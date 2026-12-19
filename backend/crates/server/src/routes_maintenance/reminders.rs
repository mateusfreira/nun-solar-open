//! Reminders: once an hour, a task that is due and a warranty about to end
//! become an event (Events page) and, when Telegram is set up, the same text
//! in the chat of the other alerts. What to remind of is decided by one pure
//! function, `due_reminders`. Each reminder has a key; the keys already sent
//! are kept in `maint_reminders_sent`, so each goes out once.

use std::collections::{BTreeMap, HashSet};
use std::sync::Arc;
use std::time::Duration;

use chrono::NaiveDate;
use futures_util::future::BoxFuture;
use nunsolar_core::{now_ms, EventLog};
use serde_json::{json, Value};

use super::repo;
use super::{db, format_date, parse_date, state, today};
use crate::app::App;
use crate::routes_library as library;

/// A task is reminded of on the day it is due (or first seen overdue) and
/// once more each time it has stayed overdue for this many days.
const REPEAT_DAYS: i64 = 7;
/// A warranty is reminded of when it has this many days left, or fewer.
pub const WARRANTY_DAYS: [i64; 3] = [60, 30, 7];
/// A key sent longer ago than this is forgotten.
const KEEP_KEYS_DAYS: i64 = 400;
/// The type of the events, and their `metadata.source`.
pub const EVENT_TYPE: &str = "maintenance";
const FIRST_ROUND: Duration = Duration::from_secs(30);
const EVERY: Duration = Duration::from_secs(3600);

/// A task as the reminders see it.
#[derive(Debug, Clone, PartialEq)]
pub struct DueTask {
    pub id: String,
    pub title: String,
    /// `None` for a task of the whole house.
    pub item_name: Option<String>,
    pub next_due_at: String,
    pub active: bool,
}

/// The warranty of an item, as the reminders see it.
#[derive(Debug, Clone, PartialEq)]
pub struct ItemWarranty {
    pub item_id: String,
    pub item_name: String,
    pub until: String,
}

#[derive(Debug, Clone, PartialEq)]
pub enum About {
    /// `days_overdue` is 0 on the day the task is due.
    Task {
        task_id: String,
        title: String,
        item_name: Option<String>,
        days_overdue: i64,
    },
    Warranty {
        item_id: String,
        item_name: String,
        days_left: i64,
        until: NaiveDate,
    },
}

#[derive(Debug, Clone, PartialEq)]
pub struct Reminder {
    pub about: About,
    /// What to record once it went out.
    pub keys: Vec<String>,
}

/// The reminders to send now, tasks first, each list in the order given.
///
/// A task (active, due today or before): key `task:<id>:<nextDueAt>:<n>`,
/// where `n` counts the whole weeks it is overdue. So it is reminded of
/// once when it falls due and again every 7 days; done, its next date
/// changes and the keys start again.
///
/// A warranty (not ended): key `warranty:<itemId>:<until>:<days>` for each
/// of 60, 30 and 7 days that it has reached. Several of them new at once
/// (a warranty first seen with 20 days left) are ONE reminder that records
/// them all. A changed end date gives new keys.
pub fn due_reminders(today: NaiveDate, tasks: &[DueTask], warranties: &[ItemWarranty], sent: &HashSet<String>) -> Vec<Reminder> {
    let mut reminders = vec![];
    for task in tasks.iter().filter(|t| t.active) {
        let Some(due) = parse_date(&task.next_due_at) else { continue };
        let days_overdue = (today - due).num_days();
        if days_overdue < 0 {
            continue;
        }
        let key = format!("task:{}:{}:{}", task.id, format_date(due), days_overdue / REPEAT_DAYS);
        if !sent.contains(&key) {
            let about = About::Task { task_id: task.id.clone(), title: task.title.clone(), item_name: task.item_name.clone(), days_overdue };
            reminders.push(Reminder { about, keys: vec![key] });
        }
    }
    for warranty in warranties {
        let Some(until) = parse_date(&warranty.until) else { continue };
        let days_left = (until - today).num_days();
        if days_left < 0 {
            continue;
        }
        let keys: Vec<String> = WARRANTY_DAYS
            .iter()
            .filter(|days| days_left <= **days)
            .map(|days| format!("warranty:{}:{}:{days}", warranty.item_id, format_date(until)))
            .filter(|key| !sent.contains(key))
            .collect();
        if !keys.is_empty() {
            let about = About::Warranty { item_id: warranty.item_id.clone(), item_name: warranty.item_name.clone(), days_left, until };
            reminders.push(Reminder { about, keys });
        }
    }
    reminders
}

/// The text of a reminder, the same in the event and on Telegram.
pub fn text(about: &About, english: bool) -> String {
    match about {
        About::Task { title, item_name, days_overdue, .. } => {
            let item = item_name.as_deref().map(|name| format!(" ({name})")).unwrap_or_default();
            if english {
                let when = match days_overdue {
                    0 => "is due today".to_string(),
                    1 => "is 1 day overdue".to_string(),
                    n => format!("is {n} days overdue"),
                };
                format!("🛠️ Maintenance: *{title}* {when}{item}. Mark it done in NunSolar → Maintenance.")
            } else {
                let when = match days_overdue {
                    0 => "vence hoje".to_string(),
                    1 => "venceu há 1 dia".to_string(),
                    n => format!("venceu há {n} dias"),
                };
                format!("🛠️ Manutenção: *{title}* {when}{item}. Marque como feito em NunSolar → Manutenção.")
            }
        }
        About::Warranty { item_name, days_left, until, .. } => {
            let date = until.format("%d/%m/%Y");
            if english {
                let when = match days_left {
                    0 => "ends today".to_string(),
                    1 => "ends in 1 day".to_string(),
                    n => format!("ends in {n} days"),
                };
                format!("🛡️ Warranty: the warranty of *{item_name}* {when} ({date}).")
            } else {
                let when = match days_left {
                    0 => "acaba hoje".to_string(),
                    1 => "acaba em 1 dia".to_string(),
                    n => format!("acaba em {n} dias"),
                };
                format!("🛡️ Garantia: a garantia de *{item_name}* {when} ({date}).")
            }
        }
    }
}

/// What the event carries besides the text.
fn metadata(reminder: &Reminder) -> Value {
    match &reminder.about {
        About::Task { task_id, days_overdue, .. } => json!({"source": EVENT_TYPE, "kind": "task", "taskId": task_id, "daysOverdue": days_overdue, "keys": reminder.keys}),
        About::Warranty { item_id, days_left, .. } => json!({"source": EVENT_TYPE, "kind": "warranty", "itemId": item_id, "daysLeft": days_left, "keys": reminder.keys}),
    }
}

/// A text for the house's Telegram chat.
pub struct Message {
    pub token: String,
    pub chat: String,
    pub text: String,
}

/// Sends a message on Telegram. A seam: unit tests put their own in the
/// module state, so none of them reaches Telegram.
pub type Telegram = Arc<dyn Fn(Message) -> BoxFuture<'static, anyhow::Result<()>> + Send + Sync>;

/// The real one: the same call as the other alerts.
#[cfg(not(test))]
fn telegram() -> Telegram {
    Arc::new(|m: Message| {
        Box::pin(async move {
            let http = reqwest::Client::builder().timeout(Duration::from_secs(20)).build()?;
            crate::app::send_telegram(&http, &m.token, &m.chat, &m.text).await
        })
    })
}

/// In unit tests there is no real one.
#[cfg(test)]
fn telegram() -> Telegram {
    Arc::new(|_| Box::pin(async { anyhow::bail!("unit tests do not send on Telegram") }))
}

/// The bot token and the chat of the house's alerts, when both are set. The
/// demo never sends on Telegram.
pub fn telegram_target(settings: &BTreeMap<String, String>, demo: bool) -> Option<(String, String)> {
    if demo {
        return None;
    }
    let set = |key: &str| settings.get(key).filter(|v| !v.is_empty()).cloned();
    Some((set("telegram_bot_token")?, set("telegram_chat_id")?))
}

/// English only when the house chose it; Portuguese otherwise.
pub fn is_english(settings: &BTreeMap<String, String>) -> bool {
    settings.get("locale").map(String::as_str) == Some("en")
}

/// One round, seen from `today`: for each reminder that is due, the event,
/// the Telegram message (its failure stops nothing) and then the record
/// that it went out. Returns how many went out.
pub async fn run(app: &Arc<App>, today: NaiveDate) -> usize {
    let Ok(items) = library::all_items(app) else { return 0 };
    let Ok((all_tasks, ownerships, sent)) = db(app, |c| Ok((repo::all_tasks(c)?, repo::warranties(c)?, repo::sent_keys(c)?))) else { return 0 };
    let name_of = |id: &str| items.iter().find(|i| i.id == id).map(|i| i.name.clone());
    let tasks: Vec<DueTask> = all_tasks
        .into_iter()
        .map(|t| DueTask { item_name: t.item_id.as_deref().and_then(name_of), id: t.id, title: t.title, next_due_at: t.next_due_at, active: t.active })
        .collect();
    let warranties: Vec<ItemWarranty> =
        ownerships.into_iter().filter_map(|(item_id, o)| Some(ItemWarranty { item_name: name_of(&item_id)?, item_id, until: o.warranty_until? })).collect();
    let reminders = due_reminders(today, &tasks, &warranties, &sent);

    let settings = app.store.settings().unwrap_or_default();
    let english = is_english(&settings);
    let target = telegram_target(&settings, app.is_demo());
    let send = state(app).telegram.lock().unwrap_or_else(|p| p.into_inner()).clone().unwrap_or_else(telegram);
    let mut out = 0;
    for reminder in &reminders {
        let message = text(&reminder.about, english);
        let mut event = EventLog::new(EVENT_TYPE, message.clone(), now_ms());
        event.metadata = Some(metadata(reminder));
        app.emit_event(event);
        if let Some((token, chat)) = &target {
            if let Err(e) = send(Message { token: token.clone(), chat: chat.clone(), text: message }).await {
                // The error may quote the request's address, which has the token in it.
                tracing::warn!("Maintenance: Telegram reminder failed: {}", format!("{e:#}").replace(token.as_str(), "<token>"));
            }
        }
        if db(app, |c| repo::mark_sent(c, &reminder.keys, now_ms())).is_err() {
            // Not recorded: stop here, so the rest is not sent again and again without a record.
            break;
        }
        out += 1;
    }
    if out > 0 {
        tracing::info!(reminders = out, "Maintenance: reminders sent");
    }
    let _ = db(app, |c| repo::prune_sent(c, now_ms() - KEEP_KEYS_DAYS * 86_400_000));
    out
}

/// Starts the reminders of this instance: a first round shortly after
/// start-up, then one every hour.
pub fn start(app: &Arc<App>) {
    if state(app).reminding.set(()).is_err() {
        return;
    }
    let weak = Arc::downgrade(app);
    tokio::spawn(async move {
        tokio::time::sleep(FIRST_ROUND).await;
        loop {
            let Some(app) = weak.upgrade() else { return };
            run(&app, today(&app)).await;
            drop(app);
            tokio::time::sleep(EVERY).await;
        }
    });
}

#[cfg(test)]
mod tests {
    use std::sync::Mutex;

    use super::super::tests::{d, day, new_demo_app, start as start_app};
    use super::*;

    const DUE: &str = "2026-03-10";

    fn task(next_due_at: &str) -> DueTask {
        DueTask { id: "t1".into(), title: "Limpar os painéis".into(), item_name: Some("Painéis do telhado".into()), next_due_at: next_due_at.into(), active: true }
    }

    fn warranty(until: &str) -> ItemWarranty {
        ItemWarranty { item_id: "it1".into(), item_name: "Inversor Felicity".into(), until: until.into() }
    }

    /// A house that remembers what was sent, as the loop does: the keys of
    /// what a day gave are recorded before the next day is seen.
    #[derive(Default)]
    struct House {
        tasks: Vec<DueTask>,
        warranties: Vec<ItemWarranty>,
        sent: HashSet<String>,
    }

    impl House {
        /// The reminders of a day, recorded as sent.
        fn on(&mut self, today: NaiveDate) -> Vec<Reminder> {
            let reminders = due_reminders(today, &self.tasks, &self.warranties, &self.sent);
            self.sent.extend(reminders.iter().flat_map(|r| r.keys.clone()));
            reminders
        }

        /// The keys of the reminders of a day.
        fn keys_on(&mut self, today: NaiveDate) -> Vec<String> {
            self.on(today).into_iter().flat_map(|r| r.keys).collect()
        }
    }

    /// `days` after the day the task is due (before it when negative).
    fn after(days: i64) -> NaiveDate {
        d(DUE) + chrono::Duration::days(days)
    }

    #[test]
    fn a_due_task_notifies_once_and_again_each_seven_days() {
        let mut house = House { tasks: vec![task(DUE)], ..House::default() };
        assert_eq!(house.keys_on(after(-1)), Vec::<String>::new(), "not due yet");
        let first = house.on(after(0));
        assert_eq!(first.len(), 1);
        assert_eq!(first[0].keys, ["task:t1:2026-03-10:0"]);
        assert_eq!(first[0].about, About::Task { task_id: "t1".into(), title: "Limpar os painéis".into(), item_name: Some("Painéis do telhado".into()), days_overdue: 0 });
        assert_eq!(house.keys_on(after(0)), Vec::<String>::new(), "the same day, an hour later");
        for late in 1..=6 {
            assert_eq!(house.keys_on(after(late)), Vec::<String>::new(), "{late} days late");
        }
        assert_eq!(house.keys_on(after(7)), ["task:t1:2026-03-10:1"]);
        for late in 8..=13 {
            assert_eq!(house.keys_on(after(late)), Vec::<String>::new(), "{late} days late");
        }
        let third = house.on(after(14));
        assert_eq!(third[0].keys, ["task:t1:2026-03-10:2"]);
        assert!(matches!(third[0].about, About::Task { days_overdue: 14, .. }));
    }

    #[test]
    fn a_task_first_seen_overdue_notifies_then_and_on_the_next_whole_week() {
        let mut house = House { tasks: vec![task(DUE)], ..House::default() };
        let first = house.on(after(3));
        assert_eq!(first[0].keys, ["task:t1:2026-03-10:0"]);
        assert!(matches!(first[0].about, About::Task { days_overdue: 3, .. }));
        assert_eq!(house.keys_on(after(6)), Vec::<String>::new());
        assert_eq!(house.keys_on(after(7)), ["task:t1:2026-03-10:1"]);
    }

    #[test]
    fn a_done_task_starts_over_and_an_inactive_one_never_notifies() {
        let mut house = House { tasks: vec![task(DUE)], ..House::default() };
        assert_eq!(house.keys_on(after(0)), ["task:t1:2026-03-10:0"]);
        // Done 2 days late: the next date is 90 days after that day.
        house.tasks = vec![task("2026-06-10")];
        assert_eq!(house.keys_on(after(2)), Vec::<String>::new());
        assert_eq!(house.keys_on(d("2026-06-10")), ["task:t1:2026-06-10:0"]);

        let mut stopped = House { tasks: vec![DueTask { active: false, ..task(DUE) }], ..House::default() };
        for late in [0, 7, 14, 400] {
            assert_eq!(stopped.keys_on(after(late)), Vec::<String>::new(), "{late} days late");
        }
    }

    #[test]
    fn a_house_task_and_a_date_that_is_not_one() {
        let mut house = House { tasks: vec![DueTask { id: "t2".into(), item_name: None, ..task(DUE) }, task("not a date")], ..House::default() };
        let reminders = house.on(after(0));
        assert_eq!(reminders.len(), 1);
        assert!(matches!(&reminders[0].about, About::Task { task_id, item_name: None, .. } if task_id == "t2"));
    }

    /// `left` days before the warranty ends.
    fn before(until: &str, left: i64) -> NaiveDate {
        d(until) - chrono::Duration::days(left)
    }

    #[test]
    fn a_warranty_notifies_at_sixty_thirty_and_seven_days() {
        const END: &str = "2027-03-10";
        let mut house = House { warranties: vec![warranty(END)], ..House::default() };
        assert_eq!(house.keys_on(before(END, 61)), Vec::<String>::new());
        let first = house.on(before(END, 60));
        assert_eq!(first.len(), 1);
        assert_eq!(first[0].keys, ["warranty:it1:2027-03-10:60"]);
        assert_eq!(first[0].about, About::Warranty { item_id: "it1".into(), item_name: "Inversor Felicity".into(), days_left: 60, until: d(END) });
        assert_eq!(house.keys_on(before(END, 60)), Vec::<String>::new(), "the same day, an hour later");
        assert_eq!(house.keys_on(before(END, 45)), Vec::<String>::new());
        assert_eq!(house.keys_on(before(END, 30)), ["warranty:it1:2027-03-10:30"]);
        assert_eq!(house.keys_on(before(END, 8)), Vec::<String>::new());
        assert_eq!(house.keys_on(before(END, 7)), ["warranty:it1:2027-03-10:7"]);
        assert_eq!(house.keys_on(before(END, 0)), Vec::<String>::new(), "the last day, after the 7 days one went out");
        assert_eq!(house.keys_on(before(END, -1)), Vec::<String>::new(), "ended");
    }

    #[test]
    fn a_warranty_first_seen_late_is_one_reminder_that_records_what_it_passed() {
        const END: &str = "2027-03-10";
        let mut house = House { warranties: vec![warranty(END)], ..House::default() };
        let first = house.on(before(END, 20));
        assert_eq!(first.len(), 1, "one reminder, not one for 60 and one for 30");
        assert_eq!(first[0].keys, ["warranty:it1:2027-03-10:60", "warranty:it1:2027-03-10:30"]);
        assert!(matches!(first[0].about, About::Warranty { days_left: 20, .. }));
        assert_eq!(house.keys_on(before(END, 19)), Vec::<String>::new());
        assert_eq!(house.keys_on(before(END, 7)), ["warranty:it1:2027-03-10:7"]);

        let mut last_day = House { warranties: vec![warranty(END)], ..House::default() };
        let only = last_day.on(d(END));
        assert_eq!(only.len(), 1);
        assert_eq!(only[0].keys.len(), 3, "60, 30 and 7 at once");
        assert!(matches!(only[0].about, About::Warranty { days_left: 0, .. }));
    }

    #[test]
    fn a_changed_end_date_notifies_again_and_an_ended_warranty_never_does() {
        let mut house = House { warranties: vec![warranty("2027-03-10")], ..House::default() };
        let today = d("2027-02-20");
        assert_eq!(house.keys_on(today).len(), 2);
        assert_eq!(house.keys_on(today), Vec::<String>::new());
        house.warranties = vec![warranty("2027-03-20")];
        assert_eq!(house.keys_on(today), ["warranty:it1:2027-03-20:60", "warranty:it1:2027-03-20:30"]);

        let mut ended = House { warranties: vec![warranty("2027-03-10"), warranty("not a date")], ..House::default() };
        for late in [1, 30, 400] {
            assert_eq!(ended.keys_on(before("2027-03-10", -late)), Vec::<String>::new(), "{late} days after the end");
        }
    }

    #[test]
    fn tasks_come_first_and_each_list_keeps_its_order() {
        let tasks = [DueTask { id: "b".into(), ..task(DUE) }, DueTask { id: "a".into(), ..task(DUE) }];
        let warranties = [ItemWarranty { item_id: "z".into(), ..warranty("2026-03-20") }, ItemWarranty { item_id: "y".into(), ..warranty("2026-03-15") }];
        let keys: Vec<String> = due_reminders(d(DUE), &tasks, &warranties, &HashSet::new()).into_iter().map(|r| r.keys[0].clone()).collect();
        assert_eq!(keys, ["task:b:2026-03-10:0", "task:a:2026-03-10:0", "warranty:z:2026-03-20:60", "warranty:y:2026-03-15:60"]);
    }

    fn task_text(item_name: Option<&str>, days_overdue: i64, english: bool) -> String {
        text(&About::Task { task_id: "t1".into(), title: "Limpar os painéis".into(), item_name: item_name.map(Into::into), days_overdue }, english)
    }

    fn warranty_text(days_left: i64, english: bool) -> String {
        text(&About::Warranty { item_id: "it1".into(), item_name: "Inversor Felicity".into(), days_left, until: d("2027-03-10") }, english)
    }

    #[test]
    fn the_texts_in_portuguese() {
        assert_eq!(
            task_text(Some("Painéis do telhado"), 0, false),
            "🛠️ Manutenção: *Limpar os painéis* vence hoje (Painéis do telhado). Marque como feito em NunSolar → Manutenção."
        );
        assert_eq!(
            task_text(Some("Painéis do telhado"), 5, false),
            "🛠️ Manutenção: *Limpar os painéis* venceu há 5 dias (Painéis do telhado). Marque como feito em NunSolar → Manutenção."
        );
        assert_eq!(task_text(None, 1, false), "🛠️ Manutenção: *Limpar os painéis* venceu há 1 dia. Marque como feito em NunSolar → Manutenção.", "the house's, one day");
        assert_eq!(task_text(None, 0, false), "🛠️ Manutenção: *Limpar os painéis* vence hoje. Marque como feito em NunSolar → Manutenção.");
        assert_eq!(warranty_text(45, false), "🛡️ Garantia: a garantia de *Inversor Felicity* acaba em 45 dias (10/03/2027).");
        assert_eq!(warranty_text(1, false), "🛡️ Garantia: a garantia de *Inversor Felicity* acaba em 1 dia (10/03/2027).");
        assert_eq!(warranty_text(0, false), "🛡️ Garantia: a garantia de *Inversor Felicity* acaba hoje (10/03/2027).");
    }

    #[test]
    fn the_texts_in_english() {
        assert_eq!(task_text(Some("Roof panels"), 0, true), "🛠️ Maintenance: *Limpar os painéis* is due today (Roof panels). Mark it done in NunSolar → Maintenance.");
        assert_eq!(task_text(Some("Roof panels"), 5, true), "🛠️ Maintenance: *Limpar os painéis* is 5 days overdue (Roof panels). Mark it done in NunSolar → Maintenance.");
        assert_eq!(task_text(None, 1, true), "🛠️ Maintenance: *Limpar os painéis* is 1 day overdue. Mark it done in NunSolar → Maintenance.");
        assert_eq!(warranty_text(45, true), "🛡️ Warranty: the warranty of *Inversor Felicity* ends in 45 days (10/03/2027).");
        assert_eq!(warranty_text(1, true), "🛡️ Warranty: the warranty of *Inversor Felicity* ends in 1 day (10/03/2027).");
        assert_eq!(warranty_text(0, true), "🛡️ Warranty: the warranty of *Inversor Felicity* ends today (10/03/2027).");
    }

    fn settings(entries: &[(&str, &str)]) -> BTreeMap<String, String> {
        entries.iter().map(|(k, v)| (k.to_string(), v.to_string())).collect()
    }

    #[test]
    fn telegram_needs_the_token_and_the_chat_and_is_never_for_the_demo() {
        let both = settings(&[("telegram_bot_token", "TOKEN"), ("telegram_chat_id", "42")]);
        assert_eq!(telegram_target(&both, false), Some(("TOKEN".into(), "42".into())));
        assert_eq!(telegram_target(&both, true), None, "the demo");
        assert_eq!(telegram_target(&settings(&[("telegram_bot_token", "TOKEN")]), false), None);
        assert_eq!(telegram_target(&settings(&[("telegram_bot_token", "TOKEN"), ("telegram_chat_id", "")]), false), None);
        assert_eq!(telegram_target(&settings(&[("telegram_chat_id", "42")]), false), None);
        assert_eq!(telegram_target(&settings(&[]), false), None);
    }

    #[test]
    fn english_only_when_the_house_chose_it() {
        assert!(is_english(&settings(&[("locale", "en")])));
        assert!(!is_english(&settings(&[("locale", "pt-BR")])));
        assert!(!is_english(&settings(&[])), "not chosen yet: Portuguese");
    }

    // ── a round, on a real instance with an in-memory database ──

    /// A sender that records what it is given and fails or not, in place of Telegram.
    fn fake_telegram(app: &App, fails: bool) -> Arc<Mutex<Vec<(String, String, String)>>> {
        let seen = Arc::new(Mutex::new(vec![]));
        let log = seen.clone();
        let send: Telegram = Arc::new(move |m: Message| {
            log.lock().unwrap().push((m.token, m.chat, m.text));
            Box::pin(async move {
                if fails {
                    anyhow::bail!("error sending request for url (https://api.telegram.org/botTOKEN/sendMessage)")
                }
                Ok(())
            })
        });
        *state(app).telegram.lock().unwrap() = Some(send);
        seen
    }

    fn events(app: &App) -> Vec<EventLog> {
        let mut events = app.store.events_by_type(EVENT_TYPE, 100).unwrap();
        events.sort_by_key(|e| e.id);
        events
    }

    fn set(app: &App, entries: &[(&str, &str)]) {
        app.store.set_settings(&settings(entries)).unwrap();
    }

    /// An item whose warranty ends in 20 days, a task of it 3 days overdue and a task of the house due today.
    fn seed(app: &App, today: NaiveDate) {
        let item = library::add_item(app, "Inversor Felicity", "inverter", "", "", None).ok().unwrap();
        state(app);
        app.store
            .with_conn(|c| {
                let ownership = super::super::parse_ownership(&json!({"warrantyUntil": day(today, 20)})).unwrap();
                repo::put_ownership(c, &item.id, &ownership)?;
                let task = |id: &str, item_id: Option<&str>, title: &str, plus: i64| repo::Task {
                    id: id.into(),
                    item_id: item_id.map(Into::into),
                    title: title.into(),
                    every_days: 90,
                    last_done_at: None,
                    next_due_at: day(today, plus),
                    template_id: None,
                    notes: String::new(),
                    active: true,
                    created_at: 1,
                };
                repo::insert_task(c, &task("t-item", Some(&item.id), "Limpar a poeira", -3))?;
                repo::insert_task(c, &task("t-house", None, "Testar os disjuntores", 0))?;
                repo::insert_task(c, &task("t-later", None, "Daqui a um mês", 31))?;
                anyhow::Ok(())
            })
            .unwrap();
    }

    #[tokio::test]
    async fn a_round_writes_the_events_records_them_and_does_not_repeat() {
        let (app, _, today) = start_app().await;
        seed(&app, today);
        assert_eq!(run(&app, today).await, 3);
        let written = events(&app);
        let date = (today + chrono::Duration::days(20)).format("%d/%m/%Y");
        assert_eq!(
            written.iter().map(|e| e.message.as_str()).collect::<Vec<_>>(),
            [
                "🛠️ Manutenção: *Limpar a poeira* venceu há 3 dias (Inversor Felicity). Marque como feito em NunSolar → Manutenção.",
                "🛠️ Manutenção: *Testar os disjuntores* vence hoje. Marque como feito em NunSolar → Manutenção.",
                format!("🛡️ Garantia: a garantia de *Inversor Felicity* acaba em 20 dias ({date}).").as_str(),
            ]
        );
        let meta = written[0].metadata.clone().unwrap();
        assert_eq!(
            (meta["source"].as_str(), meta["kind"].as_str(), meta["taskId"].as_str(), meta["daysOverdue"].as_i64()),
            (Some("maintenance"), Some("task"), Some("t-item"), Some(3))
        );
        let meta = written[2].metadata.clone().unwrap();
        assert_eq!((meta["source"].as_str(), meta["kind"].as_str(), meta["daysLeft"].as_i64()), (Some("maintenance"), Some("warranty"), Some(20)));
        assert_eq!(meta["keys"].as_array().unwrap().len(), 2, "60 and 30");
        let sent = app.store.with_conn(repo::sent_keys).unwrap();
        assert_eq!(sent.len(), 4, "two tasks, and 60 and 30 of the warranty");

        assert_eq!(run(&app, today).await, 0, "an hour later");
        assert_eq!(events(&app).len(), 3);
        // A week later the two tasks are still not done; the warranty has 13 days left, nothing new.
        assert_eq!(run(&app, today + chrono::Duration::days(7)).await, 2);
        assert_eq!(events(&app).len(), 5);
        assert!(events(&app)[3].message.contains("venceu há 10 dias"), "{}", events(&app)[3].message);
    }

    #[tokio::test]
    async fn a_house_in_english_gets_the_english_texts() {
        let (app, _, today) = start_app().await;
        seed(&app, today);
        set(&app, &[("locale", "en")]);
        assert_eq!(run(&app, today).await, 3);
        let written = events(&app);
        assert_eq!(written[0].message, "🛠️ Maintenance: *Limpar a poeira* is 3 days overdue (Inversor Felicity). Mark it done in NunSolar → Maintenance.");
        assert!(written[2].message.starts_with("🛡️ Warranty: the warranty of *Inversor Felicity* ends in 20 days ("), "{}", written[2].message);
    }

    #[tokio::test]
    async fn telegram_gets_the_same_text_in_the_house_chat() {
        let (app, _, today) = start_app().await;
        seed(&app, today);
        set(&app, &[("telegram_bot_token", "TOKEN"), ("telegram_chat_id", "42")]);
        let seen = fake_telegram(&app, false);
        assert_eq!(run(&app, today).await, 3);
        let messages = seen.lock().unwrap().clone();
        let written = events(&app);
        assert_eq!(messages.len(), 3);
        for (message, event) in messages.iter().zip(&written) {
            assert_eq!(message, &("TOKEN".to_string(), "42".to_string(), event.message.clone()));
        }
        assert_eq!(run(&app, today).await, 0);
        assert_eq!(seen.lock().unwrap().len(), 3, "nothing is sent twice");
    }

    #[tokio::test]
    async fn telegram_failing_stops_neither_the_event_nor_the_record() {
        let (app, _, today) = start_app().await;
        seed(&app, today);
        set(&app, &[("telegram_bot_token", "TOKEN"), ("telegram_chat_id", "42")]);
        let seen = fake_telegram(&app, true);
        assert_eq!(run(&app, today).await, 3);
        assert_eq!(seen.lock().unwrap().len(), 3, "each one was tried");
        assert_eq!(events(&app).len(), 3);
        assert_eq!(app.store.with_conn(repo::sent_keys).unwrap().len(), 4);
        assert_eq!(run(&app, today).await, 0, "recorded, so not tried again");
    }

    #[tokio::test]
    async fn without_telegram_set_up_only_the_events_are_written() {
        let (app, _, today) = start_app().await;
        seed(&app, today);
        set(&app, &[("telegram_bot_token", "TOKEN")]);
        let seen = fake_telegram(&app, false);
        assert_eq!(run(&app, today).await, 3);
        assert_eq!(seen.lock().unwrap().len(), 0, "no chat");
        assert_eq!(events(&app).len(), 3);
    }

    #[tokio::test]
    async fn the_demo_writes_the_events_and_never_sends_on_telegram() {
        let app = new_demo_app();
        let today = super::super::today(&app);
        seed(&app, today);
        set(&app, &[("telegram_bot_token", "TOKEN"), ("telegram_chat_id", "42")]);
        let seen = fake_telegram(&app, false);
        assert_eq!(run(&app, today).await, 3);
        assert_eq!(seen.lock().unwrap().len(), 0);
        assert_eq!(events(&app).len(), 3);
    }

    #[tokio::test]
    async fn old_keys_are_forgotten_after_400_days() {
        let (app, _, today) = start_app().await;
        let now = now_ms();
        let days = |n: i64| now - n * 86_400_000;
        app.store
            .with_conn(|c| {
                repo::migrate(c)?;
                repo::mark_sent(c, &["old".to_string()], days(401))?;
                repo::mark_sent(c, &["kept".to_string()], days(399))
            })
            .unwrap();
        assert_eq!(run(&app, today).await, 0);
        assert_eq!(app.store.with_conn(repo::sent_keys).unwrap(), HashSet::from(["kept".to_string()]));
    }
}
