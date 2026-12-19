//! The maintenance of the demo home (`NUNSOLAR_DEMO_SEED=full`): four Library
//! items with their purchase and warranty, tasks from the templates and a
//! short history, so the Maintenance page of the simulated home has
//! something on it. Every date is counted from the day the demo is first
//! started: one warranty ended, one about to end, one task overdue. Like the
//! demo's devices, it is added once, to a home that has none of it yet.

use std::sync::Arc;

use chrono::{Duration, Months, NaiveDate};
use nunsolar_core::now_ms;

use super::repo::{self, Log, Ownership, Task};
use super::{add_months, format_date, reminders, state, templates, today};
use crate::app::App;
use crate::routes_library as library;

/// The warranty about to end has about this many days left.
const ENDING_IN_DAYS: i64 = 45;
/// The ended one ended about this many days ago.
const ENDED_DAYS_AGO: i64 = 70;

/// A purchase on `purchased_at` with a warranty of `months`.
fn purchase(purchased_at: NaiveDate, months: u32, store: &str, price: f64, source: &str) -> Ownership {
    Ownership {
        purchased_at: Some(format_date(purchased_at)),
        store: store.into(),
        price: Some(price),
        warranty_months: Some(months as i64),
        warranty_until: Some(format_date(add_months(purchased_at, months))),
        warranty_source: source.into(),
        catalog_id: None,
        receipt_document_id: None,
        updated_at: 0,
    }
}

/// The day to have bought something so that a warranty of `months` ends
/// `days_left` days after `today` (before it when negative). Months have
/// different lengths, so the end can come out up to 3 days earlier.
pub fn bought_for(today: NaiveDate, months: u32, days_left: i64) -> NaiveDate {
    let end = today + Duration::days(days_left);
    end.checked_sub_months(Months::new(months)).unwrap_or(end)
}

fn template_title(id: &str, english: bool) -> String {
    let template = templates::TEMPLATES.iter().find(|t| t.id == id).expect("a template of the list");
    let title = if english { template.title_en } else { template.title_pt };
    title.to_string()
}

fn every_days(id: &str) -> i64 {
    templates::TEMPLATES.iter().find(|t| t.id == id).map_or(90, |t| t.every_days)
}

/// A task from a template, due `due_in` days from `today`.
fn task(today: NaiveDate, item_id: Option<&str>, template: &str, due_in: i64, done_days_ago: Option<i64>, english: bool) -> Task {
    Task {
        id: uuid::Uuid::new_v4().to_string(),
        item_id: item_id.map(Into::into),
        title: template_title(template, english),
        every_days: every_days(template),
        last_done_at: done_days_ago.map(|days| format_date(today - Duration::days(days))),
        next_due_at: format_date(today + Duration::days(due_in)),
        template_id: Some(template.into()),
        notes: String::new(),
        active: true,
        created_at: now_ms(),
    }
}

fn log(today: NaiveDate, item_id: Option<&str>, task_id: Option<&str>, days_ago: i64, what: &str, notes: &str, cost: Option<f64>) -> Log {
    Log {
        id: uuid::Uuid::new_v4().to_string(),
        item_id: item_id.map(Into::into),
        task_id: task_id.map(Into::into),
        done_at: format_date(today - Duration::days(days_ago)),
        what: what.into(),
        notes: notes.into(),
        cost,
        created_at: now_ms(),
    }
}

/// Adds the demo home's maintenance, seen from `today`. `false` when the
/// home already has Library items or maintenance of its own: nothing is added then.
pub fn seed_on(app: &App, today: NaiveDate) -> anyhow::Result<bool> {
    let failed = |_| anyhow::anyhow!("the Library could not be read or written");
    state(app);
    if !library::all_items(app).map_err(failed)?.is_empty() || !app.store.with_conn(repo::is_empty)? {
        return Ok(false);
    }
    let english = reminders::is_english(&app.store.settings().unwrap_or_default());
    let pick = |pt: &'static str, en: &'static str| if english { en } else { pt };
    // The demo's own devices, where the item is one of them.
    let devices = app.store.devices().unwrap_or_default();
    let device = |kind: &str| devices.iter().find(|d| d.kind == kind).map(|d| d.id.clone());
    let add = |name: &str, category: &str, brand: &str, model: &str, device_kind: Option<&str>| {
        library::add_item(app, name, category, brand, model, device_kind.and_then(device)).map_err(failed)
    };

    let inverter = add(pick("Inversores Felicity (2 × 5 kW)", "Felicity inverters (2 × 5 kW)"), "inverter", "Felicity Solar", "IVEM5048", Some("felicity_inverter"))?;
    let battery = add(pick("Banco de baterias principal", "Main battery bank"), "battery", "", "LiFePO4 48 V 100 Ah × 4", Some("lifepo4_battery"))?;
    let panels = add(pick("Painéis do telhado", "Roof panels"), "panel", "", "550 W × 12", None)?;
    let station = add("EcoFlow Delta 2", "power_station", "EcoFlow", "DELTA 2", Some("ecoflow_delta"))?;

    // The solar system was bought on one day: the inverters' two years are about to end,
    // the batteries' five and the panels' twelve are not. The power station is older.
    let installed = bought_for(today, 24, ENDING_IN_DAYS);
    let solar_store = pick("Loja Solar Exemplo", "Example Solar Store");
    let ownerships = [
        (&inverter.id, purchase(installed, 24, solar_store, 8900.0, "receipt")),
        (&battery.id, purchase(installed, 60, solar_store, 21600.0, "typed")),
        (&panels.id, purchase(installed, 144, solar_store, 14400.0, "typed")),
        (&station.id, purchase(bought_for(today, 24, -ENDED_DAYS_AGO), 24, pick("Eletrônicos Exemplo", "Example Electronics"), 5499.0, "typed")),
    ];

    // One overdue, one soon, one far, and one of the whole house.
    let clean_panels = task(today, Some(&panels.id), "panel-clean", -5, Some(95), english);
    let tasks = [
        task(today, Some(&inverter.id), "inverter-dust", 12, None, english),
        task(today, Some(&battery.id), "battery-balance", 200, None, english),
        task(today, None, "breaker-test", 20, None, english),
    ];
    let logs = [
        log(today, Some(&panels.id), Some(&clean_panels.id), 95, &clean_panels.title, pick("Com água e pano macio", "With water and a soft cloth"), None),
        log(today, Some(&inverter.id), None, 60, pick("Troca da ventoinha", "Fan replaced"), pick("Rolamento com ruído", "Noisy bearing"), Some(85.5)),
        log(today, None, None, 20, pick("Reaperto dos terminais do quadro elétrico", "Retightened the terminals of the main panel"), "", None),
    ];

    app.store.with_conn(|c| {
        let tx = c.unchecked_transaction()?;
        for (item_id, ownership) in &ownerships {
            repo::put_ownership(&tx, item_id, ownership)?;
        }
        for task in std::iter::once(&clean_panels).chain(&tasks) {
            repo::insert_task(&tx, task)?;
        }
        for log in &logs {
            repo::insert_log(&tx, log)?;
        }
        tx.commit()?;
        anyhow::Ok(())
    })?;
    Ok(true)
}

/// Adds the demo home's maintenance when the instance is a demo that has none yet.
pub fn seed(app: &Arc<App>) {
    if !app.is_demo() {
        return;
    }
    match seed_on(app, today(app)) {
        Ok(true) => tracing::info!("Maintenance: demo data added"),
        Ok(false) => {}
        Err(e) => tracing::warn!("Maintenance: demo data not added: {e:#}"),
    }
}

#[cfg(test)]
mod tests {
    use super::super::tests::{d, new_app, new_demo_app, serve, Api};
    use super::super::warranty_state;
    use super::*;

    #[test]
    fn the_warranty_ends_about_as_many_days_from_today_as_asked() {
        // Two years of todays, a leap day among them.
        let first = d("2027-01-01");
        for offset in 0..800 {
            let today = first + Duration::days(offset);
            for (months, days_left) in [(24, ENDING_IN_DAYS), (24, -ENDED_DAYS_AGO), (60, 400)] {
                let end = add_months(bought_for(today, months, days_left), months);
                let off = (today + Duration::days(days_left) - end).num_days();
                assert!((0..=3).contains(&off), "{today} {months} {days_left}: {off} days earlier");
            }
            let (left, status) = warranty_state(add_months(bought_for(today, 24, ENDING_IN_DAYS), 24), today);
            assert!((42..=45).contains(&left) && status == "ending", "{today}: {left} {status}");
            let (left, status) = warranty_state(add_months(bought_for(today, 24, -ENDED_DAYS_AGO), 24), today);
            assert!((-73..=-70).contains(&left) && status == "expired", "{today}: {left} {status}");
        }
    }

    async fn demo() -> (Arc<App>, Api) {
        let app = new_demo_app();
        let url = serve(app.clone()).await;
        (app, Api { http: reqwest::Client::new(), url })
    }

    fn texts<'a>(list: &'a serde_json::Value, key: &str) -> Vec<&'a str> {
        list.as_array().unwrap().iter().map(|v| v[key].as_str().unwrap_or("")).collect()
    }

    #[tokio::test]
    async fn the_demo_home_gets_warranties_tasks_and_a_history_counted_from_today() {
        let (app, api) = demo().await;
        seed(&app);
        let (status, seen) = api.get("/api/maintenance/overview").await;
        assert_eq!(status, 200);
        assert_eq!(seen["counts"], serde_json::json!({"overdue": 1, "next30": 2, "warrantiesEnding": 1}));

        assert_eq!(texts(&seen["warranties"], "itemName"), ["EcoFlow Delta 2", "Inversores Felicity (2 × 5 kW)", "Banco de baterias principal", "Painéis do telhado"]);
        assert_eq!(texts(&seen["warranties"], "status"), ["expired", "ending", "active", "active"]);
        assert_eq!(texts(&seen["warranties"], "source"), ["typed", "receipt", "typed", "typed"]);
        let ending = &seen["warranties"][1];
        assert!((42..=45).contains(&ending["daysLeft"].as_i64().unwrap()), "{ending}");
        assert!((5..=7).contains(&ending["pct"].as_i64().unwrap()), "{ending}");
        assert_eq!(seen["warranties"][0]["pct"], 0);

        let tasks = seen["tasks"].as_array().unwrap();
        assert_eq!(tasks.iter().map(|t| t["dueInDays"].as_i64().unwrap()).collect::<Vec<_>>(), [-5, 12, 20], "the one 200 days away is not on the page");
        assert_eq!(texts(&seen["tasks"], "itemName"), ["Painéis do telhado", "Inversores Felicity (2 × 5 kW)", ""], "the last one is the house's");
        assert_eq!(tasks[0]["title"], "Limpar os painéis (água e pano macio, de manhã cedo ou no fim da tarde)");
        assert_eq!((tasks[0]["templateId"].as_str(), tasks[0]["everyDays"].as_i64()), (Some("panel-clean"), Some(90)));
        assert_eq!(tasks[2]["itemId"], serde_json::Value::Null);

        let logs = seen["logs"].as_array().unwrap();
        assert_eq!(texts(&seen["logs"], "itemName"), ["", "Inversores Felicity (2 × 5 kW)", "Painéis do telhado"]);
        assert_eq!(logs.iter().filter(|l| !l["cost"].is_null()).count(), 1);
        assert_eq!(logs[1]["cost"], 85.5);
        assert_eq!(logs[2]["taskId"], tasks[0]["id"], "the cleaning of the panels that is now overdue again");
        assert_eq!(seen["items"].as_array().unwrap().len(), 4);

        // The battery's task, 200 days away, is on its item.
        let battery = seen["items"].as_array().unwrap().iter().find(|i| i["name"] == "Banco de baterias principal").unwrap()["id"].as_str().unwrap().to_string();
        let item = api.item(&battery).await;
        assert_eq!(item["tasks"][0]["dueInDays"], 200);
        assert_eq!(item["warranty"]["status"], "active");
    }

    #[tokio::test]
    async fn it_is_added_once_and_only_to_a_demo_that_has_nothing_yet() {
        let (app, api) = demo().await;
        seed(&app);
        seed(&app);
        let (_, seen) = api.get("/api/maintenance/overview").await;
        assert_eq!((seen["items"].as_array().unwrap().len(), seen["logs"].as_array().unwrap().len()), (4, 3), "the second start adds nothing");

        // A demo whose Library already has an item of the visitor's.
        let (app, api) = demo().await;
        library::add_item(&app, "Meu inversor", "inverter", "", "", None).ok().unwrap();
        seed(&app);
        let (_, seen) = api.get("/api/maintenance/overview").await;
        assert_eq!((seen["items"].as_array().unwrap().len(), seen["tasks"].as_array().unwrap().len()), (1, 0));

        // A real installation.
        let app = new_app();
        seed(&app);
        assert!(library::all_items(&app).ok().unwrap().is_empty());
    }

    #[tokio::test]
    async fn a_demo_in_english_gets_english_names_and_titles() {
        let (app, api) = demo().await;
        app.store.set_settings(&[("locale".to_string(), "en".to_string())].into_iter().collect()).unwrap();
        seed(&app);
        let (_, seen) = api.get("/api/maintenance/overview").await;
        assert_eq!(texts(&seen["items"], "name"), ["EcoFlow Delta 2", "Felicity inverters (2 × 5 kW)", "Main battery bank", "Roof panels"]);
        assert_eq!(seen["tasks"][0]["title"], "Clean the panels (water and a soft cloth, early morning or late afternoon)");
        assert_eq!(seen["logs"][1]["what"], "Fan replaced");
    }
}
