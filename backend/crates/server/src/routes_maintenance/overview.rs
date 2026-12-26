//! The whole house at once: GET /api/maintenance/overview, for the
//! Maintenance page. What is overdue or due in the next 30 days, the
//! warranty of every item that has one, the latest history and the items to
//! choose from. Everything is counted from the house's today.

use axum::Extension;
use chrono::NaiveDate;
use serde_json::{json, Value};

use super::photos::{self, Photos};
use super::repo::{self, Log, Ownership, Task};
use super::{db, format_date, ok, parse_date, tasks, today, warranty_state, Ext, Res};
use crate::routes_library as library;

/// The page lists what is overdue and what is due within this many days.
const SOON_DAYS: i64 = 30;
const MAX_LOGS: i64 = 100;

/// The share of a warranty still left, a whole number from 0 to 100: the
/// days left over the days from the purchase to the end. `None` without a
/// purchase date; 0 once it has ended.
pub fn pct_left(purchased_at: Option<NaiveDate>, until: NaiveDate, today: NaiveDate) -> Option<i64> {
    let whole = (until - purchased_at?).num_days();
    let days_left = (until - today).num_days();
    if days_left <= 0 {
        return Some(0);
    }
    // A purchase date on or after the end date has no length to take a share of.
    if whole <= 0 {
        return Some(if whole == 0 { 100 } else { 0 });
    }
    Some(((100.0 * days_left as f64 / whole as f64).round() as i64).clamp(0, 100))
}

/// What the page shows, from everything the house keeps. `items` are all
/// the Library items; `all_tasks` and `logs` come in their API order (logs
/// already cut to the latest ones) and keep it; `photos` are the logs'.
pub fn overview(today: NaiveDate, items: &[library::Item], all_tasks: &[Task], ownerships: &[(String, Ownership)], logs: &[Log], photos: &Photos) -> Value {
    // By name, capitals and small letters together; the same name by age.
    let mut by_name: Vec<&library::Item> = items.iter().collect();
    by_name.sort_by(|a, b| a.name.to_ascii_lowercase().cmp(&b.name.to_ascii_lowercase()).then(a.created_at.cmp(&b.created_at)).then(a.id.cmp(&b.id)));
    let name_of = |id: Option<&str>| id.and_then(|id| items.iter().find(|i| i.id == id)).map(|i| i.name.as_str());

    let (mut overdue, mut next30) = (0, 0);
    let mut due = vec![];
    for task in all_tasks.iter().filter(|t| t.active) {
        let days = tasks::due_in_days(task, today);
        if days > SOON_DAYS {
            continue;
        }
        if days < 0 {
            overdue += 1;
        } else {
            next30 += 1;
        }
        let mut view = tasks::task_view(task, today);
        view["itemName"] = json!(name_of(task.item_id.as_deref()));
        due.push(view);
    }

    let mut warranties = vec![];
    for item in &by_name {
        let Some((_, o)) = ownerships.iter().find(|(id, _)| *id == item.id) else { continue };
        let Some(end) = o.warranty_until.as_deref().and_then(parse_date) else { continue };
        let (days_left, status) = warranty_state(end, today);
        let row = json!({
            "itemId": item.id, "itemName": item.name, "category": item.category, "purchasedAt": o.purchased_at,
            "until": format_date(end), "daysLeft": days_left, "status": status, "source": o.warranty_source,
            "pct": pct_left(o.purchased_at.as_deref().and_then(parse_date), end, today),
        });
        warranties.push((end, row));
    }
    // A stable sort: the ones that end on the same day stay by item name.
    warranties.sort_by_key(|(end, _)| *end);
    let ending = warranties.iter().filter(|(_, w)| w["status"] == "ending").count();

    let logs: Vec<Value> = logs
        .iter()
        .map(|log| {
            let mut view = photos::log_view(log, photos);
            view["itemName"] = json!(name_of(log.item_id.as_deref()));
            view
        })
        .collect();

    json!({
        "today": format_date(today),
        "counts": {"overdue": overdue, "next30": next30, "warrantiesEnding": ending},
        "tasks": due,
        "warranties": warranties.into_iter().map(|(_, row)| row).collect::<Vec<_>>(),
        "logs": logs,
        "items": by_name.iter().map(|i| json!({"id": i.id, "name": i.name})).collect::<Vec<_>>(),
    })
}

pub async fn get_overview(Extension(app): Ext) -> Res {
    let items = library::all_items(&app)?;
    let (all_tasks, ownerships, logs) = db(&app, |c| Ok((repo::all_tasks(c)?, repo::warranties(c)?, repo::latest_logs(c, MAX_LOGS)?)))?;
    let photos = photos::photos_of(&app, &logs)?;
    Ok(ok(overview(today(&app), &items, &all_tasks, &ownerships, &logs, &photos)))
}

#[cfg(test)]
mod tests {
    use super::super::tests::{d, day, ids, start};
    use super::*;

    const TODAY: &str = "2026-12-19";

    fn item(id: &str, name: &str, category: &str) -> library::Item {
        library::Item {
            id: id.into(),
            name: name.into(),
            category: category.into(),
            brand: String::new(),
            model: String::new(),
            serial: String::new(),
            device_id: None,
            notes: String::new(),
            created_at: 1,
            doc_count: None,
        }
    }

    /// A task due `plus` days from today.
    fn task(id: &str, item: Option<&str>, plus: i64) -> Task {
        Task {
            id: id.into(),
            item_id: item.map(Into::into),
            title: format!("Tarefa {id}"),
            every_days: 90,
            last_done_at: None,
            next_due_at: day(d(TODAY), plus),
            template_id: None,
            notes: String::new(),
            active: true,
            created_at: 1,
        }
    }

    fn owned(item: &str, purchased_at: Option<&str>, until: Option<&str>, source: &str) -> (String, Ownership) {
        let o = Ownership {
            purchased_at: purchased_at.map(Into::into),
            store: String::new(),
            price: None,
            warranty_months: None,
            warranty_until: until.map(Into::into),
            warranty_source: source.into(),
            catalog_id: None,
            receipt_document_id: None,
            updated_at: 1,
        };
        (item.into(), o)
    }

    fn log(id: &str, item: Option<&str>) -> Log {
        Log { id: id.into(), item_id: item.map(Into::into), task_id: None, done_at: "2026-12-01".into(), what: "Limpeza".into(), notes: String::new(), cost: None, created_at: 1 }
    }

    #[test]
    fn counts_and_tasks_from_a_pinned_today() {
        let items = [item("it1", "Painéis do telhado", "panel")];
        let all = [
            task("t1", Some("it1"), -5),
            task("t2", None, 0),
            Task { active: false, ..task("t3", Some("it1"), 3) },
            task("t4", Some("it1"), 12),
            task("t5", Some("it1"), 30),
            task("t6", Some("it1"), 31),
        ];
        let seen = overview(d(TODAY), &items, &all, &[], &[], &Photos::new());
        assert_eq!(seen["today"], json!(TODAY));
        assert_eq!(seen["counts"], json!({"overdue": 1, "next30": 3, "warrantiesEnding": 0}));
        assert_eq!(ids(&seen["tasks"]), ["t1", "t2", "t4", "t5"], "the one 31 days away and the inactive one are left out; the order is kept");
        let days: Vec<i64> = seen["tasks"].as_array().unwrap().iter().map(|t| t["dueInDays"].as_i64().unwrap()).collect();
        assert_eq!(days, [-5, 0, 12, 30]);
        assert_eq!(
            seen["tasks"][0],
            json!({
                "id": "t1", "itemId": "it1", "itemName": "Painéis do telhado", "title": "Tarefa t1", "everyDays": 90, "lastDoneAt": null, "nextDueAt": "2026-12-14",
                "templateId": null, "notes": "", "active": true, "createdAt": 1, "dueInDays": -5, "status": "overdue"
            })
        );
        assert_eq!((&seen["tasks"][1]["itemId"], &seen["tasks"][1]["itemName"], &seen["tasks"][1]["status"]), (&Value::Null, &Value::Null, &json!("today")));
    }

    #[test]
    fn the_share_of_a_warranty_still_left() {
        let pct = |bought: Option<&str>, until: &str| pct_left(bought.map(d), d(until), d(TODAY));
        assert_eq!(pct(Some("2026-12-09"), "2026-12-29"), Some(50), "half-way");
        assert_eq!(pct(Some("2025-03-10"), "2027-03-10"), Some(11), "81 of 730 days");
        assert_eq!(pct(Some("2026-12-18"), "2028-12-18"), Some(100), "bought yesterday: 730 of 731 days rounds up");
        assert_eq!(pct(Some("2024-01-01"), "2026-12-18"), Some(0), "expired");
        assert_eq!(pct(Some("2024-01-01"), "2026-12-19"), Some(0), "ends today");
        assert_eq!(pct(None, "2027-03-10"), None, "no purchase date");
        assert_eq!(pct(Some("2027-01-01"), "2028-01-01"), Some(100), "a purchase date still to come is not more than all of it");
        assert_eq!(pct(Some("2027-03-10"), "2027-03-10"), Some(100), "bought on the day it ends");
        assert_eq!(pct(Some("2027-06-01"), "2027-03-10"), Some(0), "bought after it ends");
    }

    #[test]
    fn warranties_come_by_end_date_then_item_name_with_status_and_share() {
        let items = [
            item("it1", "inversor", "inverter"),
            item("it2", "Bateria", "battery"),
            item("it3", "Painéis", "panel"),
            item("it4", "Ar-condicionado", "ac"),
            item("it5", "Disjuntor", "breaker"),
            item("it6", "Estação", "power_station"),
        ];
        let ownerships = [
            owned("it1", Some("2025-03-10"), Some("2027-03-10"), "receipt"),
            owned("it2", None, Some("2027-03-10"), "typed"),
            owned("it3", Some("2016-12-19"), Some("2036-12-19"), "catalog"),
            owned("it4", Some("2025-11-01"), Some("2026-11-01"), "typed"),
            owned("it5", Some("2026-01-01"), None, "typed"),
            owned("gone", Some("2025-01-01"), Some("2026-12-25"), "typed"),
        ];
        let seen = overview(d(TODAY), &items, &[], &ownerships, &[], &Photos::new());
        let rows = seen["warranties"].as_array().unwrap();
        let order: Vec<&str> = rows.iter().map(|w| w["itemId"].as_str().unwrap()).collect();
        assert_eq!(order, ["it4", "it2", "it1", "it3"], "no end date, no purchase row and a deleted item are left out; the same day goes by name");
        assert_eq!(
            rows[2],
            json!({
                "itemId": "it1", "itemName": "inversor", "category": "inverter", "purchasedAt": "2025-03-10",
                "until": "2027-03-10", "daysLeft": 81, "status": "ending", "source": "receipt", "pct": 11
            })
        );
        assert_eq!((&rows[0]["status"], &rows[0]["daysLeft"], &rows[0]["pct"]), (&json!("expired"), &json!(-48), &json!(0)));
        assert_eq!((&rows[1]["status"], &rows[1]["purchasedAt"], &rows[1]["pct"]), (&json!("ending"), &Value::Null, &Value::Null));
        assert_eq!((&rows[3]["status"], &rows[3]["pct"]), (&json!("active"), &json!(50)));
        assert_eq!(seen["counts"]["warrantiesEnding"], json!(2));
    }

    #[test]
    fn logs_get_the_item_name_and_items_come_by_name() {
        let items = [item("it1", "painéis", "panel"), item("it2", "Bateria", "battery"), item("it3", "Inversor", "inverter")];
        let seen = overview(d(TODAY), &items, &[], &[], &[log("l1", Some("it3")), log("l2", None), log("l3", Some("gone"))], &Photos::new());
        assert_eq!(
            seen["logs"][0],
            json!({"id": "l1", "itemId": "it3", "itemName": "Inversor", "taskId": null, "doneAt": "2026-12-01", "what": "Limpeza", "notes": "", "cost": null, "createdAt": 1, "photos": []})
        );
        assert_eq!((&seen["logs"][1]["itemId"], &seen["logs"][1]["itemName"]), (&Value::Null, &Value::Null));
        assert_eq!(seen["logs"][2]["itemName"], Value::Null);
        assert_eq!(seen["items"], json!([{"id": "it2", "name": "Bateria"}, {"id": "it3", "name": "Inversor"}, {"id": "it1", "name": "painéis"}]));
    }

    // ── over HTTP, on a real instance with an in-memory database ──

    #[tokio::test]
    async fn an_empty_house_then_the_whole_house_and_the_item_tasks_and_logs() {
        let (_, api, today) = start().await;
        let path = "/api/maintenance/overview";
        assert_eq!(
            api.get(path).await,
            (200, json!({"today": format_date(today), "counts": {"overdue": 0, "next30": 0, "warrantiesEnding": 0}, "tasks": [], "warranties": [], "logs": [], "items": []}))
        );

        let (_, item) = api.post("/api/library/items", json!({"name": "Inversor", "category": "inverter"})).await;
        let id = item["id"].as_str().unwrap();
        let (_, house_task) = api.post("/api/maintenance/tasks", json!({"itemId": null, "title": "Podar as árvores", "everyDays": 365, "nextDueAt": day(today, -5)})).await;
        let (_, item_task) = api.post("/api/maintenance/tasks", json!({"itemId": id, "title": "Limpar as entradas de ar", "everyDays": 90, "nextDueAt": day(today, 12)})).await;
        api.post("/api/maintenance/tasks", json!({"itemId": id, "title": "Reapertar", "everyDays": 180})).await;
        let (_, house_log) = api.post("/api/maintenance/logs", json!({"itemId": null, "what": "Dedetização", "doneAt": day(today, -2)})).await;
        let (_, item_log) = api.post("/api/maintenance/logs", json!({"itemId": id, "what": "Troca do ventilador", "doneAt": day(today, -30), "cost": 85.5})).await;
        let ownership = json!({"purchasedAt": day(today, -320), "warrantyUntil": day(today, 45), "warrantySource": "receipt"});
        assert_eq!(api.put(&format!("/api/maintenance/items/{id}/ownership"), ownership).await.0, 200);

        let (status, seen) = api.get(path).await;
        assert_eq!(status, 200);
        assert_eq!(seen["counts"], json!({"overdue": 1, "next30": 1, "warrantiesEnding": 1}));
        let mut first = house_task.clone();
        first["itemName"] = Value::Null;
        let mut second = item_task.clone();
        second["itemName"] = json!("Inversor");
        assert_eq!(seen["tasks"], json!([first, second]), "the task 180 days away is not on the page");
        assert_eq!(
            seen["warranties"],
            json!([{
                "itemId": id, "itemName": "Inversor", "category": "inverter", "purchasedAt": day(today, -320),
                "until": day(today, 45), "daysLeft": 45, "status": "ending", "source": "receipt", "pct": 12
            }])
        );
        let mut latest = house_log.clone();
        latest["itemName"] = Value::Null;
        let mut older = item_log.clone();
        older["itemName"] = json!("Inversor");
        assert_eq!(seen["logs"], json!([latest, older]));
        assert_eq!(seen["items"], json!([{"id": id, "name": "Inversor"}]));

        // Removing the item takes its tasks, logs and warranty with it; the house's stay.
        assert_eq!(api.delete(&format!("/api/library/items/{id}")).await.0, 204);
        let (_, seen) = api.get(path).await;
        assert_eq!((ids(&seen["tasks"]), ids(&seen["logs"])), (vec![house_task["id"].as_str().unwrap()], vec![house_log["id"].as_str().unwrap()]));
        assert_eq!((&seen["warranties"], &seen["items"], &seen["counts"]["warrantiesEnding"]), (&json!([]), &json!([]), &json!(0)));
    }

    #[tokio::test]
    async fn only_the_latest_hundred_logs_are_sent() {
        let (app, api, _) = start().await;
        assert_eq!(api.get("/api/maintenance/overview").await.0, 200, "the tables exist from here on");
        app.store
            .with_conn(|c| {
                for n in 0..105 {
                    let done_at = format_date(d("2026-01-01") + chrono::Duration::days(n));
                    repo::insert_log(c, &Log { id: format!("l{n}"), done_at, created_at: n, ..log("", None) })?;
                }
                anyhow::Ok(())
            })
            .unwrap();
        let (_, seen) = api.get("/api/maintenance/overview").await;
        let logs = ids(&seen["logs"]);
        assert_eq!(logs.len(), 100);
        assert_eq!((logs[0], logs[99]), ("l104", "l5"), "the latest day first; the five oldest are left out");
    }
}
