//! Recurring tasks and the history of what was done: /api/maintenance/tasks,
//! /logs and /templates. A task repeats every `everyDays` days and belongs to
//! a Library item, or to the whole house (`itemId` null). Marking it done
//! records a log and counts the next date from the day it was DONE, not from
//! the day it was due. A log can also be recorded on its own.

use axum::body::Bytes;
use axum::extract::{Path, Query};
use axum::http::StatusCode;
use axum::response::{IntoResponse, Response};
use axum::{Extension, Json};
use chrono::{Duration, NaiveDate};
use nunsolar_core::now_ms;
use serde::Deserialize;
use serde_json::{json, Value};

use super::repo::{self, Log, Task};
use super::{body_object, db, err, format_date, ok, optional_date, optional_text, parse_date, templates, today, whole_number, Ext, Res};
use crate::app::App;
use crate::routes_library as library;

const MAX_TITLE_CHARS: usize = 200;
const MAX_NOTES_CHARS: usize = 2000;
const MAX_EVERY_DAYS: i64 = 3650;
const EVERY_DAYS: &str = "everyDays must be a whole number from 1 to 3650";
const NOT_AN_ITEM: &str = "itemId does not match a Library item";

// ── Dates ──

/// The next date of a task done on `done`: `every_days` days later.
pub fn next_due(done: NaiveDate, every_days: i64) -> NaiveDate {
    done.checked_add_signed(Duration::days(every_days)).unwrap_or(done)
}

/// A task as the API gives it: with the days left until its next date, seen
/// from `today` (negative = overdue), and the status that follows.
pub fn task_view(task: &Task, today: NaiveDate) -> Value {
    let due_in_days = parse_date(&task.next_due_at).map_or(0, |due| (due - today).num_days());
    let status = match due_in_days {
        d if d < 0 => "overdue",
        0 => "today",
        _ => "upcoming",
    };
    let mut view = serde_json::to_value(task).unwrap_or(Value::Null);
    view["dueInDays"] = json!(due_in_days);
    view["status"] = json!(status);
    view
}

// ── Bodies ──

/// Notes: missing or null is none; trimmed; at most 2000 characters.
fn notes(body: &Value) -> Result<String, &'static str> {
    let text = match body.get("notes") {
        None | Some(Value::Null) => Some(String::new()),
        Some(Value::String(s)) => Some(s.trim().to_string()),
        Some(_) => None,
    };
    text.filter(|s| s.chars().count() <= MAX_NOTES_CHARS).ok_or("notes must be at most 2000 characters")
}

fn cost(body: &Value) -> Result<Option<f64>, &'static str> {
    match body.get("cost") {
        None | Some(Value::Null) => Ok(None),
        Some(v) => v.as_f64().filter(|c| v.is_number() && c.is_finite() && *c >= 0.0).map(Some).ok_or("cost must be a number, 0 or more"),
    }
}

/// The day something was done: today when it is not given, never after today.
fn done_at(body: &Value, today: NaiveDate) -> Result<NaiveDate, &'static str> {
    let date = optional_date(body, "doneAt", "doneAt must be a date (YYYY-MM-DD)")?.unwrap_or(today);
    if date > today {
        return Err("doneAt cannot be after today");
    }
    Ok(date)
}

/// Checks the body of a new task (`current` is `None`) or of a change to one.
/// In a change, a field that is not sent keeps its value, and the next date
/// is never recalculated. The checks run in the documented order; whether
/// `itemId` is a Library item is for the caller to check, last. `id` and
/// `created_at` come from `current`, or empty for a new task.
pub fn parse_task(body: &Value, current: Option<&Task>, today: NaiveDate) -> Result<Task, &'static str> {
    let title = match (body.get("title"), current) {
        (None, Some(t)) => t.title.clone(),
        (Some(Value::String(s)), _) => s.trim().to_string(),
        _ => String::new(),
    };
    if title.is_empty() {
        return Err("title is required");
    }
    if title.chars().count() > MAX_TITLE_CHARS {
        return Err("title must be at most 200 characters");
    }
    let every_days = match (body.get("everyDays"), current) {
        (None, Some(t)) => t.every_days,
        (None, None) => return Err(EVERY_DAYS),
        (Some(v), _) => Some(v).filter(|v| v.is_number()).and_then(whole_number).filter(|d| (1..=MAX_EVERY_DAYS).contains(d)).ok_or(EVERY_DAYS)?,
    };
    let sent_next = optional_date(body, "nextDueAt", "nextDueAt must be a date (YYYY-MM-DD)")?;
    let last_done_at = match (body.get("lastDoneAt"), current) {
        (None, Some(t)) => t.last_done_at.clone(),
        _ => optional_date(body, "lastDoneAt", "lastDoneAt must be a date (YYYY-MM-DD)")?.map(format_date),
    };
    let notes = match (body.get("notes"), current) {
        (None, Some(t)) => t.notes.clone(),
        _ => notes(body)?,
    };
    let active = match (body.get("active"), current) {
        (None, Some(t)) => t.active,
        (None, None) => true,
        (Some(Value::Bool(active)), _) => *active,
        _ => return Err("active must be true or false"),
    };
    let template_id = match (body.get("templateId"), current) {
        (None, Some(t)) => t.template_id.clone(),
        _ => optional_text(body, "templateId").unwrap_or(None),
    };
    let item_id = match (body.get("itemId"), current) {
        (None, Some(t)) => t.item_id.clone(),
        (None, None) | (Some(Value::Null), _) => None,
        (Some(Value::String(id)), _) => Some(id.clone()),
        _ => return Err(NOT_AN_ITEM),
    };
    let next_due_at = match (sent_next, current) {
        (Some(date), _) => format_date(date),
        (None, Some(t)) => t.next_due_at.clone(),
        (None, None) => format_date(next_due(last_done_at.as_deref().and_then(parse_date).unwrap_or(today), every_days)),
    };
    Ok(Task {
        id: current.map(|t| t.id.clone()).unwrap_or_default(),
        item_id,
        title,
        every_days,
        last_done_at,
        next_due_at,
        template_id,
        notes,
        active,
        created_at: current.map_or(0, |t| t.created_at),
    })
}

/// What "done" carries: the day, and optional notes and cost.
#[derive(Debug, Clone, PartialEq)]
pub struct Done {
    pub done_at: NaiveDate,
    pub notes: String,
    pub cost: Option<f64>,
}

pub fn parse_done(body: &Value, today: NaiveDate) -> Result<Done, &'static str> {
    Ok(Done { done_at: done_at(body, today)?, notes: notes(body)?, cost: cost(body)? })
}

/// The task after it was done, and the log of it (`id` and `created_at` are
/// for the caller to fill). The task keeps the latest day it was done, so an
/// older day recorded afterwards does not move its dates back, and the next
/// date counts from that day.
pub fn mark_done(task: &Task, done: &Done) -> (Task, Log) {
    let last = task.last_done_at.as_deref().and_then(parse_date).map_or(done.done_at, |before| before.max(done.done_at));
    let log = Log {
        id: String::new(),
        item_id: task.item_id.clone(),
        task_id: Some(task.id.clone()),
        done_at: format_date(done.done_at),
        what: task.title.clone(),
        notes: done.notes.clone(),
        cost: done.cost,
        created_at: 0,
    };
    (Task { last_done_at: Some(format_date(last)), next_due_at: format_date(next_due(last, task.every_days)), ..task.clone() }, log)
}

/// Checks the body of a maintenance recorded on its own. As in `parse_task`,
/// whether `itemId` is a Library item is for the caller to check, last.
pub fn parse_log(body: &Value, today: NaiveDate) -> Result<Log, &'static str> {
    let what = match body.get("what") {
        Some(Value::String(s)) => s.trim().to_string(),
        _ => String::new(),
    };
    if what.is_empty() {
        return Err("what is required");
    }
    if what.chars().count() > MAX_TITLE_CHARS {
        return Err("what must be at most 200 characters");
    }
    let done_at = done_at(body, today)?;
    let notes = notes(body)?;
    let cost = cost(body)?;
    let item_id = match body.get("itemId") {
        None | Some(Value::Null) => None,
        Some(Value::String(id)) => Some(id.clone()),
        Some(_) => return Err(NOT_AN_ITEM),
    };
    Ok(Log { id: String::new(), item_id, task_id: None, done_at: format_date(done_at), what, notes, cost, created_at: 0 })
}

// ── Routes ──

fn created(v: Value) -> Response {
    (StatusCode::CREATED, Json(v)).into_response()
}

/// 400 when an item id is given and no Library item has it.
fn check_item(app: &App, item_id: Option<&str>) -> Result<(), Response> {
    match item_id {
        Some(id) if library::find_item(app, id)?.is_none() => Err(err(400, NOT_AN_ITEM)),
        _ => Ok(()),
    }
}

fn find_task(app: &App, id: &str) -> Result<Task, Response> {
    db(app, |c| repo::get_task(c, id))?.ok_or_else(|| err(404, "Task not found"))
}

#[derive(Deserialize)]
pub struct TemplateQuery {
    category: Option<String>,
}

pub async fn list_templates(Query(q): Query<TemplateQuery>) -> Response {
    ok(templates::for_category(q.category.as_deref().filter(|c| !c.is_empty())))
}

pub async fn create_task(Extension(app): Ext, body: Bytes) -> Res {
    let body = body_object(&body)?;
    let today = today(&app);
    let mut task = parse_task(&body, None, today).map_err(|e| err(400, e))?;
    check_item(&app, task.item_id.as_deref())?;
    task.id = uuid::Uuid::new_v4().to_string();
    task.created_at = now_ms();
    db(&app, |c| repo::insert_task(c, &task))?;
    tracing::info!(task = %task.id, item = ?task.item_id, every = task.every_days, "Maintenance: task created");
    Ok(created(task_view(&task, today)))
}

pub async fn update_task(Extension(app): Ext, Path(id): Path<String>, body: Bytes) -> Res {
    let current = find_task(&app, &id)?;
    let body = body_object(&body)?;
    let today = today(&app);
    let task = parse_task(&body, Some(&current), today).map_err(|e| err(400, e))?;
    if task.item_id != current.item_id {
        check_item(&app, task.item_id.as_deref())?;
    }
    db(&app, |c| repo::update_task(c, &task))?;
    Ok(ok(task_view(&task, today)))
}

pub async fn delete_task(Extension(app): Ext, Path(id): Path<String>) -> Res {
    let task = find_task(&app, &id)?;
    db(&app, |c| repo::delete_task(c, &task.id))?;
    tracing::info!(task = %task.id, "Maintenance: task removed");
    Ok(StatusCode::NO_CONTENT.into_response())
}

pub async fn done_task(Extension(app): Ext, Path(id): Path<String>, body: Bytes) -> Res {
    let task = find_task(&app, &id)?;
    // Every field is optional, so no body at all means "today, no notes, no cost".
    let body = if body.iter().all(u8::is_ascii_whitespace) { json!({}) } else { body_object(&body)? };
    let today = today(&app);
    let done = parse_done(&body, today).map_err(|e| err(400, e))?;
    let (task, mut log) = mark_done(&task, &done);
    log.id = uuid::Uuid::new_v4().to_string();
    log.created_at = now_ms();
    db(&app, |c| repo::save_done(c, &task, &log))?;
    tracing::info!(task = %task.id, done = %log.done_at, next = %task.next_due_at, "Maintenance: task done");
    Ok(created(json!({"task": task_view(&task, today), "log": log})))
}

pub async fn create_log(Extension(app): Ext, body: Bytes) -> Res {
    let body = body_object(&body)?;
    let mut log = parse_log(&body, today(&app)).map_err(|e| err(400, e))?;
    check_item(&app, log.item_id.as_deref())?;
    log.id = uuid::Uuid::new_v4().to_string();
    log.created_at = now_ms();
    db(&app, |c| repo::insert_log(c, &log))?;
    Ok(created(json!(log)))
}

pub async fn delete_log(Extension(app): Ext, Path(id): Path<String>) -> Res {
    let log = db(&app, |c| repo::get_log(c, &id))?.ok_or_else(|| err(404, "Log not found"))?;
    db(&app, |c| repo::delete_log(c, &log.id))?;
    Ok(StatusCode::NO_CONTENT.into_response())
}

#[cfg(test)]
mod tests {
    use super::super::tests::{answer, d, new_app, new_item, serve};
    use super::*;

    const TODAY: &str = "2026-03-10";

    fn task(next_due_at: &str, every_days: i64, last_done_at: Option<&str>) -> Task {
        Task {
            id: "t1".into(),
            item_id: Some("it1".into()),
            title: "Limpar os painéis".into(),
            every_days,
            last_done_at: last_done_at.map(Into::into),
            next_due_at: next_due_at.into(),
            template_id: Some("panel-clean".into()),
            notes: "com água".into(),
            active: true,
            created_at: 1_766_000_000_000,
        }
    }

    fn done_on(day: &str) -> Done {
        Done { done_at: d(day), notes: String::new(), cost: None }
    }

    /// The task's dates after it is done on `day`.
    fn dates_after(task: &Task, day: &str) -> (Option<String>, String) {
        let (task, _) = mark_done(task, &done_on(day));
        (task.last_done_at, task.next_due_at)
    }

    #[test]
    fn the_next_date_counts_from_the_day_it_was_done() {
        let due = task("2026-03-10", 90, None);
        assert_eq!(dates_after(&due, "2026-03-10"), (Some("2026-03-10".into()), "2026-06-08".into()), "done on time");
        assert_eq!(dates_after(&due, "2026-03-30"), (Some("2026-03-30".into()), "2026-06-28".into()), "done 20 days late");
        assert_eq!(dates_after(&due, "2026-03-01"), (Some("2026-03-01".into()), "2026-05-30".into()), "done early");
        assert_eq!(dates_after(&task("2024-02-20", 10, None), "2024-02-20").1, "2024-03-01", "over a leap day");
        assert_eq!(dates_after(&task("2025-12-25", 10, None), "2025-12-25").1, "2026-01-04", "over the end of the year");
        assert_eq!(format_date(next_due(d("2025-02-20"), 10)), "2025-03-02", "not a leap year");
    }

    #[test]
    fn an_older_day_makes_the_log_but_does_not_move_the_dates_back() {
        let done_before = task("2026-06-08", 90, Some("2026-03-10"));
        let (after, log) = mark_done(&done_before, &Done { done_at: d("2026-01-15"), notes: "atrasado no registro".into(), cost: Some(50.0) });
        assert_eq!((after.last_done_at.as_deref(), after.next_due_at.as_str()), (Some("2026-03-10"), "2026-06-08"));
        assert_eq!(
            log,
            Log {
                id: String::new(),
                item_id: Some("it1".into()),
                task_id: Some("t1".into()),
                done_at: "2026-01-15".into(),
                what: "Limpar os painéis".into(),
                notes: "atrasado no registro".into(),
                cost: Some(50.0),
                created_at: 0
            }
        );
        // The same day again changes nothing; a later day moves both dates.
        assert_eq!(dates_after(&done_before, "2026-03-10"), (Some("2026-03-10".into()), "2026-06-08".into()));
        assert_eq!(dates_after(&done_before, "2026-03-11"), (Some("2026-03-11".into()), "2026-06-09".into()));
    }

    #[test]
    fn days_left_and_status_from_a_pinned_today() {
        let today = d(TODAY);
        let seen = |next: &str| {
            let v = task_view(&task(next, 90, None), today);
            (v["dueInDays"].as_i64().unwrap(), v["status"].as_str().unwrap().to_string())
        };
        assert_eq!(seen("2026-03-05"), (-5, "overdue".into()));
        assert_eq!(seen("2026-03-09"), (-1, "overdue".into()));
        assert_eq!(seen("2026-03-10"), (0, "today".into()));
        assert_eq!(seen("2026-03-11"), (1, "upcoming".into()));
        assert_eq!(seen("2026-03-22"), (12, "upcoming".into()));
    }

    #[test]
    fn the_json_shape_of_a_task() {
        assert_eq!(
            task_view(&task("2026-03-22", 90, None), d(TODAY)),
            json!({
                "id": "t1", "itemId": "it1", "title": "Limpar os painéis", "everyDays": 90, "lastDoneAt": null, "nextDueAt": "2026-03-22",
                "templateId": "panel-clean", "notes": "com água", "active": true, "createdAt": 1_766_000_000_000i64, "dueInDays": 12, "status": "upcoming"
            })
        );
    }

    fn new_task(body: Value) -> Result<Task, &'static str> {
        parse_task(&body, None, d(TODAY))
    }

    #[test]
    fn a_new_task_gets_its_next_date_from_today_or_from_the_last_time_done() {
        let t = new_task(json!({"itemId": "it1", "title": "  Limpar os painéis ", "everyDays": 90})).unwrap();
        assert_eq!(
            t,
            Task {
                id: String::new(),
                item_id: Some("it1".into()),
                title: "Limpar os painéis".into(),
                every_days: 90,
                last_done_at: None,
                next_due_at: "2026-06-08".into(),
                template_id: None,
                notes: String::new(),
                active: true,
                created_at: 0
            }
        );
        let t = new_task(json!({"title": "Limpar", "everyDays": 90, "lastDoneAt": "2026-01-01", "nextDueAt": null})).unwrap();
        assert_eq!((t.last_done_at.as_deref(), t.next_due_at.as_str(), t.item_id), (Some("2026-01-01"), "2026-04-01", None), "last done + days; no item = the whole house");
        let t = new_task(json!({"itemId": null, "title": "Limpar", "everyDays": 90.0, "lastDoneAt": "2026-01-01", "nextDueAt": "2026-12-31", "templateId": "panel-clean", "notes": " n ", "active": false})).unwrap();
        assert_eq!(
            (t.next_due_at.as_str(), t.template_id.as_deref(), t.notes.as_str(), t.active, t.item_id),
            ("2026-12-31", Some("panel-clean"), "n", false, None),
            "a sent date wins"
        );
        let t = new_task(json!({"title": "Limpar", "everyDays": 1, "nextDueAt": "", "lastDoneAt": "", "templateId": "", "notes": null})).unwrap();
        assert_eq!((t.next_due_at.as_str(), t.last_done_at, t.template_id, t.notes.as_str()), ("2026-03-11", None, None, ""), "empty means not given");
    }

    fn valid() -> Value {
        json!({"itemId": "it1", "title": "Limpar os painéis", "everyDays": 90, "nextDueAt": "2026-06-08", "lastDoneAt": null, "templateId": "panel-clean", "notes": "", "active": true})
    }

    fn with(key: &str, value: Value) -> Value {
        let mut body = valid();
        body[key] = value;
        body
    }

    fn without(key: &str) -> Value {
        let mut body = valid();
        body.as_object_mut().unwrap().remove(key);
        body
    }

    #[test]
    fn each_task_validation_message() {
        let message = |body: Value| new_task(body).unwrap_err();
        for body in [without("title"), with("title", Value::Null), with("title", json!("   ")), with("title", json!(7))] {
            assert_eq!(message(body), "title is required");
        }
        assert_eq!(message(with("title", json!("x".repeat(201)))), "title must be at most 200 characters");
        assert!(new_task(with("title", json!(format!("  {}  ", "ã".repeat(200))))).is_ok(), "200 characters after trimming");
        for body in [
            without("everyDays"),
            with("everyDays", Value::Null),
            with("everyDays", json!(0)),
            with("everyDays", json!(3651)),
            with("everyDays", json!(1.5)),
            with("everyDays", json!("90")),
            with("everyDays", json!(-1)),
        ] {
            assert_eq!(message(body), "everyDays must be a whole number from 1 to 3650");
        }
        assert!(new_task(with("everyDays", json!(3650))).is_ok());
        for bad in [json!("10/03/2026"), json!("2026-02-30"), json!(20260310)] {
            assert_eq!(message(with("nextDueAt", bad.clone())), "nextDueAt must be a date (YYYY-MM-DD)");
            assert_eq!(message(with("lastDoneAt", bad)), "lastDoneAt must be a date (YYYY-MM-DD)");
        }
        assert_eq!(message(with("notes", json!("x".repeat(2001)))), "notes must be at most 2000 characters");
        assert_eq!(message(with("notes", json!(5))), "notes must be at most 2000 characters");
        for bad in [json!("yes"), json!(1), Value::Null] {
            assert_eq!(message(with("active", bad)), "active must be true or false");
        }
        assert_eq!(message(with("itemId", json!(12))), "itemId does not match a Library item");
    }

    #[test]
    fn the_task_checks_run_in_the_documented_order() {
        let mut body = json!({"title": "", "everyDays": 0, "nextDueAt": "x", "lastDoneAt": "x", "notes": "x".repeat(2001), "active": "x", "itemId": 12});
        let order = [
            ("title", json!("x".repeat(201)), "title is required"),
            ("title", json!("Limpar"), "title must be at most 200 characters"),
            ("everyDays", json!(90), "everyDays must be a whole number from 1 to 3650"),
            ("nextDueAt", Value::Null, "nextDueAt must be a date (YYYY-MM-DD)"),
            ("lastDoneAt", Value::Null, "lastDoneAt must be a date (YYYY-MM-DD)"),
            ("notes", json!(""), "notes must be at most 2000 characters"),
            ("active", json!(true), "active must be true or false"),
            ("itemId", json!("it1"), "itemId does not match a Library item"),
        ];
        for (key, fixed, message) in order {
            assert_eq!(new_task(body.clone()).unwrap_err(), message);
            body[key] = fixed;
        }
        assert!(new_task(body).is_ok());
    }

    #[test]
    fn a_change_keeps_what_is_not_sent_and_never_recalculates_the_next_date() {
        let current = task("2026-06-08", 90, Some("2026-03-10"));
        let change = |body: Value| parse_task(&body, Some(&current), d(TODAY));
        assert_eq!(change(json!({})).unwrap(), current);
        let t = change(json!({"title": " Lavar os painéis ", "everyDays": 30})).unwrap();
        assert_eq!(t, Task { title: "Lavar os painéis".into(), every_days: 30, ..current.clone() }, "the next date stays, although the days changed");
        let t = change(json!({"lastDoneAt": null, "templateId": null, "itemId": null, "notes": null})).unwrap();
        assert_eq!(t, Task { last_done_at: None, template_id: None, item_id: None, notes: String::new(), ..current.clone() }, "null clears");
        let t = change(json!({"nextDueAt": "2026-07-01", "active": false, "lastDoneAt": "2026-03-01", "itemId": "it2", "templateId": "panel-inspect", "notes": "n"})).unwrap();
        assert_eq!(
            t,
            Task {
                next_due_at: "2026-07-01".into(),
                active: false,
                last_done_at: Some("2026-03-01".into()),
                item_id: Some("it2".into()),
                template_id: Some("panel-inspect".into()),
                notes: "n".into(),
                ..current.clone()
            }
        );
        assert_eq!(change(json!({"nextDueAt": null})).unwrap().next_due_at, "2026-06-08", "the next date cannot be cleared");
        // The same messages as for a new task.
        assert_eq!(change(json!({"title": ""})).unwrap_err(), "title is required");
        assert_eq!(change(json!({"title": null})).unwrap_err(), "title is required");
        assert_eq!(change(json!({"everyDays": null})).unwrap_err(), "everyDays must be a whole number from 1 to 3650");
        assert_eq!(change(json!({"nextDueAt": "soon"})).unwrap_err(), "nextDueAt must be a date (YYYY-MM-DD)");
        assert_eq!(change(json!({"lastDoneAt": "soon"})).unwrap_err(), "lastDoneAt must be a date (YYYY-MM-DD)");
        assert_eq!(change(json!({"notes": "x".repeat(2001)})).unwrap_err(), "notes must be at most 2000 characters");
        assert_eq!(change(json!({"active": null})).unwrap_err(), "active must be true or false");
        assert_eq!(change(json!({"itemId": 5})).unwrap_err(), "itemId does not match a Library item");
    }

    #[test]
    fn each_done_validation_message_in_order() {
        let today = d(TODAY);
        assert_eq!(parse_done(&json!({}), today).unwrap(), Done { done_at: today, notes: String::new(), cost: None }, "everything is optional");
        assert_eq!(parse_done(&json!({"doneAt": null, "notes": null, "cost": null}), today).unwrap(), Done { done_at: today, notes: String::new(), cost: None });
        assert_eq!(
            parse_done(&json!({"doneAt": "2026-03-01", "notes": " trocado o filtro ", "cost": 120}), today).unwrap(),
            Done { done_at: d("2026-03-01"), notes: "trocado o filtro".into(), cost: Some(120.0) }
        );
        assert_eq!(parse_done(&json!({"doneAt": TODAY, "cost": 0}), today).unwrap().cost, Some(0.0));
        let mut body = json!({"doneAt": "10/03/2026", "notes": "x".repeat(2001), "cost": -1});
        let order = [
            ("doneAt", json!("2026-03-11"), "doneAt must be a date (YYYY-MM-DD)"),
            ("doneAt", json!("2026-03-10"), "doneAt cannot be after today"),
            ("notes", json!("x".repeat(2000)), "notes must be at most 2000 characters"),
            ("cost", json!(120.5), "cost must be a number, 0 or more"),
        ];
        for (key, fixed, message) in order {
            assert_eq!(parse_done(&body, today).unwrap_err(), message);
            body[key] = fixed;
        }
        assert!(parse_done(&body, today).is_ok());
        assert_eq!(parse_done(&json!({"cost": "120"}), today).unwrap_err(), "cost must be a number, 0 or more");
        assert_eq!(parse_done(&json!({"doneAt": "2026-02-30"}), today).unwrap_err(), "doneAt must be a date (YYYY-MM-DD)");
    }

    #[test]
    fn each_log_validation_message_in_order() {
        let today = d(TODAY);
        let log = parse_log(&json!({"itemId": "it1", "what": " Troca do disjuntor ", "notes": " 40 A ", "cost": 85.5}), today).unwrap();
        assert_eq!(
            log,
            Log {
                id: String::new(),
                item_id: Some("it1".into()),
                task_id: None,
                done_at: TODAY.into(),
                what: "Troca do disjuntor".into(),
                notes: "40 A".into(),
                cost: Some(85.5),
                created_at: 0
            }
        );
        let log = parse_log(&json!({"what": "Poda das árvores", "doneAt": "2026-02-01"}), today).unwrap();
        assert_eq!((log.item_id, log.done_at.as_str(), log.cost), (None, "2026-02-01", None), "of the whole house");
        let mut body = json!({"what": "  ", "doneAt": "x", "notes": "x".repeat(2001), "cost": "x", "itemId": 3});
        let order = [
            ("what", json!("x".repeat(201)), "what is required"),
            ("what", json!("Troca"), "what must be at most 200 characters"),
            ("doneAt", json!("2026-03-11"), "doneAt must be a date (YYYY-MM-DD)"),
            ("doneAt", Value::Null, "doneAt cannot be after today"),
            ("notes", Value::Null, "notes must be at most 2000 characters"),
            ("cost", Value::Null, "cost must be a number, 0 or more"),
            ("itemId", Value::Null, "itemId does not match a Library item"),
        ];
        for (key, fixed, message) in order {
            assert_eq!(parse_log(&body, today).unwrap_err(), message);
            body[key] = fixed;
        }
        assert!(parse_log(&body, today).is_ok());
        assert_eq!(parse_log(&json!({}), today).unwrap_err(), "what is required");
        assert_eq!(parse_log(&json!({"what": 5}), today).unwrap_err(), "what is required");
    }

    // ── over HTTP, on a real instance with an in-memory database ──

    struct Api {
        http: reqwest::Client,
        url: String,
    }

    impl Api {
        async fn send(&self, method: &str, path: &str, body: Option<Value>) -> (u16, Value) {
            let request = self.http.request(method.parse().unwrap(), format!("{}{path}", self.url));
            let response = match body {
                Some(body) => request.json(&body).send().await.unwrap(),
                None => request.send().await.unwrap(),
            };
            let status = response.status().as_u16();
            if status == 204 {
                return (status, Value::Null);
            }
            (status, response.json().await.unwrap())
        }
        async fn get(&self, path: &str) -> (u16, Value) {
            self.send("GET", path, None).await
        }
        async fn post(&self, path: &str, body: Value) -> (u16, Value) {
            self.send("POST", path, Some(body)).await
        }
        async fn put(&self, path: &str, body: Value) -> (u16, Value) {
            self.send("PUT", path, Some(body)).await
        }
        async fn delete(&self, path: &str) -> (u16, Value) {
            self.send("DELETE", path, None).await
        }
        async fn item(&self, id: &str) -> Value {
            self.get(&format!("/api/maintenance/items/{id}")).await.1
        }
    }

    /// A running instance, its API and the house's today.
    async fn start() -> (Api, NaiveDate) {
        let app = new_app();
        let today = today(&app);
        let url = serve(app).await;
        (Api { http: reqwest::Client::new(), url }, today)
    }

    fn day(date: NaiveDate, plus: i64) -> String {
        format_date(date + Duration::days(plus))
    }

    fn ids(list: &Value) -> Vec<&str> {
        list.as_array().unwrap().iter().map(|v| v["id"].as_str().unwrap()).collect()
    }

    #[tokio::test]
    async fn a_task_is_created_with_its_defaults_for_an_item_or_the_whole_house() {
        let (api, today) = start().await;
        let item = new_item(&api.http, &api.url).await;
        let (status, task) = api.post("/api/maintenance/tasks", json!({"itemId": item, "title": "Limpar os painéis", "everyDays": 90, "templateId": "panel-clean"})).await;
        assert_eq!(status, 201);
        assert!(!task["id"].as_str().unwrap().is_empty() && task["createdAt"].as_i64().unwrap() > 1_700_000_000_000);
        let expected = json!({
            "id": task["id"], "itemId": item, "title": "Limpar os painéis", "everyDays": 90, "lastDoneAt": null, "nextDueAt": day(today, 90),
            "templateId": "panel-clean", "notes": "", "active": true, "createdAt": task["createdAt"], "dueInDays": 90, "status": "upcoming"
        });
        assert_eq!(task, expected);
        assert_eq!(api.item(&item).await["tasks"], json!([expected]));

        let (status, done_before) = api.post("/api/maintenance/tasks", json!({"itemId": item, "title": "Reapertar", "everyDays": 30, "lastDoneAt": day(today, -40)})).await;
        assert_eq!((status, &done_before["nextDueAt"], &done_before["dueInDays"], &done_before["status"]), (201, &json!(day(today, -10)), &json!(-10), &json!("overdue")));

        let (status, house) = api.post("/api/maintenance/tasks", json!({"itemId": null, "title": "Podar as árvores", "everyDays": 365, "nextDueAt": day(today, 0)})).await;
        assert_eq!((status, &house["itemId"], &house["dueInDays"], &house["status"]), (201, &Value::Null, &json!(0), &json!("today")));
        assert_eq!(ids(&api.item(&item).await["tasks"]), [done_before["id"].as_str().unwrap(), task["id"].as_str().unwrap()], "the whole-house task is not the item's");
    }

    #[tokio::test]
    async fn a_bad_task_is_a_400_with_the_message_and_saves_nothing() {
        let (api, _) = start().await;
        let item = new_item(&api.http, &api.url).await;
        let path = "/api/maintenance/tasks";
        assert_eq!(api.post(path, json!({"itemId": item, "everyDays": 90})).await, (400, json!({"error": "title is required"})));
        assert_eq!(api.post(path, json!({"itemId": item, "title": "Limpar", "everyDays": 0})).await, (400, json!({"error": "everyDays must be a whole number from 1 to 3650"})));
        let unknown = json!({"error": "itemId does not match a Library item"});
        assert_eq!(api.post(path, json!({"itemId": "nope", "title": "Limpar", "everyDays": 90})).await, (400, unknown.clone()));
        assert_eq!(api.post(path, json!({"itemId": "", "title": "Limpar", "everyDays": 90})).await, (400, unknown.clone()));
        assert_eq!(
            api.post(path, json!({"itemId": "nope", "title": "Limpar", "everyDays": 90, "active": "x"})).await,
            (400, json!({"error": "active must be true or false"})),
            "the item is checked last"
        );
        assert_eq!(api.post(path, json!([1])).await, (400, json!({"error": "Bad Request"})));
        let broken = api.http.post(format!("{}{path}", api.url)).header("content-type", "application/json").body("{bad").send().await.unwrap();
        assert_eq!(answer(broken).await, (400, json!({"error": "Bad Request"})));
        assert_eq!(api.item(&item).await["tasks"], json!([]));

        let (_, task) = api.post(path, json!({"itemId": item, "title": "Limpar", "everyDays": 90})).await;
        let one = format!("{path}/{}", task["id"].as_str().unwrap());
        assert_eq!(api.put(&one, json!({"itemId": "nope"})).await, (400, unknown));
        assert_eq!(api.put(&one, json!({"everyDays": 3651})).await, (400, json!({"error": "everyDays must be a whole number from 1 to 3650"})));
        assert_eq!(api.item(&item).await["tasks"], json!([task]));
    }

    #[tokio::test]
    async fn a_change_keeps_what_is_not_sent() {
        let (api, today) = start().await;
        let (item, other) = (new_item(&api.http, &api.url).await, new_item(&api.http, &api.url).await);
        let (_, task) = api.post("/api/maintenance/tasks", json!({"itemId": item, "title": "Limpar", "everyDays": 90, "templateId": "panel-clean", "notes": "com água"})).await;
        let one = format!("/api/maintenance/tasks/{}", task["id"].as_str().unwrap());

        let (status, changed) = api.put(&one, json!({"title": "Lavar", "everyDays": 30})).await;
        assert_eq!(status, 200);
        let mut expected = task.clone();
        expected["title"] = json!("Lavar");
        expected["everyDays"] = json!(30);
        assert_eq!(changed, expected, "the next date is not recalculated");

        let (status, changed) = api.put(&one, json!({"active": false, "nextDueAt": day(today, -5), "lastDoneAt": day(today, -35), "itemId": other, "templateId": null})).await;
        assert_eq!(status, 200);
        assert_eq!(
            (&changed["active"], &changed["nextDueAt"], &changed["lastDoneAt"], &changed["itemId"], &changed["templateId"], &changed["notes"]),
            (&json!(false), &json!(day(today, -5)), &json!(day(today, -35)), &json!(other), &Value::Null, &json!("com água"))
        );
        assert_eq!((&changed["dueInDays"], &changed["status"]), (&json!(-5), &json!("overdue")));
        assert_eq!(api.item(&item).await["tasks"], json!([]), "it moved to the other item");
        assert_eq!(api.item(&other).await["tasks"], json!([changed]), "an inactive task is still listed");

        let (_, house) = api.put(&one, json!({"itemId": null, "lastDoneAt": null})).await;
        assert_eq!((&house["itemId"], &house["lastDoneAt"], &house["nextDueAt"]), (&Value::Null, &Value::Null, &json!(day(today, -5))));
    }

    #[tokio::test]
    async fn done_records_the_log_with_the_tasks_title_and_moves_the_dates() {
        let (api, today) = start().await;
        let item = new_item(&api.http, &api.url).await;
        let (_, task) = api.post("/api/maintenance/tasks", json!({"itemId": item, "title": "Limpar os painéis", "everyDays": 90, "nextDueAt": day(today, -20)})).await;
        let id = task["id"].as_str().unwrap();
        let done = format!("/api/maintenance/tasks/{id}/done");

        // 20 days late, done today: the next date counts from today.
        let (status, body) = api.post(&done, json!({"notes": " com água ", "cost": 120})).await;
        assert_eq!(status, 201);
        let (after, log) = (&body["task"], &body["log"]);
        assert_eq!(
            (&after["id"], &after["lastDoneAt"], &after["nextDueAt"], &after["dueInDays"], &after["status"]),
            (&json!(id), &json!(day(today, 0)), &json!(day(today, 90)), &json!(90), &json!("upcoming"))
        );
        assert!(!log["id"].as_str().unwrap().is_empty() && log["createdAt"].as_i64().unwrap() > 1_700_000_000_000);
        assert_eq!(
            log,
            &json!({"id": log["id"], "itemId": item, "taskId": id, "doneAt": day(today, 0), "what": "Limpar os painéis", "notes": "com água", "cost": 120.0, "createdAt": log["createdAt"]})
        );

        // An older day afterwards: the log is made, the dates stay.
        let (status, older) = api.post(&done, json!({"doneAt": day(today, -30)})).await;
        assert_eq!(status, 201);
        assert_eq!((&older["task"]["lastDoneAt"], &older["task"]["nextDueAt"]), (&json!(day(today, 0)), &json!(day(today, 90))));
        assert_eq!((&older["log"]["doneAt"], &older["log"]["notes"], &older["log"]["cost"]), (&json!(day(today, -30)), &json!(""), &Value::Null));

        // No body at all means today, without notes or cost.
        let (status, plain) = api.send("POST", &done, None).await;
        assert_eq!((status, &plain["log"]["doneAt"], &plain["log"]["cost"]), (201, &json!(day(today, 0)), &Value::Null));

        let view = api.item(&item).await;
        assert_eq!(view["tasks"], json!([plain["task"]]));
        assert_eq!(
            ids(&view["logs"]),
            [plain["log"]["id"].as_str().unwrap(), log["id"].as_str().unwrap(), older["log"]["id"].as_str().unwrap()],
            "the latest day first, then the latest recorded"
        );

        assert_eq!(api.post(&done, json!({"doneAt": day(today, 1)})).await, (400, json!({"error": "doneAt cannot be after today"})));
        assert_eq!(api.post(&done, json!({"doneAt": "ontem"})).await, (400, json!({"error": "doneAt must be a date (YYYY-MM-DD)"})));
        assert_eq!(api.post(&done, json!({"notes": "x".repeat(2001)})).await, (400, json!({"error": "notes must be at most 2000 characters"})));
        assert_eq!(api.post(&done, json!({"cost": -1})).await, (400, json!({"error": "cost must be a number, 0 or more"})));
        assert_eq!(api.post(&done, json!("hoje")).await, (400, json!({"error": "Bad Request"})));
        assert_eq!(api.item(&item).await["logs"].as_array().unwrap().len(), 3, "a refused one records nothing");
    }

    #[tokio::test]
    async fn deleting_a_task_keeps_its_logs_without_the_task() {
        let (api, today) = start().await;
        let item = new_item(&api.http, &api.url).await;
        let (_, task) = api.post("/api/maintenance/tasks", json!({"itemId": item, "title": "Limpar", "everyDays": 90})).await;
        let one = format!("/api/maintenance/tasks/{}", task["id"].as_str().unwrap());
        let (_, done) = api.post(&format!("{one}/done"), json!({})).await;
        assert_eq!(api.delete(&one).await, (204, Value::Null));
        let view = api.item(&item).await;
        assert_eq!(view["tasks"], json!([]));
        let mut kept = done["log"].clone();
        kept["taskId"] = Value::Null;
        assert_eq!(view["logs"], json!([kept]));
        assert_eq!(kept["doneAt"], json!(day(today, 0)));
    }

    #[tokio::test]
    async fn a_maintenance_on_its_own_is_recorded_and_removed() {
        let (api, today) = start().await;
        let item = new_item(&api.http, &api.url).await;
        let (_, task) = api.post("/api/maintenance/tasks", json!({"itemId": item, "title": "Limpar", "everyDays": 90})).await;
        let (_, done) = api.post(&format!("/api/maintenance/tasks/{}/done", task["id"].as_str().unwrap()), json!({})).await;

        let (status, log) =
            api.post("/api/maintenance/logs", json!({"itemId": item, "doneAt": day(today, -3), "what": " Troca do disjuntor ", "notes": "40 A", "cost": 85.5})).await;
        assert_eq!(status, 201);
        assert_eq!(
            log,
            json!({"id": log["id"], "itemId": item, "taskId": null, "doneAt": day(today, -3), "what": "Troca do disjuntor", "notes": "40 A", "cost": 85.5, "createdAt": log["createdAt"]})
        );
        let (status, house) = api.post("/api/maintenance/logs", json!({"what": "Poda das árvores"})).await;
        assert_eq!((status, &house["itemId"], &house["doneAt"], &house["cost"]), (201, &Value::Null, &json!(day(today, 0)), &Value::Null));
        assert_eq!(ids(&api.item(&item).await["logs"]), [done["log"]["id"].as_str().unwrap(), log["id"].as_str().unwrap()]);

        let path = "/api/maintenance/logs";
        assert_eq!(api.post(path, json!({"itemId": item})).await, (400, json!({"error": "what is required"})));
        assert_eq!(api.post(path, json!({"what": "x".repeat(201)})).await, (400, json!({"error": "what must be at most 200 characters"})));
        assert_eq!(api.post(path, json!({"what": "Troca", "doneAt": "3/3/26"})).await, (400, json!({"error": "doneAt must be a date (YYYY-MM-DD)"})));
        assert_eq!(api.post(path, json!({"what": "Troca", "doneAt": day(today, 1)})).await, (400, json!({"error": "doneAt cannot be after today"})));
        assert_eq!(api.post(path, json!({"what": "Troca", "notes": "x".repeat(2001)})).await, (400, json!({"error": "notes must be at most 2000 characters"})));
        assert_eq!(api.post(path, json!({"what": "Troca", "cost": "caro"})).await, (400, json!({"error": "cost must be a number, 0 or more"})));
        assert_eq!(api.post(path, json!({"what": "Troca", "itemId": "nope"})).await, (400, json!({"error": "itemId does not match a Library item"})));
        assert_eq!(api.post(path, json!(null)).await, (400, json!({"error": "Bad Request"})));

        // Removing the log of a done task does not roll the task's dates back.
        assert_eq!(api.delete(&format!("{path}/{}", done["log"]["id"].as_str().unwrap())).await, (204, Value::Null));
        let view = api.item(&item).await;
        assert_eq!(view["tasks"], json!([done["task"]]));
        assert_eq!(view["logs"], json!([log]));
    }

    #[tokio::test]
    async fn an_unknown_task_or_log_is_a_404() {
        let (api, _) = start().await;
        let no_task = json!({"error": "Task not found"});
        assert_eq!(api.put("/api/maintenance/tasks/nope", json!({"title": "Limpar"})).await, (404, no_task.clone()));
        assert_eq!(api.put("/api/maintenance/tasks/nope", json!([])).await, (404, no_task.clone()), "before the body is looked at");
        assert_eq!(api.delete("/api/maintenance/tasks/nope").await, (404, no_task.clone()));
        assert_eq!(api.post("/api/maintenance/tasks/nope/done", json!({})).await, (404, no_task));
        assert_eq!(api.delete("/api/maintenance/logs/nope").await, (404, json!({"error": "Log not found"})));
    }

    #[tokio::test]
    async fn the_templates_of_a_category() {
        let (api, _) = start().await;
        let (status, panel) = api.get("/api/maintenance/templates?category=panel").await;
        assert_eq!(status, 200);
        assert_eq!(ids(&panel), ["panel-clean", "panel-inspect"]);
        assert_eq!(
            panel[0],
            json!({
                "id": "panel-clean", "categories": ["panel"], "everyDays": 90,
                "titleEn": "Clean the panels (water and a soft cloth, early morning or late afternoon)",
                "titlePt": "Limpar os painéis (água e pano macio, de manhã cedo ou no fim da tarde)"
            })
        );
        assert_eq!(ids(&api.get("/api/maintenance/templates?category=battery").await.1), ["terminals-tighten", "battery-balance"]);
        let all = ["panel-clean", "panel-inspect", "inverter-dust", "terminals-tighten", "battery-balance", "breaker-test", "pump-check"];
        assert_eq!(ids(&api.get("/api/maintenance/templates").await.1), all);
        assert_eq!(ids(&api.get("/api/maintenance/templates?category=").await.1), all);
        assert_eq!(api.get("/api/maintenance/templates?category=toaster").await, (200, json!([])));
    }

    #[tokio::test]
    async fn the_item_gives_today_and_its_tasks_and_logs_in_order_and_deleting_it_removes_them() {
        let (api, today) = start().await;
        let (item, other) = (new_item(&api.http, &api.url).await, new_item(&api.http, &api.url).await);
        let task = |item: &str, title: &str, next: i64| json!({"itemId": item, "title": title, "everyDays": 90, "nextDueAt": day(today, next)});
        let (_, later) = api.post("/api/maintenance/tasks", task(&item, "Reapertar os terminais", 30)).await;
        let (_, sooner_b) = api.post("/api/maintenance/tasks", task(&item, "Limpar a poeira", -2)).await;
        let (_, sooner_a) = api.post("/api/maintenance/tasks", task(&item, "Conferir a ventoinha", -2)).await;
        let (_, of_other) = api.post("/api/maintenance/tasks", task(&other, "Limpar", 1)).await;
        let log = |item: &str, what: &str, done: i64| json!({"itemId": item, "what": what, "doneAt": day(today, done)});
        let (_, old) = api.post("/api/maintenance/logs", log(&item, "Instalação", -100)).await;
        let (_, recent_first) = api.post("/api/maintenance/logs", log(&item, "Troca do disjuntor", -1)).await;
        let (_, recent_second) = api.post("/api/maintenance/logs", log(&item, "Reaperto", -1)).await;
        let (_, log_of_other) = api.post("/api/maintenance/logs", log(&other, "Limpeza", 0)).await;

        let view = api.item(&item).await;
        assert_eq!(view["today"], json!(format_date(today)));
        assert_eq!(view["tasks"], json!([sooner_a, sooner_b, later]), "by next date, then title");
        assert_eq!(view["logs"], json!([recent_second, recent_first, old]), "by day, latest first, then the latest recorded");
        let (status, saved) = api.put(&format!("/api/maintenance/items/{item}/ownership"), json!({"store": "Loja"})).await;
        assert_eq!((status, &saved["today"], &saved["tasks"], &saved["logs"]), (200, &view["today"], &view["tasks"], &view["logs"]), "the PUT answers the same view");

        assert_eq!(api.delete(&format!("/api/library/items/{item}")).await.0, 204);
        assert_eq!(api.get(&format!("/api/maintenance/items/{item}")).await.0, 404);
        for gone in [&later, &sooner_a, &sooner_b] {
            assert_eq!(api.delete(&format!("/api/maintenance/tasks/{}", gone["id"].as_str().unwrap())).await.0, 404);
        }
        for gone in [&old, &recent_first, &recent_second] {
            assert_eq!(api.delete(&format!("/api/maintenance/logs/{}", gone["id"].as_str().unwrap())).await.0, 404);
        }
        let kept = api.item(&other).await;
        assert_eq!((&kept["tasks"], &kept["logs"]), (&json!([of_other]), &json!([log_of_other])));
    }
}
