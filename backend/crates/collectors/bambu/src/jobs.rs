//! Print jobs: follows `gcode_state` across reports and yields a job when a
//! print ends.

use serde::Serialize;
use serde_json::Value;

use crate::mappings::{gcode_state, num, printer_state};

/// One print, recorded when it ends.
#[derive(Debug, Clone, PartialEq, Serialize)]
#[serde(rename_all = "camelCase")]
pub struct PrintJob {
    /// Job name as sent by the slicer (`subtask_name`), e.g. the 3mf project name.
    pub name: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub gcode_file: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub task_id: Option<String>,
    pub started_at: i64,
    pub ended_at: i64,
    /// finished | failed | cancelled
    pub result: &'static str,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub total_layers: Option<f64>,
}

#[derive(Debug, Default)]
struct Open {
    name: Option<String>,
    gcode_file: Option<String>,
    task_id: Option<String>,
    started_at: i64,
    total_layers: Option<f64>,
}

fn s(v: Option<&Value>) -> Option<String> {
    v.and_then(Value::as_str).map(str::trim).filter(|x| !x.is_empty()).map(str::to_string)
}

/// A job opens on the first RUNNING / PAUSE / PREPARE report and closes on
/// FINISH (finished), FAILED (failed) or IDLE (cancelled). The printer keeps
/// reporting FINISH until the next print, so an end state with no open job
/// (e.g. right after this server starts) records nothing.
#[derive(Debug, Default)]
pub struct PrintJobTracker {
    open: Option<Open>,
}

impl PrintJobTracker {
    pub fn update(&mut self, state: &Value, now: i64) -> Option<PrintJob> {
        let p = state.get("print")?;
        let gs = p.get("gcode_state").and_then(Value::as_str).and_then(gcode_state)?;
        let active = gs == printer_state::PRINTING || gs == printer_state::PAUSED || gs == printer_state::PREPARING;
        if active {
            let o = self.open.get_or_insert_with(|| Open { started_at: now, ..Default::default() });
            if let Some(n) = s(p.get("subtask_name")) {
                o.name = Some(n);
            }
            if let Some(g) = s(p.get("gcode_file")) {
                o.gcode_file = Some(g);
            }
            if let Some(t) = s(p.get("task_id")) {
                o.task_id = Some(t);
            } else if let Some(Value::Number(n)) = p.get("task_id") {
                o.task_id = Some(n.to_string());
            }
            if let Some(l) = num(p.get("total_layer_num")).filter(|l| *l > 0.0) {
                o.total_layers = Some(l);
            }
            return None;
        }
        let o = self.open.take()?;
        let result = if gs == printer_state::FINISHED {
            "finished"
        } else if gs == printer_state::FAILED {
            "failed"
        } else {
            "cancelled"
        };
        Some(PrintJob {
            name: o.name.or_else(|| s(p.get("subtask_name"))).or_else(|| o.gcode_file.clone()).unwrap_or_else(|| "unnamed print".into()),
            gcode_file: o.gcode_file,
            task_id: o.task_id,
            started_at: o.started_at,
            ended_at: now,
            result,
            total_layers: o.total_layers,
        })
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    fn st(g: &str, extra: Value) -> Value {
        let mut p = extra.as_object().cloned().unwrap_or_default();
        p.insert("gcode_state".into(), json!(g));
        json!({ "print": p })
    }

    #[test]
    fn records_a_finished_print_with_its_name_times_and_layers() {
        let mut t = PrintJobTracker::default();
        assert_eq!(t.update(&st("PREPARE", json!({"subtask_name": "quadro_ats", "gcode_file": "quadro_ats.gcode.3mf", "task_id": "77"})), 1000), None);
        assert_eq!(t.update(&st("RUNNING", json!({"total_layer_num": 240})), 2000), None);
        assert_eq!(t.update(&st("PAUSE", json!({})), 3000), None);
        assert_eq!(t.update(&st("RUNNING", json!({})), 4000), None);
        assert_eq!(
            t.update(&st("FINISH", json!({})), 9000),
            Some(PrintJob {
                name: "quadro_ats".into(),
                gcode_file: Some("quadro_ats.gcode.3mf".into()),
                task_id: Some("77".into()),
                started_at: 1000,
                ended_at: 9000,
                result: "finished",
                total_layers: Some(240.0),
            })
        );
    }

    #[test]
    fn reports_each_print_once() {
        let mut t = PrintJobTracker::default();
        t.update(&st("RUNNING", json!({"subtask_name": "a"})), 1);
        assert_eq!(t.update(&st("FINISH", json!({})), 2).unwrap().name, "a");
        assert_eq!(t.update(&st("FINISH", json!({})), 3), None);
        assert_eq!(t.update(&st("IDLE", json!({})), 4), None);
        t.update(&st("RUNNING", json!({"subtask_name": "b"})), 5);
        let j = t.update(&st("FAILED", json!({})), 6).unwrap();
        assert_eq!((j.name.as_str(), j.result, j.started_at, j.ended_at), ("b", "failed", 5, 6));
    }

    #[test]
    fn ignores_an_end_state_seen_with_no_print_in_progress() {
        let mut t = PrintJobTracker::default();
        assert_eq!(t.update(&st("FINISH", json!({"subtask_name": "old"})), 1), None);
        assert_eq!(t.update(&json!({"print": {"mc_percent": 5}}), 2), None);
    }

    #[test]
    fn back_to_idle_is_cancelled_and_a_missing_name_falls_back() {
        let mut t = PrintJobTracker::default();
        t.update(&st("RUNNING", json!({"gcode_file": "plate_1.gcode"})), 10);
        let j = t.update(&st("IDLE", json!({})), 20).unwrap();
        assert_eq!((j.name.as_str(), j.result), ("plate_1.gcode", "cancelled"));
        t.update(&st("RUNNING", json!({})), 30);
        assert_eq!(t.update(&st("FINISH", json!({})), 40).unwrap().name, "unnamed print");
    }

    #[test]
    fn serializes_like_the_original_event_metadata() {
        let j = PrintJob { name: "x".into(), gcode_file: None, task_id: None, started_at: 1, ended_at: 2, result: "finished", total_layers: None };
        assert_eq!(serde_json::to_value(&j).unwrap(), json!({"name": "x", "startedAt": 1, "endedAt": 2, "result": "finished"}));
    }
}
