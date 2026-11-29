//! The collector's decisions, without I/O or timers (driven by
//! [`crate::client::run`] and by the tests with an explicit clock).
//!
//! A change of printer_state is published at once (rules react to it);
//! everything else is throttled to one batch per `min_interval_ms`. After the
//! connection has been down for `offline_after_ms`, printer_online = 0 is
//! published once.

use nunsolar_collector_common::{r, Reading};
use serde_json::Value;

use crate::jobs::{PrintJob, PrintJobTracker};
use crate::mappings::state_to_readings;

#[derive(Debug, Clone, Copy)]
pub struct CoreOptions {
    /// Minimum gap between published batches while printing (deltas arrive ~1/s).
    pub min_interval_ms: i64,
    /// After this long without a connection, publish printer_online = 0.
    pub offline_after_ms: i64,
    /// How often the connection is checked.
    pub watchdog_ms: i64,
}

impl Default for CoreOptions {
    fn default() -> Self {
        CoreOptions { min_interval_ms: 10_000, offline_after_ms: 60_000, watchdog_ms: 15_000 }
    }
}

/// What one report produced.
#[derive(Debug, Default, PartialEq)]
pub struct Outcome {
    /// Readings to publish now (printer_online first).
    pub publish: Option<Vec<Reading>>,
    /// A print that just ended.
    pub job: Option<PrintJob>,
}

pub struct CollectorCore {
    pub opts: CoreOptions,
    last_publish: i64,
    last_state: Option<f64>,
    pending: Option<Value>,
    /// When the throttled state is due (a scheduled flush).
    pub flush_at: Option<i64>,
    reported_offline: bool,
    jobs: PrintJobTracker,
}

fn printer_state(readings: &[Reading]) -> Option<f64> {
    readings.iter().find(|r| r.metric_name == "printer_state").map(|r| r.value)
}

impl CollectorCore {
    pub fn new(opts: CoreOptions) -> Self {
        CollectorCore {
            opts,
            last_publish: 0,
            last_state: None,
            pending: None,
            flush_at: None,
            reported_offline: false,
            jobs: PrintJobTracker::default(),
        }
    }

    /// On every report message (with the merged state).
    pub fn handle_state(&mut self, state: &Value, now: i64) -> Outcome {
        self.reported_offline = false;
        let job = self.jobs.update(state, now);
        let readings = state_to_readings(state);
        let st = printer_state(&readings);
        let changed = st.is_some() && st != self.last_state;
        let due = now - self.last_publish >= self.opts.min_interval_ms;
        if changed || due {
            return Outcome { publish: Some(self.publish(state, now)), job };
        }
        self.pending = Some(state.clone());
        if self.flush_at.is_none() {
            self.flush_at = Some(self.last_publish + self.opts.min_interval_ms);
        }
        Outcome { publish: None, job }
    }

    /// When the scheduled flush is due: the throttled state, if any.
    pub fn flush(&mut self, now: i64) -> Option<Vec<Reading>> {
        self.flush_at = None;
        let p = self.pending.take()?;
        Some(self.publish(&p, now))
    }

    fn publish(&mut self, state: &Value, now: i64) -> Vec<Reading> {
        self.pending = None;
        self.flush_at = None;
        let readings = state_to_readings(state);
        if let Some(st) = printer_state(&readings) {
            self.last_state = Some(st);
        }
        self.last_publish = now;
        let mut out = vec![r("printer_online", 1.0, "")];
        out.extend(readings);
        out
    }

    /// Watchdog: `down_since` is when the connection went down (None while connected).
    pub fn check_connection(&mut self, down_since: Option<i64>, now: i64) -> Option<Vec<Reading>> {
        let since = down_since?;
        if now - since >= self.opts.offline_after_ms && !self.reported_offline {
            self.reported_offline = true;
            return Some(vec![r("printer_online", 0.0, "")]);
        }
        None
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    fn val(b: &[Reading], m: &str) -> Option<f64> {
        b.iter().find(|r| r.metric_name == m).map(|r| r.value)
    }

    #[test]
    fn publishes_at_once_on_state_change_and_throttles_deltas() {
        let mut c = CollectorCore::new(CoreOptions { min_interval_ms: 10_000, offline_after_ms: 60_000, watchdog_ms: 1000 });
        let mut t = 1_000_000;
        let mut batches: Vec<Vec<Reading>> = vec![];
        let handle = |c: &mut CollectorCore, s: Value, t: i64, b: &mut Vec<Vec<Reading>>| {
            if let Some(p) = c.handle_state(&s, t).publish {
                b.push(p);
            }
        };
        handle(&mut c, json!({"print": {"gcode_state": "RUNNING", "mc_percent": 1}}), t, &mut batches);
        assert_eq!(batches.len(), 1);
        assert_eq!(val(&batches[0], "printer_online"), Some(1.0));
        t += 1000;
        handle(&mut c, json!({"print": {"gcode_state": "RUNNING", "mc_percent": 2}}), t, &mut batches);
        t += 1000;
        handle(&mut c, json!({"print": {"gcode_state": "RUNNING", "mc_percent": 3}}), t, &mut batches);
        assert_eq!(batches.len(), 1);
        // The flush is scheduled 10 s after the last publish.
        assert_eq!(c.flush_at, Some(1_010_000));
        t += 8000;
        assert!(t >= c.flush_at.unwrap());
        batches.extend(c.flush(t));
        assert_eq!(batches.len(), 2);
        assert_eq!(val(&batches[1], "print_progress"), Some(3.0));
        t += 500;
        handle(&mut c, json!({"print": {"gcode_state": "FINISH", "mc_percent": 100}}), t, &mut batches);
        assert_eq!(batches.len(), 3);
        assert_eq!(val(&batches[2], "printer_state"), Some(3.0));
    }

    #[test]
    fn reports_offline_once_after_the_connection_is_down_long_enough() {
        let mut c = CollectorCore::new(CoreOptions { min_interval_ms: 10_000, offline_after_ms: 60_000, watchdog_ms: 1000 });
        let down = 1_000_000;
        assert_eq!(c.check_connection(None, down), None);
        assert_eq!(c.check_connection(Some(down), down + 31_000), None);
        let b = c.check_connection(Some(down), down + 62_000).unwrap();
        assert_eq!(b, vec![r("printer_online", 0.0, "")]);
        assert_eq!(c.check_connection(Some(down), down + 67_000), None, "only once");
        // A report clears it: the next outage is reported again.
        c.handle_state(&json!({"print": {"gcode_state": "IDLE"}}), down + 70_000);
        assert!(c.check_connection(Some(down + 80_000), down + 150_000).is_some());
    }

    #[test]
    fn a_print_end_yields_the_job_and_still_publishes() {
        let mut c = CollectorCore::new(CoreOptions::default());
        let a = c.handle_state(&json!({"print": {"gcode_state": "RUNNING", "subtask_name": "plant_guard"}}), 1000);
        assert!(a.publish.is_some() && a.job.is_none());
        let b = c.handle_state(&json!({"print": {"gcode_state": "FINISH"}}), 5000);
        assert!(b.publish.is_some());
        assert_eq!(
            b.job,
            Some(PrintJob {
                name: "plant_guard".into(),
                gcode_file: None,
                task_id: None,
                started_at: 1000,
                ended_at: 5000,
                result: "finished",
                total_layers: None
            })
        );
    }
}
