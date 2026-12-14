//! Readings that rarely change (counters, flags, limits): stored the first
//! time, when they move, and on a heartbeat so history never has long holes.

use std::collections::HashMap;

use nunsolar_core::Reading;

/// A slow reading and how far it must move to be news.
#[derive(Debug, Clone, PartialEq)]
pub struct SlowReading {
    pub reading: Reading,
    pub tolerance: f64,
}

/// Decides which slow readings are worth storing this round: the first time,
/// whenever the value has moved (by more than its tolerance), and otherwise
/// once per heartbeat so history never has long holes.
pub struct SlowReadingGate {
    last: HashMap<String, (f64, i64)>,
    heartbeat_ms: i64,
}

impl SlowReadingGate {
    pub fn new(heartbeat_ms: i64) -> Self {
        SlowReadingGate { last: HashMap::new(), heartbeat_ms }
    }

    pub fn filter(&mut self, slow: Vec<SlowReading>, now: i64) -> Vec<Reading> {
        let mut due = vec![];
        for SlowReading { reading, tolerance } in slow {
            let prev = self.last.get(&reading.metric_name).copied();
            let moved = prev.map_or(true, |(v, _)| (reading.value - v).abs() > tolerance);
            if moved || prev.map_or(false, |(_, at)| now - at >= self.heartbeat_ms) {
                self.last.insert(reading.metric_name.clone(), (reading.value, now));
                due.push(reading);
            }
        }
        due
    }

    pub fn reset(&mut self) {
        self.last.clear();
    }
}

impl Default for SlowReadingGate {
    fn default() -> Self {
        Self::new(5 * 60_000)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn s(m: &str, v: f64, tol: f64) -> SlowReading {
        SlowReading { reading: Reading::new(m, v, None), tolerance: tol }
    }

    #[test]
    fn first_time_on_move_and_on_heartbeat() {
        let mut g = SlowReadingGate::new(300_000);
        assert_eq!(g.filter(vec![s("a", 1.0, 0.0), s("b", 2.0, 0.5)], 0).len(), 2);
        assert!(g.filter(vec![s("a", 1.0, 0.0), s("b", 2.4, 0.5)], 60_000).is_empty());
        let moved: Vec<String> = g.filter(vec![s("a", 2.0, 0.0), s("b", 2.4, 0.5)], 120_000).into_iter().map(|r| r.metric_name).collect();
        assert_eq!(moved, vec!["a"]);
        let beat: Vec<String> = g.filter(vec![s("a", 2.0, 0.0), s("b", 2.0, 0.5)], 300_000).into_iter().map(|r| r.metric_name).collect();
        assert_eq!(beat, vec!["b"], "b last stored at 0: heartbeat due");
    }
}
