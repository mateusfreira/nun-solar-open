//! Battery banks (`battery_bank` devices): parallel branches, each one battery
//! or several in series. Some batteries can be read (a `jbd_bms` device), the
//! rest cannot; the bank is estimated from the ones that can and stored as the
//! bank device's own readings. Pure computation plus [`BankEstimator`], which
//! sits on the reading path.

use std::collections::{HashMap, HashSet};

use nunsolar_core::{Device, Reading, ReadingBatch};
use serde_json::Value;

use crate::protocol::round;

pub const BANK_DEFAULT_STALE_SEC: f64 = 180.0;
pub const BANK_DEFAULT_SKEW_SEC: f64 = 45.0;

#[derive(Debug, Clone, PartialEq)]
pub struct BankMember {
    pub ah: f64,
    /// Set = it can be read (a `jbd_bms` device).
    pub device_id: Option<String>,
    pub label: Option<String>,
}

#[derive(Debug, Clone, PartialEq)]
pub struct BankBranch {
    pub label: Option<String>,
    pub series: Vec<BankMember>,
}

#[derive(Debug, Clone, PartialEq)]
pub struct BankConfig {
    pub nominal_voltage: Option<f64>,
    pub stale_after_sec: Option<f64>,
    pub max_skew_sec: Option<f64>,
    pub branches: Vec<BankBranch>,
}

#[derive(Debug, Clone, PartialEq)]
pub struct BankCoverage {
    pub batteries: usize,
    pub monitored: usize,
    pub branches: usize,
    pub monitored_branches: usize,
    pub total_ah: f64,
    pub monitored_ah: f64,
}

/// The latest reading of one readable battery.
#[derive(Debug, Clone, PartialEq, Default)]
pub struct BankMemberSample {
    pub at: i64,
    pub voltage_v: f64,
    pub current_a: f64,
    pub soc_pct: f64,
    pub temperature_c: Option<f64>,
    pub cell_min_v: Option<f64>,
    pub cell_max_v: Option<f64>,
    pub protection_bits: Option<u32>,
}

#[derive(Debug, Clone, PartialEq, Default)]
pub struct BankEstimate {
    pub reporting: usize,
    pub soc_pct: f64,
    pub remaining_ah: f64,
    pub voltage_v: Option<f64>,
    pub current_a: f64,
    pub power_w: Option<f64>,
    pub branch_current_a: f64,
    pub temperature_c: Option<f64>,
    pub cell_min_v: Option<f64>,
    pub cell_max_v: Option<f64>,
    pub cell_delta_mv: Option<f64>,
    pub series_voltage_delta_v: Option<f64>,
    pub series_current_delta_a: Option<f64>,
    pub series_soc_delta: Option<f64>,
    pub protection_bits: u32,
}

fn num(v: Option<&Value>) -> Option<f64> {
    v.and_then(Value::as_f64).filter(|f| f.is_finite())
}

fn text(v: Option<&Value>) -> Option<String> {
    v.and_then(Value::as_str).filter(|s| !s.is_empty()).map(str::to_string)
}

/// `metadata.bank` → a checked config, or None when it does not describe a bank.
pub fn read_bank_config(metadata: Option<&Value>) -> Option<BankConfig> {
    let raw = metadata?.get("bank")?;
    let branches_raw = raw.get("branches")?.as_array().filter(|a| !a.is_empty())?;
    let mut branches = vec![];
    for b in branches_raw {
        let series_raw = b.get("series").and_then(Value::as_array).filter(|a| !a.is_empty())?;
        let mut series = vec![];
        for m in series_raw {
            let ah = num(m.get("ah")).filter(|a| *a > 0.0)?;
            series.push(BankMember { ah, device_id: text(m.get("deviceId")), label: text(m.get("label")) });
        }
        branches.push(BankBranch { label: text(b.get("label")), series });
    }
    let pos = |k: &str| num(raw.get(k)).filter(|v| *v > 0.0);
    Some(BankConfig { nominal_voltage: pos("nominalVoltage"), stale_after_sec: pos("staleAfterSec"), max_skew_sec: pos("maxSkewSec"), branches })
}

/// A series string holds as many Ah as its smallest battery.
fn branch_ah(b: &BankBranch) -> f64 {
    b.series.iter().map(|m| m.ah).fold(f64::INFINITY, f64::min)
}

pub fn bank_member_ids(cfg: &BankConfig) -> Vec<String> {
    let mut seen = HashSet::new();
    cfg.branches.iter().flat_map(|b| b.series.iter()).filter_map(|m| m.device_id.clone()).filter(|id| seen.insert(id.clone())).collect()
}

pub fn bank_coverage(cfg: &BankConfig) -> BankCoverage {
    let monitored: Vec<&BankBranch> = cfg.branches.iter().filter(|b| b.series.iter().any(|m| m.device_id.is_some())).collect();
    BankCoverage {
        batteries: cfg.branches.iter().map(|b| b.series.len()).sum(),
        monitored: cfg.branches.iter().map(|b| b.series.iter().filter(|m| m.device_id.is_some()).count()).sum(),
        branches: cfg.branches.len(),
        monitored_branches: monitored.len(),
        total_ah: cfg.branches.iter().map(branch_ah).sum(),
        monitored_ah: monitored.iter().map(|b| branch_ah(b)).sum(),
    }
}

fn max_of(v: impl Iterator<Item = f64>) -> f64 {
    v.fold(f64::NEG_INFINITY, f64::max)
}
fn min_of(v: impl Iterator<Item = f64>) -> f64 {
    v.fold(f64::INFINITY, f64::min)
}

/// The whole bank, from the batteries that could be read just now.
///
/// Per string: its current is the batteries' current (they are in series), its
/// % is the LOWER of its batteries, and its voltage is their sum, but only when
/// every battery of the string was read at the same moment. Across the bank: %
/// is the capacity-weighted mean of the measured strings, voltage is theirs,
/// and current is the measured strings' current scaled up by capacity.
///
/// None when no battery has a fresh sample.
pub fn estimate_bank(cfg: &BankConfig, samples: &HashMap<String, BankMemberSample>, now: i64) -> Option<BankEstimate> {
    let stale_ms = cfg.stale_after_sec.unwrap_or(BANK_DEFAULT_STALE_SEC) * 1000.0;
    let skew_ms = cfg.max_skew_sec.unwrap_or(BANK_DEFAULT_SKEW_SEC) * 1000.0;
    let fresh = |id: &Option<String>| -> Option<&BankMemberSample> {
        let s = samples.get(id.as_ref()?)?;
        ((now - s.at) as f64 <= stale_ms && now as f64 >= s.at as f64 - skew_ms).then_some(s)
    };

    let (mut reporting, mut measured_ah, mut soc_ah, mut branch_current) = (0usize, 0.0, 0.0, 0.0);
    let mut voltages = vec![];
    let mut used: Vec<&BankMemberSample> = vec![];
    let (mut dv, mut da, mut dsoc): (Option<f64>, Option<f64>, Option<f64>) = (None, None, None);

    for branch in &cfg.branches {
        let read: Vec<&BankMemberSample> = branch.series.iter().filter_map(|m| fresh(&m.device_id)).collect();
        if read.is_empty() {
            continue;
        }
        let ah = branch_ah(branch);
        reporting += read.len();
        used.extend(read.iter().copied());
        measured_ah += ah;
        soc_ah += min_of(read.iter().map(|s| s.soc_pct)) * ah;
        branch_current += read.iter().map(|s| s.current_a).sum::<f64>() / read.len() as f64;
        let times = read.iter().map(|s| s.at as f64);
        let together = max_of(times.clone()) - min_of(times) <= skew_ms;
        if read.len() == branch.series.len() && together {
            voltages.push(read.iter().map(|s| s.voltage_v).sum::<f64>());
        }
        if read.len() >= 2 && together {
            let spread = |pick: fn(&BankMemberSample) -> f64| max_of(read.iter().map(|s| pick(s))) - min_of(read.iter().map(|s| pick(s)));
            dv = Some(dv.unwrap_or(0.0).max(spread(|s| s.voltage_v)));
            da = Some(da.unwrap_or(0.0).max(spread(|s| s.current_a)));
            dsoc = Some(dsoc.unwrap_or(0.0).max(spread(|s| s.soc_pct)));
        }
    }
    if reporting == 0 || measured_ah <= 0.0 {
        return None;
    }
    let total_ah = bank_coverage(cfg).total_ah;
    let soc = soc_ah / measured_ah;
    let current = branch_current * (total_ah / measured_ah);
    let voltage = (!voltages.is_empty()).then(|| voltages.iter().sum::<f64>() / voltages.len() as f64);
    let temps: Vec<f64> = used.iter().filter_map(|s| s.temperature_c).collect();
    let mins: Vec<f64> = used.iter().filter_map(|s| s.cell_min_v).collect();
    let maxs: Vec<f64> = used.iter().filter_map(|s| s.cell_max_v).collect();
    let cell_min = (!mins.is_empty()).then(|| min_of(mins.into_iter()));
    let cell_max = (!maxs.is_empty()).then(|| max_of(maxs.into_iter()));
    Some(BankEstimate {
        reporting,
        soc_pct: round(soc, 1),
        remaining_ah: round(soc / 100.0 * total_ah, 1),
        voltage_v: voltage.map(|v| round(v, 2)),
        power_w: voltage.map(|v| round(v * current, 0)),
        current_a: round(current, 2),
        branch_current_a: round(branch_current, 2),
        temperature_c: (!temps.is_empty()).then(|| max_of(temps.into_iter())),
        cell_min_v: cell_min,
        cell_max_v: cell_max,
        cell_delta_mv: match (cell_min, cell_max) {
            (Some(a), Some(b)) => Some(((b - a) * 1000.0).round()),
            _ => None,
        },
        series_voltage_delta_v: dv.map(|v| round(v, 2)),
        series_current_delta_a: da.map(|v| round(v, 2)),
        series_soc_delta: dsoc.map(|v| round(v, 1)),
        protection_bits: used.iter().fold(0, |b, s| b | s.protection_bits.unwrap_or(0)),
    })
}

/// The estimate as readings of the bank device (battery metric names where they mean the same).
pub fn estimate_to_readings(e: &BankEstimate) -> Vec<Reading> {
    let mut out = vec![
        Reading::new("battery_soc", e.soc_pct, Some("%")),
        Reading::new("battery_remaining_ah", e.remaining_ah, Some("Ah")),
        Reading::new("battery_current", e.current_a, Some("A")),
        Reading::new("branch_current", e.branch_current_a, Some("A")),
        Reading::new("bank_batteries_reporting", e.reporting as f64, None),
        Reading::new("bms_protection_bits", e.protection_bits as f64, None),
    ];
    let mut add = |m: &str, v: Option<f64>, unit: &str| {
        if let Some(v) = v {
            out.push(Reading::new(m, v, Some(unit)));
        }
    };
    add("battery_voltage", e.voltage_v, "V");
    add("battery_power", e.power_w, "W");
    add("battery_temperature", e.temperature_c, "C");
    add("cell_voltage_min", e.cell_min_v, "V");
    add("cell_voltage_max", e.cell_max_v, "V");
    add("cell_voltage_delta", e.cell_delta_mv, "mV");
    add("series_voltage_delta", e.series_voltage_delta_v, "V");
    add("series_current_delta", e.series_current_delta_a, "A");
    add("series_soc_delta", e.series_soc_delta, "%");
    out
}

/// A battery's reading batch → the sample the estimator needs, laid over what
/// was known before (flags and cell extremes are not in every batch). None when
/// the batch lacks voltage, current or %.
pub fn sample_from_readings(readings: &[Reading], at: i64, previous: Option<&BankMemberSample>) -> Option<BankMemberSample> {
    let v: HashMap<&str, f64> = readings.iter().filter(|r| r.value.is_finite()).map(|r| (r.metric_name.as_str(), r.value)).collect();
    Some(BankMemberSample {
        at,
        voltage_v: *v.get("battery_voltage")?,
        current_a: *v.get("battery_current")?,
        soc_pct: *v.get("battery_soc")?,
        temperature_c: v.get("battery_temperature").copied().or(previous.and_then(|p| p.temperature_c)),
        cell_min_v: v.get("cell_voltage_min").copied().or(previous.and_then(|p| p.cell_min_v)),
        cell_max_v: v.get("cell_voltage_max").copied().or(previous.and_then(|p| p.cell_max_v)),
        protection_bits: v.get("bms_protection_bits").map(|b| *b as u32).or(previous.and_then(|p| p.protection_bits)),
    })
}

struct Bank {
    id: String,
    config: BankConfig,
    members: Vec<String>,
}

/// Estimates each `battery_bank` device from the batteries in it that can be
/// read. Feed it every reading batch; it returns the bank batches to store
/// (through the same path as any collector's readings; feeding those back in
/// is harmless). A bank is written once per round: when all its readable
/// batteries that are currently answering have reported within a few seconds
/// of each other. A battery that stops answering is waited for until it counts
/// as silent; after that the estimate goes on from the rest.
pub struct BankEstimator {
    banks: Vec<Bank>,
    by_member: HashMap<String, Vec<usize>>,
    loaded_at: Option<i64>,
    samples: HashMap<String, BankMemberSample>,
    last_emit: HashMap<String, i64>,
    known_since: HashMap<String, i64>,
    reload_ms: i64,
}

impl Default for BankEstimator {
    fn default() -> Self {
        Self::new(15_000)
    }
}

impl BankEstimator {
    /// `reload_ms`: how long the list of banks is trusted before it is read again.
    pub fn new(reload_ms: i64) -> Self {
        BankEstimator {
            banks: vec![],
            by_member: HashMap::new(),
            loaded_at: None,
            samples: HashMap::new(),
            last_emit: HashMap::new(),
            known_since: HashMap::new(),
            reload_ms,
        }
    }

    fn reload(&mut self, now: i64, devices: &dyn Fn() -> Vec<Device>) {
        if self.loaded_at.map_or(false, |at| now - at < self.reload_ms) {
            return;
        }
        self.loaded_at = Some(now);
        let mut banks = vec![];
        for d in devices() {
            if d.kind != "battery_bank" || !d.enabled {
                continue;
            }
            let Some(config) = read_bank_config(d.metadata.as_ref()) else { continue };
            let members = bank_member_ids(&config);
            if !members.is_empty() {
                banks.push(Bank { id: d.id.clone(), config, members });
            }
        }
        self.by_member.clear();
        for (i, b) in banks.iter().enumerate() {
            for id in &b.members {
                self.by_member.entry(id.clone()).or_default().push(i);
            }
        }
        let known: HashSet<String> = banks.iter().flat_map(|b| b.members.iter().cloned()).collect();
        for id in &known {
            self.known_since.entry(id.clone()).or_insert(now);
        }
        self.known_since.retain(|id, _| known.contains(id));
        self.samples.retain(|id, _| known.contains(id));
        self.last_emit.retain(|id, _| banks.iter().any(|b| &b.id == id));
        self.banks = banks;
    }

    /// Never fails: it sits on the path every reading takes.
    pub fn handle(&mut self, batch: &ReadingBatch, now: i64, devices: &dyn Fn() -> Vec<Device>) -> Vec<ReadingBatch> {
        self.reload(now, devices);
        let Some(banks) = self.by_member.get(&batch.device_id).cloned() else { return vec![] };
        let Some(sample) = sample_from_readings(&batch.readings, batch.timestamp, self.samples.get(&batch.device_id)) else { return vec![] };
        self.samples.insert(batch.device_id.clone(), sample);
        banks.into_iter().filter_map(|i| self.estimate(i, now)).collect()
    }

    fn estimate(&mut self, idx: usize, now: i64) -> Option<ReadingBatch> {
        let bank = &self.banks[idx];
        let stale_ms = (bank.config.stale_after_sec.unwrap_or(BANK_DEFAULT_STALE_SEC) * 1000.0) as i64;
        let skew_ms = (bank.config.max_skew_sec.unwrap_or(BANK_DEFAULT_SKEW_SEC) * 1000.0) as i64;
        let mut fresh = vec![];
        let mut awaited = false;
        for id in &bank.members {
            match self.samples.get(id) {
                // Never heard from yet: give it its chance to report before estimating without it.
                None => awaited |= now - self.known_since.get(id).copied().unwrap_or(now) < stale_ms,
                Some(s) if now - s.at <= stale_ms => fresh.push(s.at),
                Some(_) => {}
            }
        }
        if fresh.is_empty() || awaited {
            return None;
        }
        let (lo, hi) = (*fresh.iter().min().unwrap(), *fresh.iter().max().unwrap());
        // Still mid-round (one battery of this round is in, another is from the round before): wait.
        if hi - lo > skew_ms {
            return None;
        }
        if let Some(last) = self.last_emit.get(&bank.id) {
            if !fresh.iter().all(|t| t > last) {
                return None;
            }
        }
        let samples: HashMap<String, BankMemberSample> =
            bank.members.iter().filter_map(|id| self.samples.get(id).map(|s| (id.clone(), s.clone()))).collect();
        let e = estimate_bank(&bank.config, &samples, now)?;
        let id = bank.id.clone();
        self.last_emit.insert(id.clone(), hi);
        Some(ReadingBatch { device_id: id, timestamp: hi, readings: estimate_to_readings(&e) })
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    const NOW: i64 = 1_795_000_000_000;

    fn owner_bank_json() -> Value {
        json!({"nominalVoltage": 25.6, "branches": [
            {"label": "String A", "series": [{"ah": 100, "deviceId": "bat-1"}, {"ah": 100, "deviceId": "bat-2"}]},
            {"label": "String B", "series": [{"ah": 100}, {"ah": 100}]},
            {"label": "Felicity", "series": [{"ah": 100}]}
        ]})
    }
    fn owner_bank() -> BankConfig {
        read_bank_config(Some(&json!({"bank": owner_bank_json()}))).unwrap()
    }
    fn sample() -> BankMemberSample {
        BankMemberSample { at: NOW, voltage_v: 13.3, current_a: -10.0, soc_pct: 80.0, ..Default::default() }
    }
    fn map(v: Vec<(&str, BankMemberSample)>) -> HashMap<String, BankMemberSample> {
        v.into_iter().map(|(k, s)| (k.to_string(), s)).collect()
    }

    #[test]
    fn reads_a_layout_and_counts_what_can_be_seen() {
        let cfg = owner_bank();
        assert_eq!(cfg.branches.len(), 3);
        assert_eq!(bank_member_ids(&cfg), vec!["bat-1", "bat-2"]);
        assert_eq!(
            bank_coverage(&cfg),
            BankCoverage { batteries: 5, monitored: 2, branches: 3, monitored_branches: 1, total_ah: 300.0, monitored_ah: 100.0 }
        );
        let cfg = read_bank_config(Some(&json!({"bank": {"branches": [{"series": [{"ah": 100, "deviceId": "a"}, {"ah": 80}]}, {"series": [{"ah": 50}]}]}}))).unwrap();
        let c = bank_coverage(&cfg);
        assert_eq!((c.total_ah, c.monitored_ah), (130.0, 80.0));
    }

    #[test]
    fn rejects_anything_that_is_not_a_bank() {
        for bad in [
            Value::Null,
            json!({}),
            json!({"bank": {}}),
            json!({"bank": {"branches": []}}),
            json!({"bank": {"branches": [{"series": []}]}}),
            json!({"bank": {"branches": [{"series": [{"ah": 0}]}]}}),
            json!({"bank": {"branches": [{"series": [{"ah": "big"}]}]}}),
            json!({"bank": {"branches": "x"}}),
        ] {
            assert_eq!(read_bank_config(Some(&bad)), None, "{bad}");
        }
        assert_eq!(read_bank_config(None), None);
    }

    #[test]
    fn owner_layout_sum_lower_soc_and_scaled_current() {
        let e = estimate_bank(
            &owner_bank(),
            &map(vec![
                ("bat-1", BankMemberSample { voltage_v: 13.31, current_a: -10.02, soc_pct: 82.0, temperature_c: Some(26.4), cell_min_v: Some(3.325), cell_max_v: Some(3.331), ..sample() }),
                ("bat-2", BankMemberSample { voltage_v: 13.36, current_a: -9.98, soc_pct: 79.0, temperature_c: Some(27.0), cell_min_v: Some(3.338), cell_max_v: Some(3.343), at: NOW - 4000, ..sample() }),
            ]),
            NOW,
        )
        .unwrap();
        assert_eq!(e.reporting, 2);
        assert_eq!(e.voltage_v, Some(26.67));
        assert_eq!(e.soc_pct, 79.0);
        assert_eq!(e.branch_current_a, -10.0);
        assert_eq!(e.current_a, -30.0);
        assert_eq!(e.power_w, Some(-800.0));
        assert_eq!(e.remaining_ah, 237.0);
        assert_eq!(e.temperature_c, Some(27.0));
        assert_eq!((e.cell_min_v, e.cell_max_v, e.cell_delta_mv), (Some(3.325), Some(3.343), Some(18.0)));
        assert_eq!((e.series_voltage_delta_v, e.series_current_delta_a, e.series_soc_delta), (Some(0.05), Some(0.04), Some(3.0)));
        assert_eq!(e.protection_bits, 0);
    }

    #[test]
    fn one_silent_battery_goes_on_without_voltage() {
        let e = estimate_bank(
            &owner_bank(),
            &map(vec![("bat-1", BankMemberSample { soc_pct: 64.0, current_a: 5.0, ..sample() }), ("bat-2", BankMemberSample { at: NOW - 600_000, ..sample() })]),
            NOW,
        )
        .unwrap();
        assert_eq!((e.reporting, e.soc_pct, e.current_a), (1, 64.0, 15.0));
        assert_eq!((e.voltage_v, e.power_w, e.series_voltage_delta_v), (None, None, None));
    }

    #[test]
    fn nothing_fresh_nothing_estimated() {
        assert_eq!(estimate_bank(&owner_bank(), &HashMap::new(), NOW), None);
        let s = map(vec![("bat-1", BankMemberSample { at: NOW - 181_000, ..sample() }), ("bat-2", BankMemberSample { at: NOW - 3_600_000, ..sample() })]);
        assert_eq!(estimate_bank(&owner_bank(), &s, NOW), None);
    }

    #[test]
    fn does_not_add_voltages_read_at_different_moments() {
        let e = estimate_bank(&owner_bank(), &map(vec![("bat-1", sample()), ("bat-2", BankMemberSample { at: NOW - 60_000, ..sample() })]), NOW).unwrap();
        assert_eq!((e.reporting, e.voltage_v, e.series_soc_delta, e.soc_pct), (2, None, None, 80.0));
    }

    #[test]
    fn collects_every_protection_flag() {
        let e = estimate_bank(
            &owner_bank(),
            &map(vec![("bat-1", BankMemberSample { protection_bits: Some(2), ..sample() }), ("bat-2", BankMemberSample { protection_bits: Some(0x200), ..sample() })]),
            NOW,
        )
        .unwrap();
        assert_eq!(e.protection_bits, 0x0202);
    }

    #[test]
    fn weights_strings_by_capacity_and_scales_by_what_is_measured() {
        let cfg = read_bank_config(Some(&json!({"bank": {"branches": [
            {"series": [{"ah": 200, "deviceId": "a"}]}, {"series": [{"ah": 100, "deviceId": "b"}]}, {"series": [{"ah": 100}]}]}}))).unwrap();
        let e = estimate_bank(
            &cfg,
            &map(vec![
                ("a", BankMemberSample { soc_pct: 90.0, current_a: -20.0, voltage_v: 26.4, ..sample() }),
                ("b", BankMemberSample { soc_pct: 60.0, current_a: -10.0, voltage_v: 26.2, ..sample() }),
            ]),
            NOW,
        )
        .unwrap();
        assert_eq!((e.soc_pct, e.branch_current_a, e.current_a, e.voltage_v), (80.0, -30.0, -40.0, Some(26.3)));
        assert_eq!(e.series_voltage_delta_v, None);
        let cfg = read_bank_config(Some(&json!({"bank": {"branches": [{"series": [{"ah": 100, "deviceId": "a"}, {"ah": 100}]}]}}))).unwrap();
        let e = estimate_bank(&cfg, &map(vec![("a", sample())]), NOW).unwrap();
        assert_eq!((e.reporting, e.soc_pct, e.current_a, e.voltage_v), (1, 80.0, -10.0, None));
    }

    #[test]
    fn estimate_becomes_readings_with_only_what_is_known() {
        let full = estimate_to_readings(
            &estimate_bank(
                &owner_bank(),
                &map(vec![
                    ("bat-1", BankMemberSample { cell_min_v: Some(3.3), cell_max_v: Some(3.31), ..sample() }),
                    ("bat-2", BankMemberSample { cell_min_v: Some(3.32), cell_max_v: Some(3.33), ..sample() }),
                ]),
                NOW,
            )
            .unwrap(),
        );
        let names: Vec<&str> = full.iter().map(|r| r.metric_name.as_str()).collect();
        for n in [
            "battery_soc",
            "battery_voltage",
            "battery_current",
            "battery_power",
            "battery_remaining_ah",
            "branch_current",
            "bank_batteries_reporting",
            "bms_protection_bits",
            "cell_voltage_delta",
            "series_voltage_delta",
            "series_current_delta",
            "series_soc_delta",
        ] {
            assert!(names.contains(&n), "{n}");
        }
        assert_eq!(full.iter().find(|r| r.metric_name == "battery_voltage").unwrap(), &Reading::new("battery_voltage", 26.6, Some("V")));
        let partial: Vec<String> = estimate_to_readings(&estimate_bank(&owner_bank(), &map(vec![("bat-1", sample())]), NOW).unwrap())
            .into_iter()
            .map(|r| r.metric_name)
            .collect();
        assert!(!partial.contains(&"battery_voltage".to_string()));
        assert!(!partial.contains(&"battery_power".to_string()));
        assert!(partial.contains(&"battery_soc".to_string()));
    }

    fn rs(pairs: &[(&str, f64)]) -> Vec<Reading> {
        pairs.iter().map(|(m, v)| Reading::new(m, *v, None)).collect()
    }

    #[test]
    fn batch_becomes_sample_keeping_old_flags() {
        let first = sample_from_readings(
            &rs(&[("battery_voltage", 13.3), ("battery_current", -4.0), ("battery_soc", 77.0), ("bms_protection_bits", 2.0), ("cell_voltage_min", 3.31), ("battery_temperature", 25.0)]),
            NOW,
            None,
        )
        .unwrap();
        assert_eq!(
            first,
            BankMemberSample { at: NOW, voltage_v: 13.3, current_a: -4.0, soc_pct: 77.0, protection_bits: Some(2), cell_min_v: Some(3.31), temperature_c: Some(25.0), cell_max_v: None }
        );
        let next = sample_from_readings(&rs(&[("battery_voltage", 13.2), ("battery_current", -5.0), ("battery_soc", 76.0)]), NOW + 60_000, Some(&first)).unwrap();
        assert_eq!((next.at, next.voltage_v, next.soc_pct, next.protection_bits, next.cell_min_v), (NOW + 60_000, 13.2, 76.0, Some(2), Some(3.31)));
        assert_eq!(sample_from_readings(&rs(&[("battery_voltage", 13.2)]), NOW, None), None);
        assert_eq!(sample_from_readings(&rs(&[("pv_power", 100.0)]), NOW, None), None);
    }

    // ── BankEstimator ──

    fn bank_device(id: &str, enabled: bool, metadata: Value) -> Device {
        Device {
            id: id.into(),
            name: "24 V bank".into(),
            kind: "battery_bank".into(),
            connection_info: json!({"type": "virtual"}),
            enabled,
            last_seen: None,
            metadata: Some(metadata),
        }
    }
    fn batch(id: &str, ts: i64, over: &[(&str, f64)]) -> ReadingBatch {
        let mut m = vec![("battery_voltage", 13.3), ("battery_current", -10.0), ("battery_soc", 80.0)];
        for (k, v) in over {
            if let Some(e) = m.iter_mut().find(|(n, _)| n == k) {
                e.1 = *v;
            } else {
                m.push((k, *v));
            }
        }
        ReadingBatch { device_id: id.into(), timestamp: ts, readings: rs(&m) }
    }
    fn val(b: &ReadingBatch, m: &str) -> Option<f64> {
        b.readings.iter().find(|r| r.metric_name == m).map(|r| r.value)
    }

    struct Setup {
        est: BankEstimator,
        devices: Vec<Device>,
        emitted: Vec<ReadingBatch>,
        calls: std::cell::Cell<usize>,
    }
    impl Setup {
        fn new(devices: Vec<Device>) -> Self {
            Setup { est: BankEstimator::default(), devices, emitted: vec![], calls: std::cell::Cell::new(0) }
        }
        fn handle(&mut self, b: ReadingBatch, now: i64) {
            let devices = self.devices.clone();
            let calls = &self.calls;
            let get = move || {
                calls.set(calls.get() + 1);
                devices.clone()
            };
            let out = self.est.handle(&b, now, &get);
            for o in out {
                // Its own batch comes back through the same path and writes nothing more.
                assert!(self.est.handle(&o, now, &get).is_empty());
                self.emitted.push(o);
            }
        }
    }
    fn owner_device() -> Device {
        bank_device("bank-24v", true, json!({"bank": owner_bank_json()}))
    }

    #[test]
    fn writes_once_per_round_when_both_are_in() {
        let mut s = Setup::new(vec![owner_device()]);
        s.handle(batch("bat-1", NOW, &[("battery_soc", 82.0)]), NOW);
        assert!(s.emitted.is_empty(), "the partner has not reported yet");
        s.handle(batch("bat-2", NOW + 4000, &[("battery_soc", 79.0), ("battery_voltage", 13.4)]), NOW + 4000);
        assert_eq!(s.emitted.len(), 1);
        let e = &s.emitted[0];
        assert_eq!((e.device_id.as_str(), e.timestamp), ("bank-24v", NOW + 4000));
        assert_eq!(val(e, "battery_soc"), Some(79.0));
        assert_eq!(val(e, "battery_voltage"), Some(26.7));
        assert_eq!(val(e, "battery_current"), Some(-30.0));
        assert_eq!(val(e, "bank_batteries_reporting"), Some(2.0));
        s.handle(batch("bat-1", NOW + 60_000, &[]), NOW + 60_000);
        assert_eq!(s.emitted.len(), 1);
        s.handle(batch("bat-2", NOW + 64_000, &[]), NOW + 64_000);
        assert_eq!(s.emitted.len(), 2);
    }

    #[test]
    fn a_silent_battery_is_waited_for_then_skipped() {
        let mut s = Setup::new(vec![owner_device()]);
        s.handle(batch("bat-1", NOW, &[]), NOW);
        s.handle(batch("bat-2", NOW, &[]), NOW);
        assert_eq!(s.emitted.len(), 1);
        for t in [60_000, 120_000, 180_000] {
            s.handle(batch("bat-1", NOW + t, &[]), NOW + t);
        }
        assert_eq!(s.emitted.len(), 1, "still waiting for bat-2");
        s.handle(batch("bat-1", NOW + 240_000, &[("battery_soc", 70.0)]), NOW + 240_000);
        assert_eq!(s.emitted.len(), 2);
        assert_eq!(val(&s.emitted[1], "bank_batteries_reporting"), Some(1.0));
        assert_eq!(val(&s.emitted[1], "battery_soc"), Some(70.0));
        assert_eq!(val(&s.emitted[1], "battery_voltage"), None);
    }

    #[test]
    fn after_a_start_it_waits_for_the_unheard_battery() {
        let mut s = Setup::new(vec![owner_device()]);
        s.handle(batch("bat-1", NOW, &[]), NOW);
        s.handle(batch("bat-1", NOW + 60_000, &[]), NOW + 60_000);
        assert!(s.emitted.is_empty());
        s.handle(batch("bat-1", NOW + 181_000, &[]), NOW + 181_000);
        assert_eq!(s.emitted.len(), 1);
        assert_eq!(val(&s.emitted[0], "bank_batteries_reporting"), Some(1.0));
    }

    #[test]
    fn ignores_other_devices_disabled_and_layoutless_banks() {
        let mut jbd = owner_device();
        jbd.id = "bat-1".into();
        jbd.kind = "jbd_bms".into();
        let mut s = Setup::new(vec![bank_device("off", false, json!({"bank": owner_bank_json()})), bank_device("empty", true, json!({})), jbd]);
        s.handle(batch("bat-1", NOW, &[]), NOW);
        s.handle(batch("bat-2", NOW, &[]), NOW);
        s.handle(batch("some-plug", NOW, &[]), NOW);
        assert!(s.emitted.is_empty());
    }

    #[test]
    fn reads_the_device_list_rarely_and_picks_up_a_new_bank() {
        let mut s = Setup::new(vec![]);
        s.handle(batch("bat-1", NOW, &[]), NOW);
        s.handle(batch("bat-2", NOW, &[]), NOW);
        s.handle(batch("bat-1", NOW + 1000, &[]), NOW + 1000);
        assert_eq!(s.calls.get(), 1);
        assert!(s.emitted.is_empty());
        s.devices.push(owner_device());
        s.handle(batch("bat-1", NOW + 16_000, &[]), NOW + 16_000);
        s.handle(batch("bat-2", NOW + 16_000, &[]), NOW + 16_000);
        assert_eq!(s.calls.get(), 2);
        assert_eq!(s.emitted.len(), 1);
    }

    #[test]
    fn an_empty_batch_is_harmless() {
        let mut s = Setup::new(vec![owner_device()]);
        s.handle(ReadingBatch { device_id: "bat-1".into(), timestamp: NOW, readings: vec![] }, NOW);
        assert!(s.emitted.is_empty());
    }
}
