//! DELTA 2 set-command shapes for the EcoFlow IoT Open API
//! (PUT /iot-open/sign/device/quota), the dashboard's allow-list of quick
//! settings, and the current settings read back from `quota/all`.
//!
//! The API maps a wrong moduleType/operateType pair to "8512: no permission
//! to do it", so commands must target the module that owns the setting:
//! 1 = PD (USB, backup reserve), 2 = BMS (SOC limits), 3 = INV,
//! 5 = MPPT (AC output, AC charge speed, 12 V car port, beeper).
//! 255 / -1 mean "keep the current value".

use serde::Serialize;
use serde_json::{json, Map, Value};

#[derive(Debug, Clone, PartialEq)]
pub struct EcoFlowCommand {
    pub module_type: i64,
    pub operate_type: String,
    pub params: Map<String, Value>,
}

impl EcoFlowCommand {
    pub fn new(module_type: i64, operate_type: &str, params: Value) -> Self {
        EcoFlowCommand { module_type, operate_type: operate_type.into(), params: params.as_object().cloned().unwrap_or_default() }
    }

    /// From a rule action config `{moduleType, operateType, params}`.
    pub fn from_value(v: &Value) -> Option<Self> {
        let module_type = v.get("moduleType").and_then(|m| m.as_f64().or_else(|| m.as_str().and_then(|s| s.parse().ok())))? as i64;
        let operate_type = v.get("operateType").and_then(Value::as_str)?.to_string();
        let params = v.get("params").and_then(Value::as_object).cloned().unwrap_or_default();
        Some(EcoFlowCommand { module_type, operate_type, params })
    }

    pub fn to_value(&self) -> Value {
        json!({"moduleType": self.module_type, "operateType": self.operate_type, "params": self.params})
    }
}

/// JavaScript `Number(v)` (None = NaN).
pub fn js_number(v: Option<&Value>) -> Option<f64> {
    match v {
        None => None,
        Some(Value::Null) => Some(0.0),
        Some(Value::Bool(b)) => Some(if *b { 1.0 } else { 0.0 }),
        Some(Value::Number(n)) => n.as_f64(),
        Some(Value::String(s)) => {
            let t = s.trim();
            if t.is_empty() {
                Some(0.0)
            } else {
                t.parse::<f64>().ok().filter(|f| f.is_finite())
            }
        }
        Some(_) => None,
    }
}

fn num_value(n: Option<f64>) -> Value {
    match n {
        Some(f) if f.fract() == 0.0 && f.abs() < 9e15 => json!(f as i64),
        Some(f) => json!(f),
        None => Value::Null,
    }
}

/// `asInt`: true → 1, false → 0, else Number(v); `default` when the field is absent or null.
fn as_int(p: &Map<String, Value>, keys: &[&str], default: i64) -> Value {
    let v = keys.iter().find_map(|k| p.get(*k).filter(|v| !v.is_null()));
    match v {
        None => json!(default),
        Some(v) => num_value(js_number(Some(v))),
    }
}

/// Rewrites a stored rule command into the shape the DELTA 2 accepts (legacy
/// presets and already-correct commands alike). Unknown operateTypes pass through.
pub fn normalize(cmd: &EcoFlowCommand) -> EcoFlowCommand {
    let p = &cmd.params;
    match cmd.operate_type.as_str() {
        "dischargeCfg" => EcoFlowCommand::new(
            1,
            "watthConfig",
            json!({"isConfig": 1, "bpPowerSoc": as_int(p, &["backupReserve", "bpPowerSoc"], 0), "minDsgSoc": 0, "minChgSoc": 0}),
        ),
        "watthConfig" => EcoFlowCommand::new(
            1,
            "watthConfig",
            json!({
                "isConfig": as_int(p, &["isConfig"], 1),
                "bpPowerSoc": as_int(p, &["bpPowerSoc"], 0),
                "minDsgSoc": as_int(p, &["minDsgSoc"], 0),
                "minChgSoc": as_int(p, &["minChgSoc"], 0),
            }),
        ),
        "acOutCfg" => EcoFlowCommand::new(
            5,
            "acOutCfg",
            json!({
                "enabled": as_int(p, &["enabled"], 255),
                "xboost": as_int(p, &["xboost"], 255),
                "out_voltage": as_int(p, &["out_voltage"], -1),
                "out_freq": as_int(p, &["out_freq"], 255),
            }),
        ),
        "acChgCfg" => EcoFlowCommand::new(
            5,
            "acChgCfg",
            json!({"chgWatts": as_int(p, &["chgWatts"], 0), "chgPauseFlag": as_int(p, &["chgPauseFlag"], 255)}),
        ),
        "mpptCar" | "quietMode" => EcoFlowCommand::new(5, &cmd.operate_type, json!({"enabled": as_int(p, &["enabled"], 1)})),
        "upsConfig" => EcoFlowCommand::new(2, "upsConfig", json!({"maxChgSoc": as_int(p, &["maxChgSoc"], 100)})),
        "dsgCfg" => EcoFlowCommand::new(2, "dsgCfg", json!({"minDsgSoc": as_int(p, &["minDsgSoc"], 0)})),
        "dcOutCfg" => EcoFlowCommand::new(1, "dcOutCfg", json!({"enabled": as_int(p, &["enabled"], 1)})),
        _ => cmd.clone(),
    }
}

/// The dashboard's boolean reading.
pub fn as_bool(v: Option<&Value>) -> Option<bool> {
    match v? {
        Value::Bool(b) => Some(*b),
        Value::Number(n) if n.as_f64() == Some(1.0) => Some(true),
        Value::Number(n) if n.as_f64() == Some(0.0) => Some(false),
        Value::String(s) if s == "true" || s == "on" => Some(true),
        Value::String(s) if s == "false" || s == "off" => Some(false),
        _ => None,
    }
}

fn range(v: Option<&Value>, min: i64, max: i64) -> Option<i64> {
    let n = js_number(v)?;
    (n.fract() == 0.0 && n >= min as f64 && n <= max as f64).then_some(n as i64)
}

/// One allowed dashboard command `{code: <operateType>, value: <number|bool|{field: x}>}`
/// → the DELTA 2 command. The AC output (it powers the network) is never allowed.
pub fn parse_quick_command(commands: &[(String, Value)]) -> Result<EcoFlowCommand, String> {
    if commands.len() != 1 {
        return Err("Send exactly one EcoFlow command".into());
    }
    let (code, value) = &commands[0];
    let field = match code.as_str() {
        "watthConfig" => "bpPowerSoc",
        "acChgCfg" => "chgWatts",
        "upsConfig" => "maxChgSoc",
        "dsgCfg" => "minDsgSoc",
        "mpptCar" | "dcOutCfg" => "enabled",
        _ => return Err(format!("EcoFlow command '{code}' is not allowed from the dashboard")),
    };
    let raw: Option<&Value> = match value {
        Value::Object(m) => m.get(field),
        v => Some(v),
    };
    let bool_int = |v: Option<&Value>| as_bool(v).map(|b| b as i64);
    let n = match code.as_str() {
        "watthConfig" => range(raw, 5, 100),
        "acChgCfg" => range(raw, 200, 1200),
        "upsConfig" => range(raw, 50, 100),
        "dsgCfg" => range(raw, 0, 30),
        _ => bool_int(raw),
    };
    let n = n.ok_or_else(|| format!("Invalid value for EcoFlow '{code}'"))?;
    Ok(match code.as_str() {
        "watthConfig" => EcoFlowCommand::new(1, "watthConfig", json!({"isConfig": 1, "bpPowerSoc": n, "minDsgSoc": 0, "minChgSoc": 0})),
        "acChgCfg" => EcoFlowCommand::new(5, "acChgCfg", json!({"chgWatts": n, "chgPauseFlag": 255})),
        "upsConfig" => EcoFlowCommand::new(2, "upsConfig", json!({"maxChgSoc": n})),
        "dsgCfg" => EcoFlowCommand::new(2, "dsgCfg", json!({"minDsgSoc": n})),
        "mpptCar" => EcoFlowCommand::new(5, "mpptCar", json!({"enabled": n})),
        _ => EcoFlowCommand::new(1, "dcOutCfg", json!({"enabled": n})),
    })
}

/// Current settings of a DELTA 2, as the dashboard's controls show them.
#[derive(Debug, Clone, PartialEq, Serialize)]
#[serde(rename_all = "camelCase")]
pub struct EcoFlowControls {
    pub backup_reserve_soc: Option<f64>,
    pub backup_reserve_enabled: Option<bool>,
    pub ac_charge_watts: Option<f64>,
    pub max_charge_soc: Option<f64>,
    pub min_discharge_soc: Option<f64>,
    pub car_port: Option<bool>,
    pub usb: Option<bool>,
    pub ac_output: Option<bool>,
}

/// Pulls the settings out of a `quota/all` answer (flat dotted keys, verified on the real device).
pub fn controls_from_quota(p: &Map<String, Value>) -> EcoFlowControls {
    let num = |k: &str| -> Option<f64> {
        match p.get(k) {
            None | Some(Value::Null) => None,
            Some(Value::String(s)) if s.is_empty() => None,
            Some(v) => js_number(Some(v)),
        }
    };
    let b = |k: &str| num(k).map(|n| n != 0.0);
    EcoFlowControls {
        backup_reserve_soc: num("pd.bpPowerSoc"),
        backup_reserve_enabled: b("pd.watchIsConfig"),
        ac_charge_watts: num("mppt.cfgChgWatts"),
        max_charge_soc: num("bms_emsStatus.maxChargeSoc"),
        min_discharge_soc: num("bms_emsStatus.minDsgSoc"),
        car_port: b("mppt.carState"),
        usb: b("pd.dcOutState"),
        ac_output: b("mppt.cfgAcEnabled"),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn cmd(m: i64, op: &str, p: Value) -> EcoFlowCommand {
        EcoFlowCommand::new(m, op, p)
    }
    fn q(code: &str, v: Value) -> Result<EcoFlowCommand, String> {
        parse_quick_command(&[(code.to_string(), v)])
    }

    #[test]
    fn legacy_discharge_cfg_becomes_watth_config() {
        assert_eq!(
            normalize(&cmd(1, "dischargeCfg", json!({"backupReserve": 95}))),
            cmd(1, "watthConfig", json!({"isConfig":1,"bpPowerSoc":95,"minDsgSoc":0,"minChgSoc":0}))
        );
    }

    #[test]
    fn ac_out_cfg_moves_to_mppt_with_keep_current_sentinels() {
        assert_eq!(
            normalize(&cmd(1, "acOutCfg", json!({"enabled": 1}))),
            cmd(5, "acOutCfg", json!({"enabled":1,"xboost":255,"out_voltage":-1,"out_freq":255}))
        );
    }

    #[test]
    fn ac_chg_cfg_moves_to_mppt_keeping_explicit_pause_flag() {
        assert_eq!(
            normalize(&cmd(1, "acChgCfg", json!({"chgWatts": 400, "chgPauseFlag": 0}))),
            cmd(5, "acChgCfg", json!({"chgWatts":400,"chgPauseFlag":0}))
        );
        assert_eq!(normalize(&cmd(5, "acChgCfg", json!({"chgWatts": 800}))).params["chgPauseFlag"], json!(255));
    }

    #[test]
    fn fixes_module_for_car_port_bms_limits_and_usb() {
        assert_eq!(normalize(&cmd(1, "mpptCar", json!({"enabled": true}))), cmd(5, "mpptCar", json!({"enabled": 1})));
        assert_eq!(normalize(&cmd(1, "upsConfig", json!({"maxChgSoc": 85}))).module_type, 2);
        assert_eq!(normalize(&cmd(1, "dsgCfg", json!({"minDsgSoc": 10}))).module_type, 2);
        assert_eq!(normalize(&cmd(5, "dcOutCfg", json!({"enabled": 0}))).module_type, 1);
    }

    #[test]
    fn unknown_commands_pass_through() {
        let c = cmd(3, "somethingElse", json!({"x": 1}));
        assert_eq!(normalize(&c), c);
    }

    #[test]
    fn quick_commands_build_delta2_shapes_on_the_right_module() {
        assert_eq!(q("acChgCfg", json!(400)).unwrap(), cmd(5, "acChgCfg", json!({"chgWatts":400,"chgPauseFlag":255})));
        assert_eq!(q("watthConfig", json!(20)).unwrap(), cmd(1, "watthConfig", json!({"isConfig":1,"bpPowerSoc":20,"minDsgSoc":0,"minChgSoc":0})));
        let c = q("upsConfig", json!({"maxChgSoc": 90})).unwrap();
        assert_eq!((c.module_type, &c.params["maxChgSoc"]), (2, &json!(90)));
        let c = q("dsgCfg", json!(10)).unwrap();
        assert_eq!((c.module_type, &c.params["minDsgSoc"]), (2, &json!(10)));
        let c = q("mpptCar", json!(false)).unwrap();
        assert_eq!((c.module_type, &c.params["enabled"]), (5, &json!(0)));
        let c = q("dcOutCfg", json!(true)).unwrap();
        assert_eq!((c.module_type, &c.params["enabled"]), (1, &json!(1)));
    }

    #[test]
    fn quick_commands_refuse_ac_output_and_out_of_range_values() {
        assert!(q("acOutCfg", json!({"enabled": 0})).is_err());
        assert!(q("acChgCfg", json!(5000)).is_err());
        assert!(q("upsConfig", json!(30)).is_err());
        assert!(q("dsgCfg", json!(50)).is_err());
        assert!(q("watthConfig", json!(2)).is_err());
        assert!(parse_quick_command(&[("mpptCar".into(), json!(true)), ("dcOutCfg".into(), json!(true))]).is_err());
    }

    #[test]
    fn reads_current_settings_from_quota_all() {
        let p = json!({"pd.bpPowerSoc":5,"pd.watchIsConfig":1,"mppt.cfgChgWatts":1000,"bms_emsStatus.maxChargeSoc":100,
            "bms_emsStatus.minDsgSoc":0,"mppt.carState":0,"pd.dcOutState":1,"mppt.cfgAcEnabled":1});
        assert_eq!(
            controls_from_quota(p.as_object().unwrap()),
            EcoFlowControls {
                backup_reserve_soc: Some(5.0),
                backup_reserve_enabled: Some(true),
                ac_charge_watts: Some(1000.0),
                max_charge_soc: Some(100.0),
                min_discharge_soc: Some(0.0),
                car_port: Some(false),
                usb: Some(true),
                ac_output: Some(true),
            }
        );
        assert_eq!(controls_from_quota(&Map::new()).ac_charge_watts, None);
        let partial = controls_from_quota(json!({"mppt.cfgChgWatts": 600, "pd.dcOutState": 0}).as_object().unwrap());
        assert_eq!((partial.ac_charge_watts, partial.usb, partial.max_charge_soc), (Some(600.0), Some(false), None));
    }
}
