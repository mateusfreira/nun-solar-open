//! Translation between TCL shadow state and NunSolar metrics/commands.

use nunsolar_core::Reading;
use serde_json::{json, Map, Value};

const TEMP_MIN: f64 = 16.0;
const TEMP_MAX: f64 = 31.0;

/// workMode integers of a standard split AC.
pub fn mode_to_int(s: &str) -> Option<i64> {
    Some(match s {
        "auto" => 0,
        "cool" => 1,
        "dehumidify" | "dehumidification" | "dry" => 2,
        "fan" => 3,
        "heat" => 4,
        _ => return None,
    })
}

pub fn int_to_mode(n: i64) -> Option<&'static str> {
    ["auto", "cool", "dehumidify", "fan", "heat"].get(usize::try_from(n).ok()?).copied()
}

/// Best-effort fan-speed name → windSpeed (auto = 0).
pub fn fan_to_int(s: &str) -> Option<i64> {
    Some(match s {
        "auto" => 0,
        "low" => 1,
        "mid" | "medium" => 3,
        "high" => 5,
        "turbo" => 6,
        _ => return None,
    })
}

/// JavaScript `String(v)`.
fn js_string(v: &Value) -> String {
    match v {
        Value::String(s) => s.clone(),
        Value::Null => "null".into(),
        Value::Array(a) => a.iter().map(js_string).collect::<Vec<_>>().join(","),
        Value::Object(_) => "[object Object]".into(),
        other => other.to_string(),
    }
}

/// JavaScript `Number(v)` (None = NaN).
fn js_number(v: &Value) -> Option<f64> {
    match v {
        Value::Null => Some(0.0),
        Value::Bool(b) => Some(*b as i64 as f64),
        Value::Number(n) => n.as_f64(),
        Value::String(s) => {
            let t = s.trim();
            if t.is_empty() {
                Some(0.0)
            } else {
                t.parse::<f64>().ok().filter(|f| f.is_finite())
            }
        }
        Value::Array(a) => match a.len() {
            0 => Some(0.0),
            1 => js_number(&Value::String(js_string(&a[0]))),
            _ => None,
        },
        Value::Object(_) => None,
    }
}

/// `num()` of the original: booleans as 0/1, finite numbers only.
fn num(v: Option<&Value>) -> Option<f64> {
    js_number(v?)
}

fn bool01(v: &Value) -> i64 {
    if let Value::Bool(b) = v {
        return *b as i64;
    }
    let s = js_string(v).to_lowercase();
    if ["1", "true", "on", "yes"].contains(&s.as_str()) {
        return 1;
    }
    if ["0", "false", "off", "no"].contains(&s.as_str()) {
        return 0;
    }
    js_number(v).map_or(0, |n| (n != 0.0) as i64)
}

fn num_value(f: f64) -> Value {
    if f.fract() == 0.0 && f.abs() < 9e15 {
        json!(f as i64)
    } else {
        json!(f)
    }
}

/// A reported shadow → readings (numeric fields only).
pub fn shadow_to_readings(state: &Map<String, Value>) -> Vec<Reading> {
    let mut out = vec![];
    let mut add = |metric: &str, key: &str, unit: Option<&str>| {
        if let Some(n) = num(state.get(key)) {
            out.push(Reading::new(metric, n, unit));
        }
    };
    add("ac_power", "powerSwitch", None);
    add("ac_set_temp", "targetTemperature", Some("C"));
    add("ac_room_temp", "currentTemperature", Some("C"));
    add("ac_mode", "workMode", None);
    add("ac_fan", "windSpeed", None);
    add("ac_eco", "ECO", None);
    add("ac_turbo", "turbo", None);
    add("ac_sleep", "sleep", None);
    out
}

/// Shadow fields a power user may set as-is.
const RAW_FIELDS: &[&str] = &[
    "powerSwitch",
    "targetTemperature",
    "workMode",
    "windSpeed",
    "ECO",
    "turbo",
    "sleep",
    "healthy",
    "screen",
    "beepSwitch",
    "silenceSwitch",
    "verticalSwitch",
    "horizontalSwitch",
];

/// One `{code, value}` command → a shadow "desired" patch. Friendly codes
/// (power/temp/mode/fan/eco/turbo/sleep) plus raw shadow field names.
pub fn command_to_desired(code: &str, value: &Value) -> Result<Map<String, Value>, String> {
    let c = code.to_lowercase();
    let one = |k: &str, v: Value| {
        let mut m = Map::new();
        m.insert(k.to_string(), v);
        m
    };
    if ["power", "powerswitch", "switch", "switch_1", "on", "ac_power"].contains(&c.as_str()) {
        return Ok(one("powerSwitch", json!(bool01(value))));
    }
    if ["temp", "temperature", "target_temp", "targettemperature", "set_temp", "settemp", "ac_set_temp"].contains(&c.as_str()) {
        let t = num(Some(value)).map(|n| (n + 0.5).floor()).ok_or_else(|| format!("invalid temperature: {}", js_string(value)))?;
        return Ok(one("targetTemperature", num_value(t.clamp(TEMP_MIN, TEMP_MAX))));
    }
    if ["mode", "workmode", "ac_mode"].contains(&c.as_str()) {
        let as_num = num(Some(value)).filter(|_| !js_string(value).trim().is_empty());
        let m = as_num.map(num_value).or_else(|| mode_to_int(&js_string(value).to_lowercase()).map(|n| json!(n)));
        let m = m.ok_or_else(|| format!("invalid mode: {} (use auto|cool|dehumidify|fan|heat or 0-4)", js_string(value)))?;
        return Ok(one("workMode", m));
    }
    if ["fan", "fanspeed", "fan_speed", "windspeed", "ac_fan"].contains(&c.as_str()) {
        let f = num(Some(value)).map(num_value).or_else(|| fan_to_int(&js_string(value).to_lowercase()).map(|n| json!(n)));
        let f = f.ok_or_else(|| format!("invalid fan: {} (use auto|low|mid|high|turbo or an int)", js_string(value)))?;
        return Ok(one("windSpeed", f));
    }
    match c.as_str() {
        "eco" => return Ok(one("ECO", json!(bool01(value)))),
        "turbo" => return Ok(one("turbo", json!(bool01(value)))),
        "sleep" => return Ok(one("sleep", json!(bool01(value)))),
        _ => {}
    }
    if RAW_FIELDS.contains(&code) {
        return Ok(one(code, num(Some(value)).map(num_value).unwrap_or_else(|| value.clone())));
    }
    Err(format!("unknown AC command code: {code}"))
}

/// A combined desired patch for a list of commands.
pub fn commands_to_desired(commands: &[(String, Value)]) -> Result<Map<String, Value>, String> {
    let mut desired = Map::new();
    for (code, value) in commands {
        desired.extend(command_to_desired(code, value)?);
    }
    Ok(desired)
}

#[cfg(test)]
mod tests {
    use super::*;

    fn d(code: &str, v: Value) -> Value {
        Value::Object(command_to_desired(code, &v).unwrap())
    }

    #[test]
    fn maps_a_reported_shadow_to_numeric_metrics() {
        let state = json!({"powerSwitch":1,"workMode":1,"targetTemperature":21,"currentTemperature":22,"windSpeed":2,
            "ECO":0,"turbo":0,"errorCode":[],"authFlag":{"google":true}});
        let r = shadow_to_readings(state.as_object().unwrap());
        let get = |m: &str| r.iter().find(|x| x.metric_name == m).map(|x| x.value);
        assert_eq!(get("ac_power"), Some(1.0));
        assert_eq!(get("ac_mode"), Some(1.0));
        assert_eq!(get("ac_set_temp"), Some(21.0));
        assert_eq!(get("ac_room_temp"), Some(22.0));
        assert_eq!(get("ac_fan"), Some(2.0));
        assert!(r.iter().all(|x| x.metric_name != "errorCode"));
        assert_eq!(get("ac_sleep"), None, "absent fields are skipped");
        assert_eq!(r.iter().find(|x| x.metric_name == "ac_set_temp").unwrap().unit.as_deref(), Some("C"));
    }

    #[test]
    fn power_accepts_bool_on_off_1_0() {
        assert_eq!(d("power", json!(true)), json!({"powerSwitch":1}));
        assert_eq!(d("power", json!("off")), json!({"powerSwitch":0}));
        assert_eq!(d("switch_1", json!(false)), json!({"powerSwitch":0}));
        assert_eq!(d("ac_power", json!(0)), json!({"powerSwitch":0}));
    }

    #[test]
    fn temp_clamps_to_16_31_and_rounds() {
        assert_eq!(d("temp", json!(22)), json!({"targetTemperature":22}));
        assert_eq!(d("temp", json!(40)), json!({"targetTemperature":31}));
        assert_eq!(d("temp", json!(5)), json!({"targetTemperature":16}));
        assert_eq!(d("temp", json!(22.5)), json!({"targetTemperature":23}));
        assert!(command_to_desired("temp", &json!("warm")).is_err());
    }

    #[test]
    fn mode_accepts_names_and_ints() {
        assert_eq!(d("mode", json!("cool")), json!({"workMode":1}));
        assert_eq!(d("mode", json!("heat")), json!({"workMode":4}));
        assert_eq!(d("mode", json!(2)), json!({"workMode":2}));
        assert_eq!(int_to_mode(3), Some("fan"));
    }

    #[test]
    fn fan_accepts_names_and_ints() {
        assert_eq!(d("fan", json!("auto")), json!({"windSpeed":0}));
        assert_eq!(d("fan", json!("high")), json!({"windSpeed":5}));
        assert_eq!(d("fan", json!(3)), json!({"windSpeed":3}));
    }

    #[test]
    fn rejects_unknown_codes_and_bad_values() {
        assert!(command_to_desired("nonsense", &json!(1)).is_err());
        assert!(command_to_desired("mode", &json!("frosty")).is_err());
    }

    #[test]
    fn raw_fields_pass_through() {
        assert_eq!(d("beepSwitch", json!("0")), json!({"beepSwitch":0}));
        assert_eq!(d("screen", json!("dim")), json!({"screen":"dim"}));
    }

    #[test]
    fn combines_multiple_commands() {
        let cmds = vec![("power".to_string(), json!(true)), ("mode".to_string(), json!("cool")), ("temp".to_string(), json!(23))];
        assert_eq!(Value::Object(commands_to_desired(&cmds).unwrap()), json!({"powerSwitch":1,"workMode":1,"targetTemperature":23}));
    }
}
