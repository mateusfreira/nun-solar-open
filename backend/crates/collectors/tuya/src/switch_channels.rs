//! A Tuya switch can have several relays behind one device id: a 2, 3 or
//! 6-button wall switch, a switch with a socket, a power strip. The cloud
//! reports each one as its own boolean: `switch_1`, `switch_2` … (a Zigbee
//! 6-button reports `switch_11` … `switch_16`).
//!
//! NunSolar keeps one device per relay. Each is then an ordinary switch for
//! everything else (rooms, rules, the assistant): commands are written for
//! `switch_1` and translated here to the relay's own code, and the relay's
//! state is stored as the usual `switch_state`.

use serde_json::Value;

use crate::DpStatus;

/// The number of a relay code: `switch` → 0, `switch_13` → 13. Never
/// `switch_backlight`, `switch_inching`, `switch_usb1` …
fn relay_number(code: &str) -> Option<u32> {
    if code == "switch" {
        return Some(0);
    }
    let n = code.strip_prefix("switch_")?;
    if n.is_empty() || !n.bytes().all(|b| b.is_ascii_digit()) {
        return None;
    }
    n.parse().ok()
}

/// A relay code (`switch` or `switch_<n>`): what a device row may carry as its `switchCode`.
pub fn is_relay_code(code: &str) -> bool {
    relay_number(code).is_some()
}

/// The code every single switch and plug uses: it needs no translation.
pub fn is_default_switch_code(code: Option<&str>) -> bool {
    matches!(code, None | Some("switch") | Some("switch_1"))
}

/// The relays in a device's status (the `status` list of the cloud device
/// listing), in button order. Anything that is not a status list gives none.
pub fn switch_channels(status: &Value) -> Vec<String> {
    let Some(list) = status.as_array() else { return vec![] };
    let mut found: Vec<(u32, String)> = vec![];
    for dp in list {
        let Some(code) = dp.get("code").and_then(Value::as_str) else { continue };
        let Some(n) = relay_number(code) else { continue };
        if !dp.get("value").map_or(false, Value::is_boolean) || found.iter().any(|(_, c)| c == code) {
            continue;
        }
        found.push((n, code.to_string()));
    }
    found.sort_by_key(|(n, _)| *n);
    found.into_iter().map(|(_, c)| c).collect()
}

/// How one Tuya device becomes NunSolar devices.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SwitchChannelPlan {
    /// Name of the NunSolar device.
    pub name: String,
    /// The relay's code. None for an ordinary single switch (and for anything that is not a switch).
    pub switch_code: Option<String>,
    /// Which button this is (counted from 1) and how many the device has. Only for a device with several.
    pub button: Option<(usize, usize)>,
}

/// One device per relay, named "<name> 1", "<name> 2" … A device with one
/// ordinary relay, or with none (a sensor), stays a single plain device.
pub fn plan_switch_channels(name: &str, status: &Value) -> Vec<SwitchChannelPlan> {
    let codes = switch_channels(status);
    if codes.len() <= 1 {
        let code = codes.into_iter().next().filter(|c| !is_default_switch_code(Some(c)));
        return vec![SwitchChannelPlan { name: name.to_string(), switch_code: code, button: None }];
    }
    let of = codes.len();
    codes
        .into_iter()
        .enumerate()
        .map(|(i, code)| SwitchChannelPlan { name: format!("{name} {}", i + 1), switch_code: Some(code), button: Some((i + 1, of)) })
        .collect()
}

/// Commands written for an ordinary switch, re-addressed to one relay of a multi-switch.
pub fn to_switch_channel(commands: &[DpStatus], switch_code: Option<&str>) -> Vec<DpStatus> {
    let Some(own) = switch_code.filter(|c| !is_default_switch_code(Some(c))) else { return commands.to_vec() };
    commands
        .iter()
        .map(|c| if c.code == "switch" || c.code == "switch_1" { DpStatus { code: own.to_string(), value: c.value.clone() } } else { c.clone() })
        .collect()
}

/// A command (already re-addressed with [`to_switch_channel`]) that reaches
/// past the relay this device is: another button's relay or countdown. Each
/// button is a device of its own, so a command sent through one must never
/// switch another.
///  - one button of a multi-switch: only its own relay code is its own;
///  - an ordinary switch is relay 1: `switch_2`, `countdown_3` … are not its own.
pub fn is_foreign_switch_command(code: &str, switch_code: Option<&str>) -> bool {
    if !is_default_switch_code(switch_code) {
        return Some(code) != switch_code;
    }
    let n = code.strip_prefix("switch_").or_else(|| code.strip_prefix("countdown_"));
    match n {
        Some(n) if !n.is_empty() && n.bytes().all(|b| b.is_ascii_digit()) => n.parse::<u32>().map_or(true, |n| n != 1),
        _ => false,
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    // "Lab lights" is a 6-button Zigbee switch: this is what the cloud lists for it.
    fn lab_lights() -> Value {
        json!([
            {"code": "countdown_1", "value": 0}, {"code": "countdown_2", "value": 0}, {"code": "child_lock", "value": false},
            {"code": "switch_11", "value": false}, {"code": "switch_12", "value": true}, {"code": "switch_13", "value": false},
            {"code": "switch_14", "value": false}, {"code": "switch_15", "value": false}, {"code": "switch_16", "value": true},
        ])
    }

    fn two_gang() -> Value {
        json!([
            {"code": "switch_1", "value": false}, {"code": "switch_2", "value": true}, {"code": "countdown_1", "value": 0},
            {"code": "switch_backlight", "value": true}, {"code": "switch_inching", "value": "AAAAAgAA"}, {"code": "relay_status_1", "value": "last"},
        ])
    }

    #[test]
    fn finds_the_relays_in_button_order_and_nothing_else() {
        assert_eq!(switch_channels(&lab_lights()), ["switch_11", "switch_12", "switch_13", "switch_14", "switch_15", "switch_16"]);
        // The backlight, the inching setting and the child lock are not relays.
        assert_eq!(switch_channels(&two_gang()), ["switch_1", "switch_2"]);
        let mixed = json!([{"code": "switch_2", "value": true}, {"code": "switch_10", "value": false}, {"code": "switch_1", "value": true}]);
        assert_eq!(switch_channels(&mixed), ["switch_1", "switch_2", "switch_10"]);
        let plug = json!([{"code": "switch_1", "value": true}, {"code": "child_lock", "value": false}, {"code": "overcharge_switch", "value": false}]);
        assert_eq!(switch_channels(&plug), ["switch_1"]);
        assert!(switch_channels(&Value::Null).is_empty());
        assert!(switch_channels(&json!([{"code": "switch_1", "value": "on"}, null, {"value": true}])).is_empty());
        assert!(is_relay_code("switch") && is_relay_code("switch_16"));
        assert!(!is_relay_code("switch_") && !is_relay_code("switch_backlight") && !is_relay_code("child_lock; drop"));
    }

    #[test]
    fn one_device_per_button_and_plain_devices_stay_single() {
        let plan = plan_switch_channels("Lab lights", &lab_lights());
        assert_eq!(plan.len(), 6);
        for (i, p) in plan.iter().enumerate() {
            assert_eq!(p.name, format!("Lab lights {}", i + 1));
            assert_eq!(p.switch_code.as_deref(), Some(format!("switch_1{}", i + 1).as_str()));
            assert_eq!(p.button, Some((i + 1, 6)));
        }
        let two = plan_switch_channels("Banheiro", &two_gang());
        assert_eq!(two.iter().map(|p| (p.name.as_str(), p.switch_code.as_deref(), p.button)).collect::<Vec<_>>(), [
            ("Banheiro 1", Some("switch_1"), Some((1, 2))),
            ("Banheiro 2", Some("switch_2"), Some((2, 2))),
        ]);
        let plain = |name: &str, status: Value| plan_switch_channels(name, &status);
        let single = SwitchChannelPlan { name: "x".into(), switch_code: None, button: None };
        assert_eq!(plain("x", json!([{"code": "switch_1", "value": false}, {"code": "switch_backlight", "value": true}])), [single.clone()]);
        assert_eq!(plain("x", json!([{"code": "switch", "value": false}])), [single.clone()]);
        assert_eq!(plain("x", json!([])), [single.clone()]);
        assert_eq!(plain("x", Value::Null), [single]);
        // A single relay with an unusual code still needs its code to be switched.
        assert_eq!(plain("Odd", json!([{"code": "switch_3", "value": true}])), [SwitchChannelPlan { name: "Odd".into(), switch_code: Some("switch_3".into()), button: None }]);
    }

    #[test]
    fn a_command_for_an_ordinary_switch_goes_to_the_button() {
        let on = vec![DpStatus::new("switch_1", json!(true))];
        assert_eq!(to_switch_channel(&on, Some("switch_13")), [DpStatus::new("switch_13", json!(true))]);
        let mixed = vec![DpStatus::new("switch", json!(false)), DpStatus::new("countdown_1", json!(60))];
        assert_eq!(to_switch_channel(&mixed, Some("switch_13")), [DpStatus::new("switch_13", json!(false)), DpStatus::new("countdown_1", json!(60))]);
        // An ordinary switch, and the first button of a 2-button one, are untouched.
        assert_eq!(to_switch_channel(&on, None), on);
        assert_eq!(to_switch_channel(&on, Some("switch_1")), on);
    }

    #[test]
    fn a_button_switches_only_itself() {
        assert!(!is_foreign_switch_command("switch_13", Some("switch_13")));
        for code in ["switch_14", "switch_1", "countdown_3", "child_lock"] {
            assert!(is_foreign_switch_command(code, Some("switch_13")), "{code}");
        }
        // An ordinary switch is relay 1.
        for code in ["switch", "switch_1", "countdown_1", "child_lock", "switch_backlight", "temp_set"] {
            assert!(!is_foreign_switch_command(code, None), "{code}");
        }
        for code in ["switch_2", "switch_16", "countdown_2"] {
            assert!(is_foreign_switch_command(code, None), "{code}");
        }
        assert!(is_foreign_switch_command("switch_2", Some("switch_1")));
    }
}
