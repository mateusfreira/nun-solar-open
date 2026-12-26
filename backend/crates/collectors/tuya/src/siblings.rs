//! The buttons of a multi-switch are separate device rows of one Tuya device.
//! Two rules keep those rows consistent when one of them is edited.

use nunsolar_collector_common::Device;
use serde_json::Value;

/// How a Tuya device is reached. The buttons of one multi-switch always share these.
const SHARED: [&str; 5] = ["type", "ip", "port", "localKey", "protocolVersion"];
/// What a Tuya row is, as opposed to how it is reached. No edit form sends these.
const IDENTITY: [&str; 3] = ["switchCode", "category", "dpMapping"];

fn is_tuya(d: &Device) -> bool {
    d.kind.starts_with("tuya_")
}

fn tuya_id(d: &Device) -> Option<&str> {
    d.conn_str("deviceId").filter(|s| !s.is_empty())
}

fn has_button(d: &Device) -> bool {
    d.conn_str("switchCode").map_or(false, |c| !c.is_empty())
}

/// When the way one button is reached changes (cloud ↔ local, a new address or
/// key), the others must follow: there is only one device to reach. Returns
/// the other rows, already changed, for the caller to store and restart. Empty
/// when the row has no siblings or nothing they share changed.
pub fn sibling_updates(before: &Device, after: &Device, all: &[Device]) -> Vec<Device> {
    let Some(id) = tuya_id(after).filter(|_| is_tuya(after)) else { return vec![] };
    if SHARED.iter().all(|k| before.connection_info.get(*k) == after.connection_info.get(*k)) {
        return vec![];
    }
    let siblings: Vec<&Device> = all.iter().filter(|d| d.id != after.id && is_tuya(d) && tuya_id(d) == Some(id)).collect();
    // Only a multi-switch: two unrelated rows of one device (a local and a cloud record) are left alone.
    if !has_button(after) && !siblings.iter().any(|d| has_button(d)) {
        return vec![];
    }
    siblings
        .into_iter()
        .map(|d| {
            let mut next = d.clone();
            if let Some(obj) = next.connection_info.as_object_mut() {
                for k in SHARED {
                    match after.connection_info.get(k) {
                        Some(v) => obj.insert(k.to_string(), v.clone()),
                        None => obj.remove(k),
                    };
                }
            }
            next
        })
        .collect()
}

/// The device forms rebuild a Tuya connection from the fields they show (mode,
/// id, key, address), so a rename used to drop the rest: a water tester lost
/// its data-point names, and a button of a multi-switch would lose which
/// button it is. An edit that leaves these out keeps the stored value, as long
/// as it is still the same Tuya device. Send `null` to remove one on purpose.
pub fn keep_identity(updated: &mut Device, existing: Option<&Device>) {
    let Some(existing) = existing.filter(|e| is_tuya(e) && is_tuya(updated)) else { return };
    if existing.connection_info.get("deviceId") != updated.connection_info.get("deviceId") {
        return;
    }
    let (Some(next), Some(stored)) = (updated.connection_info.as_object_mut(), existing.connection_info.as_object()) else { return };
    for k in IDENTITY {
        match (next.get(k), stored.get(k)) {
            (Some(Value::Null), _) => {
                next.remove(k);
            }
            (None, Some(v)) => {
                next.insert(k.to_string(), v.clone());
            }
            _ => {}
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    fn dev(id: &str, name: &str, ci: Value) -> Device {
        serde_json::from_value(json!({"id": id, "name": name, "type": "tuya_switch", "connectionInfo": ci, "enabled": true})).unwrap()
    }

    #[test]
    fn moving_one_button_moves_the_others_and_keeps_which_button_each_is() {
        let b1 = dev("k1", "k1", json!({"type": "tuya_cloud", "deviceId": "gang", "switchCode": "switch_1"}));
        let b2 = dev("k2", "k2", json!({"type": "tuya_cloud", "deviceId": "gang", "switchCode": "switch_2"}));
        let other = dev("pump", "pump", json!({"type": "tuya_cloud", "deviceId": "pump"}));
        let local = |id: &str, code: &str| dev(id, id, json!({"type": "tuya_local", "deviceId": "gang", "switchCode": code, "localKey": "key", "ip": "192.168.86.40", "protocolVersion": "3.4"}));
        let edited = local("k1", "switch_1");
        assert_eq!(sibling_updates(&b1, &edited, &[edited.clone(), b2.clone(), other.clone()]), [local("k2", "switch_2")]);
        // Back to the cloud: the local fields are dropped from the siblings too.
        assert_eq!(sibling_updates(&edited, &b1, &[b1.clone(), local("k2", "switch_2")]), [b2.clone()]);

        // A rename, or an edit of an ordinary switch, touches nothing else.
        let mut renamed = b1.clone();
        renamed.name = "Bancada".into();
        assert!(sibling_updates(&b1, &renamed, &[renamed.clone(), b2.clone(), other.clone()]).is_empty());
        let pump_local = dev("pump", "pump", json!({"type": "tuya_local", "deviceId": "pump", "localKey": "k", "ip": "192.168.1.9"}));
        assert!(sibling_updates(&other, &pump_local, &[pump_local.clone(), b1.clone(), b2]).is_empty());
        // Two plain rows of one device (a local and a cloud record of the same plug) are not a multi-switch.
        let twin = dev("pump-cloud", "pump", json!({"type": "tuya_cloud", "deviceId": "pump"}));
        assert!(sibling_updates(&other, &pump_local, &[pump_local.clone(), twin]).is_empty());
    }

    #[test]
    fn an_edit_that_leaves_out_what_a_row_is_keeps_it() {
        let stored = dev("lab-3", "Lab lights 3", json!({"type": "tuya_cloud", "deviceId": "eba09b", "switchCode": "switch_13", "category": "kg"}));
        // What the form sends: only the fields it shows.
        let mut renamed = dev("lab-3", "Bancada", json!({"type": "tuya_cloud", "deviceId": "eba09b"}));
        keep_identity(&mut renamed, Some(&stored));
        assert_eq!(renamed.connection_info, json!({"type": "tuya_cloud", "deviceId": "eba09b", "switchCode": "switch_13", "category": "kg"}));

        // null removes it on purpose.
        let mut cleared = dev("lab-3", "x", json!({"type": "tuya_cloud", "deviceId": "eba09b", "switchCode": null}));
        keep_identity(&mut cleared, Some(&stored));
        assert_eq!(cleared.connection_info, json!({"type": "tuya_cloud", "deviceId": "eba09b", "category": "kg"}));

        // Pointed at another Tuya device: nothing of the old one is carried over.
        let mut repointed = dev("lab-3", "x", json!({"type": "tuya_cloud", "deviceId": "another"}));
        keep_identity(&mut repointed, Some(&stored));
        assert_eq!(repointed.connection_info, json!({"type": "tuya_cloud", "deviceId": "another"}));

        // A water tester keeps its data-point names.
        let tester = dev("t", "Tank", json!({"type": "tuya_local", "deviceId": "t1", "localKey": "k", "ip": "10.0.0.1", "dpMapping": {"101": "ph_current"}}));
        let mut edited = dev("t", "Tank 2", json!({"type": "tuya_local", "deviceId": "t1", "localKey": "k", "ip": "10.0.0.2"}));
        keep_identity(&mut edited, Some(&tester));
        assert_eq!(edited.connection_info["dpMapping"], json!({"101": "ph_current"}));
        // A new row, or another kind of device, is left alone.
        let mut fresh = dev("n", "n", json!({"type": "tuya_cloud", "deviceId": "eba09b"}));
        keep_identity(&mut fresh, None);
        assert_eq!(fresh.connection_info, json!({"type": "tuya_cloud", "deviceId": "eba09b"}));
    }
}
