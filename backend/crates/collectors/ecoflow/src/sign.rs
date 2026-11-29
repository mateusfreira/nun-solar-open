//! EcoFlow IoT Open API request signing: the request parameters are flattened
//! to dot/bracket keys, sorted, joined with `&`, then `accessKey`, `nonce` and
//! `timestamp` are appended and the string is HMAC-SHA256'd with the secret key.

use hmac::{Hmac, Mac};
use serde_json::Value;
use sha2::Sha256;

/// JavaScript `String(v)` of a JSON scalar.
pub fn js_string(v: &Value) -> String {
    match v {
        Value::String(s) => s.clone(),
        Value::Null => "null".into(),
        Value::Bool(b) => b.to_string(),
        Value::Number(n) => {
            if let Some(i) = n.as_i64() {
                i.to_string()
            } else if let Some(u) = n.as_u64() {
                u.to_string()
            } else {
                let f = n.as_f64().unwrap_or(f64::NAN);
                if f.fract() == 0.0 && f.abs() < 1e21 {
                    format!("{}", f as i64)
                } else {
                    f.to_string()
                }
            }
        }
        other => other.to_string(),
    }
}

/// `{ sn: "R1", params: { a: 1 } }` → `[("sn","R1"), ("params.a","1")]`; arrays become `parent[i]`.
pub fn flatten_params(v: &Value, prefix: &str, out: &mut Vec<(String, String)>) {
    match v {
        Value::Object(m) => {
            for (k, val) in m {
                let next = if prefix.is_empty() { k.clone() } else { format!("{prefix}.{k}") };
                flatten_params(val, &next, out);
            }
        }
        Value::Array(a) => {
            for (i, val) in a.iter().enumerate() {
                flatten_params(val, &format!("{prefix}[{i}]"), out);
            }
        }
        scalar => {
            if !prefix.is_empty() {
                out.push((prefix.to_string(), js_string(scalar)));
            }
        }
    }
}

/// Flatten + sort + join with `&` (empty for no body).
pub fn build_sign_params(body: Option<&Value>) -> String {
    let Some(b) = body else { return String::new() };
    let mut flat = vec![];
    flatten_params(b, "", &mut flat);
    flat.sort_by(|a, b| a.0.cmp(&b.0));
    flat.iter().map(|(k, v)| format!("{k}={v}")).collect::<Vec<_>>().join("&")
}

pub fn sign_string(params: &str, access_key: &str, nonce: &str, timestamp: &str) -> String {
    if params.is_empty() {
        format!("accessKey={access_key}&nonce={nonce}&timestamp={timestamp}")
    } else {
        format!("{params}&accessKey={access_key}&nonce={nonce}&timestamp={timestamp}")
    }
}

pub fn hmac_hex(secret: &str, msg: &str) -> String {
    let mut m = Hmac::<Sha256>::new_from_slice(secret.as_bytes()).expect("hmac key");
    m.update(msg.as_bytes());
    hex::encode(m.finalize().into_bytes())
}

/// The `sign` header for these params.
pub fn sign(params: &str, access_key: &str, secret_key: &str, nonce: &str, timestamp: &str) -> String {
    hmac_hex(secret_key, &sign_string(params, access_key, nonce, timestamp))
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    const AK: &str = "test-access-key";
    const SK: &str = "test-secret-key";

    #[test]
    fn set_quota_signature_is_hmac_of_flattened_sorted_body() {
        let body = json!({"sn":"HW11ZCH4SF6K0047","moduleType":1,"operateType":"silentMode","params":{"enabled":1}});
        let p = build_sign_params(Some(&body));
        assert_eq!(p, "moduleType=1&operateType=silentMode&params.enabled=1&sn=HW11ZCH4SF6K0047");
        let s = sign(&p, AK, SK, "abc123", "1700000000000");
        assert_eq!(s, hmac_hex(SK, &format!("{p}&accessKey={AK}&nonce=abc123&timestamp=1700000000000")));
        // Not the old (broken) signature over the auth params only.
        assert_ne!(s, hmac_hex(SK, &format!("accessKey={AK}&nonce=abc123&timestamp=1700000000000")));
    }

    #[test]
    fn get_without_body_signs_auth_params_only() {
        let s = sign(&build_sign_params(None), AK, SK, "n", "1");
        assert_eq!(s, hmac_hex(SK, &format!("accessKey={AK}&nonce=n&timestamp=1")));
    }

    #[test]
    fn nested_params_flatten_for_signing() {
        let body = json!({"sn":"SN123","moduleType":2,"operateType":"outputPower","params":{"ac":{"enabled":1,"power":500},"usb":0}});
        assert_eq!(
            build_sign_params(Some(&body)),
            "moduleType=2&operateType=outputPower&params.ac.enabled=1&params.ac.power=500&params.usb=0&sn=SN123"
        );
        let mut out = vec![];
        flatten_params(&json!({"a":[{"b":1},2.5,true,null]}), "", &mut out);
        assert_eq!(out, vec![("a[0].b".into(), "1".into()), ("a[1]".into(), "2.5".into()), ("a[2]".into(), "true".into()), ("a[3]".into(), "null".into())]);
    }

    #[test]
    fn hmac_known_vector() {
        // RFC 4231 test case 2.
        assert_eq!(hmac_hex("Jefe", "what do ya want for nothing?"), "5bdcc146bf60754e6a042426089575c75a003f089d2739839dec58b964ec3843");
    }
}
