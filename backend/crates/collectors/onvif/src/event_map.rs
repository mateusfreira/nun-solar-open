//! ONVIF notification → NunSolar metric.

use crate::xml;

pub const CAMERA_MOTION: &str = "camera_motion";
pub const CAMERA_PERSON: &str = "camera_person";
pub const CAMERA_ONLINE: &str = "camera_online";

#[derive(Debug, Clone, PartialEq)]
pub struct ParsedOnvifEvent {
    pub metric_name: &'static str,
    pub label: &'static str,
    pub active: bool,
}

/// Data item names that carry the on/off state of an event.
const STATE_KEYS: [&str; 6] = ["IsMotion", "State", "IsPeople", "IsHuman", "IsInside", "Value"];

fn rule(topic: &str) -> Option<(&'static str, &'static str)> {
    let t = topic.to_ascii_lowercase();
    // Order matters: first match wins.
    if t.ends_with("cellmotiondetector/motion") || t.ends_with("videosource/motionalarm") || t.contains("motiondetection") || t.contains("motiondetector") {
        return Some((CAMERA_MOTION, "Motion"));
    }
    if ["peopledetect", "humandetect", "persondetect", "humanshape"].iter().any(|k| t.contains(k)) {
        return Some((CAMERA_PERSON, "Person"));
    }
    None
}

fn strip_prefix(topic: &str) -> &str {
    match topic.find(':') {
        Some(i) if i > 0 && topic[..i].chars().all(|c| c.is_ascii_alphanumeric()) => &topic[i + 1..],
        _ => topic,
    }
}

/// Pure mapping of a notification (topic + data items) to a metric and its
/// state. None for topics NunSolar does not track. A notification without a
/// state item is a momentary "on" (the collector's reset turns it off).
pub fn parse_onvif_event(topic: &str, data: &[(String, String)]) -> Option<ParsedOnvifEvent> {
    let (metric_name, label) = rule(strip_prefix(topic))?;
    let state = STATE_KEYS.iter().find_map(|k| data.iter().find(|(n, _)| n == k).map(|(_, v)| v.as_str()));
    let active = state.map_or(true, |v| v == "true" || v == "1");
    Some(ParsedOnvifEvent { metric_name, label, active })
}

#[derive(Debug, Clone, PartialEq)]
pub struct Notification {
    pub topic: String,
    pub data: Vec<(String, String)>,
    /// Epoch ms (the message's UtcTime, else now).
    pub time: i64,
}

/// Flattens one `wsnt:NotificationMessage` (inner XML) into topic, data items and time.
pub fn flatten_notification(notification_xml: &str) -> Option<Notification> {
    let topic = xml::text(notification_xml, "Topic").filter(|t| !t.is_empty())?;
    let mut time = None;
    let mut msg_scope = notification_xml;
    // wsnt:Message wraps tt:Message (which carries UtcTime); look through both.
    for _ in 0..2 {
        let Some(m) = xml::first(msg_scope, "Message") else { break };
        if let Some(t) = xml::attr(m.attrs, "UtcTime") {
            time = chrono::DateTime::parse_from_rfc3339(&t).ok().map(|d| d.timestamp_millis());
            msg_scope = m.inner;
            break;
        }
        msg_scope = m.inner;
    }
    let mut data = vec![];
    if let Some(d) = xml::first(msg_scope, "Data").or_else(|| xml::first(notification_xml, "Data")) {
        for it in xml::elements(d.inner, "SimpleItem") {
            if let Some(name) = xml::attr(it.attrs, "Name") {
                data.push((name, xml::attr(it.attrs, "Value").unwrap_or_default()));
            }
        }
    }
    Some(Notification { topic, data, time: time.unwrap_or_else(nunsolar_core::now_ms) })
}

/// Every notification of a PullMessagesResponse.
pub fn notifications(pull_response: &str) -> Vec<Notification> {
    xml::elements(pull_response, "NotificationMessage").into_iter().filter_map(|e| flatten_notification(e.inner)).collect()
}

#[cfg(test)]
mod tests {
    use super::*;

    fn d(pairs: &[(&str, &str)]) -> Vec<(String, String)> {
        pairs.iter().map(|(a, b)| (a.to_string(), b.to_string())).collect()
    }

    #[test]
    fn maps_the_dahua_intelbras_motion_topics_to_camera_motion_with_the_state() {
        assert_eq!(
            parse_onvif_event("tns1:RuleEngine/CellMotionDetector/Motion", &d(&[("IsMotion", "true")])),
            Some(ParsedOnvifEvent { metric_name: "camera_motion", label: "Motion", active: true })
        );
        assert_eq!(
            parse_onvif_event("tns1:RuleEngine/CellMotionDetector/Motion", &d(&[("IsMotion", "false")])),
            Some(ParsedOnvifEvent { metric_name: "camera_motion", label: "Motion", active: false })
        );
        let e = parse_onvif_event("tns1:VideoSource/MotionAlarm", &d(&[("State", "true")])).unwrap();
        assert_eq!((e.metric_name, e.active), ("camera_motion", true));
    }

    #[test]
    fn maps_people_detection_to_camera_person_and_ignores_unrelated_topics() {
        let e = parse_onvif_event("tns1:RuleEngine/MyRuleDetector/PeopleDetect", &d(&[("IsPeople", "true")])).unwrap();
        assert_eq!((e.metric_name, e.label, e.active), ("camera_person", "Person", true));
        assert_eq!(parse_onvif_event("tns1:VideoSource/ImageTooDark/ImagingService", &d(&[("State", "true")])), None);
        assert_eq!(parse_onvif_event("tns1:Device/Trigger/DigitalInput", &d(&[("LogicalState", "true")])), None);
    }

    #[test]
    fn treats_a_notification_without_a_state_item_as_a_momentary_on() {
        assert!(parse_onvif_event("tns1:RuleEngine/CellMotionDetector/Motion", &[]).unwrap().active);
    }

    #[test]
    fn reads_topic_simple_items_and_the_utc_time() {
        let single = r#"<wsnt:NotificationMessage><wsnt:Topic Dialect="http://www.onvif.org/ver10/tev/topicExpression/ConcreteSet">tns1:RuleEngine/CellMotionDetector/Motion</wsnt:Topic><wsnt:Message><tt:Message UtcTime="2026-11-04T12:00:00Z" PropertyOperation="Changed"><tt:Source><tt:SimpleItem Name="VideoSourceConfigurationToken" Value="vsc"/></tt:Source><tt:Data><tt:SimpleItem Name="IsMotion" Value="true"/></tt:Data></tt:Message></wsnt:Message></wsnt:NotificationMessage>"#;
        let n = notifications(&format!("<tev:PullMessagesResponse>{single}</tev:PullMessagesResponse>"));
        assert_eq!(n.len(), 1);
        assert_eq!(
            n[0],
            Notification {
                topic: "tns1:RuleEngine/CellMotionDetector/Motion".into(),
                data: d(&[("IsMotion", "true")]),
                time: chrono::DateTime::parse_from_rfc3339("2026-11-04T12:00:00Z").unwrap().timestamp_millis(),
            }
        );
        let multi = r#"<wsnt:Topic>tns1:X</wsnt:Topic><wsnt:Message><tt:Message><tt:Data><tt:SimpleItem Name="A" Value="1"/><tt:SimpleItem Name="B" Value="false"/></tt:Data></tt:Message></wsnt:Message>"#;
        assert_eq!(flatten_notification(multi).unwrap().data, d(&[("A", "1"), ("B", "false")]));
        assert_eq!(flatten_notification("<wsnt:Message></wsnt:Message>"), None);
    }
}
