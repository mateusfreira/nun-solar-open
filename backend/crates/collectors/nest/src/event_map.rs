//! SDM event names → NunSolar metrics and activity-log labels.

pub const CAMERA_MOTION: &str = "camera_motion";
pub const CAMERA_PERSON: &str = "camera_person";
pub const CAMERA_CHIME: &str = "camera_chime";
pub const CAMERA_SOUND: &str = "camera_sound";
pub const CAMERA_ONLINE: &str = "camera_online";

pub const CLIP_PREVIEW_EVENT: &str = "sdm.devices.events.CameraClipPreview.ClipPreview";

/// SDM event name → metric emitted as 1 (auto-reset to 0).
pub fn metric_for(event: &str) -> Option<&'static str> {
    match event {
        "sdm.devices.events.CameraMotion.Motion" => Some(CAMERA_MOTION),
        "sdm.devices.events.CameraPerson.Person" => Some(CAMERA_PERSON),
        "sdm.devices.events.DoorbellChime.Chime" => Some(CAMERA_CHIME),
        "sdm.devices.events.CameraSound.Sound" => Some(CAMERA_SOUND),
        _ => None,
    }
}

/// Human label used in the activity log ("Person detected on Front Door").
pub fn label_for(event: &str) -> Option<&'static str> {
    match event {
        "sdm.devices.events.CameraMotion.Motion" => Some("Motion detected"),
        "sdm.devices.events.CameraPerson.Person" => Some("Person detected"),
        "sdm.devices.events.DoorbellChime.Chime" => Some("Doorbell pressed"),
        "sdm.devices.events.CameraSound.Sound" => Some("Sound detected"),
        _ => None,
    }
}
