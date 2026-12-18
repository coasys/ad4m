//! A device the holder links: what the person scanned or pasted for it, and the entry it gets in
//! the private record. The desktop (`ad4m-custody`) and the phone (`ad4m-phone-custody`) take
//! both decisions here, so a browser is listed as one whichever of them linked it.

use ad4m_identity_core::record::{DeviceEntry, DeviceKind, HoldsMaster, Place};

/// What the new device is, as far as the holder can tell. ad4m's claim carries a name hint and
/// whether the device may keep the master key, never what the device is, so this is a guess made
/// from how the link began.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum NewDevice {
    /// Linked from an offer of kind bot: it runs no executor and keeps no master key.
    Bot,
    /// Linked from a browser's link: it is listed as a browser, which runs no executor and never
    /// keeps the master key.
    Browser,
    /// Any other device: a computer when it may keep the master key, else a server.
    Other,
}

/// The device string in what the person scanned or pasted, and whether it came from a browser's
/// link (`https://<auth domain>/link#<device string>`) rather than as the bare string a computer
/// or a phone shows. A fragment on anything that is not a web address is no browser's link.
pub fn browser_link(code: &str) -> (&str, bool) {
    match code.trim().split_once('#') {
        Some((origin, string))
            if origin.starts_with("https://") || origin.starts_with("http://") =>
        {
            (string, true)
        }
        _ => (code, false),
    }
}

/// The entry the record gets for a device just linked. `name` is the one the person gave, else
/// the device's `hint`, else what it is called by default. `may_keep`: the claim allows the device
/// to keep the master key; a browser never does, so it is not a computer whatever the claim says.
pub fn linked_entry(
    name: Option<String>,
    hint: Option<String>,
    device: NewDevice,
    may_keep: bool,
) -> DeviceEntry {
    let app = may_keep && device == NewDevice::Other;
    let (kind, place, default_name) = match device {
        NewDevice::Bot => (DeviceKind::Bot, None, "A bot"),
        NewDevice::Browser => (DeviceKind::Browser, None, "Browser"),
        NewDevice::Other if app => (
            DeviceKind::DesktopApp,
            Some(Place::Computer),
            "Another device",
        ),
        NewDevice::Other => (DeviceKind::Server, Some(Place::Server), "Another device"),
    };
    DeviceEntry {
        name: name.or(hint).unwrap_or_else(|| default_name.into()),
        kind,
        place,
        address: None,
        runs_executor: device == NewDevice::Other,
        holds_master: HoldsMaster::No,
        master_index: None,
        vault: None,
        operator: None,
        // The device's own signed word: it writes it itself.
        holder_fact: None,
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_browsers_link_is_read_and_flagged() {
        assert_eq!(
            browser_link("  coasys:device:1:abc\n"),
            ("  coasys:device:1:abc\n", false)
        );
        assert_eq!(
            browser_link("https://id.coasys.example/link#coasys:device:1:abc"),
            ("coasys:device:1:abc", true)
        );
        assert_eq!(
            browser_link("  http://localhost:5173/link#coasys:device:1:abc\n"),
            ("coasys:device:1:abc", true)
        );
        // A fragment on something that is not a web address is no browser's link.
        assert!(!browser_link("ftp://x/#coasys:device:1:abc").1);
    }

    #[test]
    fn a_browser_is_listed_as_one_and_never_keeps_the_master_key() {
        let entry = linked_entry(None, None, NewDevice::Browser, true);
        assert_eq!(entry.kind, DeviceKind::Browser);
        assert_eq!(entry.name, "Browser");
        assert_eq!((entry.place, entry.runs_executor), (None, false));
        assert_eq!(
            linked_entry(None, Some("Safari".into()), NewDevice::Browser, false).name,
            "Safari"
        );
    }

    #[test]
    fn another_device_is_a_computer_when_it_may_keep_the_key_else_a_server() {
        let computer = linked_entry(Some("Desk".into()), None, NewDevice::Other, true);
        assert_eq!(
            (computer.kind, computer.place, computer.runs_executor),
            (DeviceKind::DesktopApp, Some(Place::Computer), true)
        );
        assert_eq!(computer.name, "Desk");
        let server = linked_entry(None, None, NewDevice::Other, false);
        assert_eq!(
            (server.kind, server.place, server.name.as_str()),
            (DeviceKind::Server, Some(Place::Server), "Another device")
        );
    }

    #[test]
    fn a_bot_runs_no_executor_and_has_no_place() {
        let bot = linked_entry(None, None, NewDevice::Bot, true);
        assert_eq!(
            (bot.kind, bot.place, bot.runs_executor, bot.name.as_str()),
            (DeviceKind::Bot, None, false, "A bot")
        );
    }
}
