//! The `link_language` slot's write from outside `ensure_link_language`
//! (perspective_instance.rs): the detach path. `impl PerspectiveInstance`
//! lives here, not in `perspective_instance.rs` — see `perspectives/AGENTS.md`.

use super::PerspectiveInstance;

impl PerspectiveInstance {
    /// Detach the link language: the slot follows the handle's
    /// `neighbourhood`, so a `None` there means no language here. Called by
    /// `web::boot::detach_link_language` after it clears the handle, and the
    /// attach loop's `neighbourhood: None` pass clears it again — writing it
    /// here closes the window between the handle change and that pass, so a
    /// commit or a sync tick that lands in it finds no language to act on.
    // The only caller today is `web::boot::detach_link_language`, so this is
    // dead code on native builds.
    #[allow(dead_code)]
    pub(crate) async fn detach_link_language(&self) {
        *self.link_language.write().await = None;
    }
}
