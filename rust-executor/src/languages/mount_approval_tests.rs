//! Mount approval through signed language metadata and the real installer.
use super::*;
use crate::agent::signatures::TestSigner;
use crate::languages::mount_types::MountState;
use crate::perspectives::perspective_instance::mount_entry::{MountTemplate, SharedMount};
use crate::perspectives::perspective_instance::PerspectiveInstance;
use crate::types::{LinkExpression, LinkStatus};
use serde_json::json;

struct ApprovalFixture {
    controller: LanguageController,
    ll: String,
    previous_ll: Option<String>,
    previous_runtime: Option<RuntimeService>,
    counts: Arc<Counts>,
    bad: String,
    good: String,
    target: String,
    bad_author: String,
    good_author: String,
    signer: TestSigner,
    timestamp: chrono::DateTime<chrono::Utc>,
}

impl ApprovalFixture {
    async fn new() -> (Self, PerspectiveInstance) {
        crate::test_utils::init_v8_platform();
        crate::test_utils::test_languages_directory();
        let (perspective, _, _) =
            crate::perspectives::interpretation_test_support::setup_perspective_no_llm(&[]).await;
        let seed = tempfile::NamedTempFile::new().unwrap();
        std::fs::write(seed.path(), crate::globals::MAINNET_JSON).unwrap();
        let previous_runtime = RuntimeService::global_instance().lock().unwrap().take();
        RuntimeService::init_global_instance(seed.path().to_str().unwrap().into());
        let controller = LanguageController::global_instance();
        let (ll, previous_ll, counts) = install_fake_language_language(&controller, true).await;
        let bad_author = TestSigner::generate();
        let good_author = TestSigner::generate();
        RuntimeService::with_global_instance(|rs| {
            rs.add_trusted_agent(vec![good_author.did.clone()])
        });
        // Different source addresses produce identical clones after replacing dataset.
        let instance = Uuid::new_v4();
        let source = |dataset: &str| {
            format!(
            "//!@ad4m-template-variable\nconst dataset = \"{dataset}\"\nexport const name = \"approval-fixture\";\nexport async function init() {{}}\n// instance {instance}\n"
        )
        };
        let publish = |source: String, author: &TestSigner| {
            let address = controller.calculate_language_hash(&source);
            let meta = serde_json::to_value(author.sign(crate::js_core::utils::sort_json_value(&json!({
                "address": address, "name": "approval-fixture", "description": "mount approval test"
            }))))
            .unwrap();
            counts
                .catalogue
                .lock()
                .unwrap()
                .insert(address.clone(), (meta, source));
            address
        };
        let bad = publish(source("untrusted"), &bad_author);
        let good = publish(source("trusted"), &good_author);
        let target = controller.calculate_language_hash(&source("shared"));
        (
            Self {
                controller,
                ll,
                previous_ll,
                previous_runtime,
                counts,
                bad,
                good,
                target,
                bad_author: bad_author.did,
                good_author: good_author.did,
                signer: TestSigner::generate(),
                timestamp: chrono::Utc::now() - chrono::Duration::seconds(1),
            },
            perspective,
        )
    }

    fn template(&self, source: &str) -> MountTemplate {
        MountTemplate {
            source: source.into(),
            data: json!({"dataset": "shared"}),
        }
    }

    async fn entry(&self, perspective: &mut PerspectiveInstance, source: &str, revision: i64) {
        let mut entry = SharedMount::mount("files", &self.target, None, vec![]);
        entry.template = Some(self.template(source));
        let mut link = LinkExpression::from(self.signer.sign_at(
            entry.to_link().unwrap(),
            self.timestamp + chrono::Duration::seconds(revision),
        ));
        link.status = Some(LinkStatus::Shared);
        assert!(link.compute_proof_valid());
        perspective
            .add_link_expression(link, LinkStatus::Shared, None)
            .await
            .unwrap();
    }

    async fn pending(&self, perspective: &mut PerspectiveInstance) {
        let mut events = get_global_pubsub().await.subscribe_events();
        self.entry(perspective, &self.bad, 0).await;
        perspective.reconcile_mounts().await;
        let list = perspective.mount_list().await.unwrap();
        assert_eq!(
            list[0].phase,
            MountState::PendingApproval {
                language: self.bad.clone(),
                author: self.bad_author.clone(),
            }
        );
        let mut prompt = false;
        while let Ok(event) = events.try_recv() {
            prompt |= event.topic == crate::events::Topic::ExceptionOccurred
                && event.payload["addon"] == self.bad_author;
        }
        assert!(
            prompt,
            "the installer never emitted its untrusted-author prompt"
        );
        assert!(!self.controller.is_language_loaded(&self.bad).await);
        assert!(!self.controller.is_language_loaded(&self.target).await);
        assert!(!languages_directory()
            .join(&self.bad)
            .join("bundle.js")
            .exists());
        assert_eq!(self.counts.source.load(Ordering::SeqCst), 0);
        let requested = self.counts.meta.load(Ordering::SeqCst);
        perspective.reconcile_mounts().await;
        assert_eq!(
            self.counts.meta.load(Ordering::SeqCst),
            requested,
            "unchanged pending entry retried"
        );
    }

    async fn finish(mut self) {
        self.controller
            .system_addresses
            .lock()
            .await
            .language_language = self.previous_ll.take();
        self.controller.set_runtime_for_test(&self.ll, None).await;
    }
}

impl Drop for ApprovalFixture {
    fn drop(&mut self) {
        *RuntimeService::global_instance().lock().unwrap() = self.previous_runtime.take();
        crate::db_backend::db_backend()
            .remove_trusted_agents(vec![self.bad_author.clone(), self.good_author.clone()])
            .unwrap();
    }
}

#[tokio::test]
async fn mount_pending_approval_rechecks_a_corrected_entry() {
    let (fixture, mut perspective) = ApprovalFixture::new().await;
    fixture.pending(&mut perspective).await;
    fixture.entry(&mut perspective, &fixture.good, 1).await;
    perspective.reconcile_mounts().await;
    let list = perspective.mount_list().await.unwrap();
    let installed = fixture.controller.is_language_loaded(&fixture.target).await;
    let bad_installed = fixture.controller.is_language_loaded(&fixture.bad).await;
    fixture.finish().await;
    assert_eq!(list[0].phase, MountState::Active);
    assert!(installed);
    assert!(!bad_installed);
}

#[tokio::test]
async fn mount_pending_approval_rechecks_an_independently_installed_language() {
    let (fixture, mut perspective) = ApprovalFixture::new().await;
    fixture.pending(&mut perspective).await;
    fixture
        .controller
        .language_by_ref(&fixture.good)
        .await
        .unwrap();
    let built = fixture
        .controller
        .apply_template_local(
            &fixture.good,
            json!({"dataset": "shared"}).as_object().unwrap().clone(),
        )
        .await
        .unwrap();
    assert_eq!(built, fixture.target);
    // The pending source's author remains untrusted; the approved target is now installed.
    perspective.reconcile_mounts().await;
    let phase = perspective.mount_list().await.unwrap()[0].phase.clone();
    fixture.finish().await;
    assert_eq!(phase, MountState::Active);
}

#[tokio::test]
async fn mount_pending_approval_installs_after_the_author_is_approved() {
    let (fixture, mut perspective) = ApprovalFixture::new().await;
    fixture.pending(&mut perspective).await;
    RuntimeService::with_global_instance(|rs| {
        rs.add_trusted_agent(vec![fixture.bad_author.clone()])
    });
    perspective.reconcile_mounts().await;
    let phase = perspective.mount_list().await.unwrap()[0].phase.clone();
    let installed = fixture.controller.is_language_loaded(&fixture.target).await;
    fixture.finish().await;
    assert_eq!(phase, MountState::Active);
    assert!(installed);
}
