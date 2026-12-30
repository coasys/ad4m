use deno_core::anyhow::anyhow;
use deno_core::error::AnyError;
use uuid::Uuid;

use crate::agent::{did_for_context, AgentContext};
use crate::languages::LanguageController;
use crate::logging::span;
use crate::perspectives::{
    add_perspective, all_perspectives, get_perspective, update_perspective_with,
};
use crate::perspectives::perspective_instance::owner_context_of;
use crate::types::*;
use crate::types::{Neighbourhood, Perspective, PerspectiveHandle, PerspectiveState};

pub async fn _neighbourhood_publish_from_perspective(
    uuid: &str,
    link_language: String,
    meta: Perspective,
) -> Result<String, AnyError> {
    neighbourhood_publish_from_perspective_with_context(
        uuid,
        link_language,
        meta,
        &AgentContext::main_agent(),
    )
    .await
}

pub async fn neighbourhood_publish_from_perspective_with_context(
    uuid: &str,
    link_language: String,
    meta: Perspective,
    context: &AgentContext,
) -> Result<String, AnyError> {
    let _total = span(format!("publish {}", link_language));
    let perspective = get_perspective(uuid).ok_or(anyhow!("Perspective not found"))?;
    // A perspective has one neighbourhood. Its link language attaches once,
    // and only that attach queues the shared links and leaves
    // `NeighbourhoodCreationInitiated`: a second publish would stay in that
    // state and send nothing to the new neighbourhood.
    if let Some(url) = perspective.persisted.load().shared_url.clone() {
        return Err(anyhow!(
            "Perspective {} is already shared as neighbourhood {}",
            uuid,
            url
        ));
    }

    // Early, so a refused publish creates no neighbourhood and claims no room.
    // `claim_neighbourhood` checks again under the membership lock.
    let creator_did = did_for_context(context)?;
    refuse_second_mount_owner(&perspective, uuid, &creator_did).await?;

    // The creator's link language loads before the URL exists: loading it is
    // what claims the neighbourhood's backing store (a server-link room makes
    // its first member the admin), so a joiner must not get there first. If
    // `apply_template` is still installing it, this waits for that install.
    let installing = span(format!("publish.linkLanguageInstall {}", link_language));
    LanguageController::install_language(link_language.clone()).await?;
    drop(installing);

    let neighbourhood = Neighbourhood {
        link_language,
        meta,
    };

    // Create neighbourhood with context
    let creating = span("publish.createNeighbourhood");
    let neighbourhood_address =
        LanguageController::create_neighbourhood_with_context(neighbourhood, context).await?;
    drop(creating);

    let neighbourhood_url = format!("neighbourhood://{}", neighbourhood_address);
    let reading = span("publish.readNeighbourhood");
    let neighbourhood_exp = LanguageController::get_neighbourhood(neighbourhood_address)
        .await?
        .ok_or(anyhow!("Could not retrieve NeigbourhoodExpression which was just created. Problem with Neighbourhood language"))?;
    drop(reading);

    // Add shared perspective to original perspective and then update controller.
    // Initialize owners list with the creator's DID if not already set
    let updating = span("publish.updateHandle");
    claim_neighbourhood(
        &perspective.uuid,
        &neighbourhood_url,
        neighbourhood_exp,
        &creator_did,
    )
    .await?;
    drop(updating);
    Ok(neighbourhood_url)
}

/// Whether `did` holds `handle` for the single-owner rule: on its owners
/// list, or the main agent of a perspective that records no owner — an
/// ownerless perspective's mounts belong to the main agent
/// (`single_mount_owner`).
fn holds_mount_ownership(handle: &PerspectiveHandle, did: &str) -> bool {
    handle.is_owned_by(did)
        || (handle.is_unowned()
            && owner_context_of(Some(did.to_string())).is_main_agent())
}

/// Refuses a publish by an agent who would become a second owner beside a
/// mount's single owner. The answer holds only while the caller
/// has `mount_membership_lock`; without it, it is an early hint.
async fn refuse_second_mount_owner(
    perspective: &crate::perspectives::perspective_instance::PerspectiveInstance,
    uuid: &str,
    creator_did: &str,
) -> Result<(), AnyError> {
    if !holds_mount_ownership(&perspective.persisted.snapshot(), creator_did)
        && (perspective.has_local_mount_presence().await?
            || !perspective.mounts().await?.is_empty())
    {
        return Err(anyhow!(
            "perspective {uuid} has a mount binding, local mount work, or mirror data for its owner on this executor; \
             another local agent cannot publish it because a mount requires a single owner"
        ));
    }
    Ok(())
}

/// Makes the perspective the neighbourhood at `url`, in one handle write that
/// checks `shared_url` again: a publish that raced another one past the first
/// check fails here and changes nothing, so the perspective keeps the
/// neighbourhood whose link language attaches.
///
/// A creator who is not already an owner joins the owners here — the same
/// mutation a join makes, under the same `mount_membership_lock` and the same
/// refusal: mount storage is shared by the perspective, so beside a mount's
/// single owner nobody else may become an owner.
async fn claim_neighbourhood(
    uuid: &str,
    url: &str,
    neighbourhood: DecoratedNeighbourhoodExpression,
    creator_did: &str,
) -> Result<(), AnyError> {
    let perspective = get_perspective(uuid).ok_or(anyhow!("Perspective not found"))?;
    let _membership = perspective.mount_membership_lock().await;
    refuse_second_mount_owner(&perspective, uuid, creator_did).await?;
    let mut shared_as = None;
    update_perspective_with(uuid, |h| {
        if h.shared_url.is_some() {
            shared_as = h.shared_url.clone();
            return;
        }
        h.shared_url = Some(url.to_string());
        h.neighbourhood = Some(neighbourhood);
        h.state = PerspectiveState::NeighbourhoodCreationInitiated;
        if h.owners.is_none() {
            h.owners = Some(vec![creator_did.to_string()]);
        } else if !h.is_owned_by(creator_did) {
            h.add_owner(creator_did);
        }
    })
    .await
    .map_err(|e| anyhow!(e))?;
    match shared_as {
        Some(shared) => Err(anyhow!(
            "Perspective {} is already shared as neighbourhood {}",
            uuid,
            shared
        )),
        None => Ok(()),
    }
}

pub async fn _install_neighbourhood(url: String) -> Result<PerspectiveHandle, AnyError> {
    install_neighbourhood_with_context(url, &crate::agent::AgentContext::main_agent()).await
}

/// Tell `perspective`'s link language its owners without waiting for it.
/// In p-diff-sync that is a Holochain zome call queued behind everything else
/// the language's runtime is doing, which on a busy executor holds a join RPC
/// past the client's timeout. The join is already recorded (database and
/// owners list); `update_local_agents` reads the owners when it sends, logs a
/// failure, and the next registration (another join, or the link language's
/// own attach) sends the full owners list again.
fn register_owners_in_background(
    perspective: &crate::perspectives::perspective_instance::PerspectiveInstance,
) {
    let perspective = perspective.clone();
    tokio::spawn(async move { perspective.update_local_agents().await });
}

pub async fn install_neighbourhood_with_context(
    url: String,
    context: &crate::agent::AgentContext,
) -> Result<PerspectiveHandle, AnyError> {
    let _total = span(format!("join {}", url));
    let perspectives = all_perspectives();

    // Check if neighbourhood already exists
    for p in perspectives.iter() {
        let handle = p.persisted.snapshot();
        if handle.shared_url == Some(url.clone()) {
            // Neighbourhood exists - add this user as owner if it's a user context
            log::info!(
                "Adding agent {:?} to existing neighbourhood {}",
                context,
                url
            );
            // Keep the check and both owner mutations atomic with reserving a first mount.
            let _membership = p.mount_membership_lock().await;
            // Mount storage is shared by the perspective: a second owner would read the
            // mirror of the first owner's mount. Refuse a NEW owner while a binding is in
            // force, local work has not retired, or marked mirror data remains — an agent
            // already in the owners list joins without adding an owner, and an
            // ownerless perspective's mount belongs to the main agent.
            let joiner_did = crate::agent::did_for_context(context)?;
            if !holds_mount_ownership(&p.persisted.snapshot(), &joiner_did)
                && (p.has_local_mount_presence().await? || !p.mounts().await?.is_empty())
            {
                return Err(anyhow!(
                    "neighbourhood {url} has a mount binding, local mount work, or mirror data for its owner on this executor; \
                     another local agent cannot join it because a mount requires a single owner"
                ));
            }
            if let Some(user_did) = context.managed_did().map(str::to_string) {
                // Update database
                crate::db_backend::db_backend().add_owner_to_neighbourhood(&url, &user_did)?;

                // Add user to owners list, under the perspective's lock so
                // concurrent joins cannot overwrite each other's owner
                let handle = update_perspective_with(&p.uuid, |h| h.add_owner(&user_did))
                    .await
                    .map_err(|e| anyhow!(e))?;

                // Update link language with new owners list
                register_owners_in_background(p);

                log::info!(
                    "Added agent {} to existing neighbourhood {}. Registering the new owners with the link language in the background.",
                    user_did,
                    url
                );
                return Ok(handle.clone());
            } else {
                // Main agent trying to join existing neighbourhood
                // Add main agent to owners list for access control
                let main_agent_did = crate::agent::did_for_context(context)?;

                // Update database
                crate::db_backend::db_backend()
                    .add_owner_to_neighbourhood(&url, &main_agent_did)?;

                // Add main agent to owners list, under the perspective's lock
                let handle = update_perspective_with(&p.uuid, |h| h.add_owner(&main_agent_did))
                    .await
                    .map_err(|e| anyhow!(e))?;

                // Update link language with new owners list
                register_owners_in_background(p);

                log::info!(
                    "Added main agent to existing neighbourhood {}. Registering the new owners with the link language in the background.",
                    url
                );
                return Ok(handle.clone());
            }
        }
    }

    let expression_ref = ExpressionRef::try_from(url.to_string())?;
    let neighbourhood_exp =
        LanguageController::get_neighbourhood(expression_ref.expression).await?;
    if neighbourhood_exp.is_none() {
        return Err(anyhow!("Could not find neighbourhood with URL {}", url));
    }
    log::info!(
        "Core.install_neighbourhood(): Got neighbourhood {:?}",
        neighbourhood_exp
    );
    let neighbourhood = neighbourhood_exp.unwrap();

    // The link language is installed by the new perspective's
    // `ensure_link_language`, not here: fetching a language another executor
    // has just published can take until its deadline, and loading a Holochain
    // one installs an app. The state goes on to LinkLanguageInstalledButNotSynced
    // and Synced, or LinkLanguageFailedToInstall, and each change is an event.
    let state = PerspectiveState::NeighbourhoodJoinInitiated;

    log::info!(
        "Core.install_neighbourhood(): Creating perspective {}, {:?}, {:?}",
        url,
        neighbourhood,
        state
    );

    let owner_did = did_for_context(context)?;

    let handle = PerspectiveHandle {
        uuid: Uuid::new_v4().to_string(),
        name: Some(url.clone()),
        shared_url: Some(url.clone()),
        neighbourhood: Some(neighbourhood.clone()),
        state,
        owners: Some(vec![owner_did.clone()]), // Initialize owners list with creator
    };
    add_perspective(handle.clone(), Some(true))
        .await
        .map_err(|e| anyhow!(e))?;

    log::info!(
        "Created new perspective for neighbourhood {}. Link language will handle DID mapping when accessed by user {}",
        url,
        owner_did
    );

    Ok(handle)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::agent::AgentService;
    use crate::db::Ad4mDb;

    /// Users joining one neighbourhood at the same moment each add an owner;
    /// none may be lost, in memory or in the database (staging, 16 Oct: one
    /// of three joiners got 403 on its own perspective).
    #[tokio::test(flavor = "multi_thread", worker_threads = 8)]
    async fn concurrent_joins_keep_every_owner() {
        crate::test_utils::setup_wallet();
        Ad4mDb::init_global_instance(":memory:").unwrap();
        AgentService::init_global_test_instance();
        let url = "neighbourhood://concurrent-joins".to_string();
        let mut handle = PerspectiveHandle::new_from_name("joined by many".to_string());
        handle.shared_url = Some(url.clone());
        let link_language = "concurrent-joins-link-language".to_string();
        handle.neighbourhood = Some(DecoratedNeighbourhoodExpression {
            author: "did:test:creator".to_string(),
            timestamp: "0".to_string(),
            data: crate::types::domain::Neighbourhood {
                link_language: link_language.clone(),
                meta: crate::types::domain::Perspective::default(),
            },
            proof: DecoratedExpressionProof::default(),
        });
        add_perspective(handle.clone(), None).await.unwrap();

        let emails: Vec<String> = (0..50).map(|i| format!("joiner{i}@test")).collect();
        let dids: Vec<String> = emails
            .iter()
            .map(|email| crate::test_utils::create_test_user(email))
            .collect();
        let joins = dids.iter().cloned().map(|did| {
            let url = url.clone();
            tokio::spawn(async move {
                let context = AgentContext::managed(did);
                install_neighbourhood_with_context(url, &context)
                    .await
                    .unwrap();
            })
        });
        for joined in futures::future::join_all(joins).await {
            joined.unwrap();
        }

        let in_memory = get_perspective(&handle.uuid).unwrap().persisted.snapshot();
        let stored = crate::db_backend::db_backend()
            .get_all_perspectives()
            .unwrap()
            .into_iter()
            .find(|s| s.uuid == handle.uuid)
            .unwrap();
        // Signals reach owners through the link language's cached handle.
        let cached = crate::perspectives::cached_perspective_handle(&link_language).unwrap();
        for (email, did) in emails.iter().zip(&dids) {
            assert!(
                in_memory.owners.as_ref().unwrap().contains(did),
                "lost {email} in memory"
            );
            assert!(
                stored.owners.as_ref().unwrap().contains(did),
                "lost {email} in the db"
            );
            assert!(
                cached.owners.as_ref().unwrap().contains(did),
                "lost {email} in the signal routing cache"
            );
        }
        // Other tests expect the global perspective map to start empty.
        crate::perspectives::remove_perspective(&handle.uuid).await;
    }

    /// A shared perspective is not published again: nothing would attach the
    /// new link language or queue the shared links, and the perspective would
    /// stay `NeighbourhoodCreationInitiated`. The refusal changes nothing.
    #[tokio::test(flavor = "multi_thread", worker_threads = 2)]
    async fn publishing_a_shared_perspective_is_refused() {
        crate::test_utils::setup_wallet();
        Ad4mDb::init_global_instance(":memory:").unwrap();
        AgentService::init_global_test_instance();
        let url = "neighbourhood://already-shared".to_string();
        let mut handle = PerspectiveHandle::new_from_name("already shared".to_string());
        handle.shared_url = Some(url.clone());
        handle.state = PerspectiveState::Synced;
        add_perspective(handle.clone(), None).await.unwrap();

        let error = neighbourhood_publish_from_perspective_with_context(
            &handle.uuid,
            "another-link-language".to_string(),
            Perspective::default(),
            &AgentContext::main_agent(),
        )
        .await
        .expect_err("a shared perspective was published again");
        assert!(error.to_string().contains("already shared"), "{error}");

        let after = get_perspective(&handle.uuid).unwrap().persisted.snapshot();
        assert_eq!(after.shared_url, Some(url));
        assert_eq!(after.state, PerspectiveState::Synced);
        crate::perspectives::remove_perspective(&handle.uuid).await;
    }

    /// Two publishes of one perspective can both pass the first `shared_url`
    /// check. The handle write checks again: one claim wins, the other fails
    /// and changes nothing, so the stored neighbourhood is the winner's.
    #[tokio::test(flavor = "multi_thread", worker_threads = 4)]
    async fn of_two_racing_publishes_one_claims_the_perspective() {
        crate::test_utils::setup_wallet();
        Ad4mDb::init_global_instance(":memory:").unwrap();
        AgentService::init_global_test_instance();
        let handle = PerspectiveHandle::new_from_name("published twice at once".to_string());
        add_perspective(handle.clone(), None).await.unwrap();
        let claim = |n: usize| {
            let uuid = handle.uuid.clone();
            tokio::spawn(async move {
                let url = format!("neighbourhood://race-{n}");
                let nh = DecoratedNeighbourhoodExpression {
                    data: crate::types::domain::Neighbourhood {
                        link_language: format!("race-link-language-{n}"),
                        meta: crate::types::domain::Perspective::default(),
                    },
                    ..Default::default()
                };
                (
                    url.clone(),
                    claim_neighbourhood(&uuid, &url, nh, "did:test:creator").await,
                )
            })
        };
        let (a, b) = tokio::join!(claim(1), claim(2));
        let results = [a.unwrap(), b.unwrap()];

        let won: Vec<&String> = results
            .iter()
            .filter(|(_, r)| r.is_ok())
            .map(|(url, _)| url)
            .collect();
        assert_eq!(won.len(), 1, "exactly one claim wins");
        let lost = results.iter().find(|(_, r)| r.is_err()).unwrap();
        let error = lost.1.as_ref().unwrap_err().to_string();
        assert!(error.contains("already shared"), "{error}");
        let stored = get_perspective(&handle.uuid).unwrap().persisted.snapshot();
        assert_eq!(stored.shared_url.as_ref(), Some(won[0]));
        assert_eq!(
            stored.neighbourhood.unwrap().data.link_language,
            won[0].replace("neighbourhood://race-", "race-link-language-")
        );
        assert_eq!(
            stored.state,
            PerspectiveState::NeighbourhoodCreationInitiated
        );
        crate::perspectives::remove_perspective(&handle.uuid).await;
    }

    /// The main agent joining a neighbourhood a user already holds becomes an owner beside
    /// the user, in memory and in the database.
    #[tokio::test(flavor = "multi_thread", worker_threads = 2)]
    async fn the_main_agent_joining_keeps_the_existing_owner() {
        crate::test_utils::setup_wallet();
        Ad4mDb::init_global_instance(":memory:").unwrap();
        AgentService::init_global_test_instance();
        let url = "neighbourhood://main-agent-joins".to_string();
        let user = crate::test_utils::create_test_user("held-by-user@test");
        let mut handle = PerspectiveHandle::new_from_name("held by a user".to_string());
        handle.shared_url = Some(url.clone());
        handle.owners = Some(vec![user.clone()]);
        add_perspective(handle.clone(), None).await.unwrap();

        install_neighbourhood_with_context(url, &AgentContext::main_agent())
            .await
            .unwrap();

        let main = did_for_context(&AgentContext::main_agent()).unwrap();
        let in_memory = get_perspective(&handle.uuid).unwrap().persisted.snapshot();
        let stored = crate::db_backend::db_backend()
            .get_all_perspectives()
            .unwrap()
            .into_iter()
            .find(|s| s.uuid == handle.uuid)
            .unwrap();
        for owners in [in_memory.owners.unwrap(), stored.owners.unwrap()] {
            assert!(owners.contains(&user), "the user stays an owner");
            assert!(owners.contains(&main), "the main agent becomes an owner");
        }
        crate::perspectives::remove_perspective(&handle.uuid).await;
    }

    /// The link language's install sets the perspective's state while users join (CI,
    /// 18 Oct: #1439's e10 waited 60 s for a state a join had written back over). Neither
    /// change may overwrite the other.
    #[tokio::test(flavor = "multi_thread", worker_threads = 8)]
    async fn a_state_change_during_joins_keeps_the_state_and_every_owner() {
        crate::test_utils::setup_wallet();
        Ad4mDb::init_global_instance(":memory:").unwrap();
        AgentService::init_global_test_instance();
        let url = "neighbourhood://state-during-joins".to_string();
        let mut handle = PerspectiveHandle::new_from_name("installs while joined".to_string());
        handle.shared_url = Some(url.clone());
        handle.state = PerspectiveState::NeighbourhoodJoinInitiated;
        add_perspective(handle.clone(), None).await.unwrap();
        let p = get_perspective(&handle.uuid).unwrap();

        let emails: Vec<String> = (0..50).map(|i| format!("stater{i}@test")).collect();
        let dids: Vec<String> = emails
            .iter()
            .map(|email| crate::test_utils::create_test_user(email))
            .collect();
        let mut tasks: Vec<_> = dids
            .iter()
            .cloned()
            .map(|did| {
                let url = url.clone();
                tokio::spawn(async move {
                    let context = AgentContext::managed(did);
                    install_neighbourhood_with_context(url, &context)
                        .await
                        .unwrap();
                })
            })
            .collect();
        let installer = p.clone();
        tasks.insert(
            25,
            tokio::spawn(async move {
                installer
                    .update_perspective_state(PerspectiveState::LinkLanguageInstalledButNotSynced)
                    .await
                    .unwrap();
            }),
        );
        for task in futures::future::join_all(tasks).await {
            task.unwrap();
        }

        let persisted = p.persisted.snapshot();
        assert_eq!(
            persisted.state,
            PerspectiveState::LinkLanguageInstalledButNotSynced,
            "a join wrote back a stale state"
        );
        for (email, did) in emails.iter().zip(&dids) {
            assert!(
                persisted.owners.as_ref().unwrap().contains(did),
                "lost {email}"
            );
        }
        crate::perspectives::remove_perspective(&handle.uuid).await;
    }

    /// A mount's storage belongs to the perspective's one owner, so the claim
    /// a publish makes refuses to add a second owner beside it — the same rule
    /// a join checks. The owner herself still publishes it.
    #[tokio::test(flavor = "multi_thread", worker_threads = 4)]
    async fn publishing_a_mounted_perspective_under_another_agent_is_refused() {
        crate::test_utils::setup_wallet();
        Ad4mDb::init_global_instance(":memory:").unwrap();
        AgentService::init_global_test_instance();
        let lang = crate::languages::mount_tests::load_mount_test_language().await;
        let (mut p, _shapes, _ctx) =
            crate::perspectives::interpretation_test_support::setup_perspective_no_llm(&[]).await;
        let alice = crate::test_utils::create_test_user("mounted-owner@publish.test");
        p.persisted.update(|h| h.add_owner(&alice)).await;
        p.mount_purpose_by(&lang, Some("things"), &AgentContext::managed(alice.clone()))
            .await
            .unwrap();
        crate::perspectives::register_perspective(p.uuid.clone(), p.clone());

        let bob = crate::test_utils::create_test_user("other-publisher@publish.test");
        let neighbourhood = || DecoratedNeighbourhoodExpression {
            data: crate::types::domain::Neighbourhood {
                link_language: lang.clone(),
                meta: crate::types::domain::Perspective::default(),
            },
            ..Default::default()
        };
        let error = claim_neighbourhood(
            &p.uuid,
            "neighbourhood://mounted-pub",
            neighbourhood(),
            &bob,
        )
        .await
        .expect_err("a second agent's publish claimed a mounted perspective");
        assert!(error.to_string().contains("single owner"), "{error}");
        // The whole publish refuses before it installs a language or creates a
        // neighbourhood: this link language does not exist, so reaching the
        // install would fail with another error.
        let error = neighbourhood_publish_from_perspective_with_context(
            &p.uuid,
            "no-such-link-language".to_string(),
            crate::types::Perspective::default(),
            &AgentContext::managed(bob.clone()),
        )
        .await
        .expect_err("a second agent published a mounted perspective");
        assert!(error.to_string().contains("single owner"), "{error}");
        assert!(
            get_perspective(&p.uuid)
                .unwrap()
                .persisted
                .snapshot()
                .owners
                .unwrap()
                == vec![alice.clone()],
            "bob must not have become an owner"
        );

        claim_neighbourhood(
            &p.uuid,
            "neighbourhood://mounted-pub",
            neighbourhood(),
            &alice,
        )
        .await
        .expect("the owner publishes her mounted perspective");
        let stored = get_perspective(&p.uuid).unwrap().persisted.snapshot();
        assert_eq!(
            stored.shared_url.as_deref(),
            Some("neighbourhood://mounted-pub")
        );
        crate::perspectives::remove_perspective(&p.uuid).await;
        crate::perspectives::unregister_mount(&lang, &p.uuid);
    }

    /// A main-agent `perspective.add` records no owner, so a mount the main
    /// agent makes on that perspective belongs to the main agent
    /// (`mount_owner` reads an ownerless perspective's single owner as the
    /// main agent). Publishing that space is the owner publishing, not a
    /// second owner; a managed agent publishing or joining it still adds an
    /// owner beside the mount's and is refused.
    #[tokio::test(flavor = "multi_thread", worker_threads = 4)]
    async fn the_main_agent_publishes_its_ownerless_mounted_perspective() {
        crate::test_utils::setup_wallet();
        Ad4mDb::init_global_instance(":memory:").unwrap();
        AgentService::init_global_test_instance();
        let lang = crate::languages::mount_tests::load_mount_test_language().await;
        let (mut p, _shapes, _ctx) =
            crate::perspectives::interpretation_test_support::setup_perspective_no_llm(&[]).await;
        p.persisted
            .update(|h| {
                crate::db::Ad4mDb::with_global_instance(|db| db.add_perspective(h)).unwrap();
            })
            .await;
        p.mount_purpose_by(&lang, Some("things"), &AgentContext::main_agent())
            .await
            .unwrap();
        crate::perspectives::register_perspective(p.uuid.clone(), p.clone());
        let main = did_for_context(&AgentContext::main_agent()).unwrap();
        let url = "neighbourhood://main-mounted";
        let neighbourhood = || DecoratedNeighbourhoodExpression {
            data: crate::types::domain::Neighbourhood {
                link_language: lang.clone(),
                meta: crate::types::domain::Perspective::default(),
            },
            ..Default::default()
        };

        // A managed agent's publish of the ownerless mounted perspective
        // would add a second owner beside the mount's: refused.
        let bob = crate::test_utils::create_test_user("other-publisher@main-mount.test");
        let error = claim_neighbourhood(&p.uuid, url, neighbourhood(), &bob)
            .await
            .expect_err("a managed agent claimed an ownerless mounted perspective");
        assert!(error.to_string().contains("single owner"), "{error}");

        // The main agent's publish is the owner publishing it.
        claim_neighbourhood(&p.uuid, url, neighbourhood(), &main)
            .await
            .expect("the main agent publishes its mounted perspective");
        let stored = get_perspective(&p.uuid).unwrap().persisted.snapshot();
        assert_eq!(stored.shared_url.as_deref(), Some(url));
        assert_eq!(stored.get_owners(), vec![main.clone()]);

        // A managed agent joining the space adds an owner beside the
        // mount's: refused.
        let error =
            install_neighbourhood_with_context(url.to_string(), &AgentContext::managed(bob))
                .await
                .expect_err("a managed agent joined a mounted space");
        assert!(error.to_string().contains("single owner"), "{error}");
        assert_eq!(
            get_perspective(&p.uuid)
                .unwrap()
                .persisted
                .snapshot()
                .get_owners(),
            vec![main.clone()],
            "bob must not have become an owner"
        );

        // An agent already on the owners list joins again, adding no owner.
        install_neighbourhood_with_context(url.to_string(), &AgentContext::main_agent())
            .await
            .expect("the main agent rejoins its mounted space");

        crate::perspectives::remove_perspective(&p.uuid).await;
        crate::perspectives::unregister_mount(&lang, &p.uuid);
    }
}
