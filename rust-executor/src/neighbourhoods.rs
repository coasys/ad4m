use std::collections::HashMap;
use std::sync::{Arc, Mutex as StdMutex, OnceLock};

use deno_core::anyhow::anyhow;
use deno_core::error::AnyError;
use uuid::Uuid;

use crate::agent::{did_for_context, AgentContext};
use crate::languages::LanguageController;
use crate::logging::span;
use crate::perspectives::{
    add_perspective, all_perspectives, get_perspective, update_perspective_with,
};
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
    let creator_did = did_for_context(context)?;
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

/// Makes the perspective the neighbourhood at `url`, in one handle write that
/// checks `shared_url` again: a publish that raced another one past the first
/// check fails here and changes nothing, so the perspective keeps the
/// neighbourhood whose link language attaches.
async fn claim_neighbourhood(
    uuid: &str,
    url: &str,
    neighbourhood: DecoratedNeighbourhoodExpression,
    creator_did: &str,
) -> Result<(), AnyError> {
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

/// The open perspective whose `shared_url` is `url`.
fn loaded_neighbourhood(
    url: &str,
) -> Option<crate::perspectives::perspective_instance::PerspectiveInstance> {
    all_perspectives()
        .into_iter()
        .find(|p| p.persisted.snapshot().shared_url.as_deref() == Some(url))
}

/// The stored handle whose `shared_url` is `url`, opened or not.
fn stored_neighbourhood(url: &str) -> Result<Option<PerspectiveHandle>, AnyError> {
    Ok(crate::db_backend::db_backend()
        .get_all_perspectives()
        .map_err(|e| anyhow!(e))?
        .into_iter()
        .find(|handle| handle.shared_url.as_deref() == Some(url)))
}

/// Adds `context` as an owner of a neighbourhood this executor already has.
/// The handle write is under the perspective's lock, so concurrent joins
/// cannot overwrite each other's owner.
async fn join_loaded_neighbourhood(
    perspective: &crate::perspectives::perspective_instance::PerspectiveInstance,
    url: &str,
    context: &crate::agent::AgentContext,
) -> Result<PerspectiveHandle, AnyError> {
    let owner_did = did_for_context(context)?;
    log::info!(
        "Adding agent {:?} to existing neighbourhood {}",
        context,
        url
    );
    crate::db_backend::db_backend().add_owner_to_neighbourhood(url, &owner_did)?;
    let handle = update_perspective_with(&perspective.uuid, |h| h.add_owner(&owner_did))
        .await
        .map_err(|e| anyhow!(e))?;
    register_owners_in_background(perspective);
    log::info!(
        "Added agent {} to existing neighbourhood {}. Registering the new owners with the link language in the background.",
        owner_did,
        url
    );
    Ok(handle)
}

/// Adds `context` as an owner of a neighbourhood `failed_to_open` names.
/// There is no instance to update. The row is that neighbourhood: a second
/// perspective is not created.
async fn join_stored_neighbourhood(
    url: &str,
    context: &crate::agent::AgentContext,
) -> Result<PerspectiveHandle, AnyError> {
    let owner_did = did_for_context(context)?;
    log::info!(
        "Adding agent {:?} to existing neighbourhood {} before its perspective is open",
        context,
        url
    );
    crate::db_backend::db_backend().add_owner_to_neighbourhood(url, &owner_did)?;
    stored_neighbourhood(url)?
        .ok_or_else(|| anyhow!("Perspective with shared_url '{}' not found", url))
}

/// One lock per neighbourhood address, held for the whole join.
///
/// `add_perspective` writes the row, opens the store, then registers the
/// instance. A second join in that gap finds the row and no instance. Two
/// joins that both find no row each create a perspective. The guard is `Send`
/// (`futures_util::lock`): a join is spawned, and the handler that awaits this
/// function must stay `Send`.
///
/// The map keeps an entry only while a join holds it. This guard's drop
/// removes the entry when it is the last holder ([`Arc::strong_count`] == 2:
/// the map's and the `Arc` this drop took out), under the map lock. The drop
/// takes that `Arc` out before it counts and lets it go while the map lock is
/// still held, so two drops at once cannot both count their own holds. A join
/// still waiting holds its own `Arc`, so the first drop leaves the entry.
struct AddressLock {
    url: String,
    lock: Option<Arc<futures_util::lock::Mutex<()>>>,
}

impl AddressLock {
    async fn lock(&self) -> futures_util::lock::MutexGuard<'_, ()> {
        self.lock.as_ref().unwrap().lock().await
    }
}

impl Drop for AddressLock {
    fn drop(&mut self) {
        let Some(locks) = LOCKS.get() else {
            return;
        };
        let mut map = locks
            .lock()
            .unwrap_or_else(|poisoned| poisoned.into_inner());
        let Some(lock) = self.lock.take() else {
            return;
        };
        if map
            .get(&self.url)
            .is_some_and(|held| Arc::ptr_eq(held, &lock))
            && Arc::strong_count(&lock) == 2
        {
            map.remove(&self.url);
        }
    }
}

static LOCKS: OnceLock<StdMutex<HashMap<String, Arc<futures_util::lock::Mutex<()>>>>> =
    OnceLock::new();

fn lock_for_address(url: &str) -> AddressLock {
    let locks = LOCKS.get_or_init(StdMutex::default);
    let mut map = locks
        .lock()
        .unwrap_or_else(|poisoned| poisoned.into_inner());
    let lock = map
        .entry(url.to_string())
        .or_insert_with(|| Arc::new(futures_util::lock::Mutex::new(())))
        .clone();
    AddressLock {
        url: url.to_string(),
        lock: Some(lock),
    }
}

/// Address locks still in the map. A finished join must not leave one behind.
#[cfg(test)]
fn retained_address_locks() -> usize {
    LOCKS
        .get()
        .map(|locks| locks.lock().unwrap_or_else(|p| p.into_inner()).len())
        .unwrap_or(0)
}

pub async fn install_neighbourhood_with_context(
    url: String,
    context: &crate::agent::AgentContext,
) -> Result<PerspectiveHandle, AnyError> {
    let _total = span(format!("join {}", url));
    // Held until this function returns, so the second join finds the finished
    // perspective. The `Arc` outlives the guard: the guard borrows it.
    let address_lock = lock_for_address(&url);
    let _address = address_lock.lock().await;

    // One address is one perspective. The in-memory registry is filled from
    // the database at start-up (`open_at_start`), after a join can arrive.
    // A row for this address is that neighbourhood even while its instance
    // is not in the registry yet: wait for the fill, then join that one.
    // The web executor never calls `open_at_start`, so `opened()` does not
    // end there.
    if let Some(existing) = loaded_neighbourhood(&url) {
        return join_loaded_neighbourhood(&existing, &url, context).await;
    }
    if let Some(stored) = stored_neighbourhood(&url)? {
        #[cfg(not(target_arch = "wasm32"))]
        {
            crate::perspectives::opened().await;
            if let Some(existing) = loaded_neighbourhood(&url) {
                return join_loaded_neighbourhood(&existing, &url, context).await;
            }
        }
        if crate::perspectives::failed_to_open(&stored.uuid) {
            return join_stored_neighbourhood(&url, context).await;
        }
        return Err(anyhow!(
            "Neighbourhood {} is already stored and its perspective is not open",
            url
        ));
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

    /// Joining an address this executor already stored returns that perspective,
    /// also while start-up has not opened the registry yet (`open_at_start`
    /// fills it from the database after the API can accept a join). A second
    /// managed agent is added as an owner of that same perspective.
    #[tokio::test(flavor = "multi_thread", worker_threads = 2)]
    async fn joining_while_perspectives_are_still_loading_returns_the_existing_one() {
        use futures::FutureExt;

        crate::test_utils::setup_wallet();
        Ad4mDb::init_global_instance(":memory:").unwrap();
        AgentService::init_global_test_instance();

        let url = "neighbourhood://already-on-this-executor".to_string();
        let main_did = did_for_context(&AgentContext::main_agent()).unwrap();
        let user_did = crate::test_utils::create_test_user("second-owner@test");
        let mut handle = PerspectiveHandle::new_from_name("already joined".to_string());
        handle.shared_url = Some(url.clone());
        handle.state = PerspectiveState::Synced;
        handle.owners = Some(vec![main_did.clone()]);
        handle.neighbourhood = Some(DecoratedNeighbourhoodExpression {
            author: "did:test:creator".to_string(),
            timestamp: "0".to_string(),
            data: crate::types::domain::Neighbourhood {
                link_language: "already-joined-link-language".to_string(),
                meta: crate::types::domain::Perspective::default(),
            },
            proof: DecoratedExpressionProof::default(),
        });
        // In the database only. The in-memory registry does not have it yet.
        Ad4mDb::with_global_instance(|db| db.add_perspective(&handle)).unwrap();
        let existing = handle.uuid.clone();
        crate::perspectives::set_opened(false);

        let main = AgentContext::main_agent();
        let user = AgentContext::managed(user_did.clone());
        let mut main_join = Box::pin(install_neighbourhood_with_context(url.clone(), &main));
        let mut user_join = Box::pin(install_neighbourhood_with_context(url.clone(), &user));
        // One poll: the lookup either misses the unopened perspective and
        // finishes, or waits until start-up marks the registry opened.
        let main_done = main_join.as_mut().now_or_never();
        let user_done = user_join.as_mut().now_or_never();
        if main_done.is_none() || user_done.is_none() {
            for task in crate::perspectives::initialize_from_db() {
                task.await.expect("opening the stored perspective");
            }
            crate::perspectives::set_opened(true);
        }

        let expect_existing =
            |result: Result<PerspectiveHandle, AnyError>, who: &str| -> PerspectiveHandle {
                let got = result.unwrap_or_else(|e| {
                    panic!("{who} join of a neighbourhood this executor already has failed: {e}")
                });
                assert_eq!(
                got.uuid, existing,
                "{who} join returned a new perspective for an address this executor already has"
            );
                got
            };
        let main_handle = match main_done {
            Some(result) => expect_existing(result, "the same agent"),
            None => {
                let result = tokio::time::timeout(std::time::Duration::from_secs(5), main_join)
                    .await
                    .expect("the same agent's join did not return once the stored perspectives were open");
                expect_existing(result, "the same agent")
            }
        };
        let user_handle = match user_done {
            Some(result) => expect_existing(result, "a second agent"),
            None => {
                let result = tokio::time::timeout(std::time::Duration::from_secs(5), user_join)
                    .await
                    .expect("a second agent's join did not return once the stored perspectives were open");
                expect_existing(result, "a second agent")
            }
        };

        assert!(main_handle.owners.as_ref().unwrap().contains(&main_did));
        assert!(
            user_handle.owners.as_ref().unwrap().contains(&user_did),
            "the second agent is an owner of the existing perspective"
        );

        let stored: Vec<_> = crate::db_backend::db_backend()
            .get_all_perspectives()
            .unwrap()
            .into_iter()
            .filter(|h| h.shared_url.as_deref() == Some(url.as_str()))
            .collect();
        assert_eq!(
            stored.len(),
            1,
            "one perspective for the address, got {stored:?}"
        );
        assert_eq!(stored[0].uuid, existing);
        let owners = stored[0].owners.clone().unwrap();
        assert!(owners.contains(&main_did));
        assert!(
            owners.contains(&user_did),
            "the second agent is an owner in the database"
        );

        crate::perspectives::set_opened(true);
        crate::perspectives::remove_perspective(&existing).await;
    }

    /// The address lock is taken before the URL is parsed, so a bad address
    /// still enters the map. Distinct failures must not leave those entries:
    /// nothing stored corresponds to them.
    #[tokio::test]
    async fn failed_join_attempts_do_not_keep_address_locks() {
        crate::test_utils::setup_wallet();
        Ad4mDb::init_global_instance(":memory:").unwrap();
        AgentService::init_global_test_instance();
        let before = super::retained_address_locks();
        for i in 0..32 {
            let url = format!("not-a-neighbourhood-{i}");
            let err = install_neighbourhood_with_context(url, &AgentContext::main_agent())
                .await
                .expect_err("an address that is not a URL was joined");
            assert!(err.to_string().contains("Couldn't parse"), "{err}");
        }
        assert_eq!(
            super::retained_address_locks(),
            before,
            "failed joins left address locks behind"
        );
    }

    /// Dropping one holder must leave the entry while another join of that
    /// address still holds it, and the entry goes when the last holder drops.
    #[test]
    fn an_address_lock_stays_while_another_join_holds_it() {
        let url = format!("neighbourhood://held-{}", Uuid::new_v4());
        let before = super::retained_address_locks();
        let first = super::lock_for_address(&url);
        let second = super::lock_for_address(&url);
        assert_eq!(super::retained_address_locks(), before + 1);
        drop(first);
        assert_eq!(
            super::retained_address_locks(),
            before + 1,
            "dropped the lock a join still holds"
        );
        drop(second);
        assert_eq!(super::retained_address_locks(), before);
    }
}
