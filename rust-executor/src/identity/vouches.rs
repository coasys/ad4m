//! The count of vouches a newcomer shows to a space that admits by vouches
//! (`perspectives::admission`): relationship credentials (VRC) that name the newcomer as one end,
//! carry the space's context, and come from distinct current members.
//!
//! A credential counts when all of these hold, checked in this order:
//! 1. the newcomer is one end of it;
//! 2. its context equals the space's context;
//! 3. the other end, the voucher, is in the member set;
//! 4. it passes `check_vrc` against both key logs this executor holds (a key revoked from a time
//!    before the credential was issued ends it; a credential has no other end of life);
//! 5. no credential of the same voucher counted before.
//!
//! The credentials are shown to the admitting member and never enter the neighbourhood's links.

use std::collections::HashSet;

use ad4m_identity_core::vrc::check_vrc;

use super::service::IdentityService;
use super::types::Vrc;
use super::vrc::{code_of, lookup_of, now_ms, to_core};
use crate::api::ws_handler::WsRpcError;

/// A credential that did not count, and why.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct VouchRefusal {
    pub vrc: String,
    /// `not-ours`, `wrong-context`, `not-member`, `duplicate` or `invalid:<code>` with the code
    /// of `identity.vrcCheck`.
    pub reason: String,
}

/// What the credentials a newcomer showed add up to.
#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct Vouches {
    /// The vouchers that count, once each, in the order shown.
    pub counted: Vec<String>,
    pub refused: Vec<VouchRefusal>,
}

impl IdentityService {
    /// The vouches in `shown` for `newcomer` (a `did:scid`) in `context`, from `members`.
    pub async fn count_vouches(
        &self,
        newcomer: &str,
        context: &str,
        members: &HashSet<String>,
        shown: &[Vrc],
    ) -> Result<Vouches, WsRpcError> {
        let mut out = Vouches::default();
        for vrc in shown {
            let mut refuse = |reason: &str| {
                out.refused.push(VouchRefusal {
                    vrc: vrc.id.clone(),
                    reason: reason.to_string(),
                })
            };
            let voucher = if vrc.a == newcomer {
                &vrc.b
            } else if vrc.b == newcomer {
                &vrc.a
            } else {
                refuse("not-ours");
                continue;
            };
            if vrc.context != context {
                refuse("wrong-context");
                continue;
            }
            if !members.contains(voucher) {
                refuse("not-member");
                continue;
            }
            let core = to_core(vrc)?;
            let mut held = Vec::new();
            for did in [&core.a, &core.b] {
                if let Some(log) = self.held_log(did).await? {
                    held.push(log);
                }
            }
            if let Err(e) = check_vrc(&core, &lookup_of(&held), now_ms()) {
                refuse(&format!("invalid:{}", code_of(&e).0));
                continue;
            }
            if out.counted.contains(voucher) {
                refuse("duplicate");
                continue;
            }
            out.counted.push(voucher.clone());
        }
        Ok(out)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::identity::cache::tests::accept_signed;
    use crate::identity::record::tests::Bound;
    use crate::identity::vrc::tests::exchange_between;
    use std::sync::atomic::Ordering;

    const CONTEXT: &str = "space:one:member";

    /// `n` people, each with an executor over a store that is down, each holding every log.
    async fn people(seed: u8, n: u8) -> Vec<Bound> {
        let mut all = Vec::new();
        for i in 0..n {
            let one = Bound::new(seed + i).await;
            one.store.store_down.store(true, Ordering::SeqCst);
            all.push(one);
        }
        for holder in &all {
            for other in &all {
                accept_signed(&holder.service.cache, &other.log.events).await;
            }
        }
        all
    }

    fn did(p: &Bound) -> String {
        p.log.chain().state().did.clone()
    }

    fn members(of: &[&Bound]) -> HashSet<String> {
        of.iter().map(|p| did(p)).collect()
    }

    /// `voucher` and `newcomer` make a credential in `context`.
    async fn vouch(voucher: &Bound, newcomer: &Bound, context: &str) -> Vrc {
        exchange_between(voucher, newcomer, context).await
    }

    #[tokio::test]
    async fn k_vouches_from_members_count_and_k_minus_one_do_not() {
        // p0, p1, p2 are members; p3 is the newcomer; p4 checks.
        let p = people(100, 5).await;
        let set = members(&[&p[0], &p[1], &p[2]]);
        let mut shown = Vec::new();
        for voucher in &p[..3] {
            shown.push(vouch(voucher, &p[3], CONTEXT).await);
        }
        let got = p[4]
            .service
            .count_vouches(&did(&p[3]), CONTEXT, &set, &shown)
            .await
            .unwrap();
        assert_eq!(got.counted.len(), 3, "{got:?}");
        assert!(got.refused.is_empty(), "{got:?}");
        let two = p[4]
            .service
            .count_vouches(&did(&p[3]), CONTEXT, &set, &shown[..2])
            .await
            .unwrap();
        assert_eq!(two.counted.len(), 2, "one short of three: {two:?}");
    }

    #[tokio::test]
    async fn an_outsider_vouch_does_not_count() {
        // p0, p1 members; p2 is not a member; p3 is the newcomer; p4 checks.
        let p = people(110, 5).await;
        let set = members(&[&p[0], &p[1]]);
        let mut shown = Vec::new();
        for voucher in &p[..3] {
            shown.push(vouch(voucher, &p[3], CONTEXT).await);
        }
        let got = p[4]
            .service
            .count_vouches(&did(&p[3]), CONTEXT, &set, &shown)
            .await
            .unwrap();
        assert_eq!(got.counted.len(), 2, "{got:?}");
        assert_eq!(
            got.refused,
            vec![VouchRefusal {
                vrc: shown[2].id.clone(),
                reason: "not-member".into()
            }]
        );
    }

    #[tokio::test]
    async fn a_credential_of_another_context_or_another_person_does_not_count() {
        let p = people(120, 5).await;
        let set = members(&[&p[0], &p[1], &p[2]]);
        let other_context = vouch(&p[0], &p[3], "space:other:member").await;
        let for_someone_else = vouch(&p[1], &p[2], CONTEXT).await;
        let right = vouch(&p[2], &p[3], CONTEXT).await;
        let shown = [other_context.clone(), for_someone_else.clone(), right];
        let got = p[4]
            .service
            .count_vouches(&did(&p[3]), CONTEXT, &set, &shown)
            .await
            .unwrap();
        assert_eq!(got.counted, vec![did(&p[2])]);
        assert_eq!(
            got.refused,
            vec![
                VouchRefusal {
                    vrc: other_context.id,
                    reason: "wrong-context".into()
                },
                VouchRefusal {
                    vrc: for_someone_else.id,
                    reason: "not-ours".into()
                }
            ]
        );
    }

    /// A voucher's device key, revoked from a time before the credential was issued, ends the
    /// credential for a checker that learns of the revoke.
    #[tokio::test]
    async fn a_revoked_vouch_does_not_count() {
        use ad4m_identity_core::build::revoke;
        let p = people(130, 5).await;
        let set = members(&[&p[0], &p[1], &p[2]]);
        let mut shown = Vec::new();
        for voucher in &p[..3] {
            shown.push(vouch(voucher, &p[3], CONTEXT).await);
        }
        let before = p[4]
            .service
            .count_vouches(&did(&p[3]), CONTEXT, &set, &shown)
            .await
            .unwrap();
        assert_eq!(before.counted.len(), 3, "{before:?}");

        let key = p[1]
            .service
            .bound_position(&p[1].agent)
            .await
            .unwrap()
            .key_id;
        let mut events = p[1].log.events.clone();
        let chain = ad4m_identity_core::fold(&events).unwrap();
        events.push(
            revoke(
                &chain,
                &p[1].log.master,
                &[key],
                Some(shown[1].issued_ms - 1_000),
            )
            .unwrap(),
        );
        accept_signed(&p[4].service.cache, &events).await;

        let after = p[4]
            .service
            .count_vouches(&did(&p[3]), CONTEXT, &set, &shown)
            .await
            .unwrap();
        assert_eq!(after.counted, vec![did(&p[0]), did(&p[2])], "{after:?}");
        assert_eq!(
            after.refused,
            vec![VouchRefusal {
                vrc: shown[1].id.clone(),
                reason: "invalid:key-revoked-since".into()
            }]
        );
    }

    #[tokio::test]
    async fn two_credentials_of_one_voucher_count_once() {
        let p = people(140, 4).await;
        let set = members(&[&p[0], &p[1]]);
        let first = vouch(&p[0], &p[2], CONTEXT).await;
        let second = vouch(&p[0], &p[2], CONTEXT).await;
        assert_ne!(first.id, second.id);
        let got = p[3]
            .service
            .count_vouches(&did(&p[2]), CONTEXT, &set, &[first, second.clone()])
            .await
            .unwrap();
        assert_eq!(got.counted, vec![did(&p[0])]);
        assert_eq!(
            got.refused,
            vec![VouchRefusal {
                vrc: second.id,
                reason: "duplicate".into()
            }]
        );
    }
}
