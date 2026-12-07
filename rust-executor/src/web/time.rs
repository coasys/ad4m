//! Clocks and timers on the JS host: the wasm32 half of `crate::rt::time`.
//!
//! - `Instant`, `SystemTime`, `UNIX_EPOCH`: `web_time`, which reads `performance.now()`
//!   and `Date.now()` (std's clocks panic on wasm32-unknown-unknown).
//! - The timers and their clock (`TimerInstant`): `wasmtimer`, the tokio timer API on
//!   `setTimeout`. A `sleep` wakes no earlier than asked, as tokio's does; the JS host
//!   decides how much later (a background tab throttles `setTimeout` to 1 s or more).

pub use wasmtimer::std::Instant as TimerInstant;
pub use wasmtimer::tokio::{interval, sleep, sleep_until, timeout};
pub use web_time::{Instant, SystemTime, UNIX_EPOCH};

#[cfg(test)]
mod tests {
    use super::*;
    use futures::task::noop_waker_ref;
    use std::future::Future;
    use std::pin::Pin;
    use std::sync::Once;
    use std::task::{Context, Poll};
    use std::time::Duration;
    use wasm_bindgen_test::wasm_bindgen_test;
    use wasmtimer::tokio::{advance, pause};

    /// wasmtimer panics if `pause` runs twice, and a paused clock does not auto-advance.
    fn pause_clock() {
        static ONCE: Once = Once::new();
        ONCE.call_once(pause);
    }

    fn poll<F: Future>(mut fut: Pin<&mut F>) -> Poll<F::Output> {
        let mut cx = Context::from_waker(noop_waker_ref());
        fut.as_mut().poll(&mut cx)
    }

    #[wasm_bindgen_test]
    async fn sleep_stays_pending_until_the_deadline() {
        pause_clock();
        let start = TimerInstant::now();
        let mut slept = std::pin::pin!(sleep(Duration::from_millis(50)));
        assert!(poll(slept.as_mut()).is_pending());
        advance(Duration::from_millis(49)).await;
        assert!(
            poll(slept.as_mut()).is_pending(),
            "sleep is still pending 1ms early"
        );
        assert!(start.elapsed() < Duration::from_millis(50));
        advance(Duration::from_millis(1)).await;
        assert!(poll(slept.as_mut()).is_ready());
        assert!(start.elapsed() >= Duration::from_millis(50));
    }

    #[wasm_bindgen_test]
    async fn timeout_gives_up_when_the_deadline_passes() {
        pause_clock();
        let mut slow = std::pin::pin!(timeout(
            Duration::from_millis(10),
            sleep(Duration::from_secs(1))
        ));
        assert!(poll(slow.as_mut()).is_pending());
        advance(Duration::from_millis(9)).await;
        assert!(
            poll(slow.as_mut()).is_pending(),
            "timeout is still pending 1ms early"
        );
        advance(Duration::from_millis(1)).await;
        assert!(matches!(poll(slow.as_mut()), Poll::Ready(Err(_))));

        // A future that is already ready does not wait for the deadline.
        let mut fast = std::pin::pin!(timeout(Duration::from_secs(1), async { 3 }));
        assert_eq!(
            match poll(fast.as_mut()) {
                Poll::Ready(result) => result.expect("ready future inside its deadline"),
                Poll::Pending => panic!("a ready future waited for the deadline"),
            },
            3
        );
    }

    #[wasm_bindgen_test]
    async fn sleep_until_and_interval_run_on_the_timer_clock() {
        pause_clock();
        let start = TimerInstant::now();
        let mut until = std::pin::pin!(sleep_until(start + Duration::from_millis(20)));
        assert!(poll(until.as_mut()).is_pending());
        advance(Duration::from_millis(19)).await;
        assert!(poll(until.as_mut()).is_pending());
        advance(Duration::from_millis(1)).await;
        assert!(poll(until.as_mut()).is_ready());
        assert!(TimerInstant::now() >= start + Duration::from_millis(20));

        let mut ticks = interval(Duration::from_millis(10));
        {
            let mut first = std::pin::pin!(ticks.tick());
            assert!(
                poll(first.as_mut()).is_ready(),
                "the first tick is at once, as tokio's"
            );
        }
        let mut second = std::pin::pin!(ticks.tick());
        assert!(poll(second.as_mut()).is_pending());
        advance(Duration::from_millis(9)).await;
        assert!(poll(second.as_mut()).is_pending());
        advance(Duration::from_millis(1)).await;
        assert!(poll(second.as_mut()).is_ready());
        assert!(start.elapsed() >= Duration::from_millis(30));
    }

    #[wasm_bindgen_test]
    fn the_clocks_read_without_panicking() {
        let a = Instant::now();
        let b = Instant::now();
        assert!(b >= a);
        let since_epoch = SystemTime::now().duration_since(UNIX_EPOCH).unwrap();
        // After 2020-01-01: the clock is the host's wall clock, not zero.
        assert!(since_epoch > Duration::from_secs(1_577_836_800));
        let _ = TimerInstant::now();
    }
}
