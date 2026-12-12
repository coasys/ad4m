//! Tasks on the JS event loop: the wasm32 half of `crate::rt`.
//!
//! The names match tokio's (`spawn`, `spawn_blocking`, `JoinHandle`, `AbortHandle`,
//! `JoinError`, `JoinSet`). A call site that stays on the methods below builds on both targets.
//! What differs, because there is one thread:
//! - `spawn` takes a future that need not be `Send`; it runs on
//!   `wasm_bindgen_futures::spawn_local`.
//! - `spawn_blocking` runs the closure at once, on the caller's stack, and returns a handle
//!   that is already finished.
//! - `JoinError` has `is_cancelled` and `is_panic` only. There is no panic payload
//!   (`try_into_panic`, `into_panic`, `id` are native only). `is_panic` is always
//!   false: a panic on wasm32 aborts the module.

use futures::channel::oneshot;
use futures::future::{AbortHandle as FutAbortHandle, Abortable};
use std::fmt;
use std::future::Future;
use std::pin::Pin;
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::Arc;
use std::task::{Context, Poll};

/// Why awaiting a [`JoinHandle`] gave no value: the task was aborted, or it was dropped
/// without finishing. Methods on both targets: [`is_cancelled`](Self::is_cancelled) and
/// [`is_panic`](Self::is_panic). This type has no panic payload.
#[derive(Debug)]
pub struct JoinError {
    _private: (),
}

impl JoinError {
    fn cancelled() -> Self {
        JoinError { _private: () }
    }

    pub fn is_cancelled(&self) -> bool {
        true
    }

    pub fn is_panic(&self) -> bool {
        false
    }
}

impl fmt::Display for JoinError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str("task was cancelled")
    }
}

impl std::error::Error for JoinError {}

/// Aborts a task without owning its result.
#[derive(Clone, Debug)]
pub struct AbortHandle {
    abort: FutAbortHandle,
    finished: Arc<AtomicBool>,
}

impl AbortHandle {
    /// Stops the task at its next await; it never resumes, and its handle gives a
    /// cancelled [`JoinError`]. Aborting a finished task does nothing.
    pub fn abort(&self) {
        self.abort.abort();
    }

    /// The task returned, or it was aborted and has stopped.
    pub fn is_finished(&self) -> bool {
        self.finished.load(Ordering::SeqCst)
    }
}

/// The task's result, once it finishes. Dropping the handle detaches the task: it runs on.
pub struct JoinHandle<T> {
    result: oneshot::Receiver<T>,
    abort: AbortHandle,
}

impl<T> JoinHandle<T> {
    pub fn abort(&self) {
        self.abort.abort();
    }

    pub fn is_finished(&self) -> bool {
        self.abort.is_finished()
    }

    pub fn abort_handle(&self) -> AbortHandle {
        self.abort.clone()
    }
}

impl<T> fmt::Debug for JoinHandle<T> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_struct("JoinHandle")
            .field("finished", &self.is_finished())
            .finish()
    }
}

impl<T> Future for JoinHandle<T> {
    type Output = Result<T, JoinError>;

    fn poll(mut self: Pin<&mut Self>, cx: &mut Context<'_>) -> Poll<Self::Output> {
        Pin::new(&mut self.result)
            .poll(cx)
            .map(|r| r.map_err(|oneshot::Canceled| JoinError::cancelled()))
    }
}

/// Runs `future` on the JS event loop.
pub fn spawn<F>(future: F) -> JoinHandle<F::Output>
where
    F: Future + 'static,
    F::Output: 'static,
{
    let (tx, result) = oneshot::channel();
    let (abort, registration) = FutAbortHandle::new_pair();
    let finished = Arc::new(AtomicBool::new(false));
    let task = Abortable::new(future, registration);
    let done = finished.clone();
    wasm_bindgen_futures::spawn_local(async move {
        if let Ok(output) = task.await {
            // The handle may be gone: then the output is dropped, as tokio drops it.
            let _ = tx.send(output);
        }
        done.store(true, Ordering::SeqCst);
    });
    JoinHandle {
        result,
        abort: AbortHandle { abort, finished },
    }
}

/// Runs `f` now, on the caller's stack (there is no other thread), and returns a finished
/// handle with its result.
pub fn spawn_blocking<F, R>(f: F) -> JoinHandle<R>
where
    F: FnOnce() -> R,
{
    let (tx, result) = oneshot::channel();
    let _ = tx.send(f());
    let (abort, _registration) = FutAbortHandle::new_pair();
    JoinHandle {
        result,
        abort: AbortHandle {
            abort,
            finished: Arc::new(AtomicBool::new(true)),
        },
    }
}

/// A set of tasks whose results come back in the order they finish: tokio's
/// `tokio::task::JoinSet` (needs a tokio runtime), over [`spawn`]. The methods the executor
/// uses: `spawn`, `try_join_next`, `join_next`, `abort_all`, `len`, `is_empty`. Dropping the
/// set aborts its tasks, as tokio's does.
pub struct JoinSet<T> {
    tasks: futures::stream::FuturesUnordered<JoinHandle<T>>,
}

impl<T> Default for JoinSet<T> {
    fn default() -> Self {
        JoinSet {
            tasks: futures::stream::FuturesUnordered::new(),
        }
    }
}

impl<T: 'static> JoinSet<T> {
    pub fn new() -> Self {
        Self::default()
    }

    /// Runs `future` on the JS event loop as a task of this set.
    pub fn spawn<F>(&mut self, future: F) -> AbortHandle
    where
        F: Future<Output = T> + 'static,
    {
        let handle = spawn(future);
        let abort = handle.abort_handle();
        self.tasks.push(handle);
        abort
    }

    /// The result of a task that has finished, if one has; never waits.
    pub fn try_join_next(&mut self) -> Option<Result<T, JoinError>> {
        use futures::stream::Stream;
        let mut cx = Context::from_waker(futures::task::noop_waker_ref());
        match Pin::new(&mut self.tasks).poll_next(&mut cx) {
            Poll::Ready(result) => result,
            Poll::Pending => None,
        }
    }

    /// Waits for the next task to finish; `None` once the set is empty.
    pub async fn join_next(&mut self) -> Option<Result<T, JoinError>> {
        use futures::stream::StreamExt;
        self.tasks.next().await
    }

    /// Aborts every task that is still running. A task that already finished keeps its
    /// `Ok` result. A task that was still running comes back from `join_next`, cancelled.
    pub fn abort_all(&mut self) {
        for task in self.tasks.iter() {
            task.abort();
        }
    }
}

impl<T> JoinSet<T> {
    pub fn len(&self) -> usize {
        self.tasks.len()
    }

    pub fn is_empty(&self) -> bool {
        self.tasks.is_empty()
    }
}

impl<T> Drop for JoinSet<T> {
    fn drop(&mut self) {
        for task in self.tasks.iter() {
            task.abort();
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::cell::Cell;
    use std::rc::Rc;
    use wasm_bindgen_test::wasm_bindgen_test;

    /// Lets every task that is ready run once.
    async fn yield_to_tasks() {
        let (tx, rx) = oneshot::channel::<()>();
        wasm_bindgen_futures::spawn_local(async move {
            let _ = tx.send(());
        });
        let _ = rx.await;
    }

    #[wasm_bindgen_test]
    async fn a_spawned_task_runs_and_gives_its_output() {
        let ran = Rc::new(Cell::new(false));
        let flag = ran.clone();
        let handle = spawn(async move {
            flag.set(true);
            7
        });
        assert_eq!(handle.await.unwrap(), 7);
        assert!(ran.get());
    }

    #[wasm_bindgen_test]
    async fn an_aborted_task_does_not_finish() {
        let (_never, wait) = oneshot::channel::<()>();
        let reached_end = Rc::new(Cell::new(false));
        let flag = reached_end.clone();
        let handle = spawn(async move {
            let _ = wait.await;
            flag.set(true);
        });
        let abort = handle.abort_handle();
        yield_to_tasks().await;
        assert!(!handle.is_finished());
        handle.abort();
        let err = handle.await.unwrap_err();
        assert!(err.is_cancelled());
        assert!(!err.is_panic());
        assert!(abort.is_finished());
        assert!(!reached_end.get());
    }

    #[wasm_bindgen_test]
    async fn a_task_aborted_before_it_starts_never_runs() {
        let ran = Rc::new(Cell::new(false));
        let flag = ran.clone();
        let handle = spawn(async move { flag.set(true) });
        handle.abort();
        assert!(handle.await.unwrap_err().is_cancelled());
        assert!(!ran.get());
    }

    #[wasm_bindgen_test]
    async fn a_dropped_handle_detaches_the_task() {
        let (tx, rx) = oneshot::channel();
        drop(spawn(async move {
            let _ = tx.send(5);
        }));
        assert_eq!(rx.await.unwrap(), 5);
    }

    #[wasm_bindgen_test]
    async fn spawn_blocking_returns_its_value() {
        let handle = spawn_blocking(|| 2 + 2);
        assert!(handle.is_finished());
        assert_eq!(handle.await.unwrap(), 4);
    }
}
