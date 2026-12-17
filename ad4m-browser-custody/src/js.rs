//! The wasm-bindgen surface: `BrowserCustody`, and the JavaScript objects that stand in for the
//! ports (`Storage`, `Sealer`, `fetch`, the clock).
//!
//! `BrowserCustody.open(config)` takes
//! `{ storeUrl, storeKeys, storage, sealer, fetch? }`:
//! - `storage.get(key) -> Promise<Uint8Array | null>`, `storage.put(key, bytes) -> Promise<void>`;
//! - `sealer.seal(label, bytes) -> Promise<Uint8Array>`, `sealer.open(label, sealed) -> Promise<Uint8Array>`;
//! - `fetch` is the global `fetch` unless given.
//!
//! The package's `index.js` supplies IndexedDB and WebCrypto for `storage` and `sealer`.
//! Every method answers a Promise (the two that need no I/O answer at once), and every refusal is
//! a JavaScript `Error` whose `code` is the Rust error's variant name.

use std::rc::Rc;

use ad4m_identity_client::{HttpClient, HttpError, HttpRequest, HttpResponse};
use async_trait::async_trait;
use js_sys::{Array, Function, Object, Promise, Reflect, Uint8Array};
use serde::Serialize;
use wasm_bindgen::prelude::*;
use wasm_bindgen_futures::{future_to_promise, JsFuture};

use crate::custody::{Custody, StoreConfig};
use crate::error::Error;
use crate::ports::{Env, Sealer, Storage};
use crate::session::SessionRequest;

#[wasm_bindgen(start)]
fn start() {
    console_error_panic_hook::set_once();
}

fn message(value: &JsValue) -> String {
    if let Some(error) = value.dyn_ref::<js_sys::Error>() {
        return String::from(error.message());
    }
    value.as_string().unwrap_or_else(|| format!("{value:?}"))
}

fn field(object: &JsValue, name: &str) -> Result<JsValue, String> {
    Reflect::get(object, &JsValue::from_str(name)).map_err(|e| message(&e))
}

/// `object[name](...args)`, awaited.
async fn call(object: &JsValue, name: &str, args: &[JsValue]) -> Result<JsValue, String> {
    let function: Function = field(object, name)?
        .dyn_into()
        .map_err(|_| format!("`{name}` is not a function"))?;
    let result = Reflect::apply(&function, object, &args.iter().collect::<Array>())
        .map_err(|e| message(&e))?;
    JsFuture::from(Promise::resolve(&result))
        .await
        .map_err(|e| message(&e))
}

fn bytes_of(value: &JsValue) -> Result<Vec<u8>, String> {
    if value.is_instance_of::<Uint8Array>() {
        Ok(Uint8Array::new(value).to_vec())
    } else {
        Err("expected a Uint8Array".into())
    }
}

struct JsStorage(JsValue);

#[async_trait(?Send)]
impl Storage for JsStorage {
    async fn get(&self, key: &str) -> Result<Option<Vec<u8>>, String> {
        let value = call(&self.0, "get", &[JsValue::from_str(key)]).await?;
        if value.is_null() || value.is_undefined() {
            return Ok(None);
        }
        bytes_of(&value).map(Some)
    }
    async fn put(&self, key: &str, value: Vec<u8>) -> Result<(), String> {
        call(
            &self.0,
            "put",
            &[JsValue::from_str(key), Uint8Array::from(&value[..]).into()],
        )
        .await
        .map(|_| ())
    }
}

struct JsSealer(JsValue);

#[async_trait(?Send)]
impl Sealer for JsSealer {
    async fn seal(&self, label: &str, plain: &[u8]) -> Result<Vec<u8>, String> {
        let sealed = call(
            &self.0,
            "seal",
            &[JsValue::from_str(label), Uint8Array::from(plain).into()],
        )
        .await?;
        bytes_of(&sealed)
    }
    async fn open(&self, label: &str, sealed: &[u8]) -> Result<Vec<u8>, String> {
        let plain = call(
            &self.0,
            "open",
            &[JsValue::from_str(label), Uint8Array::from(sealed).into()],
        )
        .await?;
        bytes_of(&plain)
    }
}

struct JsEnv;

#[async_trait(?Send)]
impl Env for JsEnv {
    fn now_ms(&self) -> u64 {
        js_sys::Date::now() as u64
    }
    async fn sleep_ms(&self, ms: u32) {
        let promise = Promise::new(&mut |resolve, _| {
            if let Ok(set_timeout) = Reflect::get(&js_sys::global(), &"setTimeout".into()) {
                if let Ok(set_timeout) = set_timeout.dyn_into::<Function>() {
                    let _ = set_timeout.call2(&JsValue::UNDEFINED, &resolve, &JsValue::from(ms));
                    return;
                }
            }
            let _ = resolve.call0(&JsValue::UNDEFINED);
        });
        let _ = JsFuture::from(promise).await;
    }
}

/// The store's HTTP over `fetch`.
struct JsHttp {
    fetch: Function,
}

#[async_trait(?Send)]
impl HttpClient for JsHttp {
    async fn send(&self, request: HttpRequest) -> Result<HttpResponse, HttpError> {
        let fail = |e: JsValue| HttpError(message(&e));
        let headers = Object::new();
        for (name, value) in &request.headers {
            Reflect::set(&headers, &name.into(), &value.into()).map_err(fail)?;
        }
        let init = Object::new();
        Reflect::set(&init, &"method".into(), &request.method.as_str().into()).map_err(fail)?;
        Reflect::set(&init, &"headers".into(), &headers).map_err(fail)?;
        if !request.body.is_empty() {
            Reflect::set(&init, &"body".into(), &Uint8Array::from(&request.body[..]))
                .map_err(fail)?;
        }
        let pending = self
            .fetch
            .call2(&JsValue::UNDEFINED, &request.url.as_str().into(), &init)
            .map_err(fail)?;
        let response = JsFuture::from(Promise::resolve(&pending))
            .await
            .map_err(fail)?;

        let status = field(&response, "status").map_err(HttpError)?;
        let status = status
            .as_f64()
            .ok_or_else(|| HttpError("the response has no status".into()))?
            as u16;
        let mut pairs = Vec::new();
        let header_list = field(&response, "headers").map_err(HttpError)?;
        let entries = call_sync(&header_list, "entries").map_err(HttpError)?;
        for entry in js_sys::try_iter(&entries)
            .map_err(fail)?
            .ok_or_else(|| HttpError("the response headers do not iterate".into()))?
        {
            let pair: Array = entry.map_err(fail)?.into();
            if let (Some(name), Some(value)) = (pair.get(0).as_string(), pair.get(1).as_string()) {
                pairs.push((name, value));
            }
        }
        let buffer = call(&response, "arrayBuffer", &[])
            .await
            .map_err(HttpError)?;
        Ok(HttpResponse {
            status,
            headers: pairs,
            body: Uint8Array::new(&buffer).to_vec(),
        })
    }
}

fn call_sync(object: &JsValue, name: &str) -> Result<JsValue, String> {
    let function: Function = field(object, name)?
        .dyn_into()
        .map_err(|_| format!("`{name}` is not a function"))?;
    function.call0(object).map_err(|e| message(&e))
}

fn js_error(error: &Error) -> JsValue {
    let js = js_sys::Error::new(&error.to_string());
    // Setting a property on a fresh Error cannot fail.
    let _ = Reflect::set(&js, &"code".into(), &error.code().into());
    js.into()
}

fn to_js<T: Serialize>(value: &T) -> Result<JsValue, JsValue> {
    value
        .serialize(&serde_wasm_bindgen::Serializer::json_compatible())
        .map_err(|e| {
            js_error(&Error::Invalid {
                reason: e.to_string(),
            })
        })
}

fn config_error(reason: String) -> JsValue {
    js_error(&Error::Invalid { reason })
}

/// A browser's device custody. Make one with `BrowserCustody.open(config)`.
#[wasm_bindgen]
pub struct BrowserCustody {
    inner: Rc<Custody>,
}

#[wasm_bindgen]
impl BrowserCustody {
    /// Opens the key file (when there is one) and its sealed seeds; makes nothing.
    pub async fn open(config: JsValue) -> Result<BrowserCustody, JsValue> {
        let store_url = field(&config, "storeUrl")
            .map_err(config_error)?
            .as_string()
            .ok_or_else(|| config_error("`storeUrl` must be a string".into()))?;
        let keys: Vec<String> =
            serde_wasm_bindgen::from_value(field(&config, "storeKeys").map_err(config_error)?)
                .map_err(|e| {
                    config_error(format!("`storeKeys` must be an array of strings: {e}"))
                })?;
        let storage = field(&config, "storage").map_err(config_error)?;
        let sealer = field(&config, "sealer").map_err(config_error)?;
        for (name, port) in [("storage", &storage), ("sealer", &sealer)] {
            if !port.is_object() {
                return Err(config_error(format!("`{name}` is missing")));
            }
        }
        let fetch = match field(&config, "fetch").map_err(config_error)? {
            f if f.is_undefined() || f.is_null() => field(&js_sys::global(), "fetch")
                .map_err(config_error)?
                .dyn_into::<Function>()
                .map_err(|_| config_error("this environment has no `fetch`".into()))?,
            f => f
                .dyn_into::<Function>()
                .map_err(|_| config_error("`fetch` must be a function".into()))?,
        };
        let custody = Custody::open(
            Rc::new(JsStorage(storage)),
            Rc::new(JsSealer(sealer)),
            Rc::new(JsHttp { fetch }),
            Rc::new(JsEnv),
            StoreConfig {
                url: store_url,
                keys,
            },
        )
        .await
        .map_err(|e| js_error(&e))?;
        Ok(BrowserCustody { inner: custody })
    }

    /// `{ keys, identity, pending, protection }`.
    pub fn status(&self) -> Result<JsValue, JsValue> {
        to_js(&self.inner.status())
    }

    /// Makes the two keys: `{ sign, enc, didKey, protection }`. `KeysExist` when it has them.
    pub fn create(&self) -> Promise {
        let custody = self.inner.clone();
        future_to_promise(async move { to_js(&custody.create().await.map_err(|e| js_error(&e))?) })
    }

    /// Claims the offer in `link`: `{ did, matchCode, progress }`.
    pub fn join(&self, link: String, hint: Option<String>) -> Promise {
        let custody = self.inner.clone();
        future_to_promise(async move {
            to_js(&custody.join(&link, hint).await.map_err(|e| js_error(&e))?)
        })
    }

    /// The claim's progress after up to `seconds` (60 by default).
    #[wasm_bindgen(js_name = waitJoined)]
    pub fn wait_joined(&self, seconds: Option<u32>) -> Promise {
        let custody = self.inner.clone();
        future_to_promise(async move {
            to_js(
                &custody
                    .wait_joined(seconds.map(u64::from))
                    .await
                    .map_err(|e| js_error(&e))?,
            )
        })
    }

    #[wasm_bindgen(js_name = cancelJoin)]
    pub fn cancel_join(&self) -> Promise {
        let custody = self.inner.clone();
        future_to_promise(async move {
            custody.cancel_join().await.map_err(|e| js_error(&e))?;
            Ok(Object::new().into())
        })
    }

    /// Signs a `coasys:session` statement: `{ statement, sig }`. Needs no I/O.
    #[wasm_bindgen(js_name = signSession)]
    pub fn sign_session(&self, request: JsValue) -> Result<JsValue, JsValue> {
        let request: SessionRequest = serde_wasm_bindgen::from_value(request).map_err(|e| {
            js_error(&Error::Invalid {
                reason: e.to_string(),
            })
        })?;
        to_js(
            &self
                .inner
                .sign_session(&request)
                .map_err(|e| js_error(&e))?,
        )
    }

    #[wasm_bindgen(js_name = identityStatus)]
    pub fn identity_status(&self) -> Promise {
        let custody = self.inner.clone();
        future_to_promise(async move {
            to_js(&custody.identity_status().await.map_err(|e| js_error(&e))?)
        })
    }

    pub fn devices(&self) -> Promise {
        let custody = self.inner.clone();
        future_to_promise(async move { to_js(&custody.devices().await.map_err(|e| js_error(&e))?) })
    }
}
