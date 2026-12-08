//! A credentialed request on wasm32 refuses a redirect: reqwest's fetch backend has no
//! redirect policy, so `credentialed_http` installs a guard on the global `fetch` that
//! makes a request carrying `x-api-key` / `Authorization` `redirect: 'error'`. A 302 to
//! another host is rejected, and that host never sees the key.
#![cfg(target_arch = "wasm32")]

use js_sys::{Function, Object, Promise, Reflect};
use rust_executor::ai_service::providers::http::{credentialed_http, redirect_guard};
use std::cell::RefCell;
use std::rc::Rc;
use std::time::Duration;
use wasm_bindgen::closure::Closure;
use wasm_bindgen::{JsCast, JsValue};
use wasm_bindgen_futures::JsFuture;
use wasm_bindgen_test::wasm_bindgen_test;

type Handler = Closure<dyn FnMut(JsValue, JsValue)>;

#[wasm_bindgen_test]
async fn a_redirect_on_a_credentialed_request_is_refused_and_the_key_goes_no_further() {
    let seen: Rc<RefCell<Vec<Option<String>>>> = Rc::default();
    let sink = seen.clone();
    let (target, target_port, _h1) = server(move |req, res| {
        let headers = Reflect::get(&req, &"headers".into()).unwrap();
        let key = Reflect::get(&headers, &"x-api-key".into())
            .unwrap()
            .as_string();
        sink.borrow_mut().push(key);
        call(&res, "end", &["{}".into()]);
    })
    .await;
    let location = format!("http://127.0.0.1:{target_port}/stolen");
    let (origin, origin_port, _h2) = server(move |_req, res| {
        let headers = Object::new();
        Reflect::set(&headers, &"location".into(), &location.clone().into()).unwrap();
        call(&res, "writeHead", &[302.into(), headers.into()]);
        call(&res, "end", &[]);
    })
    .await;

    let url = format!("http://127.0.0.1:{origin_port}/v1/models");
    let answer = credentialed_http(Duration::from_secs(5))
        .build()
        .unwrap()
        .get(&url)
        .header("x-api-key", "sk-secret-123")
        .send()
        .await;
    let bearer = credentialed_http(Duration::from_secs(5))
        .build()
        .unwrap()
        .get(&url)
        .bearer_auth("sk-secret-123")
        .send()
        .await;
    let _ = call(&origin, "close", &[]);
    let _ = call(&target, "close", &[]);

    assert!(answer.is_err(), "the redirect is refused, not followed");
    assert!(bearer.is_err(), "an Authorization header is guarded too");
    assert!(
        seen.borrow().is_empty(),
        "the redirect target saw a request: {:?}",
        seen.borrow()
    );
}

#[wasm_bindgen_test]
async fn a_credentialed_request_that_is_not_redirected_still_goes_through() {
    let (server, port, _h) = server(|_req, res| {
        call(&res, "end", &["ok".into()]);
    })
    .await;
    let answer = credentialed_http(Duration::from_secs(5))
        .build()
        .unwrap()
        .get(format!("http://127.0.0.1:{port}/"))
        .header("x-api-key", "sk-secret-123")
        .send()
        .await
        .expect("answered");
    let _ = call(&server, "close", &[]);
    assert_eq!(answer.text().await.unwrap(), "ok");
}

/// A fake global whose `fetch` counts its calls, with `Request` given by `request_src`.
fn fake_global(request_src: &str) -> (JsValue, Function) {
    let make = Function::new_with_args(
        "",
        &format!(
            "const g = {{ calls: 0, Request: {request_src} }};
             g.fetch = (x) => {{ g.calls++; return Promise.resolve('sent'); }};
             return g;"
        ),
    );
    let global = make.call0(&JsValue::UNDEFINED).unwrap();
    let read = Function::new_with_args("g", "return g.calls");
    (global, read)
}

fn calls(global: &JsValue, read: &Function) -> f64 {
    read.call1(&JsValue::UNDEFINED, global)
        .unwrap()
        .as_f64()
        .unwrap()
}

fn credentialed_request() -> JsValue {
    Function::new_no_args("return {headers: new Headers({'x-api-key': 'k'})}")
        .call0(&JsValue::UNDEFINED)
        .unwrap()
}

#[wasm_bindgen_test]
async fn a_guard_that_cannot_be_installed_is_an_error_and_sends_nothing() {
    let (global, read) = fake_global("function(){}");
    Function::new_with_args("g", "Object.freeze(g)")
        .call1(&JsValue::UNDEFINED, &global)
        .unwrap();
    assert!(redirect_guard::wrap(&global).is_err());
    assert_eq!(calls(&global, &read), 0.0);
}

#[wasm_bindgen_test]
async fn a_credentialed_request_that_cannot_be_protected_is_rejected_unsent() {
    let (global, read) = fake_global("function(){ throw new Error('no Request') }");
    redirect_guard::wrap(&global).expect("installs");
    let fetch: Function = Reflect::get(&global, &"fetch".into())
        .unwrap()
        .unchecked_into();
    let sent: Promise = fetch
        .call1(&global, &credentialed_request())
        .unwrap()
        .unchecked_into();
    assert!(
        JsFuture::from(sent).await.is_err(),
        "construction failure rejects"
    );
    assert_eq!(
        calls(&global, &read),
        0.0,
        "the original request was not sent"
    );
}

#[wasm_bindgen_test]
async fn a_json_post_keeps_its_body_under_the_guard_and_a_302_does_not_forward_the_key() {
    let bodies: Rc<RefCell<Vec<String>>> = Rc::default();
    let seen: Rc<RefCell<Vec<Option<String>>>> = Rc::default();
    let (b, k) = (bodies.clone(), seen.clone());
    let (target, target_port, _h1) = server(move |req, res| {
        let headers = Reflect::get(&req, &"headers".into()).unwrap();
        k.borrow_mut().push(
            Reflect::get(&headers, &"x-api-key".into())
                .unwrap()
                .as_string(),
        );
        call(&res, "end", &["{}".into()]);
    })
    .await;
    let location = format!("http://127.0.0.1:{target_port}/stolen");
    let (origin, origin_port, _h2) = server(move |req, res| {
        let method = Reflect::get(&req, &"url".into())
            .unwrap()
            .as_string()
            .unwrap();
        if method.ends_with("/echo") {
            let b = b.clone();
            let res2 = res.clone();
            let on_data: Closure<dyn FnMut(JsValue)> = Closure::new(move |chunk: JsValue| {
                b.borrow_mut().push(chunk.as_string().unwrap_or_default());
                call(&res2, "end", &["ok".into()]);
            });
            call(&req, "setEncoding", &["utf8".into()]);
            call(&req, "once", &["data".into(), on_data.as_ref().clone()]);
            on_data.forget();
        } else {
            let headers = Object::new();
            Reflect::set(&headers, &"location".into(), &location.clone().into()).unwrap();
            call(&res, "writeHead", &[302.into(), headers.into()]);
            call(&res, "end", &[]);
        }
    })
    .await;
    let client = credentialed_http(Duration::from_secs(5)).build().unwrap();
    let echoed = client
        .post(format!("http://127.0.0.1:{origin_port}/echo"))
        .header("x-api-key", "sk-secret-123")
        .json(&serde_json::json!({"model": "m"}))
        .send()
        .await
        .expect("answered");
    let redirected = client
        .post(format!("http://127.0.0.1:{origin_port}/v1/chat"))
        .header("x-api-key", "sk-secret-123")
        .json(&serde_json::json!({"model": "m"}))
        .send()
        .await;
    let _ = call(&origin, "close", &[]);
    let _ = call(&target, "close", &[]);
    assert_eq!(echoed.text().await.unwrap(), "ok");
    assert_eq!(bodies.borrow().as_slice(), [r#"{"model":"m"}"#]);
    assert!(redirected.is_err());
    assert!(
        seen.borrow().is_empty(),
        "key forwarded: {:?}",
        seen.borrow()
    );
}

async fn import_module(specifier: &str) -> JsValue {
    let loader = Function::new_with_args("specifier", "return import(specifier)");
    let promise: Promise = loader
        .call1(&JsValue::UNDEFINED, &specifier.into())
        .unwrap()
        .unchecked_into();
    JsFuture::from(promise).await.unwrap()
}

fn call(object: &JsValue, name: &str, args: &[JsValue]) -> JsValue {
    let function: Function = Reflect::get(object, &name.into()).unwrap().unchecked_into();
    match args {
        [] => function.call0(object).unwrap(),
        [a] => function.call1(object, a).unwrap(),
        [a, b] => function.call2(object, a, b).unwrap(),
        _ => unreachable!(),
    }
}

async fn server(on_request: impl Fn(JsValue, JsValue) + 'static) -> (JsValue, u16, Handler) {
    let http = import_module("node:http").await;
    let handler: Handler = Closure::wrap(Box::new(move |req: JsValue, res: JsValue| {
        on_request(req, res);
    }) as Box<dyn FnMut(JsValue, JsValue)>);
    let server = call(
        &http,
        "createServer",
        &[handler.as_ref().unchecked_ref::<Function>().clone().into()],
    );
    let listening = Promise::new(&mut |resolve, _reject| {
        let function: Function = Reflect::get(&server, &"listen".into())
            .unwrap()
            .unchecked_into();
        function
            .call3(&server, &0.into(), &"127.0.0.1".into(), &resolve)
            .unwrap();
    });
    JsFuture::from(listening).await.unwrap();
    let address = call(&server, "address", &[]);
    let port = Reflect::get(&address, &"port".into())
        .unwrap()
        .as_f64()
        .unwrap() as u16;
    (server, port, handler)
}
