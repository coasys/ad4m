//! A credentialed request on wasm32 refuses a redirect: reqwest's fetch backend has no
//! redirect policy, so `credentialed_http` installs a guard on the global `fetch` that
//! makes a request carrying `x-api-key` / `Authorization` `redirect: 'error'`. A 302 to
//! another host is rejected, and that host never sees the key.
#![cfg(target_arch = "wasm32")]

use js_sys::{Function, Object, Promise, Reflect};
use rust_executor::ai_service::providers::http::credentialed_http;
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
