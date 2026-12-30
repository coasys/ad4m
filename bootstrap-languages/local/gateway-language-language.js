// ad4m-universe: local
var __defProp = Object.defineProperty;
var __getOwnPropNames = Object.getOwnPropertyNames;
var __esm = (fn, res) => function __init() {
  return fn && (res = (0, fn[__getOwnPropNames(fn)[0]])(fn = 0)), res;
};
var __export = (target, all) => {
  for (var name2 in all)
    __defProp(target, name2, { get: all[name2], enumerable: true });
};

// ../../ad4m-ldk/js/lib/imports.js
var imports_exports = {};
__export(imports_exports, {
  agentCreateSignedExpression: () => agentCreateSignedExpression,
  agentCreateSignedExpressionForUser: () => agentCreateSignedExpressionForUser,
  agentDid: () => agentDid,
  agentDidForUser: () => agentDidForUser,
  agentGetAllLocalUserDids: () => agentGetAllLocalUserDids,
  agentOpenSealed: () => agentOpenSealed,
  agentSign: () => agentSign,
  agentSignStringHex: () => agentSignStringHex,
  agentSigningKeyId: () => agentSigningKeyId,
  emitPerspectiveDiff: () => emitPerspectiveDiff,
  emitSignal: () => emitSignal,
  emitSyncStateChange: () => emitSyncStateChange,
  emitTelepresenceSignal: () => emitTelepresenceSignal,
  hash: () => hash,
  holochainCall: () => holochainCall,
  holochainCallAsync: () => holochainCallAsync,
  holochainRegisterDnas: () => holochainRegisterDnas,
  httpFetch: () => httpFetch,
  languageAddress: () => languageAddress,
  languageSettings: () => languageSettings,
  languageStorageDirectory: () => languageStorageDirectory,
  readStorageFile: () => readStorageFile,
  storageDelete: () => storageDelete,
  storageGet: () => storageGet,
  storageListKeys: () => storageListKeys,
  storagePut: () => storagePut,
  writeStorageFile: () => writeStorageFile
});
import {
  agentDid,
  agentSigningKeyId,
  agentSign,
  agentSignStringHex,
  agentOpenSealed,
  agentCreateSignedExpression,
  agentGetAllLocalUserDids,
  agentCreateSignedExpressionForUser,
  agentDidForUser,
  holochainRegisterDnas,
  holochainCall,
  holochainCallAsync,
  httpFetch,
  hash,
  languageStorageDirectory,
  languageAddress,
  languageSettings,
  emitPerspectiveDiff,
  emitSyncStateChange,
  emitTelepresenceSignal,
  emitSignal,
  storageGet,
  storagePut,
  storageDelete,
  storageListKeys,
  readStorageFile,
  writeStorageFile
} from "ad4m:host";
var init_imports = __esm({
  "../../ad4m-ldk/js/lib/imports.js"() {
  }
});

// ../../ad4m-ldk/js/lib/index.js
init_imports();

// ../../ad4m-ldk/js/lib/defineLanguage.js
function isInteractionCommand(action) {
  if (!action || typeof action !== "object")
    return false;
  const kind = action.action;
  return kind === "interact";
}
function resolveMountInteractionSources(shape, languageAddress2) {
  const sub = (v) => typeof v === "string" && v.includes("{language}") ? v.replaceAll("{language}", languageAddress2) : v;
  const actions = (list) => Array.isArray(list) ? list.map((a) => isInteractionCommand(a) ? { ...a, source: sub(a.source), target: sub(a.target) } : a) : list;
  const s = shape;
  if (!s || typeof s !== "object")
    return shape;
  return {
    ...s,
    ...s.constructor_actions && { constructor_actions: actions(s.constructor_actions) },
    ...s.destructor_actions && { destructor_actions: actions(s.destructor_actions) },
    ...Array.isArray(s.properties) && {
      properties: s.properties.map((p) => p && typeof p === "object" ? {
        ...p,
        ...p.setter && { setter: actions(p.setter) },
        ...p.adder && { adder: actions(p.adder) },
        ...p.remover && { remover: actions(p.remover) }
      } : p)
    }
  };
}
function textHasLanguage(value) {
  return typeof value === "string" && value.includes("{language}");
}
function actionHasLanguage(action) {
  if (!isInteractionCommand(action))
    return false;
  return textHasLanguage(action.source) || textHasLanguage(action.target);
}
function listHasLanguage(list) {
  return Array.isArray(list) && list.some(actionHasLanguage);
}
function usesLanguagePlaceholder(shape) {
  const s = shape;
  if (listHasLanguage(s.constructor_actions) || listHasLanguage(s.destructor_actions))
    return true;
  if (!Array.isArray(s.properties))
    return false;
  return s.properties.some((p) => {
    if (!p || typeof p !== "object")
      return false;
    const prop = p;
    return listHasLanguage(prop.setter) || listHasLanguage(prop.adder) || listHasLanguage(prop.remover);
  });
}
function derivedMountShapeUri(targetClass) {
  const schemePos = targetClass.indexOf("://");
  let namespace;
  if (schemePos !== -1) {
    const after = targetClass.slice(schemePos + 3);
    if (!after.includes("/") && !after.includes("#")) {
      namespace = targetClass.slice(0, schemePos + 3);
    }
  }
  if (namespace === void 0) {
    const hashPos = targetClass.lastIndexOf("#");
    if (hashPos !== -1)
      namespace = targetClass.slice(0, hashPos + 1);
  }
  if (namespace === void 0 && schemePos !== -1) {
    const after = targetClass.slice(schemePos + 3);
    const lastSlash = after.lastIndexOf("/");
    if (lastSlash !== -1)
      namespace = targetClass.slice(0, schemePos + 3 + lastSlash + 1);
  }
  if (namespace === void 0)
    return void 0;
  const localAt = Math.max(targetClass.lastIndexOf("#"), targetClass.lastIndexOf(":"), targetClass.lastIndexOf("/"));
  const local = localAt < 0 ? targetClass : targetClass.slice(localAt + 1);
  if (!local)
    return void 0;
  return `${namespace}${local}Shape`;
}
function defineLanguage(spec) {
  const out = {
    name: spec.name,
    version: spec.version,
    init: spec.init.bind(spec)
  };
  if (typeof spec.isPublic === "boolean") {
    const v = spec.isPublic;
    out.isPublic = () => v;
  }
  if (spec.teardown)
    out.teardown = spec.teardown.bind(spec);
  if (spec.interactions)
    out.interactions = spec.interactions.bind(spec);
  if (spec.expression) {
    const e = spec.expression;
    if (e.get)
      out.expressionGet = e.get.bind(e);
    if (e.create)
      out.expressionCreate = e.create.bind(e);
    if (e.addressOf)
      out.expressionAddressOf = e.addressOf.bind(e);
    if (e.isImmutable)
      out.isImmutableExpression = e.isImmutable.bind(e);
    if (e.icon)
      out.expressionIcon = e.icon.bind(e);
    if (e.constructorIcon)
      out.expressionConstructorIcon = e.constructorIcon.bind(e);
  }
  if (spec.languageSource) {
    out.languageGetSource = spec.languageSource.getSource.bind(spec.languageSource);
  }
  if (spec.commit) {
    out.perspectiveCommit = spec.commit.commit.bind(spec.commit);
  }
  if (spec.sync) {
    const s = spec.sync;
    out.perspectiveSyncSync = s.sync.bind(s);
    out.perspectiveSyncRender = s.render.bind(s);
    out.perspectiveSyncCurrentRevision = s.currentRevision.bind(s);
    if (s.missing)
      out.perspectiveSyncMissing = s.missing.bind(s);
    if (s.status)
      out.perspectiveSyncStatus = s.status.bind(s);
  }
  if (spec.query) {
    out.perspectiveQuerySupportedKinds = spec.query.supportedKinds.bind(spec.query);
    out.perspectiveQueryRun = spec.query.run.bind(spec.query);
  }
  if (spec.peers) {
    out.peersSetLocal = spec.peers.setLocal.bind(spec.peers);
    out.peersRemote = spec.peers.remote.bind(spec.peers);
  }
  if (spec.telepresence) {
    const t = spec.telepresence;
    if (t.setOnlineStatus)
      out.telepresenceSetOnlineStatus = t.setOnlineStatus.bind(t);
    if (t.getOnlineAgents)
      out.telepresenceGetOnlineAgents = t.getOnlineAgents.bind(t);
    if (t.sendSignal)
      out.telepresenceSendSignal = t.sendSignal.bind(t);
    if (t.sendBroadcast)
      out.telepresenceSendBroadcast = t.sendBroadcast.bind(t);
    if (t.registerSignalCallback)
      out.telepresenceRegisterSignalCallback = t.registerSignalCallback.bind(t);
  }
  if (spec.identity) {
    const i = spec.identity;
    out.identityLog = i.log.bind(i);
    out.identityHead = i.head.bind(i);
    out.identityAppend = i.append.bind(i);
    out.identityKeyOwner = i.keyOwner.bind(i);
    out.identityPowParams = i.powParams.bind(i);
    out.identityAttachNote = i.attachNote.bind(i);
    out.identityPutAgent = i.putAgent.bind(i);
    out.identityOpenOffer = i.openOffer.bind(i);
    out.identityListOffers = i.listOffers.bind(i);
    out.identityCancelOffer = i.cancelOffer.bind(i);
    out.identityClaimOffer = i.claimOffer.bind(i);
    out.identityOfferState = i.offerState.bind(i);
    out.identityInboxPut = i.inboxPut.bind(i);
    out.identityInboxList = i.inboxList.bind(i);
    out.identityInboxAck = i.inboxAck.bind(i);
    out.identityGetRecord = i.getRecord.bind(i);
    out.identityPutRecord = i.putRecord.bind(i);
    out.identityPostRequest = i.postRequest.bind(i);
    out.identityListRequests = i.listRequests.bind(i);
    out.identityDeleteRequest = i.deleteRequest.bind(i);
  }
  if (spec.token) {
    const t = spec.token;
    out.tokenAssets = t.assets.bind(t);
    out.tokenBalance = t.balance.bind(t);
    out.tokenSend = t.send.bind(t);
    out.tokenReceived = t.received.bind(t);
    out.tokenOnTransfer = t.onTransfer.bind(t);
  }
  if (spec.handleHolochainSignal) {
    out.handleHolochainSignal = spec.handleHolochainSignal.bind(spec);
  }
  if (spec.mount) {
    const m = spec.mount;
    if ("classes" in m) {
      const resolveAddress = async () => {
        const la = m.languageAddress;
        if (typeof la === "function")
          return la.call(m);
        if (la)
          return la;
        const { languageAddress: languageAddress2 } = await Promise.resolve().then(() => (init_imports(), imports_exports));
        return languageAddress2();
      };
      out.mountShapes = async () => {
        const version2 = typeof m.version === "function" ? await m.version() : m.version;
        const shapes = [];
        const declaredToDerived = /* @__PURE__ */ new Map();
        let address;
        for (const cls of m.classes) {
          const gen = cls.generateSHACL?.();
          if (!gen?.shape?.toJSON) {
            throw new Error(`mount class ${cls.className ?? cls.name} has no generateSHACL() \u2014 decorate it with @Model (from "@coasys/ad4m/model") or provide one`);
          }
          const name2 = gen.name ?? cls.className ?? cls.name;
          const shape = gen.shape.toJSON();
          const declared = shape.node_shape_uri;
          const targetClass = shape.target_class;
          delete shape.node_shape_uri;
          if (typeof declared === "string" && typeof targetClass === "string") {
            const derived = derivedMountShapeUri(targetClass);
            if (derived)
              declaredToDerived.set(declared, derived);
          }
          if (usesLanguagePlaceholder(shape) && address === void 0) {
            address = await resolveAddress();
          }
          shapes.push({
            name: name2,
            shape: address === void 0 ? shape : resolveMountInteractionSources(shape, address)
          });
        }
        for (const entry of shapes) {
          const shape = entry.shape;
          if (!Array.isArray(shape.parent_shapes))
            continue;
          shape.parent_shapes = shape.parent_shapes.map((uri) => typeof uri === "string" && declaredToDerived.has(uri) ? declaredToDerived.get(uri) : uri);
        }
        return { version: version2, shapes };
      };
      out.mountSnapshot = m.snapshot.bind(m);
    } else {
      out.mountShapes = m.shapes.bind(m);
      out.mountSnapshot = m.snapshot.bind(m);
    }
  }
  return out;
}

// https://deno.land/x/url_join@1.0.0/mod.ts
var urlJoin = function(...args) {
  let input;
  if (typeof args[0] === "object") {
    input = args[0];
  } else {
    input = [].slice.call(args);
  }
  return normalize(input);
};
var normalize = (strArray) => {
  const resultArray = [];
  if (strArray.length === 0) {
    return "";
  }
  if (typeof strArray[0] !== "string") {
    throw new TypeError("Url must be a string. Received " + strArray[0]);
  }
  if (strArray[0].match(/^[^/:]+:\/*$/) && strArray.length > 1) {
    const first = strArray.shift();
    strArray[0] = first + strArray[0];
  }
  if (strArray[0].match(/^file:\/\/\//)) {
    strArray[0] = strArray[0].replace(/^([^/:]+):\/*/, "$1:///");
  } else {
    strArray[0] = strArray[0].replace(/^([^/:]+):\/*/, "$1://");
  }
  for (let i = 0; i < strArray.length; i++) {
    let component = strArray[i];
    if (typeof component !== "string") {
      throw new TypeError("Url must be a string. Received " + component);
    }
    if (component === "") {
      continue;
    }
    if (i > 0) {
      component = component.replace(/^[\/]+/, "");
    }
    if (i < strArray.length - 1) {
      component = component.replace(/[\/]+$/, "");
    } else {
      component = component.replace(/[\/]+$/, "/");
    }
    resultArray.push(component);
  }
  let str = resultArray.join("/");
  str = str.replace(/\/(\?|&|#[^!])/g, "$1");
  let parts = str.split("?");
  str = parts.shift() + (parts.length > 0 ? "?" : "") + parts.join("&");
  return str;
};

// https://deno.land/x/axiod@0.26.2/helpers.ts
var methods = [
  "get",
  "post",
  "put",
  "delete",
  "options",
  "head",
  "connect",
  "trace",
  "patch"
];
var addInterceptor = () => {
  const interceptor = {
    list: [],
    use: function(fulfilled, rejected) {
      const id = this.list.length;
      this.list.push({
        fulfilled,
        rejected
      });
      return id;
    },
    eject: function(index) {
      if (this.list[index]) {
        this.list[index] = null;
      }
    }
  };
  return interceptor;
};

// https://deno.land/x/axiod@0.26.2/mod.ts
function axiod(url, config) {
  if (typeof url === "string") {
    return axiod.request(Object.assign({}, axiod.defaults, { url }, config));
  }
  return axiod.request(Object.assign({}, axiod.defaults, url));
}
axiod.defaults = {
  url: "/",
  method: "get",
  timeout: 0,
  withCredentials: false,
  validateStatus: (status) => {
    return status >= 200 && status < 300;
  }
};
axiod.create = (config) => {
  const instance = axiod.bind({});
  instance.defaults = Object.assign({}, axiod.defaults, config);
  instance._request = request;
  instance.request = (options) => {
    return instance._request(Object.assign({}, instance.defaults, options));
  };
  instance.get = (url, config2) => {
    return instance.request(
      Object.assign({}, { url }, config2, { method: "get" })
    );
  };
  instance.post = (url, data, config2) => {
    return instance.request(
      Object.assign({}, { url }, config2, { method: "post", data })
    );
  };
  instance.put = (url, data, config2) => {
    return instance.request(
      Object.assign({}, { url }, config2, { method: "put", data })
    );
  };
  instance.delete = (url, data, config2) => {
    return instance.request(
      Object.assign({}, { url }, config2, { method: "delete", data })
    );
  };
  instance.options = (url, data, config2) => {
    return instance.request(
      Object.assign({}, { url }, config2, { method: "options", data })
    );
  };
  instance.head = (url, data, config2) => {
    return instance.request(
      Object.assign({}, { url }, config2, { method: "head", data })
    );
  };
  instance.connect = (url, data, config2) => {
    return instance.request(
      Object.assign({}, { url }, config2, { method: "connect", data })
    );
  };
  instance.trace = (url, data, config2) => {
    return instance.request(
      Object.assign({}, { url }, config2, { method: "trace", data })
    );
  };
  instance.patch = (url, data, config2) => {
    return instance.request(
      Object.assign({}, { url }, config2, { method: "patch", data })
    );
  };
  instance.interceptors = {
    request: addInterceptor(),
    response: addInterceptor()
  };
  instance.interceptors.request.list = [];
  instance.interceptors.response.list = [];
  return instance;
};
async function request(config) {
  if (this.interceptors.request.list.length > 0) {
    for (const interceptor of this.interceptors.request.list) {
      if (interceptor) {
        const { fulfilled } = interceptor;
        if (fulfilled && config) {
          config = await fulfilled(config);
        }
      }
    }
  }
  let {
    url = "/",
    baseURL,
    method,
    headers,
    params = {},
    data,
    timeout,
    withCredentials,
    auth,
    validateStatus,
    paramsSerializer,
    transformRequest,
    transformResponse,
    redirect,
    responseType = "json"
  } = config;
  if (baseURL) {
    url = urlJoin(baseURL, url);
  }
  if (method) {
    if (methods.indexOf(method.toLowerCase().trim()) === -1) {
      throw new Error(`Method ${method} is not supported`);
    } else {
      method = method.toLowerCase().trim();
    }
  } else {
    method = "get";
  }
  let _params = "";
  if (params) {
    if (paramsSerializer) {
      _params = paramsSerializer(params);
    } else {
      _params = Object.keys(params).map((key) => {
        return encodeURIComponent(key) + "=" + encodeURIComponent(params[key]);
      }).join("&");
    }
  }
  if (withCredentials) {
    if (auth?.username && auth?.password) {
      if (!headers) {
        headers = {};
      }
      headers["Authorization"] = "Basic " + btoa(unescape(encodeURIComponent(`${auth.username}:${auth.password}`)));
    }
  }
  const fetchRequestObject = {};
  if (method !== "get") {
    fetchRequestObject.method = method.toUpperCase();
  }
  if (_params) {
    url = urlJoin(url, `?${_params}`);
  }
  if (data && method !== "get") {
    if (transformRequest && Array.isArray(transformRequest) && transformRequest.length > 0) {
      for (var i = 0; i < (transformRequest || []).length; i++) {
        if (transformRequest && transformRequest[i]) {
          data = transformRequest[i](data, headers);
        }
      }
    }
    if (typeof data === "string" || data instanceof FormData || data instanceof URLSearchParams) {
      fetchRequestObject.body = data;
    } else {
      try {
        fetchRequestObject.body = JSON.stringify(data);
        if (!headers) {
          headers = {};
        }
        headers["Accept"] = "application/json";
        headers["Content-Type"] = "application/json";
      } catch (ex) {
      }
    }
  }
  if (headers) {
    const _headers = new Headers();
    Object.keys(headers).forEach((header) => {
      if (headers && headers[header]) {
        _headers.set(header, headers[header]);
      }
    });
    fetchRequestObject.headers = _headers;
  }
  const controller = new AbortController();
  fetchRequestObject.signal = controller.signal;
  let timeoutCounter = 0;
  if ((timeout || 0) > 0) {
    timeoutCounter = setTimeout(() => {
      timeoutCounter = 0;
      controller.abort();
    }, timeout);
  }
  if (redirect) {
    fetchRequestObject.redirect = redirect;
  }
  return fetch(url, fetchRequestObject).then(async (x) => {
    if (timeoutCounter) {
      clearTimeout(timeoutCounter);
    }
    const _status = x.status;
    const _statusText = x.statusText;
    let _data = null;
    try {
      const response2 = x.clone();
      if (responseType === "json") {
        _data = await response2.json();
      } else if (responseType === "text") {
        _data = await response2.text();
      } else if (responseType === "arraybuffer") {
        _data = await response2.arrayBuffer();
      } else if (responseType === "blob") {
        _data = await response2.blob();
      } else if (responseType === "stream") {
        _data = (await response2.blob()).stream();
      } else {
        _data = await response2.text();
      }
    } catch (ex) {
      _data = await x.clone().text();
    }
    if (transformResponse) {
      if (transformResponse && Array.isArray(transformResponse) && transformResponse.length > 0) {
        for (var i2 = 0; i2 < (transformResponse || []).length; i2++) {
          if (transformResponse && transformResponse[i2]) {
            _data = transformResponse[i2](_data);
          }
        }
      }
    }
    const _headers = x.headers;
    const _config = {
      url,
      baseURL,
      method,
      headers,
      params,
      data,
      timeout,
      withCredentials,
      auth,
      paramsSerializer,
      redirect,
      responseType
    };
    let isValidStatus = true;
    if (validateStatus) {
      isValidStatus = validateStatus(_status);
    } else {
      isValidStatus = _status >= 200 && _status <= 303;
    }
    let response = null;
    let error = null;
    if (isValidStatus) {
      response = {
        status: _status,
        statusText: _statusText,
        data: _data,
        headers: _headers,
        config: _config
      };
    } else {
      error = {
        response: {
          status: _status,
          statusText: _statusText,
          data: _data,
          headers: _headers
        },
        config: _config
      };
    }
    if (this.interceptors.response.list.length > 0) {
      for (const interceptor of this.interceptors.response.list) {
        if (interceptor) {
          const { fulfilled, rejected } = interceptor;
          if (fulfilled && response) {
            response = await fulfilled(response);
          }
          if (rejected && error) {
            error = await rejected(error);
          }
        }
      }
    }
    if (error) {
      return Promise.reject(error);
    }
    return Promise.resolve(response);
  });
}
axiod._request = request;
axiod.request = request;
axiod.get = (url, config) => {
  return axiod.request(
    Object.assign({}, { url }, config, { method: "get" })
  );
};
axiod.post = (url, data, config) => {
  return axiod.request(
    Object.assign({}, { url }, config, { method: "post", data })
  );
};
axiod.put = (url, data, config) => {
  return axiod.request(
    Object.assign({}, { url }, config, { method: "put", data })
  );
};
axiod.delete = (url, data, config) => {
  return axiod.request(
    Object.assign({}, { url }, config, { method: "delete", data })
  );
};
axiod.options = (url, data, config) => {
  return axiod.request(
    Object.assign({}, { url }, config, { method: "options", data })
  );
};
axiod.head = (url, data, config) => {
  return axiod.request(
    Object.assign({}, { url }, config, { method: "head", data })
  );
};
axiod.connect = (url, data, config) => {
  return axiod.request(
    Object.assign({}, { url }, config, { method: "connect", data })
  );
};
axiod.trace = (url, data, config) => {
  return axiod.request(
    Object.assign({}, { url }, config, { method: "trace", data })
  );
};
axiod.patch = (url, data, config) => {
  return axiod.request(
    Object.assign({}, { url }, config, { method: "patch", data })
  );
};
axiod.interceptors = {
  request: addInterceptor(),
  response: addInterceptor()
};
var mod_default = axiod;

// index.ts
var PROXY_URL = "http://127.0.0.1:8787";
var metaCache = /* @__PURE__ */ new Map();
async function store(key, value) {
  try {
    await mod_default.post(PROXY_URL, { key, value });
  } catch (e) {
    const data = e?.response?.data;
    if (e?.response?.status == 400 && typeof data === "string" && data.includes("Key already exists"))
      return;
    console.error(`[Cloudflare-based Language Language]: storing ${key} failed:`, data ?? e);
    throw e;
  }
}
var lang = defineLanguage({
  name: "languages",
  version: "0.1.0",
  async init() {
  },
  teardown() {
  },
  interactions(_address) {
    return [];
  },
  expression: {
    async create(language) {
      const computed = hash(language.bundle.toString());
      if (computed != language.meta.address)
        throw new Error(
          `Language Persistence: Can't store language. Address stated in meta differs from actual file
Wanted: ${language.meta.address}
Got: ${computed}`
        );
      const expression = agentCreateSignedExpression(language.meta);
      await store(computed, language.bundle.toString());
      await store(`meta-${computed}`, JSON.stringify(expression));
      return computed;
    },
    async get(address) {
      if (address.substring(0, 2) != "Qm" && address.substring(0, 4) != "bafk") {
        console.error("LanguageLanguage.get(): The address is not a valid hash");
        return null;
      }
      if (metaCache.has(address))
        return metaCache.get(address);
      const metaDataKey = `meta-${address}`;
      let presignedUrl;
      try {
        const getPresignedUrl = await mod_default.get(PROXY_URL + `?key=${metaDataKey}`);
        presignedUrl = getPresignedUrl.data.url;
      } catch (e) {
        console.error("Get meta information failed at getting presigned url", address);
        return null;
      }
      let metaObject;
      try {
        const getMetaObject = await mod_default.get(presignedUrl);
        metaObject = getMetaObject.data;
      } catch (e) {
        console.error("Get meta information failed at getting meta information", presignedUrl);
        return null;
      }
      if (metaObject)
        metaCache.set(address, metaObject);
      return metaObject;
    }
  },
  languageSource: {
    async getSource(address) {
      if (address.substring(0, 2) != "Qm" && address.substring(0, 4) != "bafk") {
        console.error("LanguageLanguage.getLanguageSource(): The address is not a valid hash");
        return "";
      }
      const cid = address.toString();
      let presignedUrl;
      try {
        const getPresignedUrl = await mod_default.get(PROXY_URL + `?key=${cid}`);
        presignedUrl = getPresignedUrl.data.url;
      } catch (e) {
        console.error("Get language source failed at getting presigned url", address);
        throw e;
      }
      let languageSource;
      try {
        const getLanguageSource = await mod_default.get(presignedUrl);
        languageSource = getLanguageSource.data;
      } catch (e) {
        console.error("Get language source failed at getting language source", address);
        throw e;
      }
      return languageSource;
    }
  }
});
var language_language_default = lang;
var {
  name,
  version,
  init,
  teardown,
  interactions,
  expressionCreate,
  expressionGet,
  languageGetSource
} = lang;
export {
  language_language_default as default,
  expressionCreate,
  expressionGet,
  init,
  interactions,
  languageGetSource,
  name,
  teardown,
  version
};
