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

// ../../ad4m-ldk/js/lib/imports.js
import {
  agentDid,
  agentSigningKeyId,
  agentSign,
  agentSignStringHex,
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

// ../../ad4m-ldk/js/lib/defineLanguage.js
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
  if (spec.handleHolochainSignal) {
    out.handleHolochainSignal = spec.handleHolochainSignal.bind(spec);
  }
  return out;
}

// index.ts
var PROXY_URL = "https://bootstrap-store-gateway.perspect3vism.workers.dev/";
var language = defineLanguage({
  name: "centralized-file-store",
  version: "0.1.0",
  async init() {
  },
  async teardown() {
  },
  interactions() {
    return [];
  },
  expression: {
    async create(fileData) {
      try {
        if (typeof fileData === "string") {
          fileData = JSON.parse(fileData);
        }
      } catch (_e) {
      }
      const data_uncompressed = Uint8Array.from(
        Buffer.from(fileData.data_base64, "base64")
      );
      const fileMetadata = {
        name: fileData.name,
        size: data_uncompressed.length,
        file_type: fileData.file_type,
        data_base64: fileData.data_base64
      };
      const address = hash(JSON.stringify(fileMetadata));
      const expression = agentCreateSignedExpression(fileMetadata);
      const postData = {
        key: address,
        value: JSON.stringify(expression)
      };
      try {
        const postResult = await mod_default.post(PROXY_URL, postData);
        if (postResult.status != 200) {
          console.error("Upload file data gets error: ", postResult);
        }
      } catch (e) {
        if (e?.response?.status === 400 && e?.response?.data === "Key already exists") {
          console.log("File already exists at key:", address, "\u2014 reusing existing upload");
        } else {
          throw e;
        }
      }
      return address;
    },
    async get(address) {
      const cid = address.toString();
      let presignedUrl;
      try {
        const getPresignedUrl = await mod_default.get(PROXY_URL + `?key=${cid}`);
        presignedUrl = getPresignedUrl.data.url;
      } catch (e) {
        console.error("Get File failed at getting presigned url", e);
        return null;
      }
      let object;
      try {
        const getObject = await mod_default.get(presignedUrl);
        object = getObject.data;
      } catch (e) {
        console.error("Get meta information failed at getting meta information", e);
        return null;
      }
      return object;
    }
  }
});
var {
  name,
  version,
  init,
  teardown,
  interactions,
  expressionGet,
  expressionCreate
} = language;
export {
  expressionCreate,
  expressionGet,
  init,
  interactions,
  name,
  teardown,
  version
};
