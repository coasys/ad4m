import {
    perspective_diff_received, sync_state_changed, telepresence_signal_received,
    register_holochain_signal_handler, ad4m_signal_emitted,
    language_storage_directory, language_address, language_settings,
    op_language_storage_read, op_language_storage_write,
    language_kv_get, language_kv_put, language_kv_delete, language_kv_list
} from 'ext:core/ops';

((globalThis) => {
    globalThis.LANGUAGE_CONTROLLER = {
        perspectiveDiffReceived: (diff, language_address) => {
            return perspective_diff_received(diff, language_address);
        },
        syncStateChanged: (syncState, language_address) => {
            return sync_state_changed(syncState, language_address);
        },
        telepresenceSignalReceived: (signal, language_address, recipientDid) => {
            return telepresence_signal_received(signal, language_address, recipientDid);
        },
        ad4mSignalEmitted: (signal, language_address) => {
            return ad4m_signal_emitted(signal, language_address);
        },
        registerHolochainSignalHandler: (cellIdKey, language_address) => {
            return register_holochain_signal_handler(cellIdKey, language_address);
        },
        // Language context ops - used by ad4m:host via LANGUAGE_CONTROLLER
        languageStorageDirectory: () => {
            return language_storage_directory();
        },
        languageAddress: () => {
            return language_address();
        },
        languageSettings: () => {
            return language_settings();
        },
        // The calling language's storage files, sealed by the host. The bootstrap
        // exposes them as readStorageFile / writeStorageFile. A write replaces the
        // file atomically.
        languageStorageRead: (path) => {
            return op_language_storage_read(path);
        },
        languageStorageWrite: (path, content) => {
            return op_language_storage_write(path, content);
        },
        // The language's key-value store (language_kv.rs): one SQLite file per language.
        storageGet: (key) => language_kv_get(wellFormed("storageGet", "key", key)),
        storagePut: (key, value) => language_kv_put(
            wellFormed("storagePut", "key", key),
            wellFormed("storagePut", "value", value),
        ),
        storageDelete: (key) => language_kv_delete(wellFormed("storageDelete", "key", key)),
        storageListKeys: (prefix) => language_kv_list(wellFormed("storageListKeys", "prefix", prefix)),
    };

    // The ops take UTF-8: the conversion turns a lone surrogate into U+FFFD, so two
    // different strings would become one key or one value. Refuse them instead.
    function wellFormed(method, name, s) {
        if (typeof s === "string" && !s.isWellFormed()) {
            throw new TypeError(`${method}: the ${name} is not well-formed UTF-16 (it has a lone surrogate)`);
        }
        return s;
    }
  })(globalThis);
