import { computed, onScopeDispose, shallowRef, watch } from "vue";
import { Ad4mClient, PerspectiveProxy } from "@coasys/ad4m";
import { useLive } from "./useLive";

type UUID = string;

/**
 * The agent's perspectives, read from the client's mirror: the executor's
 * `perspective-added`, `-updated` and `-removed` events change the list, a reconnect
 * reloads it. Calls with one client share the list and its proxies; two clients share
 * nothing. Link callbacks fire for every perspective listed.
 */
export function usePerspectives(client: Ad4mClient) {
  const snapshot = useLive(client.perspective.all());
  const perspectives = shallowRef<{ [x: UUID]: PerspectiveProxy }>({});
  const onAddedLinkCbs: Function[] = [];
  const onRemovedLinkCbs: Function[] = [];
  /** Per listed proxy, what releases this call's link listeners. The proxy is shared. */
  const listening = new Map<PerspectiveProxy, (() => void)[]>();

  const addListeners = (p: PerspectiveProxy) => [
    p.on("link-added", ({ link }) => {
      onAddedLinkCbs.forEach((cb) => {
        cb(p, link);
      });
    }),

    p.on("link-removed", ({ link }) => {
      onRemovedLinkCbs.forEach((cb) => {
        cb(p, link);
      });
    }),

    // An update replaces a link: the old one leaves, the new one arrives.
    p.on("link-updated", ({ oldLink, newLink }) => {
      onRemovedLinkCbs.forEach((cb) => cb(p, oldLink));
      onAddedLinkCbs.forEach((cb) => cb(p, newLink));
    }),
  ];

  /** Releases the listeners of every proxy that is not in `keep`. */
  function releaseAllBut(keep: Set<PerspectiveProxy>) {
    for (const [p, releases] of listening) {
      if (keep.has(p)) continue;
      releases.forEach((release) => release());
      listening.delete(p);
    }
  }

  watch(
    () => snapshot.value.value,
    (listed) => {
      if (!listed) return;
      releaseAllBut(new Set(listed));
      for (const p of listed) if (!listening.has(p)) listening.set(p, addListeners(p));
      perspectives.value = Object.fromEntries(listed.map((p) => [p.uuid, p]));
    },
    { immediate: true }
  );

  // The listeners go with the calling effect scope.
  onScopeDispose(() => releaseAllBut(new Set()));

  const neighbourhoods = computed(() =>
    Object.fromEntries(Object.entries(perspectives.value).filter(([, p]) => p.sharedUrl))
  );

  function onLinkAdded(cb: Function) {
    onAddedLinkCbs.push(cb);
  }

  function onLinkRemoved(cb: Function) {
    onRemovedLinkCbs.push(cb);
  }

  return { perspectives, neighbourhoods, onLinkAdded, onLinkRemoved };
}
