import { useEffect, useMemo, useRef } from "react";
import { Ad4mClient, PerspectiveProxy } from "@coasys/ad4m";
import { useLive } from "./useLive";

type UUID = string;

/**
 * The agent's perspectives, read from the client's mirror: the executor's
 * `perspective-added`, `-updated` and `-removed` events change the list and re-render, a
 * reconnect reloads it. Hooks with one client share the list and its proxies; two clients
 * share nothing. Link callbacks fire for every perspective listed.
 */
export function usePerspectives(client: Ad4mClient) {
    const listed = useLive(useMemo(() => client.perspective.all(), [client]))?.value;
    const perspectives = useMemo<{ [x: UUID]: PerspectiveProxy }>(
        () => Object.fromEntries((listed ?? []).map((p) => [p.uuid, p])),
        [listed]
    );
    const onAddedLinkCbs = useRef<Function[]>([]);
    const onRemovedLinkCbs = useRef<Function[]>([]);
    /** Per listed proxy, what releases this hook's link listeners. The proxy is shared. */
    const listening = useRef(new Map<PerspectiveProxy, (() => void)[]>());

    const addListeners = (p: PerspectiveProxy) => [
        p.on("link-added", ({ link }) => {
            onAddedLinkCbs.current.forEach((cb) => {
                cb(p, link);
            });
        }),

        p.on("link-removed", ({ link }) => {
            onRemovedLinkCbs.current.forEach((cb) => {
                cb(p, link);
            });
        }),

        // An update replaces a link: the old one leaves, the new one arrives.
        p.on("link-updated", ({ oldLink, newLink }) => {
            onRemovedLinkCbs.current.forEach((cb) => cb(p, oldLink));
            onAddedLinkCbs.current.forEach((cb) => cb(p, newLink));
        }),
    ];

    /** Releases the listeners of every proxy that is not in `keep`. */
    const releaseAllBut = (keep: Set<PerspectiveProxy>) => {
        for (const [p, releases] of listening.current) {
            if (keep.has(p)) continue;
            releases.forEach((release) => release());
            listening.current.delete(p);
        }
    };

    useEffect(() => {
        releaseAllBut(new Set(listed));
        for (const p of listed ?? []) if (!listening.current.has(p)) listening.current.set(p, addListeners(p));
    }, [listed]);

    // The listeners go with the component.
    useEffect(() => () => releaseAllBut(new Set()), []);

    const neighbourhoods = useMemo(
        () => Object.fromEntries(Object.entries(perspectives).filter(([, p]) => p.sharedUrl)),
        [perspectives]
    );

    function onLinkAdded(cb: Function) {
        onAddedLinkCbs.current.push(cb);
    }

    function onLinkRemoved(cb: Function) {
        onRemovedLinkCbs.current.push(cb);
    }

    return { perspectives, neighbourhoods, onLinkAdded, onLinkRemoved };
}
