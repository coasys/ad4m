#!/usr/bin/env python3
"""Unit tests of scripts/republish-space, with a fake WS-RPC connection: no executor, no
network, no third-party package. Run: python3 scripts/republish-space.test.py"""

import asyncio
import contextlib
import importlib.machinery
import importlib.util
import io
import json
import os
import sys
import tempfile
import types
import unittest
from argparse import Namespace

# The script needs `websockets` only to open a connection; the fake below opens none.
sys.dont_write_bytecode = True  # no __pycache__ beside the script
sys.modules.setdefault("websockets", types.ModuleType("websockets"))
_path = os.path.join(os.path.dirname(os.path.abspath(__file__)), "republish-space")
_loader = importlib.machinery.SourceFileLoader("republish_space", _path)
rs = importlib.util.module_from_spec(importlib.util.spec_from_loader("republish_space", _loader))
_loader.exec_module(rs)

OLD, NEW, OTHER, PDIFF = "QmOldServerLink", "QmNewServerLink", "QmOtherServerLink", "QmPDiffSync"
ME = "did:key:alice"


def server_link(address):
    return {"address": address, "possibleTemplateParams": ["SERVER_URL", "UID"]}


def link(n, status="SHARED", verdict="valid"):
    return {"author": ME, "timestamp": f"2026-01-01T00:00:{n:02d}Z",
            "data": {"source": "ad4m://self", "predicate": "p", "target": f"literal://{n}"},
            "proof": {"key": "k", "signature": f"sig{n}", "valid": True},
            "status": status, "verdict": {"kind": verdict}}


class FakeRpc:
    """Answers the calls of the script as an executor does for a managed agent, from
    `perspectives` (uuid -> perspective with `links`) and `templates` (the executor's
    runtime.linkLanguageTemplates)."""

    def __init__(self, perspectives=None, templates=()):
        self.perspectives = perspectives or {}
        self.templates = list(templates)
        self.calls = []
        self.pending = {}

    async def __aenter__(self):
        return self

    async def __aexit__(self, *exc):
        pass

    async def send(self, op, params):
        req_id = object()
        self.pending[req_id] = (op, params)
        return req_id

    async def reply(self, op, req_id):
        return self.handle(*self.pending.pop(req_id))

    async def __call__(self, op, params=None):
        return self.handle(op, params or {})

    def handle(self, op, params):
        self.calls.append((op, params))
        if op in ("runtime.exportData", "runtime.importData"):  # a managed agent, not the operator
            raise rs.RpcError(op, {"code": 403, "message": "operator only"})
        if op == "runtime.linkLanguageTemplates":
            return self.templates
        if op == "language.meta":
            if params["address"] == "QmSourceLinkLanguage":
                return {"templateSourceLanguageAddress": OLD,
                        "templateAppliedParams": json.dumps({"SERVER_URL": "wss://s", "UID": "u1"})}
            return next((t for t in self.templates if t["address"] == params["address"]), {})
        if op == "agent.status":
            return {"did": ME}
        if op == "perspective.get":
            return self.perspectives.get(params["uuid"])
        if op == "perspective.all":
            return list(self.perspectives.values())
        if op == "perspective.queryLinks":
            assert params["includeUnverified"] is True
            return self.perspectives[params["uuid"]]["links"]
        if op == "perspective.create":
            self.perspectives["copy"] = {"uuid": "copy", "name": params["name"], "links": []}
            return {"uuid": "copy"}
        if op == "perspective.addLinkExpression":
            self.perspectives[params["uuid"]]["links"].append(
                {**params["link"], "status": params["status"], "verdict": {"kind": "valid"}})
            return None
        raise AssertionError(f"unexpected call {op}")

    def added(self):
        return [p for op, p in self.calls if op == "perspective.addLinkExpression"]


def run(coro):
    with contextlib.redirect_stderr(io.StringIO()), contextlib.redirect_stdout(io.StringIO()) as out:
        asyncio.run(coro)
    return out.getvalue()


class PickTemplate(unittest.TestCase):
    def setUp(self):
        self.dir = tempfile.TemporaryDirectory()
        self.addCleanup(self.dir.cleanup)
        self.old_seed = rs.SEED
        self.addCleanup(setattr, rs, "SEED", self.old_seed)

    def seed(self, *addresses):
        rs.SEED = os.path.join(self.dir.name, "seed.json")
        with open(rs.SEED, "w") as f:
            json.dump({"knownLinkLanguages": list(addresses)}, f)

    def pick(self, rpc, old, override=None):
        with contextlib.redirect_stderr(io.StringIO()):
            return asyncio.run(rs.pick_template(rpc, old, override))

    def test_picks_the_seed_template_when_the_executor_knows_old_and_new(self):
        self.seed(PDIFF, NEW)
        rpc = FakeRpc(templates=[{"address": PDIFF}, server_link(OLD), server_link(NEW)])
        self.assertEqual(self.pick(rpc, OLD), NEW)

    def test_refuses_a_source_already_on_the_seed_template_when_both_are_known(self):
        self.seed(PDIFF, NEW)
        rpc = FakeRpc(templates=[{"address": PDIFF}, server_link(OLD), server_link(NEW)])
        with self.assertRaises(SystemExit) as e:
            self.pick(rpc, NEW)
        self.assertIn("already uses the new template", str(e.exception))

    def test_refuses_an_ambiguous_seed_match_and_asks_for_template(self):
        self.seed(PDIFF, NEW, OTHER)
        rpc = FakeRpc(templates=[server_link(OLD), server_link(NEW), server_link(OTHER)])
        with self.assertRaises(SystemExit) as e:
            self.pick(rpc, OLD)
        self.assertIn("knows 2 server-link templates", str(e.exception))
        self.assertIn("--template", str(e.exception))

    def test_template_override_wins_over_an_ambiguous_seed(self):
        self.seed(PDIFF, NEW, OTHER)
        rpc = FakeRpc(templates=[server_link(OLD), server_link(NEW), server_link(OTHER)])
        self.assertEqual(self.pick(rpc, OLD, OTHER), OTHER)


class Copy(unittest.TestCase):
    def test_managed_copy_keeps_invalid_and_local_links_with_signed_fields_and_status(self):
        links = [link(1), link(2, verdict="invalid"), link(3, status="LOCAL")]
        rpc = FakeRpc({"src": {"uuid": "src", "links": links}})
        with contextlib.redirect_stderr(io.StringIO()):
            new_uuid, read, skipped, _how = asyncio.run(rs.copy_links(rpc, "src", "copy name", "/nonexistent/export.json"))
        self.assertEqual((new_uuid, read, skipped), ("copy", 3, 0))
        self.assertEqual(rpc.added(), [
            {"uuid": "copy", "status": l["status"],
             "link": {k: l[k] for k in ("author", "data", "proof", "timestamp")}} for l in links])


class Rerun(unittest.TestCase):
    def setUp(self):
        self.old_rpc = rs.Rpc
        self.addCleanup(setattr, rs, "Rpc", self.old_rpc)

    def fixture(self):
        source = {"uuid": "src", "name": "space", "sharedUrl": "neighbourhood://QmOld", "owners": [ME],
                  "neighbourhood": {"data": {"linkLanguage": "QmSourceLinkLanguage", "meta": {"links": []}}},
                  "links": [link(1), link(2), link(3, status="LOCAL")]}
        copy = {"uuid": "copy", "name": "space (republished from src)", "sharedUrl": "neighbourhood://QmNew",
                "links": [link(1)]}
        rpc = FakeRpc({"src": source, "copy": copy}, templates=[server_link(OLD), server_link(NEW)])
        rs.Rpc = lambda url, token: rpc
        return rpc

    def args(self, **kw):
        return Namespace(**{"url": "ws://x", "token": "t", "uuid": "src", "template": None, "dry_run": False,
                            "export_file": None, "verify_url": None, **kw})

    def test_rerun_adds_the_shared_links_the_source_got_since_the_last_run(self):
        rpc = self.fixture()
        out = run(rs.run(self.args()))
        self.assertEqual(out, "neighbourhood://QmOld neighbourhood://QmNew\n")
        self.assertEqual([p["link"]["data"]["target"] for p in rpc.added()], ["literal://2"])
        self.assertEqual(run(rs.run(self.args())), out)
        self.assertEqual(len(rpc.added()), 1, "a third run adds nothing")

    def test_rerun_with_dry_run_changes_nothing(self):
        rpc = self.fixture()
        run(rs.run(self.args(dry_run=True)))
        self.assertEqual(rpc.added(), [])


if __name__ == "__main__":
    unittest.main()
