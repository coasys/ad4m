// Unit tests of scripts/perf (record, check, report). Runner: Node's built-in test runner.
//   node --test 'scripts/perf/*.test.mjs'   (tests/js: pnpm run test-perf-unit)
// CI: the js-unit-tests job. The history is a local bare repository in a temp directory, never
// the real one: every command gets PERF_HISTORY_REPO, and CI is unset. store.test.mjs tests the
// git side (push races, an unreachable history).

import assert from "node:assert/strict";
import { spawnSync } from "node:child_process";
import fs from "node:fs";
import os from "node:os";
import path from "node:path";
import { after, describe, test } from "node:test";
import { fileURLToPath } from "node:url";

import { cleanGitEnv, evaluateRun, judge, limitsFor, loadThresholds, parseResults, verdicts } from "./lib.mjs";
import { renderReport, seriesOf } from "./report.mjs";

const HERE = path.dirname(fileURLToPath(import.meta.url));
const PERF = path.join(HERE, "perf.mjs");
const SHA = "0123456789abcdef0123456789abcdef01234567";
const SHA2 = "fedcba9876543210fedcba9876543210fedcba98";

const roots = [];
function tmp() {
  const d = fs.mkdtempSync(path.join(os.tmpdir(), "perf-test-"));
  roots.push(d);
  return d;
}
after(() => roots.forEach((d) => fs.rmSync(d, { recursive: true, force: true })));

// No CircleCI variables leak into the commands (CI=true would make the default repo writable).
const ENV = Object.fromEntries(
  Object.entries(process.env).filter(([k]) => !k.startsWith("CIRCLE") && !k.startsWith("PERF_") && k !== "WE_SHA" && k !== "CI"),
);

const jsonl = (text) => (text ?? "").split("\n").filter(Boolean).map((l) => JSON.parse(l));

const GIT_ENV = cleanGitEnv(process.env);

/** A fresh history: an empty bare repository, and the env that points the commands at it. */
function history(extra = {}) {
  const root = tmp();
  const bare = path.join(root, "history.git");
  spawnSync("git", ["init", "-q", "--bare", "-b", "main", bare], { env: GIT_ENV });
  const env = { ...ENV, PERF_HISTORY_REPO: bare, TMPDIR: root, ...extra };
  const read = (file) => {
    const r = spawnSync("git", ["-C", bare, "show", `main:nightly/${file}`], { encoding: "utf8", env: GIT_ENV });
    return r.status === 0 ? jsonl(r.stdout) : [];
  };
  return { env, records: (job = "j") => read(`${job}.jsonl`), checks: (job = "j") => read(`${job}.checks.jsonl`) };
}

function perf(args, env) {
  const r = spawnSync(process.execPath, [PERF, ...args], { encoding: "utf8", env });
  return { code: r.status, out: r.stdout, err: r.stderr };
}

function writeResults(dir, name, metrics) {
  const f = path.join(dir, name);
  fs.writeFileSync(f, JSON.stringify({ metrics }));
  return f;
}

/** Record `value` of metric m (lower is better) as run `id` at day `day`. */
function recordValue(h, id, day, value, { metric = "m.latency_ms", params, status, job = "j", unit = "ms" } = {}) {
  const f = writeResults(tmp(), "r.json", [{ metric, value, unit, better: "lower", ...(params ? { params } : {}) }]);
  const args = ["record", "--job", job, "--ad4m-sha", SHA, "--run-id", id, "--run-at", `2026-11-${String(day).padStart(2, "0")}T02:00:00Z`];
  if (status) args.push("--status", status);
  const r = perf([...args, f], h.env);
  assert.equal(r.code, 0, r.err);
  return r;
}

const check = (h, id, more = [], job = "j") => perf(["check", "--job", job, ...(id ? ["--run-id", id] : []), ...more], h.env);

describe("judge", () => {
  const rec = (value, better = "lower") => ({ job: "j", metric: "m", value, unit: "ms", better, params: {} });
  const limits = { factor: 1.5, min_delta: 0 };

  test("a value worse than 1.5x the median regresses; at 1.5x it does not", () => {
    assert.equal(judge(rec(151), [100, 100, 100], limits).regressed, true);
    assert.equal(judge(rec(150), [100, 100, 100], limits).regressed, false);
  });

  test("the median, not the mean, is the baseline", () => {
    // Mean 400, median 100: 140 is fine.
    assert.equal(judge(rec(140), [100, 100, 1000], limits).regressed, false);
    assert.equal(judge(rec(160), [90, 100, 1000], limits).median, 100);
  });

  test("higher is better: below median / factor regresses", () => {
    assert.equal(judge(rec(60, "higher"), [100, 100, 100], limits).regressed, true);
    assert.equal(judge(rec(70, "higher"), [100, 100, 100], limits).regressed, false);
  });

  test("min_delta keeps a small absolute change from failing", () => {
    assert.equal(judge(rec(40), [10, 10, 10], { factor: 1.5, min_delta: 50 }).regressed, false);
    assert.equal(judge(rec(70), [10, 10, 10], { factor: 1.5, min_delta: 50 }).regressed, true);
  });

  test("under 3 runs the factor rule reports only", () => {
    const j = judge(rec(1000), [100, 100], limits);
    assert.equal(j.reportOnly, true);
    assert.equal(j.regressed, false);
  });

  test("a ceiling or floor fails at any history, report-only or not", () => {
    const j = judge(rec(1000), [], { ...limits, ceiling: 500 });
    assert.equal(j.reportOnly, true);
    assert.equal(j.regressed, true);
    assert.match(j.reasons[0], /ceiling 500/);
    assert.equal(judge(rec(5, "higher"), [], { ...limits, floor: 10 }).regressed, true);
    assert.equal(judge(rec(500), [], { ...limits, ceiling: 500 }).regressed, false);
  });

  test("a zero median takes no factor rule", () => {
    assert.equal(judge(rec(3), [0, 0, 0], limits).regressed, false);
  });

  test("max_cv: a noisy baseline does not fail the factor rule; a ceiling still does", () => {
    // The cited join window. Its first three runs already vary (CV above 0.5), so the jump to 7.2 reports.
    const join = [1.29, 0.94, 0.38, 7.2, 3.6, 2.3, 4.2];
    const noisy = { factor: 1.5, min_delta: 1, max_cv: 0.5 };
    const jump = judge(rec(7.2), join.slice(0, 3), noisy);
    assert.ok(jump.cv > 0.5);
    assert.equal(jump.regressed, false);
    assert.equal(jump.reportOnly, true);
    assert.match(jump.report, /does not fail/);
    // The same jump with no max_cv is a regression: the field is what suppresses it.
    assert.equal(judge(rec(7.2), join.slice(0, 3), { factor: 1.5, min_delta: 1 }).regressed, true);
    // A calm baseline (CV near 0) still fails a jump.
    const calm = judge(rec(4), [1.2, 1.25, 1.1, 1.3, 1.15, 1.22, 1.18], noisy);
    assert.ok(calm.cv < 0.5);
    assert.equal(calm.regressed, true);
    assert.match(calm.reasons[0], /above the median/);
    // A ceiling fails at once, including when the factor hit would only have been reported.
    const capped = judge(rec(20), join, { ...noisy, ceiling: 5 });
    assert.equal(capped.regressed, true);
    assert.match(capped.reasons.join(" "), /ceiling 5/);
    assert.doesNotMatch(capped.reasons.join(" "), /median/);
  });
});

describe("thresholds.json", () => {
  test("the defaults, then every matching rule in order", () => {
    const f = path.join(tmp(), "t.json");
    fs.writeFileSync(f, JSON.stringify({ rules: [{ job: "j", metric: "a.*", factor: 2 }, { job: "*", metric: "a.b", min_delta: 5 }, { metric: "a.b", factor: 3 }] }));
    const rules = loadThresholds(f);
    assert.deepEqual(limitsFor({ job: "j", metric: "a.b" }, rules), { factor: 3, min_delta: 5 });
    assert.deepEqual(limitsFor({ job: "j", metric: "a.c" }, rules), { factor: 2, min_delta: 0 });
    assert.deepEqual(limitsFor({ job: "k", metric: "x" }, rules), { factor: 1.5, min_delta: 0 });
  });

  test("a rule with params matches only the series with those param values", () => {
    const f = path.join(tmp(), "t.json");
    fs.writeFileSync(f, JSON.stringify({ rules: [{ metric: "a", min_delta: 1 }, { metric: "a", params: { n: 3 }, min_delta: 50 }] }));
    const rules = loadThresholds(f);
    assert.equal(limitsFor({ job: "j", metric: "a", params: { n: 3, v: "x" } }, rules).min_delta, 50);
    assert.equal(limitsFor({ job: "j", metric: "a", params: { n: 8 } }, rules).min_delta, 1);
    assert.equal(limitsFor({ job: "j", metric: "a", params: { n: "3" } }, rules).min_delta, 1);
    assert.equal(limitsFor({ job: "j", metric: "a" }, rules).min_delta, 1);
  });

  test("the committed file loads, and its llm rules name metrics llm-e2e-results writes", () => {
    const rules = loadThresholds();
    assert.equal(limitsFor({ job: "llm-e2e", metric: "llm.rust.latency_ms.p90" }, rules).min_delta, 1000);
    assert.equal(limitsFor({ job: "llm-e2e", metric: "llm.js_model.failures" }, rules).factor, 2);
    assert.equal(limitsFor({ job: "integration-tests-sfu", metric: "sfu.suite.duration_ms" }, rules).ceiling, 1800000);
  });

  test("an LLM maximum needs 3 times its median, a p90 2.5 times, a median 1.5 times", () => {
    const rules = loadThresholds();
    for (const suite of ["rust", "js_model"]) {
      const limits = (stat) => limitsFor({ job: "llm-e2e", metric: `llm.${suite}.latency_ms.${stat}` }, rules);
      assert.deepEqual(limits("max"), { factor: 3, min_delta: 1000 });
      assert.deepEqual(limits("median"), { factor: 1.5, min_delta: 1000 });
      assert.deepEqual(limits("p90"), { factor: 2.5, min_delta: 1000 });
    }
  });

  test("the 5-call js_integration series needs 3 times its baseline; its calls and failures keep 2", () => {
    const rules = loadThresholds();
    const limits = (metric) => limitsFor({ job: "llm-e2e", metric: `llm.js_integration.${metric}` }, rules);
    assert.deepEqual(limits("latency_ms.median"), { factor: 3, min_delta: 1000 });
    assert.deepEqual(limits("latency_ms.p90"), { factor: 3, min_delta: 1000 });
    assert.deepEqual(limits("output_tokens_per_s.median"), { factor: 3, min_delta: 2 });
    assert.equal(limits("calls").factor, 2);
    assert.equal(limits("failures").factor, 2);
  });

  test("an llm-e2e test's duration needs 4 times its median and 30 s more", () => {
    const rules = loadThresholds();
    const limits = limitsFor({ job: "llm-e2e", metric: "test.rust.some_real_llm_test.duration" }, rules);
    assert.deepEqual(limits, { factor: 4, min_delta: 30 });
  });

  test("the agent-scale rules: later rules win, a growth is a ratio, a leak has a ceiling of 0", () => {
    const rules = loadThresholds();
    const limits = (metric) => limitsFor({ job: "agent-scale", metric }, rules);
    assert.deepEqual(limits("agent_scale.read.query_ms.median"), { factor: 1.5, min_delta: 5 });
    assert.equal(limits("agent_scale.read.query_ms.p95").min_delta, 50);
    assert.equal(limits("agent_scale.onboard.concurrent_login_ms.wall").min_delta, 500);
    assert.equal(limits("agent_scale.restart.first_query_ms.p95").min_delta, 50);
    assert.equal(limits("agent_scale.restart.ready_ms").min_delta, 1000);
    assert.equal(limits("agent_scale.events.leaked").ceiling, 0);
    assert.equal(limits("agent_scale.rss_peak_mib").factor, 1.3);
    // A growth name also matches the rules of the metric it is the growth of: the last rule wins.
    // Every growth rule inherits max_cv from the general growth rule. The absolute series and other jobs do not.
    assert.deepEqual(limits("agent_scale.rss_peak_mib.growth_10_100"), { factor: 1.5, min_delta: 1, max_cv: 0.5 });
    assert.deepEqual(limits("agent_scale.threads_peak.growth_10_100"), { factor: 1.5, min_delta: 1, max_cv: 0.5 });
    // Idle CPU at 10 agents is under 1 per cent of a core: its growth fails only at 3x.
    assert.deepEqual(limits("agent_scale.idle.cpu_pct.growth_10_100"), { factor: 3, min_delta: 1, max_cv: 0.5 });
    // The growth of a time divides by a few ms at 10 agents: only a twenty-fold change fails.
    assert.deepEqual(limits("agent_scale.restart.ready_ms.growth_10_100"), { factor: 20, min_delta: 1, max_cv: 0.5 });
    assert.deepEqual(limits("agent_scale.restart.first_query_ms.median.growth_10_100"), { factor: 20, min_delta: 1, max_cv: 0.5 });
    assert.deepEqual(limits("agent_scale.onboard.concurrent_login_ms.wall.growth_10_100"), { factor: 20, min_delta: 1, max_cv: 0.5 });
    assert.equal(limits("agent_scale.read.query_ms.median").max_cv, undefined);
    assert.equal(limits("agent_scale.events.leaked").max_cv, undefined);
    assert.equal(limitsFor({ job: "feed-scale", metric: "feed.newest_page.median" }, rules).max_cv, undefined);
    // Another job's metrics are not touched.
    assert.deepEqual(limitsFor({ job: "feed-scale", metric: "agent_scale.read.query_ms.median" }, rules), { factor: 1.5, min_delta: 0 });
  });

  test("the s2 cascade's download per peer depends on where the peers land: 3x for its mean and median, 100x for its minimum", () => {
    const rules = loadThresholds();
    const limits = (metric) => limitsFor({ job: "integration-tests-sfu", metric }, rules);
    assert.deepEqual(limits("sfu.s2-sfu.downloadMean"), { factor: 3, min_delta: 500 });
    assert.deepEqual(limits("sfu.s2-sfu.downloadBytesPerPeer.median"), { factor: 3, min_delta: 500 });
    assert.deepEqual(limits("sfu.s2-sfu.downloadBytesPerPeer.min"), { factor: 100, min_delta: 500 });
    // The t6 and t7 scenarios keep the default.
    assert.deepEqual(limits("sfu.t6.downloadBytesPerPeer.min"), { factor: 1.5, min_delta: 500 });
  });

  test("the SFU's CPU per thousand datagrams needs 50 ms more at 3 participants, 3 ms more at 8 and 16", () => {
    const rules = loadThresholds();
    const limits = (metric, participants) =>
      limitsFor({ job: "integration-tests-sfu-capacity", metric, params: { participants, video: "320x240" } }, rules);
    assert.deepEqual(limits("sfu_capacity.cpu_ms_per_kdatagram", 3), { factor: 1.2, min_delta: 50 });
    assert.deepEqual(limits("sfu_capacity.cpu_ms_per_kdatagram", 8), { factor: 1.2, min_delta: 3 });
    assert.deepEqual(limits("sfu_capacity.cpu_ms_per_kdatagram", 16), { factor: 1.2, min_delta: 3 });
    assert.deepEqual(limits("sfu_capacity.cpu_percent", 3), { factor: 1.2, min_delta: 3 });
  });

  test("a large-room time needs 2 times its median and 10 s more; the large room's memory keeps 1.3", () => {
    const rules = loadThresholds();
    const limits = (metric) => limitsFor({ job: "link-scale", metric }, rules);
    assert.deepEqual(limits("link_scale.large.join.all_links_ms"), { factor: 2, min_delta: 10000 });
    assert.deepEqual(limits("link_scale.large.publish.accepted_ms"), { factor: 2, min_delta: 10000 });
    assert.deepEqual(limits("link_scale.large.peak_rss_mib"), { factor: 1.3, min_delta: 200 });
    assert.deepEqual(limits("link_scale.join.all_links_ms"), { factor: 1.5, min_delta: 2000 });
  });
});

describe("results JSON", () => {
  const ok = { metric: "a.b", value: 1, unit: "ms", better: "lower" };

  test("reads {metrics:[...]}; params default to {}", () => {
    const [m] = parseResults(JSON.stringify({ metrics: [ok] }), "x");
    assert.deepEqual(m, { ...ok, params: {} });
  });

  test("refuses bad entries and anything but {metrics:[...]}", () => {
    const bad = [
      { metric: "a b", value: 1, unit: "ms", better: "lower" },
      { metric: "a", value: "1", unit: "ms", better: "lower" },
      { metric: "a", value: Infinity, unit: "ms", better: "lower" },
      { metric: "a", value: 1, better: "lower" },
      { metric: "a", value: 1, unit: "ms", better: "faster" },
      { metric: "a", value: 1, unit: "ms", better: "lower", params: { x: { y: 1 } } },
    ];
    for (const m of bad) assert.throws(() => parseResults(JSON.stringify({ metrics: [m] }), "x"), undefined, JSON.stringify(m));
    assert.throws(() => parseResults(JSON.stringify([ok]), "x"), /expected \{"metrics"/);
    assert.throws(() => parseResults("{", "x"));
  });
});

describe("record", () => {
  test("writes the spec's fields, one line per metric, to the history and the artifacts", () => {
    const out = tmp();
    const h = history({ PERF_ARTIFACTS_DIR: out, CIRCLE_BUILD_NUM: "123", CIRCLE_WORKFLOW_ID: "wf-1", PERF_PIPELINE_NUMBER: "77" });
    const f = writeResults(tmp(), "a.json", [
      { metric: "a.x", value: 1.5, unit: "ms", better: "lower", params: { peers: 8 } },
      { metric: "a.y", value: 3, unit: "count", better: "higher" },
    ]);
    const r = perf(["record", "--job", "j", "--ad4m-sha", SHA, "--we-sha", SHA2, f], h.env);
    assert.equal(r.code, 0, r.err);
    const lines = h.records();
    assert.equal(lines.length, 2);
    assert.deepEqual(Object.keys(lines[0]), [
      "job", "metric", "value", "unit", "better", "ad4m_sha", "we_sha", "run_at", "pipeline", "workflow_id", "job_number", "host", "params", "run_id", "status",
    ]);
    assert.equal(lines[0].we_sha, SHA2);
    assert.equal(lines[0].pipeline, 77);
    assert.equal(lines[0].job_number, 123);
    assert.equal(lines[0].workflow_id, "wf-1");
    assert.equal(lines[0].run_id, "circleci-123");
    assert.equal(lines[0].status, "passed");
    assert.deepEqual(lines[0].params, { peers: 8 });
    assert.deepEqual(jsonl(fs.readFileSync(path.join(out, "records.jsonl"), "utf8")), lines);
  });

  test("reads every *.json directly inside a directory", () => {
    const h = history();
    const dir = tmp();
    writeResults(dir, "a.json", [{ metric: "a", value: 1, unit: "ms", better: "lower" }]);
    writeResults(dir, "b.json", [{ metric: "b", value: 2, unit: "ms", better: "lower" }]);
    fs.writeFileSync(path.join(dir, "notes.txt"), "not read");
    fs.mkdirSync(path.join(dir, "raw"));
    writeResults(path.join(dir, "raw"), "c.json", [{ metric: "c", value: 3, unit: "ms", better: "lower" }]);
    assert.equal(perf(["record", "--job", "j", "--ad4m-sha", SHA, dir], h.env).code, 0);
    assert.deepEqual(h.records().map((l) => l.metric), ["a", "b"]);
  });

  test("refuses a bad job, a bad sha, a duplicate metric, an unknown option and an empty passed run", () => {
    const h = history();
    const f = writeResults(tmp(), "a.json", [{ metric: "a", value: 1, unit: "ms", better: "lower" }]);
    for (const args of [
      ["--job", "Bad Job", "--ad4m-sha", SHA, f],
      ["--job", "j", "--ad4m-sha", "abc", f],
      ["--job", "j", "--ad4m-sha", SHA, f, f],
      ["--job", "j", "--ad4m-sha", SHA, tmp()],
      ["--job", "j", "--ad4m-sha", SHA, "--factor", "2", f],
    ]) {
      assert.equal(perf(["record", ...args], h.env).code, 2, args.join(" "));
    }
    assert.deepEqual(h.records(), [], "nothing written");
  });

  test("a failed run with no measurements records nothing and succeeds", () => {
    const h = history();
    const r = perf(["record", "--job", "j", "--ad4m-sha", SHA, "--status", "failed", path.join(tmp(), "missing")], h.env);
    assert.equal(r.code, 0, r.err);
    assert.deepEqual(h.records(), []);
  });
});

describe("check", () => {
  test("reports only under 3 earlier runs, then fails a 1.5x regression", () => {
    const h = history();
    recordValue(h, "r1", 1, 100);
    recordValue(h, "r2", 2, 110);
    recordValue(h, "r3", 3, 1000);
    let r = check(h, "r3");
    assert.equal(r.code, 0, r.out + r.err);
    assert.match(r.out, /perf check j: 1 metrics, 0 regressed, 1 report-only/);
    // r3 was report-only, so it stays in the baseline: 100, 110, 1000 → median 110.
    recordValue(h, "r4", 4, 160);
    r = check(h, "r4");
    assert.equal(r.code, 0, r.out);
    assert.match(r.out, /0 regressed, 0 report-only.* - OK/);
    recordValue(h, "r5", 5, 300);
    r = check(h, "r5");
    assert.equal(r.code, 1, r.out);
    assert.match(r.out, /^REGRESSION j m\.latency_ms: 300 ms/m);
    assert.match(r.out, /1 regressed/);
    assert.equal(r.out.trim().split("\n").filter((l) => l.startsWith("perf check")).length, 1, "one summary line");
    assert.deepEqual(h.checks().map((c) => [c.run_id, c.verdict]), [["r3", "report-only"], ["r4", "ok"], ["r5", "regressed"]]);
  });

  test("values with other params never compare", () => {
    const h = history();
    for (let d = 1; d <= 4; d++) recordValue(h, `small-${d}`, d, 10, { params: { messages: 1000 } });
    recordValue(h, "big-5", 5, 5000, { params: { messages: 1000000 } });
    const r = check(h, "big-5");
    assert.equal(r.code, 0, r.out);
    assert.match(r.out, /1 report-only/);
    recordValue(h, "small-6", 6, 100, { params: { messages: 1000 } });
    assert.equal(check(h, "small-6").code, 1);
  });

  test("other jobs and metrics never compare", () => {
    const h = history();
    for (let d = 1; d <= 3; d++) recordValue(h, `a-${d}`, d, 10, { job: "a" });
    recordValue(h, "b-4", 4, 1000, { job: "b" });
    assert.equal(check(h, "b-4", [], "b").code, 0);
    for (let d = 1; d <= 3; d++) recordValue(h, `x-${d}`, d, 10, { metric: "other" });
    recordValue(h, "x-4", 4, 1000, { metric: "m.latency_ms" });
    assert.match(check(h, "x-4").out, /1 report-only/);
  });

  test("a ceiling from thresholds.json fails the first run", () => {
    const rules = loadThresholds();
    const rec = { job: "integration-tests-sfu", metric: "sfu.suite.duration_ms", value: 2_000_000, unit: "ms", better: "lower", params: {}, run_id: "r1", run_at: "2026-11-01T00:00:00Z", status: "passed" };
    const { results } = evaluateRun([rec], [], "r1", rules);
    assert.equal(results[0].reportOnly, true);
    assert.equal(results[0].regressed, true);
    assert.match(results[0].reasons[0], /above the ceiling 1800000 ms/);
  });

  test("a history that cannot be read: runs in the artifacts make no baseline (report only), a ceiling still fails", () => {
    const root = tmp();
    const art = path.join(root, "artifacts");
    const h = { env: { ...ENV, PERF_HISTORY_REPO: path.join(root, "missing.git"), TMPDIR: root, PERF_ARTIFACTS_DIR: art } };
    // Four runs end up in one records.jsonl (the history unreachable each time); the last is 10x.
    for (let d = 1; d <= 3; d++) recordValue(h, `r${d}`, d, 100);
    recordValue(h, "r4", 4, 1000);
    let r = check(h, "r4");
    assert.equal(r.code, 0, r.out + r.err);
    assert.match(r.err, /history not read/);
    assert.match(r.out, /1 metrics, 0 regressed, 1 report-only/);
    recordValue(h, "r5", 5, 2_000_000, { metric: "sfu.suite.duration_ms", job: "integration-tests-sfu" });
    r = check(h, "r5", [], "integration-tests-sfu");
    assert.equal(r.code, 1, r.out + r.err);
    assert.match(r.out, /above the ceiling/);
  });

  test("llm failures: a zero baseline never trips the factor, so thresholds.json caps them (0 → 135 fails, 3 passes)", () => {
    const rules = loadThresholds();
    const rec = (run, day, value) => ({ job: "llm-e2e", metric: "llm.rust.failures", value, unit: "count", better: "lower", params: { model: "m" }, run_id: run, run_at: `2026-11-${String(day).padStart(2, "0")}T00:00:00Z`, status: "passed" });
    const zeros = [1, 2, 3, 4, 5].map((d) => rec(`r${d}`, d, 0));
    const at = (value) => evaluateRun([...zeros, rec("r6", 6, value)], [], "r6", rules).results[0];
    assert.equal(at(135).regressed, true);
    assert.match(at(135).reasons.join(), /above the ceiling 5 count/);
    assert.equal(at(3).regressed, false);
    assert.equal(at(5).regressed, false);
    assert.equal(at(6).regressed, true);
  });

  test("only the last 7 passing runs make the baseline; failed and regressed runs are left out until accepted", () => {
    const h = history();
    // Seven old slow runs, then seven fast ones: only the fast ones count.
    for (let d = 1; d <= 7; d++) recordValue(h, `old-${d}`, d, 1000);
    for (let d = 8; d <= 14; d++) recordValue(h, `new-${d}`, d, 100);
    recordValue(h, "failed-15", 15, 1, { status: "failed" });
    recordValue(h, "r16", 16, 200);
    let r = check(h, "r16");
    assert.equal(r.code, 1, r.out);
    assert.match(r.out, /median 100 ms of 7 runs/);
    // r16 was found regressed: it does not move the next baseline.
    recordValue(h, "r17", 17, 140);
    r = check(h, "r17");
    assert.equal(r.code, 0, r.out);
    // Accept r16: it joins later baselines.
    r = check(h, null, ["--accept", "r16"]);
    assert.equal(r.code, 0, r.err);
    assert.equal(h.checks().at(-1).verdict, "accepted");
    const records = h.records();
    const checks = h.checks();
    // With a window of one run, r17's baseline is the run just before it: r16 (200), no longer
    // skipped as regressed.
    assert.equal(evaluateRun(records, checks, "r17", [], { window: 1, minRuns: 1 }).results[0].median, 200);
    const before = checks.filter((c) => c.verdict !== "accepted");
    assert.equal(evaluateRun(records, before, "r17", [], { window: 1, minRuns: 1 }).results[0].median, 100);
    // --accept of a run the history does not have is refused.
    assert.equal(check(h, null, ["--accept", "nope"]).code, 2);
  });

  test("--accept resets the baseline (default window 7, min 3 runs): after a step change the next run is report-only, not a regression, then compares with the new level", () => {
    const h = history();
    for (let d = 1; d <= 7; d++) recordValue(h, `old-${d}`, d, 100);
    recordValue(h, "step-8", 8, 300);
    assert.equal(check(h, "step-8").code, 1, "the step change is a regression");
    assert.equal(check(h, null, ["--accept", "step-8"]).code, 0);
    // The accept is final: checking the run again writes no `regressed` over it.
    const lines = h.checks().length;
    assert.match(check(h, "step-8").out, /run step-8 was accepted; its verdict stays/);
    assert.equal(h.checks().length, lines);
    assert.equal(verdicts([...h.checks(), { run_id: "step-8", verdict: "regressed" }]).get("step-8"), "accepted");
    // Without the reset the baseline would be old-2..7 and step-8: median 100, and 310 would fail.
    recordValue(h, "r9", 9, 310);
    let r = check(h, "r9");
    assert.equal(r.code, 0, r.out);
    assert.match(r.out, /1 metrics, 0 regressed, 1 report-only/, "one run since the reset");
    recordValue(h, "r10", 10, 300);
    assert.match(check(h, "r10").out, /0 regressed, 1 report-only/, "two runs since the reset");
    recordValue(h, "r11", 11, 290);
    r = check(h, "r11");
    assert.equal(r.code, 0, r.out);
    assert.match(r.out, /0 regressed, 0 report-only.* - OK/, "three runs since the reset: judged");
    // The new normal is the baseline now: 1.5x of it (median 300) still fails.
    recordValue(h, "r12", 12, 460);
    r = check(h, "r12");
    assert.equal(r.code, 1, r.out);
    assert.match(r.out, /median 300 ms of 4 runs/);
  });

  test("agent-scale growth ratios: one noisy jump reports, a calm series still fails, a ceiling fails at once", () => {
    const rules = loadThresholds();
    const params = { from: 10, to: 100, links: 200 };
    // Judge `value` against the earlier runs of one series. The window keeps the last 7.
    const at = (metric, before, value, job = "agent-scale") => {
      const rec = (id, day, v) => ({
        job, metric, value: v, unit: "ratio", better: "lower", params, run_id: id, status: "passed",
        run_at: `2026-11-${String(day).padStart(2, "0")}T03:00:00Z`,
      });
      const records = before.map((v, i) => rec(`b${i}`, i + 1, v)).concat([rec("now", before.length + 1, value)]);
      return evaluateRun(records, [], "now", rules).results[0];
    };

    // shared.join p95 growth, the cited window, oldest to newest. The jump from the first three to 7.2
    // is one noisy run: it does not fail. The same numbers on the absolute series (no max_cv) do.
    const join = [1.29, 0.94, 0.38, 7.2, 3.6, 2.3, 4.2];
    const once = at("agent_scale.threads_peak.growth_10_100", join.slice(0, 3), 7.2);
    assert.equal(once.regressed, false);
    assert.match(once.report, /baseline CV .* is above 0\.5, so this does not fail/);
    const tail = at("agent_scale.threads_peak.growth_10_100", join.slice(0, -1), 4.2);
    assert.equal(tail.regressed, false);
    assert.match(tail.report, /does not fail/);
    const absolute = at("agent_scale.read.query_ms.median", join.slice(0, 3), 7.2);
    assert.equal(absolute.regressed, true, "a non-growth series keeps the factor rule");

    // read.query median growth, wind-tunnel ratios, oldest to newest. The series runs from 1.5 to 25.
    const read = [4.94, 14.63, 10.89, 7.75, 9.82, 7.29, 3.23, 7.04, 25.05, 5.11, 8.47, 1.46, 4.13, 2.56, 6.18, 10.07];
    assert.ok(Math.min(...read) <= 1.5 && Math.max(...read) >= 25);
    const readHit = at("agent_scale.read.query_ms.median.growth_10_100", read.slice(0, -1), read.at(-1));
    assert.ok(readHit.cv > 0.5);
    // A time's growth fails only at 20x its median (dev's rule), so this is no factor hit at all.
    assert.equal(readHit.regressed, false);

    // restart first_query median growth, oldest to newest. The series runs from 6 to 205.
    // 35.27 is a single jump off a baseline that already spans that noise.
    const restart = [118.41, 57.01, 75.45, 175.63, 204.69, 10.44, 13.86, 18.02, 137.51, 15.49, 12.03, 10.55, 6.43, 7.77, 35.27, 15.61];
    assert.ok(Math.min(...restart) < 7 && Math.max(...restart) > 200);
    const restartHit = at("agent_scale.restart.first_query_ms.median.growth_10_100", restart.slice(0, 14), 35.27);
    assert.ok(restartHit.cv > 0.5);
    // A time's growth fails only at 20x its median (dev's rule), so this is no factor hit at all.
    assert.equal(restartHit.regressed, false);

    // A calm growth series that then jumps still fails.
    const calm = at("agent_scale.threads_peak.growth_10_100", [1.2, 1.25, 1.1, 1.3, 1.15, 1.22, 1.18], 4);
    assert.ok(calm.cv < 0.5);
    assert.equal(calm.regressed, true);
    assert.match(calm.reasons[0], /above the median/);

    // feed-scale is unchanged: a high-CV series still fails, and it has no max_cv.
    const feed = at("feed.newest_page.median", [1000, 5000, 1200, 4800, 1100, 4700, 1300], 20000, "feed-scale");
    assert.ok(feed.cv > 0.5);
    assert.equal(feed.regressed, true);
    assert.equal(feed.report, undefined);

    // The leaked-events ceiling fails on the first run, before any baseline exists.
    const leak = {
      job: "agent-scale", metric: "agent_scale.events.leaked", value: 1, unit: "count", better: "lower",
      params: { agents: 100, links: 200 }, run_id: "r1", run_at: "2026-11-01T00:00:00Z", status: "passed",
    };
    const leaked = evaluateRun([leak], [], "r1", rules).results[0];
    assert.equal(leaked.regressed, true);
    assert.match(leaked.reasons[0], /above the ceiling 0 count/);
  });

  test("a noisy growth jump prints why it did not fail and exits 0", () => {
    const h = history();
    const metric = "agent_scale.threads_peak.growth_10_100";
    const params = { from: 10, to: 100, links: 200 };
    const opt = { metric, params, job: "agent-scale", unit: "ratio" };
    [1.29, 0.94, 0.38].forEach((v, i) => recordValue(h, `b${i}`, i + 1, v, opt));
    recordValue(h, "jump", 4, 7.2, opt);
    const r = check(h, "jump", [], "agent-scale");
    assert.equal(r.code, 0, r.out + r.err);
    assert.match(r.out, /REPORT agent-scale agent_scale\.threads_peak\.growth_10_100/);
    assert.match(r.out, /7\.2 ratio .* baseline CV .* above 0\.5, so this does not fail/);
    assert.match(r.out, /1 metrics, 0 regressed, 1 report-only - OK/);
    assert.equal(h.checks("agent-scale").at(-1).verdict, "report-only");
  });

  test("defaults to the newest run in the history; exit 2 without history", () => {
    const h = history();
    assert.equal(check(h, null).code, 2);
    for (let d = 1; d <= 3; d++) recordValue(h, `r${d}`, d, 100);
    recordValue(h, "r4", 4, 1000);
    const r = check(h, null);
    assert.equal(r.code, 1);
    assert.match(r.out, /run r4/);
  });
});

describe("report", () => {
  test("the drawn baseline comes from the whole series, as check's; the window only limits the points", () => {
    const rec = (d, value) => ({ job: "j", metric: "m", value, unit: "ms", better: "lower", params: {}, run_id: `r${d}`, run_at: `2026-11-${String(d).padStart(2, "0")}T00:00:00Z`, status: "passed", ad4m_sha: SHA });
    const records = [1, 2, 3, 4, 5, 6, 7].map((d) => rec(d, 100)).concat([rec(8, 200), rec(9, 200), rec(10, 150)]);
    const [s] = seriesOf(records, [], 3);
    assert.deepEqual(s.points.map((p) => p.run_id), ["r8", "r9", "r10"]);
    // The 7 passing runs before r10: r3..r9 = five 100s and two 200s. Inside the window: 200.
    assert.equal(s.baseline, 100);
    assert.equal(evaluateRun(records, [], "r10", []).results[0].median, s.baseline);
  });

  test("an accepted latest run still shows the baseline check judged it by", () => {
    const rec = (d, value) => ({ job: "j", metric: "m", value, unit: "ms", better: "lower", params: {}, run_id: `r${d}`, run_at: `2026-11-${String(d).padStart(2, "0")}T00:00:00Z`, status: "passed", ad4m_sha: SHA });
    const records = [1, 2, 3].map((d) => rec(d, 100)).concat([rec(4, 300)]);
    const checks = [{ run_id: "r4", verdict: "accepted" }];
    const [s] = seriesOf(records, checks, 90);
    // r4's accept resets the baselines after it; r4 itself was judged by r1..r3.
    assert.equal(s.baseline, 100);
    assert.equal(evaluateRun(records, checks, "r4", []).results[0].median, s.baseline);
  });

  test("draws one chart per series with commit links", () => {
    const h = history();
    for (let d = 1; d <= 3; d++) recordValue(h, `r${d}`, d, 100 + d);
    recordValue(h, "p", 4, 7, { params: { n: 2 } });
    const out = path.join(tmp(), "trend.html");
    const r = perf(["report", "--job", "j", "--out", out], h.env);
    assert.equal(r.code, 0, r.err);
    assert.match(r.out, /1 jobs, 2 series/);
    const html = fs.readFileSync(out, "utf8");
    assert.equal((html.match(/<svg /g) ?? []).length, 2);
    assert.ok(html.includes(`https://github.com/coasys/ad4m/commit/${SHA}`));
    assert.equal((html.match(/<circle /g) ?? []).length, 4);
    assert.equal(perf(["report", "--out", out], h.env).code, 2, "--job is required");
  });

  const rec = (metric, run_id, day, value) => ({ job: "j", metric, value, unit: "ms", better: "lower", ad4m_sha: SHA, run_at: `2026-11-0${day}T00:00:00Z`, run_id, status: "passed", params: {} });

  test("draws only the newest runs", () => {
    const records = [1, 2, 3, 4, 5].map((d) => rec("a", `r${d}`, d, d));
    assert.equal((renderReport([{ job: "j", records, checks: [] }], { runs: 3 }).match(/<circle /g) ?? []).length, 3);
  });

  test("marks red only the series a check found regressed, not the run's other metrics", () => {
    const records = [rec("a", "r1", 1, 1), rec("b", "r1", 1, 1), rec("a", "r2", 2, 9), rec("b", "r2", 2, 1)];
    const checks = [{ job: "j", run_id: "r2", verdict: "regressed", regressions: [{ metric: "a", params: {}, value: 9, median: 1, reasons: ["factor"] }] }];
    const html = renderReport([{ job: "j", records, checks }]);
    assert.equal((html.match(/class="pt regressed"/g) ?? []).length, 1);
    assert.equal((html.match(/class="pt passed"/g) ?? []).length, 3);
  });

  test("escapes what it prints", () => {
    const html = renderReport([{ job: "j", records: [{ ...rec("a", "r", 1, 1), unit: "<b>", params: { q: "<i>" } }], checks: [] }]);
    assert.ok(!html.includes("<b>"));
    assert.ok(!html.includes("<i>"));
  });
});
