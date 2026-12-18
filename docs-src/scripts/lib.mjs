// Shared helpers for the docs-src scripts. No dependencies.
import fs from "node:fs";
import path from "node:path";
import { fileURLToPath } from "node:url";

export const DOCS_SRC = path.resolve(path.dirname(fileURLToPath(import.meta.url)), "..");
export const REPO_ROOT = path.resolve(DOCS_SRC, "..");
export const PAGES_DIR = path.join(DOCS_SRC, "pages");
export const OUT_DIR = path.join(DOCS_SRC, "out");

/** Directories under pages/ that are generated or shell-owned, not portable content. */
export const GENERATED_PREFIXES = ["jsdoc/", "reference/mcp-topics/"];
export const GENERATED_FILES = new Set([
  "reference/language-interface-spec.md",
  "reference/host-contract.md",
  "reference/social-conventions.md",
]);

export function walk(dir, pred = () => true, acc = []) {
  if (!fs.existsSync(dir)) return acc;
  for (const entry of fs.readdirSync(dir, { withFileTypes: true })) {
    const p = path.join(dir, entry.name);
    if (entry.isDirectory()) walk(p, pred, acc);
    else if (pred(p)) acc.push(p);
  }
  return acc;
}

export function contentPages() {
  return walk(PAGES_DIR, (p) => /\.(mdx|md)$/.test(p)).filter((p) => {
    const rel = path.relative(PAGES_DIR, p).replace(/\\/g, "/");
    if (GENERATED_PREFIXES.some((pre) => rel.startsWith(pre))) return false;
    if (GENERATED_FILES.has(rel)) return false;
    return true;
  });
}

/**
 * Minimal YAML frontmatter reader: `key: value` lines only.
 * `errors` lists lines the real YAML parser (gray-matter in the Nextra build,
 * and every other site generator) would reject or read differently: a plain
 * scalar that contains `: ` or ` #`, starts with a YAML indicator, or a quoted
 * scalar that does not close. Every page must be plain enough that both
 * readers agree, so these are reported as portability problems.
 */
export function readFrontmatter(src) {
  const m = /^---\r?\n([\s\S]*?)\r?\n---\r?\n/.exec(src);
  if (!m) return { data: null, body: src, errors: [] };
  const data = {};
  const errors = [];
  m[1].split(/\r?\n/).forEach((line, i) => {
    if (!line.trim()) return;
    const kv = /^([A-Za-z_][\w-]*):\s*(.*)$/.exec(line);
    if (!kv) {
      errors.push(`frontmatter line ${i + 1} is not a \`key: value\` line: ${line.trim()}`);
      return;
    }
    const [, key, raw] = kv;
    const v = raw.trim();
    if (/^"/.test(v)) {
      if (!/^"(?:[^"\\]|\\.)*"$/.test(v)) errors.push(`frontmatter.${key}: double-quoted value does not close cleanly`);
      data[key] = v.slice(1, -1).replace(/\\(.)/g, "$1");
    } else if (/^'/.test(v)) {
      if (!/^'(?:[^']|'')*'$/.test(v)) errors.push(`frontmatter.${key}: single-quoted value does not close cleanly`);
      data[key] = v.slice(1, -1).replace(/''/g, "'");
    } else {
      if (/^[-?:,\[\]{}#&*!|>%@`]/.test(v) || /:\s/.test(v) || /\s#/.test(v) || /:$/.test(v)) {
        errors.push(`frontmatter.${key}: value needs double quotes to be valid YAML (contains ": ", " #" or starts with a YAML indicator)`);
      }
      data[key] = v;
    }
  });
  return { data, body: src.slice(m[0].length), errors };
}

/** Remove fenced code blocks and inline code so samples are not scanned. */
export function stripCode(body) {
  return stripFences(body, true)
    .replace(/`[^`\n]*`/g, (s) => " ".repeat(s.length));
}

/** Route (as Next serves it) for a page file. */
export function routeFor(pageFile) {
  const rel = path.relative(PAGES_DIR, pageFile).replace(/\\/g, "/");
  let route = "/" + rel.replace(/\.(mdx|md)$/, "");
  return route.replace(/\/index$/, "") || "/";
}

/** Page file for a route, if one exists. */
export function fileForRoute(route) {
  const base = path.join(PAGES_DIR, route === "/" ? "index" : route.replace(/^\//, ""));
  for (const cand of [base + ".mdx", base + ".md", path.join(base, "index.mdx"), path.join(base, "index.md")]) {
    if (fs.existsSync(cand)) return cand;
  }
  return null;
}

/**
 * Slug for a heading, as Nextra 2 produces it with github-slugger: lowercase, drop
 * punctuation and symbols but keep letters, marks, numbers, `_` and `-`, then turn
 * EACH space into `-` without collapsing ("Firewall & Port" -> "firewall--port",
 * "`ad4m_language!`" -> "ad4m_language"). Works on the heading's markdown source and
 * reduces it to the rendered text first: links keep their text, inline-code backticks and
 * `*`/`~` emphasis markers are dropped, and `_` emphasis (`_Setup_`, `__Setup__`) is
 * unwrapped outside inline code. Any other `_` is kept: in headings it is part of
 * identifiers far more often than emphasis.
 */
export function slug(text) {
  return renderedHeadingText(text.replace(/\s*\[#[\w-]+\]\s*$/, "").trim())
    .toLowerCase()
    .replace(/<[^>]+>/g, "")
    .replace(/[`*~]/g, "")
    .replace(/[^\p{L}\p{M}\p{N}\p{Pc}\s-]/gu, "")
    .replace(/\s/g, "-");
}

/** Markdown heading source -> the text it renders, enough for slugging (see `slug`). */
function renderedHeadingText(md) {
  return md
    .replace(/!?\[([^\]]*)\]\([^)]*\)/g, "$1")
    .split(/(`[^`]*`)/)
    .map((part) =>
      part.startsWith("`")
        ? part
        : part.replace(/(^|[^\p{L}\p{N}_])(_{1,2})(?=\S)(.+?)(?<=\S)\2(?=$|[^\p{L}\p{N}_])/gu, "$1$3"),
    )
    .join("");
}

/**
 * Remove fenced code blocks line by line, as CommonMark does: a fence opens with three or
 * more backticks or tildes, and only a line holding nothing but at least as many of the
 * same character (plus whitespace) closes it. A "```" inside a code line does not.
 * An unclosed fence runs to the end of the text. With `blank`, fenced lines (fences
 * included) become spaces instead of being removed, so line and column numbers hold.
 */
export function stripFences(text, blank = false) {
  const out = [];
  let open = null;
  const drop = (line) => {
    if (blank) out.push(line.replace(/[^\n]/g, " "));
  };
  for (const line of text.split("\n")) {
    if (open) {
      const close = line.match(/^ {0,3}(`{3,}|~{3,})\s*$/);
      if (close && close[1][0] === open[0] && close[1].length >= open.length) open = null;
      drop(line);
      continue;
    }
    const m = line.match(/^ {0,3}(`{3,}|~{3,})/);
    if (m && !(m[1][0] === "`" && line.slice(line.indexOf(m[1]) + m[1].length).includes("`"))) {
      open = m[1];
      drop(line);
      continue;
    }
    out.push(line);
  }
  return out.join("\n");
}

export function fail(msgs, what) {
  if (msgs.length) {
    console.error(`\n${what}: ${msgs.length} problem(s)\n`);
    for (const m of msgs) console.error("  - " + m);
    console.error();
    process.exit(1);
  }
  console.log(`${what}: ok`);
}
