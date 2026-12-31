// Cloudflare Pages `_headers` files: parse them and apply them to a request path.
// The identity site depends on these rules (its Content-Security-Policy, framing and cache rules),
// so the local server of the site must serve what Pages serves.

/**
 * Parses a `_headers` file. A line with no indent is a path pattern; the indented lines below it
 * are `Name: value` headers of that pattern; `! Name` removes a header an earlier rule set;
 * `#` starts a comment. Returns `[{pattern, set: {name: value}, unset: [name]}]` in file order.
 * A header named twice in one rule joins its values with ", " (as Pages does).
 */
export function parseHeaders(text) {
  const rules = [];
  for (const raw of text.split(/\r?\n/)) {
    if (!raw.trim() || raw.trim().startsWith('#')) continue;
    if (!/^\s/.test(raw)) {
      rules.push({ pattern: raw.trim(), set: {}, unset: [] });
      continue;
    }
    const rule = rules.at(-1);
    if (!rule) throw new Error(`_headers: a header before any path: "${raw.trim()}"`);
    const line = raw.trim();
    if (line.startsWith('!')) {
      rule.unset.push(line.slice(1).trim().toLowerCase());
      continue;
    }
    const colon = line.indexOf(':');
    if (colon < 1) throw new Error(`_headers: not a header line: "${line}"`);
    const name = line.slice(0, colon).trim();
    const value = line.slice(colon + 1).trim();
    const key = Object.keys(rule.set).find((existing) => existing.toLowerCase() === name.toLowerCase()) ?? name;
    rule.set[key] = key in rule.set ? `${rule.set[key]}, ${value}` : value;
  }
  return rules;
}

/** The regular expression of a pattern: `*` is a splat (anything), `:name` one path segment. */
function patternToRegExp(pattern) {
  let source = '';
  for (let i = 0; i < pattern.length; i++) {
    const char = pattern[i];
    if (char === '*') source += '.*';
    else if (char === ':' && /[A-Za-z_]/.test(pattern[i + 1] ?? '')) {
      while (/\w/.test(pattern[i + 1] ?? '')) i++;
      source += '[^/]+';
    } else source += char.replace(/[.+?^${}()|[\]\\]/g, '\\$&');
  }
  return new RegExp(`^${source}$`);
}

/** Whether `pathname` falls under `pattern`. `/x` and `/x/` are two paths (Pages lists both when it means both). */
export function matches(pattern, pathname) {
  return patternToRegExp(pattern).test(pathname);
}

/** The headers `rules` put on `pathname`: every matching rule in file order; later rules add or replace, `!` removes. */
export function headersFor(rules, pathname) {
  const headers = new Map();
  for (const rule of rules) {
    if (!matches(rule.pattern, pathname)) continue;
    for (const name of rule.unset) headers.delete(name);
    for (const [name, value] of Object.entries(rule.set)) {
      const key = name.toLowerCase();
      // Rules that match one path add to a header they share (Pages joins them).
      headers.set(key, headers.has(key) ? `${headers.get(key)}, ${value}` : value);
    }
  }
  return Object.fromEntries(headers);
}
