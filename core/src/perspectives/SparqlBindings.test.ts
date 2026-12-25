import { Literal } from '../Literal';
import type { SparqlTerm } from '../generated/api';
import { parseLit, parseLitNumber, parseLitBoolean, parseSparqlCount } from './SparqlBindings';

const term = (value: string): SparqlTerm => ({ type: 'literal', value });

describe('parseLit', () => {
  it('returns empty string for undefined/null/empty', () => {
    expect(parseLit(undefined)).toBe('');
    expect(parseLit(null)).toBe('');
    expect(parseLit(term(''))).toBe('');
  });

  it('reads a uri term by its value and a triple term as empty', () => {
    expect(parseLit({ type: 'uri', value: 'app://a' })).toBe('app://a');
    expect(parseLit({ type: 'triple', value: { subject: term('s'), predicate: term('p'), object: term('o') } })).toBe('');
  });

  it('returns the raw value unchanged when Literal.fromUrl throws (non-literal URI)', () => {
    expect(parseLit(term('just a string'))).toBe('just a string');
    expect(parseLit(term('http://example.com/resource'))).toBe('http://example.com/resource');
  });

  it('decodes literal:string: primitives', () => {
    expect(parseLit(term(Literal.from('hello').toUrl()))).toBe('hello');
    expect(parseLit(term(Literal.from('hello world').toUrl()))).toBe('hello world');
  });

  it('decodes literal:number: and literal:boolean: primitives to their string form', () => {
    expect(parseLit(term(Literal.from(42).toUrl()))).toBe('42');
    expect(parseLit(term(Literal.from(true).toUrl()))).toBe('true');
    expect(parseLit(term(Literal.from(false).toUrl()))).toBe('false');
  });

  // Signed-envelope literals are produced by the `literal` language on write
  // for any property declared with `resolveLanguage: 'literal'` — see
  // rust-executor/src/languages/mod.rs (`expression_create` literal branch,
  // which calls `create_signed_expression` before `literal_encode`).
  // Consumers expect `.data` on read, not the envelope JSON.
  it("extracts `.data` from signed-envelope literals (resolveLanguage: 'literal')", () => {
    const envelope = {
      author: 'did:key:z6MkTest',
      timestamp: '2026-08-19T14:00:00.000Z',
      data: '<p>hello</p>',
      proof: { key: 'did:key:z6MkTest#z6MkTest', signature: 'deadbeef' },
    };
    expect(parseLit(term(Literal.from(envelope).toUrl()))).toBe('<p>hello</p>');
  });

  it('extracts `.data` when the envelope only carries a `data` field', () => {
    expect(parseLit(term(Literal.from({ data: 'extracted' }).toUrl()))).toBe('extracted');
  });

  it('falls back to JSON.stringify for objects without a string `.data`', () => {
    expect(parseLit(term(Literal.from({ foo: 'bar' }).toUrl()))).toBe(JSON.stringify({ foo: 'bar' }));
  });

  it('falls back to JSON.stringify when `.data` is a non-string value', () => {
    const payload = { data: { nested: 'object' } };
    expect(parseLit(term(Literal.from(payload).toUrl()))).toBe(JSON.stringify(payload));
  });

  // Some storage backends / query paths surface signed envelopes for
  // `resolveLanguage: 'literal'` properties as a bare JSON string rather
  // than a `literal:json:*` URL — the Flux Synergy view hit this when
  // Message.body arrived as `{"author":..,"timestamp":..,"data":"hi","proof":..}`
  // straight out of a SPARQL binding.  parseLit must still unwrap `.data`
  // in that shape or the raw envelope leaks into the chat UI.
  it('extracts .data from a plain-JSON signed envelope (no literal: URL wrapper)', () => {
    const envelope = JSON.stringify({
      author: 'did:key:z6MkTest',
      timestamp: '2026-08-19T14:00:00.000Z',
      data: '<p>hello</p>',
      proof: { key: 'did:key:z6MkTest#z6MkTest', signature: 'deadbeef' },
    });
    expect(parseLit(term(envelope))).toBe('<p>hello</p>');
  });

  it('leaves plain-JSON objects without a string .data unchanged', () => {
    // Not an envelope — preserve original JSON so downstream code sees
    // exactly what was stored.
    const raw = JSON.stringify({ foo: 'bar' });
    expect(parseLit(term(raw))).toBe(raw);
  });

  it('leaves plain text values that happen to start with `{` unchanged', () => {
    expect(parseLit(term('{ not really json'))).toBe('{ not really json');
  });
});

describe('parseLitNumber', () => {
  it('returns 0 for empty input', () => {
    expect(parseLitNumber(undefined)).toBe(0);
    expect(parseLitNumber(null)).toBe(0);
    expect(parseLitNumber(term(''))).toBe(0);
  });

  it('decodes literal:number: bindings', () => {
    expect(parseLitNumber(term(Literal.from(42).toUrl()))).toBe(42);
    expect(parseLitNumber(term(Literal.from(3.14).toUrl()))).toBe(3.14);
  });

  it('returns 0 for non-numeric decoded values', () => {
    expect(parseLitNumber(term(Literal.from('not a number').toUrl()))).toBe(0);
  });
});

describe('parseLitBoolean', () => {
  it('returns false for empty input', () => {
    expect(parseLitBoolean(undefined)).toBe(false);
    expect(parseLitBoolean(null)).toBe(false);
    expect(parseLitBoolean(term(''))).toBe(false);
  });

  it('decodes literal:boolean: bindings', () => {
    expect(parseLitBoolean(term(Literal.from(true).toUrl()))).toBe(true);
    expect(parseLitBoolean(term(Literal.from(false).toUrl()))).toBe(false);
  });

  it('returns false for any non-"true" decoded value', () => {
    expect(parseLitBoolean(term(Literal.from('yes').toUrl()))).toBe(false);
    expect(parseLitBoolean(term(Literal.from(1).toUrl()))).toBe(false);
  });
});

describe('parseSparqlCount', () => {
  it('returns 0 for undefined/null/empty result arrays', () => {
    expect(parseSparqlCount(undefined)).toBe(0);
    expect(parseSparqlCount(null)).toBe(0);
    expect(parseSparqlCount([])).toBe(0);
  });

  it('parses the first row `count` value', () => {
    expect(parseSparqlCount([{ count: term('5') }])).toBe(5);
    expect(parseSparqlCount([{ count: term('0') }])).toBe(0);
    expect(parseSparqlCount([{ count: term('123') }, { count: term('999') }])).toBe(123);
  });

  it('returns 0 for non-integer count values', () => {
    expect(parseSparqlCount([{ count: term('not-a-number') }])).toBe(0);
  });
});
