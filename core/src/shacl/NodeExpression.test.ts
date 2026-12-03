import { coalesce, concat, exists, fn, focus, ifExpr, literal, path } from './builders';
import { evaluateNodeExpression, type NodeExpression } from './NodeExpression';

/** The rules are those of the executor (`model_query/eval_transform.rs`). */
describe('evaluateNodeExpression', () => {
  const file = { data_base64: 'aGk=', file_type: 'text/plain' };

  it.each([
    ['focus', focus(), 'x', 'x'],
    ['literal', literal(5), 'x', 5],
    ['the part after `#`', path('a://b/c#name'), { name: 1 }, 1],
    ['the part after `/`', path('file_storage://data_base64'), file, 'aGk='],
    ['a path with no key', path('a://missing'), file, null],
    ['a path on text', path('a://length'), 'text', null],
    ['concat, which leaves out null', concat(literal('a'), path('x://none'), literal(2), literal(true)), {}, 'a2true'],
    ['concat of an object', concat(focus()), { a: 1 }, '{"a":1}'],
    ['coalesce', coalesce(path('x://none'), literal('other')), {}, 'other'],
    ['exists of zero', exists(focus()), 0, false],
    ['exists of an empty list', exists(focus()), [], false],
    ['exists of an object', exists(focus()), { a: 1 }, true],
    ['if on zero', ifExpr(focus()).then(literal('yes')).else(literal('no')), 0, 'yes'],
    ['if on an empty string', ifExpr(focus()).then(literal('yes')).else(literal('no')), '', 'no'],
    ['an unknown function', fn('a://fn/none', [literal('y')]), 'x', 'x'],
    ['the file decode function', fn('ad4m://fn/defaultFileDecode'), file, 'data:text/plain;base64,aGk='],
    ['the file decode of text', fn('ad4m://fn/defaultFileDecode'), 'x', 'x'],
  ] as Array<[string, NodeExpression, unknown, unknown]>)('%s', (_name, expr, value, expected) => {
    expect(evaluateNodeExpression(expr, value)).toEqual(expected);
  });
});
