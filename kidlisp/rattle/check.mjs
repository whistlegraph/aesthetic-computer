import { KidLisp } from "../../system/public/aesthetic.computer/lib/kidlisp.mjs";
import { KidLispExecution } from "../../system/public/aesthetic.computer/lib/kidlisp-execution.mjs";
import { compileNumeric, runNumeric } from "../../system/public/aesthetic.computer/lib/kidlisp-plan.mjs";
import { instantiateNumericWasm } from "../../system/public/aesthetic.computer/lib/kidlisp-plan-wasm.mjs";
import { compileRattle, parseExpression } from "./compile.mjs";
import { encodeRequest } from "./native.mjs";

export const examples = [
  "(/ 10 0 2)", "(/ 10 2)", "(% 10 0)", "(+ 1 2)", "(- 2 3)", "(* 2 3)",
  "(- 0)", "(round -0.5)", "(floor 0.5)", "(ceil -0.5)", "(/)", "(/ 7)", "(+)", "(*)",
  "(mod 5)", "(-)", "(round)", "(mul (+ 1 2) (/ 3 0 4))", "(/ (- 1) (mod 2 3))",
];

// Rebind literals by position. A compiled expression is checked against the
// interpreter and both existing numeric backends on identical binary64 data.
function bind(tree, values) {
  let i = 0;
  const visit = expr => typeof expr === "number" ? values[i++] : [expr[0], ...expr.slice(1).map(visit)];
  return visit(tree);
}

export const show = n => Object.is(n, -0) ? "-0" : String(n);

function* variations(width) {
  const edge = [
    0, -0, 1, -1, 2.5, -2.5, 0.5, -0.5, 0.49999999999999994, -0.5000000000000001,
    2 ** 52 + 1, Number.MIN_VALUE, -Number.MIN_VALUE, Number.MAX_VALUE, Infinity, -Infinity, NaN,
  ];
  if (width === 1) for (const x of edge) yield [x];
  if (width === 2) for (const x of edge) for (const y of edge) yield [x, y];
  if (width === 3) for (const x of edge) for (const y of edge) for (const z of edge) yield [x, y, z];
  if (width === 0) return;

  // Exercise exponents and subnormals that a uniform real-valued sample misses.
  let seed = 0x4b4c3236;
  const word = () => seed = (Math.imul(seed, 1664525) + 1013904223) >>> 0;
  const bits = Buffer.alloc(8);
  const number = () => {
    bits.writeUInt32LE(word(), 0);
    bits.writeUInt32LE(word(), 4);
    return bits.readDoubleLE(0);
  };
  for (let i = 0; i < 64; i++) yield Array.from({ length: width }, number);
}

export function prepare(sources, sweep = false) {
  const expressions = sources.map(parseExpression);
  const { source, rows } = compileRattle(expressions);
  const execution = new KidLispExecution();
  const lisp = new KidLisp({ execution });
  const api = { screen: { width: 1, height: 1 } };
  const requests = [], expected = [];
  for (const [tag, tree] of expressions.entries()) {
    const values = rows[tag];
    const slots = values.map((_, i) => "input" + i);
    const plan = compileNumeric(bind(tree, slots), { bindings: slots, fold: false });
    const wasm = instantiateNumericWasm(plan);
    const add = inputs => {
      execution.beginFrame(expected.length);
      const result = lisp.evaluate(bind(tree, inputs), api);
      if (!Object.is(runNumeric(plan, inputs), result) || !Object.is(wasm.run(inputs), result)) {
        throw new Error("Reference disagreement for " + sources[tag] + " with " + inputs.map(show).join(", "));
      }
      requests.push(encodeRequest(tag, inputs));
      expected.push(result);
    };
    add(values);
    if (sweep) for (const inputs of variations(values.length)) add(inputs);
  }
  return { source, requests, expected };
}

export function compare({ requests, expected }, results) {
  if (results.length !== expected.length) throw new Error("Wrong number of Rattle answers");
  for (const [i, value] of expected.entries()) {
    if (!Object.is(value, results[i])) {
      const packet = requests[i];
      const row = [];
      for (let j = 1; j < packet.length; j += 8) row.push(show(packet.readDoubleLE(j)));
      throw new Error("Expression " + packet[0] + " with [" + row.join(", ") +
        "] expected " + show(value) + ", got " + show(results[i]));
    }
  }
}
