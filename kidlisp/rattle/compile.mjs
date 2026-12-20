// The plan and the contract take separate paths from the same KidLisp tree.
// Every literal becomes a binary64 input, so a checked function works for
// any values at those positions, including the next frame's values.
import { KidLisp } from "../../system/public/aesthetic.computer/lib/kidlisp.mjs";
import { KidLispExecution } from "../../system/public/aesthetic.computer/lib/kidlisp-execution.mjs";
import { numericOperationById } from "../../system/public/aesthetic.computer/lib/kidlisp-ops.mjs";
import { compileNumeric } from "../../system/public/aesthetic.computer/lib/kidlisp-plan.mjs";

export function parseExpression(source) {
  if (typeof source !== "string" || source.length > 4096) throw new RangeError("Expected up to 4096 characters");
  const lisp = new KidLisp({ execution: new KidLispExecution({ maxDepth: 16 }) });
  const forms = lisp.parse(source);
  if (lisp.lastParseError) throw lisp.lastParseError;
  if (lisp.lastValidationErrors) throw new SyntaxError(lisp.lastValidationErrors.join(", "));
  if (forms.length !== 1) throw new SyntaxError("Expected one KidLisp expression");
  return forms[0];
}

// Work directly from the tree so a mistake in the plan can't rewrite its own contract.
function contract(expr, bindings, inputs) {
  if (typeof expr === "string") return `x${bindings.indexOf(expr)}`;
  if (typeof expr === "number") {
    inputs.push(expr);
    return `x${bindings.length + inputs.length - 1}`;
  }
  const [name, ...children] = expr;
  const args = children.map(child => contract(child, bindings, inputs));
  const [first = "specs.zero", second] = args;
  const step = op => (a, b) => `(specs.${op} ${a} ${b})`;
  switch (name) {
    case "+": return args.reduce(step("plus"), "specs.zero");
    case "mul":
    case "*": return args.reduce(step("times"), "specs.one");
    case "-": return args.length === 1 ? `(specs.negate ${first})` : args.slice(1).reduce(step("minus"), first);
    case "/": return args.slice(1).reduce(step("over"), first);
    case "mod":
    case "%": return second ? step("modulo")(first, second) : "specs.zero";
    case "floor":
    case "ceil":
    case "round": return `(specs.${name === "round" ? "nearest" : name} ${first})`;
    default: throw new TypeError("Unsupported Rattle contract");
  }
}

// Straight-line code from the portable, unfolded numeric-v1 plan.
// Only generated identifiers and known operators enter the Rattle source.
function emitPlan(plan) {
  const body = [], stack = [];
  let slot = plan.bindings.length;
  const bind = expression => {
    const local = `v${body.length}`;
    body.push(`    let ${local}: Number = ${expression};`);
    return local;
  };
  for (const ins of plan.code) {
    if (ins.op === "input") {
      stack.push(`x${ins.slot}`);
      continue;
    }
    if (ins.op === "const") {
      stack.push(`x${slot++}`);
      continue;
    }
    const op = numericOperationById(ins.id).name;
    const args = stack.splice(stack.length - ins.count, ins.count);
    let value;
    if (op === "+" || op === "*") {
      value = bind(op === "+" ? "0.0" : "1.0");
      for (const x of args) value = bind(`${value} ${op} ${x}`);
    } else if (op === "-" || op === "/") {
      value = args[0] ?? bind("0.0");
      if (op === "-" && args.length === 1) value = bind(`-${value}`);
      for (const x of args.slice(1)) {
        value = bind(op === "/" ? `math::over(${value}, ${x})` : `${value} - ${x}`);
      }
    } else if (op === "%") {
      value = bind(args.length < 2 ? "0.0" : `math::modulo(${args[0]}, ${args[1]})`);
    } else if (op === "floor" || op === "ceil" || op === "round") {
      const x = args[0] ?? bind("0.0");
      value = bind(op === "round" ? `math::nearest(${x})` : `${x}.${op}()`);
    } else throw new TypeError("Unsupported Rattle operation");
    stack.push(value);
  }
  if (stack.length !== 1) throw new TypeError("Invalid result stack");
  return [...body, "    " + stack[0]].join("\n");
}

// The wire order is the explicit bindings, then literals in tree order.
export function compileRattle(expressions, { bindings = [] } = {}) {
  if (!Array.isArray(expressions) || !expressions.length || expressions.length > 32) {
    throw new RangeError("Expected 1 to 32 numeric expressions");
  }
  const functions = [], cases = [], rows = [];
  for (const [index, expr] of expressions.entries()) {
    const plan = compileNumeric(expr, { bindings, fold: false, maxDepth: 16, maxNodes: 64 });
    const inputs = [];
    const claim = contract(expr, bindings, inputs);
    const arity = bindings.length + inputs.length;
    if (arity > 32) throw new RangeError("At most 32 inputs per expression");
    const params = Array.from({ length: arity }, (_, i) => `x${i}: Number`).join(", ");
    const name = `expression_${index}`;
    functions.push([
      "#[total]",
      `fn ${name}(${params}) -> Number`,
      `    ensures { result ≡ ${claim} }`,
      "{", emitPlan(plan), "}",
    ].join("\n"));
    const args = Array(arity).fill("read_number()?").join(", ");
    cases.push(`        ${index} => Some(${name}(${args})),`);
    rows.push(inputs);
  }
  const source = [
    "use crate::math::{self, Number};", "use crate::read_number;", "",
    functions.join("\n\n"), "", "#[unconfined]", "pub fn run(tag: u8) -> Option<Number> {",
    "    match tag {", ...cases, "        _ => None,", "    }", "}", "",
  ].join("\n");
  return { source, rows };
}
