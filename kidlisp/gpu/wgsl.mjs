// KidLisp → WGSL, a first experiment (2026-12-06, @jeffrey: "i wonder if our
// application logic can run on the gpu … maybe via a kidlisp subset … then we
// could be like isomorphic?").
//
// One KidLisp form, two back ends. `compile(source)` reads `later` forms
// that are pure functions of numbers and gives back the same functions twice:
// as JavaScript, and as WGSL for a shader. Nothing here touches the real
// evaluator (lib/kidlisp.mjs); the meanings below are copied from it, so a
// form in this subset says the same thing in all three places.
//
// The subset:
//   (later name a b c (form) (form) …)   a function; its value is its last form
//   (def v form)                          a name for a value, inside a function
//   (if test then else other)             both branches one form each
//   + - * / % mod   > < =   sin cos tan abs sqrt floor ceil exp sign
//   min max pow atan2 clamp   numbers, names, calls to other `later`s
//
// Left out, because a shader has no place for them: strings, lists, `repeat`,
// `once`, timing words, drawing, the network, and a function that calls
// itself. A comparison is 1 or 0 where a number is wanted.

// 📖 Read: source text → nested arrays of words and numbers.
export function read(source) {
  const words = source.replace(/;[^\n]*/g, "").match(/[()]|[^\s()]+/g) || [];
  let at = 0;
  const form = () => {
    const word = words[at++];
    if (word === undefined) throw new Error("kidlisp/gpu: a form is not closed");
    if (word === ")") throw new Error("kidlisp/gpu: a stray )");
    if (word !== "(") return /^-?(\d+\.?\d*|\.\d+)$/.test(word) ? Number(word) : word;
    const list = [];
    while (words[at] !== ")") list.push(form());
    at++;
    return list;
  };
  const forms = [];
  while (at < words.length) forms.push(form());
  return forms;
}

// 🧮 The words of the subset: how many values each takes (0 = any number of
// them) and how it is written in each language. `a` is the list of values
// already written out.
const fold = (sign, empty) => (a) => (a.length ? `(${a.join(` ${sign} `)})` : empty);
const WORDS = {
  "+": { js: fold("+", "0"), wgsl: fold("+", "0.0") },
  "*": { js: fold("*", "1"), wgsl: fold("*", "1.0") },
  "-": {
    js: (a) => (a.length === 1 ? `(-${a[0]})` : fold("-", "0")(a)),
    wgsl: (a) => (a.length === 1 ? `(-${a[0]})` : fold("-", "0.0")(a)),
  },
  // (The evaluator passes over a divisor of zero, and a remainder by zero is 0.)
  "/": {
    js: (a) => a.slice(1).reduce((acc, b) => `kl_div(${acc}, ${b})`, a[0] ?? "0"),
    wgsl: (a) => a.slice(1).reduce((acc, b) => `kl_div(${acc}, ${b})`, a[0] ?? "0.0"),
  },
  "%": { takes: 2, js: (a) => `kl_mod(${a.join(", ")})`, wgsl: (a) => `kl_mod(${a.join(", ")})` },
  ">": { takes: 2, test: true, js: (a) => `(${a[0]} > ${a[1]})`, wgsl: (a) => `(${a[0]} > ${a[1]})` },
  "<": { takes: 2, test: true, js: (a) => `(${a[0]} < ${a[1]})`, wgsl: (a) => `(${a[0]} < ${a[1]})` },
  "=": { takes: 2, test: true, js: (a) => `(${a[0]} === ${a[1]})`, wgsl: (a) => `(${a[0]} == ${a[1]})` },
  sqrt: { takes: 1, js: (a) => `Math.sqrt(Math.max(0, ${a}))`, wgsl: (a) => `sqrt(max(0.0, ${a}))` },
  min: { js: (a) => `Math.min(${a.join(", ")})`, wgsl: (a) => a.reduce((acc, b) => `min(${acc}, ${b})`) },
  max: { js: (a) => `Math.max(${a.join(", ")})`, wgsl: (a) => a.reduce((acc, b) => `max(${acc}, ${b})`) },
  clamp: { takes: 3, js: (a) => `Math.max(${a[1]}, Math.min(${a[2]}, ${a[0]}))`, wgsl: (a) => `max(${a[1]}, min(${a[2]}, ${a[0]}))` },
};
WORDS.mul = WORDS["*"];
WORDS.mod = WORDS["%"];
for (const name of ["sin", "cos", "tan", "abs", "floor", "ceil", "exp", "sign"])
  WORDS[name] = { takes: 1, js: (a) => `Math.${name}(${a.join(", ")})`, wgsl: (a) => `${name}(${a.join(", ")})` };
for (const name of ["pow", "atan2"])
  WORDS[name] = { takes: 2, js: (a) => `Math.${name}(${a.join(", ")})`, wgsl: (a) => `${name}(${a.join(", ")})` };

// What both languages need beside the functions themselves.
const HELP = {
  js: `const kl_div = (a, b) => (b !== 0 ? a / b : a);
const kl_mod = (a, b) => (b !== 0 ? a % b : 0);`,
  wgsl: `fn kl_div(a: f32, b: f32) -> f32 { return select(a, a / b, b != 0.0); }
fn kl_mod(a: f32, b: f32) -> f32 { return select(0.0, a % b, b != 0.0); }`,
};

const plain = (name) => String(name).replace(/[^A-Za-z0-9_]/g, "_"); // (a name with a dash in it is written with an underscore)
const number = (n, lang) => (lang === "wgsl" && Number.isInteger(n) ? `${n}.0` : String(n));

// ✍️ Write one form out in `lang`. `scope` holds the names it may use and
// `made` the functions already defined. `wants` is "test" where a yes or no
// is wanted (an `if`'s first form) and "number" everywhere else.
function write(form, lang, scope, made, wants = "number") {
  const asked = (text, isTest) => {
    if (isTest === (wants === "test")) return text;
    if (isTest) return lang === "wgsl" ? `select(0.0, 1.0, ${text})` : `(${text} ? 1 : 0)`;
    return lang === "wgsl" ? `(${text} != 0.0)` : `(${text} !== 0)`;
  };
  if (typeof form === "number") return asked(number(form, lang), false);
  if (typeof form === "string") {
    if (!scope.has(form)) throw new Error(`kidlisp/gpu: "${form}" is not a name here`);
    return asked(plain(form), false);
  }
  const [head, ...rest] = form;
  if (head === "if") {
    const split = rest.indexOf("else");
    if (split !== 2 || rest.length !== 4)
      throw new Error("kidlisp/gpu: write `if` as (if test then else other), one form each side");
    const test = write(rest[0], lang, scope, made, "test");
    const then = write(rest[1], lang, scope, made), other = write(rest[3], lang, scope, made);
    // (Both sides are worked out and one is chosen: they are pure, so nothing is lost by it.)
    return asked(lang === "wgsl" ? `select(${other}, ${then}, ${test})` : `(${test} ? ${then} : ${other})`, false);
  }
  const values = rest.map((value) => write(value, lang, scope, made));
  const word = WORDS[head];
  if (word) {
    if (word.takes && values.length !== word.takes)
      throw new Error(`kidlisp/gpu: \`${head}\` takes ${word.takes}, given ${values.length}`);
    if (!word.takes && head !== "+" && head !== "*" && head !== "mul" && !values.length)
      throw new Error(`kidlisp/gpu: \`${head}\` needs a value`);
    return asked(word[lang](values), !!word.test);
  }
  const fn = made.get(head);
  if (!fn) throw new Error(`kidlisp/gpu: \`${head}\` is not in the subset, or is used before it is made`);
  if (values.length !== fn.params.length)
    throw new Error(`kidlisp/gpu: \`${head}\` takes ${fn.params.length}, given ${values.length}`);
  return asked(`${plain(head)}(${values.join(", ")})`, false);
}

// One `later` form, in `lang`.
function writeLater([, name, ...rest], lang, made) {
  const first = rest.findIndex(Array.isArray); // (the names up to the first form are what it takes, as the evaluator has it)
  if (typeof name !== "string" || first < 0) throw new Error("kidlisp/gpu: write (later name a b (form) …)");
  const params = rest.slice(0, first), body = rest.slice(first);
  const scope = new Set(params), lines = [];
  body.forEach((form, i) => {
    const last = i === body.length - 1;
    if (Array.isArray(form) && form[0] === "def") {
      if (last || form.length !== 3 || typeof form[1] !== "string") throw new Error("kidlisp/gpu: write (def name form), and not as the last form");
      lines.push(`  ${lang === "wgsl" ? "let" : "const"} ${plain(form[1])} = ${write(form[2], lang, scope, made)};`);
      scope.add(form[1]);
    } else if (last) lines.push(`  return ${write(form, lang, scope, made)};`);
    else throw new Error("kidlisp/gpu: only `def` may stand before a function's last form");
  });
  made.set(name, { params });
  const takes = params.map((p) => (lang === "wgsl" ? `${plain(p)}: f32` : plain(p))).join(", ");
  const opens = lang === "wgsl" ? `fn ${plain(name)}(${takes}) -> f32 {` : `function ${plain(name)}(${takes}) {`;
  return [opens, ...lines, "}"].join("\n");
}

// 🚪 The door. `source` is KidLisp text of `later` forms; the answer holds
// the WGSL text, the JavaScript text, the functions themselves (`fns`, by
// their KidLisp names) and what each takes (`params`).
export function compile(source) {
  const laters = read(source);
  for (const form of laters)
    if (!Array.isArray(form) || form[0] !== "later") throw new Error("kidlisp/gpu: only `later` forms at the top");
  const out = {};
  for (const lang of ["js", "wgsl"]) {
    const made = new Map();
    out[lang] = [HELP[lang], ...laters.map((form) => writeLater(form, lang, made))].join("\n");
    out.params = Object.fromEntries([...made].map(([name, { params }]) => [name, params]));
  }
  const names = Object.keys(out.params);
  const made = new Function(`${out.js}\nreturn { ${names.map((n) => `${JSON.stringify(n)}: ${plain(n)}`).join(", ")} };`)();
  return { wgsl: out.wgsl, js: out.js, fns: made, params: out.params };
}

// 🌊 The demo: a soft body's wobble, a corner at a time. Where the corner
// rests (x y z), the time, how far it may move and how fast: three forms,
// one for each of the place it is moved to. (Three numbers out as three
// forms: the subset has no vectors yet.)
export const WOBBLE = `
(later wave along t speed
  (sin (+ (* along 3.1) (* t speed))))

(later swell y amount
  (def high (clamp (/ (+ y 1) 2) 0 1))
  (* amount (* high high)))

(later wobble_x x y z t amount speed
  (+ x (* (swell y amount) (wave z t speed))))

(later wobble_y x y z t amount speed
  (def squash (* 0.25 (swell y amount) (cos (* t speed 2))))
  (if (> y 0) (+ y squash) else y))

(later wobble_z x y z t amount speed
  (+ z (* (swell y amount) (wave x t (* speed 1.3)))))
`;
