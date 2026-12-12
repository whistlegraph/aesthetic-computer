// Aesel's settings arrive as AESEL_* in the environment. Entry points import
// this first, before anything reads process.env.
//
// No node: imports on purpose — the phone runs this under a shimmed `process`.

export function adoptLegacyEnv(env = process.env) {
  return env;
}

// What Aesel hands a child: the variables that are set.
export function bothNames(vars) {
  const out = {};
  for (const [key, value] of Object.entries(vars)) if (value !== undefined) out[key] = value;
  return out;
}
