// Geometry and the texture loader share one name table. Building a model
// on the server does not need the browser's loaders, HUD or sign-in code.
const names = [], keys = new Map();
export const keyOf = (name) => {
  if (!keys.has(name)) { keys.set(name, names.length); names.push(name); }
  return keys.get(name);
};
export const nameOf = (key) => names[key] ?? null;
