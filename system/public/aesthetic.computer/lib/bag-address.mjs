export const bagSigils = {tape: "!", kidlisp: "$", painting: "#"};

// Posted tape codes are alphanumeric. The s- prefix carries the arguments
// for a generated tape so its address works without a catalog or an upload.
const recipeWords = /^[a-z0-9.]+(?:~[a-z0-9.]+)*$/i;
export function generatedTapeAddress(recipe) {
  const match = /^video~(?:scrub|synth)(?:~(.+))?$/.exec(recipe);
  if (!match) return;
  const words = match[1] || "bed";
  if (recipeWords.test(words)) return "!s-" + words.replaceAll("~", "-");
}

export function generatedTapeRecipe(address) {
  if (!address?.startsWith("!s-")) return;
  const words = address.slice(3).replaceAll("-", "~");
  if (recipeWords.test(words)) return "video~scrub~" + words;
}

export function bagItemAddress({type, code}) {
  if (type === "piece") return generatedTapeAddress(code) || code;
  const sigil = bagSigils[type] || "";
  return code.startsWith(sigil) ? code : sigil + code;
}
