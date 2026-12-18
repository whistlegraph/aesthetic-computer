// A host can opt in to a collection, a single tool, or a sequence. Leave
// existing seed arguments alone. Only explicitly named AC media is fetched.
import { npBrushes, acBrushes, npBrushAddress, findNPBrush, prepareNPBrush } from "./np-brushes.mjs";
import { isNPSource } from "./np-source.mjs";
import { proposalDefinition } from "./nopaint-proposals.mjs";

export function npSelection(params) {
  const mode = params[0];
  const named = mode === "mix" || mode === "playlist";
  if (!named && !/^(?:np|ac):/.test(mode)) return null;
  const tokens = named ? params.slice(1) : params;
  const words = tokens.length || mode !== "mix" ? tokens : ["np:all", "ac:all"];
  if (!words.length || words.length > 64) throw Error("Choose 1–64 brushes");
  const addresses = words.flatMap(word =>
    word === "np:all" ? npBrushes.map(npBrushAddress) :
    word === "ac:all" ? acBrushes.map(npBrushAddress) : [word]);
  if (addresses.length > 64 || !addresses.every(a => findNPBrush(a) || isNPSource(a))) {
    throw Error("Unknown or oversized No Paint selection");
  }
  return { addresses, playlist: mode === "playlist", tokens: params.slice() };
}

export async function prepareNPPicker(selection, api) {
  const prepared = new Map();
  const cache = new Map();
  // Deduplicate explicitly repeated entries. A playlist may use one stamp twice.
  for (const address of new Set(selection.addresses)) {
    prepared.set(address, await prepareNPBrush(address, api, cache));
  }
  const contracts = new Map(), assets = new Map();
  const catalog = selection.addresses.map(address => {
    const item = prepared.get(address);
    const { slug, label } = item.contract;
    contracts.set(slug, item.contract);
    for (const [key, image] of item.assets) assets.set(key, image);
    return proposalDefinition(slug) ?? { name: slug, label, weight: 1 };
  });
  return { contracts, assets, catalog,
    at: number => selection.playlist ? [catalog[number % catalog.length]] : catalog,
  };
}
