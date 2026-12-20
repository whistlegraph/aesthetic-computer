// filter, 24.04.10.19.23
// This module filters words for obscenities.

import {
  RegExpMatcher,
  englishDataset,
  englishRecommendedTransformers,
  collapseDuplicatesTransformer,
  createSimpleTransformer,
  remapCharactersTransformer,
  resolveConfusablesTransformer,
  skipNonAlphabeticTransformer,
  toAsciiLowerCaseTransformer,
  DataSet,
  pattern,
} from "obscenity";

const aestheticDataset = new DataSet()
  .addAll(englishDataset)
  .addPhrase((phrase) =>
    phrase
      .setMetadata({ originalWord: "beaner" })
      .addPattern(pattern`bean er`)
      .addPattern(pattern`beaner`),
  )
  .addPhrase((phrase) =>
    phrase.setMetadata({ originalWord: "nig" }).addPattern(pattern`nlg`),
  )
  .addPhrase((phrase) =>
    phrase.setMetadata({ originalWord: "n i g a" }).addPattern(pattern`n ig a`),
  )
  .addPhrase((phrase) =>
    phrase.setMetadata({ originalWord: "fuck" }).addPattern(pattern`f u ck`),
  )
  .addPhrase((phrase) =>
    phrase.setMetadata({ originalWord: "pegging" }).addPattern(pattern`pegging`),
  )
  .addPhrase((phrase) =>
    phrase
      .setMetadata({ originalWord: "nigger" })
      .addPattern(pattern`n!gger`)
      .addPattern(pattern`nig hair`)
      .addPattern(pattern`n ig a`)
      .addPattern(pattern`n_?_g_g_e_r`)
      .addPattern(pattern`n?66er`)
      .addPattern(pattern`n***er`)
      .addPattern(pattern`reggin`)
      .addPattern(pattern`n*gger`),
  );

const matcher = new RegExpMatcher({
  ...aestheticDataset.build(),
  ...englishRecommendedTransformers,
});

const whitelist = new Set(["rapper", "arse"]);

// Separators, repeated letters and lookalikes. Joining every English word in
// the main list would flag ordinary sentences ("finish it", "of a game").
// Keep short forms bounded and leave two g's distinct from one (e.g. Niger).
const slurPatterns = {
  phaggot: pattern`phag[g]ot`,
  faggot: pattern`fag[g]ot`,
  phaqot: pattern`phaq[q]ot`,
  faqot: pattern`faq[q]ot`,
  phaggit: pattern`phag[g]it`,
  faggit: pattern`fag[g]it`,
  nigger: pattern`nigger`,
  nigga: pattern`nigga`,
  phag: pattern`phag[g][s]`,
  fag: pattern`fag[g][s]`,
};

const joined = new RegExpMatcher({
  blacklistedTerms: Object.entries({
    ...slurPatterns,
    fuck: pattern`fuck`,
    shit: pattern`shit`,
    bitch: pattern`bitch`,
    cunt: pattern`cunt`,
  }).map(([id, pattern]) => ({ id, pattern })),
  whitelistedTerms: [
    "snigger", "phagotroph", "phagotherap", "phagotyp", "esophagotom",
    "contrafagotto", "unfagoted", "shitake", "shiitake",
  ],
  whitelistMatcherTransformers: englishRecommendedTransformers.whitelistMatcherTransformers,
  blacklistMatcherTransformers: [
    // Normalize styled letters individually to retain the source indices.
    createSimpleTransformer((c) => c < 128 ? c : String.fromCodePoint(c).normalize("NFKD").codePointAt(0)),
    resolveConfusablesTransformer(),
    toAsciiLowerCaseTransformer(),
    remapCharactersTransformer({ a: "@4", e: "3", g: "69", i: "1!|", o: "0", s: "$5", t: "7+" }),
    // Collapse repeats inside each word before joining words. Otherwise
    // the last letter in "up" can swallow the first p in the next word.
    createSimpleTransformer((c) => /[a-z\s]/u.test(String.fromCodePoint(c)) ? c : undefined),
    collapseDuplicatesTransformer({ customThresholds: new Map([["g", 2]]) }),
    skipNonAlphabeticTransformer(),
  ],
});

function joinedMatches(text) {
  return joined.getAllMatches(text).filter(({ termId, startIndex, endIndex }) => {
    const startsWord = !/[\p{L}\p{N}]/u.test(text[startIndex - 1] || "");
    if (termId === "phag" || termId === "fag") {
      return startsWord && /^[g69]*[s5]?(?:$|[^\p{L}\p{N}])/iu.test(text.slice(endIndex + 1));
    }
    if (termId === "phaggit" || termId === "faggit") {
      return startsWord && !/[a-z]/i.test(text[endIndex + 1] || "");
    }
    // Allow long slurs in compound handles, but never start halfway
    // through another word when joining a sentence.
    return startsWord || (Object.hasOwn(slurPatterns, termId) && !/\s/u.test(text.slice(startIndex, endIndex + 1)));
  });
}

// Handles, speaker names and voiced chat have no link exemption. Keep indices
// in the original string (including UTF-16 pairs), never the folded spelling.
export function filterPlainText(text, debug = false) {
  const matches = [...matcher.getAllMatches(text), ...joinedMatches(text)];
  if (!matches.length) return text;
  if (debug) console.log("Profanity filter matches:", matches.length);
  matches.sort((a, b) => a.startIndex - b.startIndex);
  let out = "", cursor = 0;
  for (const { startIndex, endIndex } of matches) {
    if (endIndex < cursor) continue;
    const start = Math.max(cursor, startIndex);
    let end = endIndex + 1;
    while (end < text.length && !/\s/u.test(text[end])) end++;
    const word = text.slice(start, end);
    if (whitelist.has(word.toLowerCase())) continue;
    out += text.slice(cursor, start) + word.replace(/\S/g, "_");
    cursor = end;
  }
  return out + text.slice(cursor);
}

// Preserve ordinary links for AC's click-to-reveal UI without using a
// placeholder that a sender can forge. Never exempt @mentions or treat
// a bare "www.word" handle as a URL.
const urlRegex = /(?<![\w@])(?:https?:\/\/|www\.)(?:[^\s./]+\.)+[^\s./]+\S*/gi;
export function filter(text, debug = false) {
  let out = "", cursor = 0;
  for (const match of text.matchAll(urlRegex)) {
    const { index } = match;
    const url = match[0];
    out += filterPlainText(text.slice(cursor, index), debug);
    const hide = joinedMatches(url).some(({ termId }) => Object.hasOwn(slurPatterns, termId));
    out += hide ? "_".repeat(url.length) : url;
    cursor = index + url.length;
  }
  return out + filterPlainText(text.slice(cursor), debug);
}

export function isSensitiveUrl(url) {
  return matcher.hasMatch(url) || joinedMatches(url).length > 0;
}
