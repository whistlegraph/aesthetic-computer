// spell-words, 26.12.28
// The words of the spelling games, by themselves: the games draw from them
// (lib/onebut-spell.mjs) and the voice is recorded from them
// (pop/bin/spell-said.mjs). It imports nothing.

// 📖 The words: plain things, each spelled the one way.
export const words = {
  3: "cat dog sun hat bug cup pig bed fox jam bus pen map net owl key toy egg ant bee cow hen jar leg mud nut pan rug web zip",
  4: "frog fish cake bird tree ship bell drum kite leaf snow bear duck milk book hand lamp nose ring sock wave moon star boat coin door fork goat king lion nest pond rope seed tent worm",
  5: "apple cloud grape heart house lemon mouse piano robot smile tiger train water zebra bread chair clock horse juice plant queen snake spoon truck whale",
};
for (const n in words) words[n] = words[n].split(" ");
export const all = new Set(Object.values(words).flat());
// Words that are often spelled wrong, each with two ways it is.
export const tricky = [
  ["friend", "freind", "frend"], ["because", "becuase", "becaus"], ["people", "peple", "poeple"], ["little", "littel", "litle"],
  ["school", "scool", "shcool"], ["again", "agian", "agen"], ["said", "sed", "siad"], ["which", "wich", "whitch"],
  ["would", "woud", "wuold"], ["every", "evry", "evrey"], ["many", "meny", "mnay"], ["water", "wator", "watre"],
  ["beautiful", "beutiful", "beautifull"], ["different", "diffrent", "diferent"], ["together", "togehter", "togather"],
  ["tomorrow", "tommorow", "tomorow"], ["animal", "animul", "aminal"], ["enough", "enuff", "enoguh"], ["thought", "thot", "thougt"],
  ["laugh", "laff", "luagh"], ["answer", "anser", "awnser"], ["island", "iland", "ilsand"], ["believe", "beleive", "belive"],
  ["weird", "wierd", "weerd"], ["really", "realy", "raelly"], ["pretty", "prety", "pritty"], ["orange", "ornge", "oragne"],
  ["purple", "purpel", "pruple"], ["yellow", "yelow", "yello"], ["minute", "minit", "minut"],
];
// Everything a round can end on, for the voice that says it (pop/bin/spell-said.mjs).
export const spoken = [...all, ...tricky.map(([right]) => right)];
