// 🔫 What kind of item a thing is, from its words: 'shoot', 'poke', 'throw'
// or null. Shared by the builders (a typed build) and the store (a thing
// placed before typed items existed, named by its prompt or its own name).
export const ITEM_KINDS = ['shoot', 'poke', 'throw'];
// A typed build is an item when its main noun is one: "a big gun" can be
// carried, "a house with a cannon on top" is a house. Only the words before
// the first "with", "on", "that"… are read. The ring's own kind wins.
const ITEM_WORDS = {
  shoot: /\b(smg|minigun|gun|pistol|blaster|ray ?gun|water ?gun|rifle|shotgun|revolver|uzi|musket|bazooka|launcher|slingshot|crossbow|bow(?! ?tie)|cannon|laser)s?\b/i,
  poke: /\b(sword|spear|hammer|axe|wand|lance|dagger|knife|katana|mace|trident|scythe|pickaxe|bat|club|staff|saber|sabre)s?\b/i,
  throw: /\b(ball|baseball|football|frisbee|bomb|grenade|dynamite|snowball|boomerang|dart|shuriken|pie|javelin)s?\b/i,
};
export function itemOf(prompt = '') {
  const head = String(prompt).split(/\b(?:with|on|that|which|holding|made of|in|under|over|next to|beside|and)\b/i)[0];
  return ITEM_KINDS.find((kind) => ITEM_WORDS[kind].test(head)) || null;
}

// 🔫 A gun that goes on firing while its trigger is held: the SMG and its kind (match.mjs useItem).
const AUTO_WORDS = /\b(smg|uzi|sub ?machine ?gun|machine ?gun|tommy ?gun|minigun|gatling ?gun)s?\b/i;
export function autoOf(prompt = '') {
  const head = String(prompt).split(/\b(?:with|on|that|which|holding|made of|in|under|over|next to|beside|and)\b/i)[0];
  return AUTO_WORDS.test(head);
}
export const autoOfObject = (first = '', name = '') => autoOf(first) || autoOf(name);
// 🔫 A gun that throws a spread of shot at one pull: the shotgun and its kind (match.mjs useItem, `scatter`).
const SCATTER_WORDS = /\b(shot ?gun|scatter ?gun|blunderbuss|boom ?stick|sawn[- ]off)s?\b/i;
export function scatterOf(prompt = '') {
  const head = String(prompt).split(/\b(?:with|on|that|which|holding|made of|in|under|over|next to|beside|and)\b/i)[0];
  return SCATTER_WORDS.test(head);
}
export const scatterOfObject = (first = '', name = '') => scatterOf(first) || scatterOf(name);

// A placed thing with no kind: its first prompt, or else its own name
// (a $code called in has only the code as its prompt; "; Pistol" names it).
export function itemOfObject(first = '', name = '') {
  return itemOf(first) || itemOf(name);
}

// 🎯 A thing built to be hit: it stands where it was built, takes every
// round, poke, throw and blast, and the page pops how much (match.mjs strike).
const TARGET_WORDS = /\b(scarecrows?|dumm(y|ies)|targets?|zombies?|bullseyes?|punching ?bags?|mannequins?|skeletons?|ghouls?|undead|training ?dumm(y|ies))\b/i;
export function targetOf(prompt = '') {
  const head = String(prompt).split(/\b(?:with|on|that|which|holding|made of|in|under|over|next to|beside|and)\b/i)[0];
  return TARGET_WORDS.test(head);
}
export function targetOfObject(first = '', name = '') {
  return targetOf(first) || targetOf(name);
}
