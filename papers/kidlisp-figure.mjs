// Static print treatment of the shared editor tokens. Never evaluate a program.
import {
  tokenizeWithPositions, getTokenType, TOKEN_TYPES as T,
  colorFadeExpression, colorRainbow, colorZebra, cssColors, staticColorMap,
} from "../shared/kidlisp-syntax.mjs";

// KidLisp '26 palette, darkened for the cream background in ac-paper-table.sty.
const ink = {
  [T.COMMENT]: "625E65", [T.STRING]: "815000",
  [T.NUMBER]: "B01257", [T.RGB_CHANNEL]: "B01257",
  [T.TIMING]: "865100", [T.TIMING_CYCLE]: "865100",
  [T.FUNCTION]: "00647A", [T.SPECIAL_FORM]: "712B96",
  [T.MATH_OPERATOR]: "12652D", [T.IDENTIFIER]: "93430B",
  [T.EMBEDDED_CODE]: "116834", [T.PAINTING_REF]: "A12970", [T.TAPE_REF]: "155D76",
};
const neutral = "443A55";

// Retain the hues of named colors and each letter of "rainbow". Scale bright
// channels together until contrast against the paper tint exceeds 4.5:1.
function printedColor(color) {
  const rgb = Array.isArray(color) ? color
    : color.startsWith("#") ? color.slice(1).match(/../g).map(v => parseInt(v, 16))
    : color.includes(",") ? color.split(",").map(Number)
    : Object.hasOwn(cssColors, color) ? cssColors[color] : null;
  if (!rgb || rgb.length !== 3 || !rgb.every(v => Number.isInteger(v) && v >= 0 && v <= 255)) return neutral;
  let [r,g,b] = rgb;
  const linear = v => v <= 10 ? v / 3294.6 : ((v / 255 + 0.055) / 1.055) ** 2.4;
  while (0.2126 * linear(r) + 0.7152 * linear(g) + 0.0722 * linear(b) > 0.15) {
    [r,g,b] = [r,g,b].map(v => Math.floor(v * 0.95));
  }
  return [r,g,b].map(v => v.toString(16).padStart(2, "0")).join("").toUpperCase();
}

function segments(token, tokens, i) {
  const type = getTokenType(token, tokens, i);
  const one = color => [{text: token, color}];
  if (type === T.COLOR_NAME) return one(printedColor(token.toLowerCase()));
  if (type === T.COLOR_CODE) return one(printedColor(staticColorMap[Number(token.slice(1))] || "orange"));
  if (type === T.PATTERN_CODE && /^p[01]$/i.test(token)) {
    return (token[1] === "0" ? colorRainbow : colorZebra)(token)
      .map(({text, color}) => ({text, color: printedColor(color)}));
  }
  if (type === T.FADE || type === T.RAINBOW || type === T.ZEBRA) {
    const parts = type === T.FADE ? colorFadeExpression(token)
      : type === T.RAINBOW ? colorRainbow(token) : colorZebra(token);
    // An unrecognized fade modifier must survive verbatim, even if the editor
    // doesn't emit a color span for it yet.
    if (parts.map(p => p.text).join("") !== token) return one(ink[T.FUNCTION]);
    return parts.map(({text,color}) => ({text, color: printedColor(color)}));
  }
  if (token === "repeat") return one("9A1986");
  if (token === "?") return one(ink[T.SPECIAL_FORM]);
  return one(ink[type] || neutral);
}

// Only fixed TeX commands and hex colors reach the typesetter. Keep literal
// backslashes, braces, comments, whitespace and references printable as data.
function literal(text) {
  return text.replace(/[\\{}$#%&_^~ ]/g, ch =>
    ch === " " ? "\\space{}" : "\\char" + ch.charCodeAt(0) + "{}");
}

export function renderKidLisp(source) {
  const text = source.replace(/\r\n?/g, "\n").replace(/\n$/, "");
  if (!text.trim()) throw new Error("Empty KidLisp figure");
  const spans = tokenizeWithPositions(text);
  const tokens = spans.map(t => t.value);
  const lines = [""];
  function append(raw, color) {
    for (const [i, part] of raw.split("\n").entries()) {
      if (i) lines.push("");
      if (!part) continue;
      const body = literal(part.replaceAll("\t", "  "));
      lines[lines.length - 1] += color ? "\\textcolor[HTML]{" + color + "}{" + body + "}" : body;
    }
  }
  let cursor = 0;
  for (const [i, {value, pos}] of spans.entries()) {
    append(text.slice(cursor, pos));
    for (const part of segments(value, tokens, i)) append(part.text, part.color);
    cursor = pos + value.length;
  }
  append(text.slice(cursor));
  return lines.map(line => "\\acKLline{" + line + "}\n").join("");
}
