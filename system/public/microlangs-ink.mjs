import { splitColorCodes } from "/aesthetic.computer/lib/color-codes.mjs";
import { buildColoredMelodyString } from "/aesthetic.computer/lib/melody-highlighter.mjs";
import { buildMelodyState, parseClockMelody } from "/aesthetic.computer/lib/melody-parser.mjs";
import { colorFadeExpression, colorizeColorName, generateNopaintHUDLabel } from "/aesthetic.computer/lib/color-highlighting.mjs";
import { getNoteColor } from "/aesthetic.computer/lib/note-colors.mjs";

const mark = (color, text) => `\\${color}\\${text}`;
const stageColors = ["red", "255,127,0", "yellow", "0,200,0", "0,150,255", "155,0,255", "255,0,127"];
let kidlisp;

function melody(text) {
  return buildColoredMelodyString(text, buildMelodyState(parseClockMelody(text)));
}

async function colorCodes(text, syntax) {
  switch (syntax) {
    case "clock":
      return "clock " + melody(text.slice(6));
    case "keys":
      return text.replace(/[a-z]/gi, key => {
        const note = parseClockMelody(key).tracks[0][0];
        return mark(getNoteColor(note.note), key);
      });
    case "melody":
      return melody(text);
    case "lisp": {
      const { KidLisp } = await import("/aesthetic.computer/lib/kidlisp.mjs");
      kidlisp ??= new KidLisp();
      kidlisp.isEditMode = true;
      kidlisp.syntaxHighlightSource = text;
      return kidlisp.buildColoredKidlispString();
    }
    case "chat": {
      const { parseMessageElements, applyColorCodes, defaultColorTheme } = await import("/aesthetic.computer/lib/chat-highlighting.mjs");
      return applyColorCodes(text, parseMessageElements(text), defaultColorTheme);
    }
    case "color":
      return text.startsWith("fade:") ? colorFadeExpression(text) : colorizeColorName(text);
    case "brush": {
      const [brush, ...args] = text.split(" ");
      const colon = brush.indexOf(":");
      const name = colon < 0 ? brush : brush.slice(0, colon);
      const mods = brush.slice(name.length);
      return generateNopaintHUDLabel(name, args.map(arg => /^\d+$/.test(arg) ? Number(arg) : arg), args, mods);
    }
    case "stage":
      return text.replace(/./g, c => mark(stageColors[c.charCodeAt(0) - 65] || "gray", c));
    case "lyrics":
      return text.replace(/\b([A-G])(:)([^ ]+)/g, (_, note, colon, word) =>
        mark(getNoteColor(note.toLowerCase()), note) + mark("gray", colon) + mark("white", word));
    case "card":
      return text.replace(/([2-9tjqka])([cdhs])\b/i, (_, rank, suit) =>
        mark("white", rank) + mark(/[hd]/i.test(suit) ? "red" : "silver", suit));
    default:
      return text.replace(/(-?\d+(?:\.\d+)?)|([:@~,/-])|([^\s:@~,/-]+)/g,
        (part, number, separator) => mark(number ? "yellow" : separator ? "gray" : "white", part));
  }
}

// Disk's HUD emits alternating text and ink codes. Keep the copyable notation
// intact even when a runtime label abbreviates a token for the canvas.
export async function highlight(node) {
  const text = node.textContent;
  const parts = splitColorCodes(await colorCodes(text, node.dataset.ink));
  if (node.textContent !== text || parts.filter((_, i) => i % 2 === 0).join("") !== text) return;
  const fragment = document.createDocumentFragment();
  fragment.append(parts[0]);
  for (let i = 1; i < parts.length; i += 2) {
    if (!parts[i + 1]) continue;
    const color = /^\d+\s*,/.test(parts[i]) ? `rgb(${parts[i]})` : parts[i];
    const token = document.createElement("i");
    if (CSS.supports("color", color)) token.style.setProperty("--ink", color);
    token.textContent = parts[i + 1];
    fragment.append(token);
  }
  node.replaceChildren(fragment);
}
