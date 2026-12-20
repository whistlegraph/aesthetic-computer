// Public chat text follows the room's language policy. Names never get the
// link exemption, including external labels and handles created before signup
// rules changed.
import { profanityFiltered } from "./chat-capabilities.mjs";
import { filter, filterPlainText } from "./filter.mjs";

export function chatText(channel, text, debug = false) {
  if (typeof text !== "string") return "";
  return profanityFiltered(channel) ? filter(text, debug) : text;
}

export function chatName(name) {
  if (typeof name !== "string") return "";
  return name.startsWith("@") ? "@" + filterPlainText(name.slice(1)) : filterPlainText(name);
}

// Only the font IDs supported by disks/chat.mjs may travel with a message.
export function chatFont(font) {
  return font === "matrix" || font === "unifont" ? font : "font_1";
}
