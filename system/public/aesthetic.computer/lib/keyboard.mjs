// ⌨ Keyboard
import { createNotepatKeyRoute } from "./notepat-chords.mjs";
import { notepatHasEditor } from "./notepat-focus.mjs";
import { MetaBrowser, Aesthetic, MacOS } from "./platform.mjs";

// TODO: Add more of these properties as needed:
//       https://developer.mozilla.org/en-US/docs/Web/API/KeyboardEvent

export class Keyboard {
  events = [];
  #lastKeyCodeDown;
  input;
  focusHandler;
  #held = new Set();
  #rebootSequence = []; // Track Ctrl+R+B sequence for reboot, Ctrl+R+R for quick tape
  #sequenceTimeout = null;
  needsImmediateOpen = false;

  constructor(dispatch = () => false, { isNotepat = () => false } = {}) {
    const emit = event => { if (!dispatch(event)) this.events.push(event); };
    const routeNotepat=createNotepatKeyRoute();
    const musicalFocus=()=>isNotepat()&&!notepatHasEditor(document.activeElement,this.input);
    window.addEventListener("keydown", (e) => {
      if (this.promptControls && (e.key === "Tab" || e.isComposing)) return;
      if(routeNotepat(e,true,musicalFocus(),emit))return;
      // console.log("⌨️ Key event:", e);

      this.#held.add(e.key);
      // Firefox "repeat" seems to be broken on linux, so here is
      // some redundancy. 22.07.29.17.43
      const repeat = e.code === this.#lastKeyCodeDown;
      this.#lastKeyCodeDown = e.code;

      // 🔄 Global Ctrl+R sequences: Ctrl+R+B (reboot), Ctrl+R+R (quick tape)
      if (e.ctrlKey && e.key.toLowerCase() === "r") {
        e.preventDefault(); // Prevent browser reload
        this.#rebootSequence = ["r"];
        // Clear sequence after 1 second if no follow-up
        clearTimeout(this.#sequenceTimeout);
        this.#sequenceTimeout = setTimeout(() => {
          this.#rebootSequence = [];
        }, 1000);
        return; // Don't process this event further
      } else if (this.#rebootSequence.length === 1 && this.#rebootSequence[0] === "r" && e.key.toLowerCase() === "b") {
        e.preventDefault();
        clearTimeout(this.#sequenceTimeout);
        this.#rebootSequence = [];
        console.log("🔄 Reboot sequence triggered: Ctrl+R+B");
        location.reload(); // Reload the page
        return; // Don't process this event further
      } else if (this.#rebootSequence.length === 1 && this.#rebootSequence[0] === "r" && e.key.toLowerCase() === "r") {
        // 📼 Quick tape sequence: Ctrl+R+R
        e.preventDefault();
        clearTimeout(this.#sequenceTimeout);
        this.#rebootSequence = [];
        console.log("📼 Quick tape sequence triggered: Ctrl+R+R");
        // Send a keyboard event that disk.mjs can listen for
        this.events.push({
          name: "keyboard:quick-tape",
          key: "QuickTape",
          ctrl: true,
        });
        return; // Don't process this event further
      } else if (this.#rebootSequence.length > 0 && e.key.toLowerCase() !== "control") {
        // Any other key cancels the sequence (except holding Ctrl)
        clearTimeout(this.#sequenceTimeout);
        this.#rebootSequence = [];
      }

      // Send a parent message to defocus the ac extension.
      if (e.key === "a" && e.ctrlKey && e.altKey) {
        // console.log("Sending defocus...");
        window.parent?.postMessage({ type: "vscode-extension:defocus" }, "*");
      }

      const keyboardFocused = this.focusHandler(e); // Focus DOM input field
      //                                               as neded for text entry.

      if (keyboardFocused) return;
      // Skip any initial keyboard event.

      // Skip sending most keyboard events from here if we are using text input
      // which generates a synthetic keyboard event back
      //  in `bios` under `Keyboard`
      const mediaKey = isMediaKey(e.key);
      if (
        document.activeElement === this.input &&
        // Remaps "Unidentified" to "Backspace" below, avoiding `Enter` code.
        //(MetaBrowser && e.which !== 13) &&
        !mediaKey &&
        e.key !== "Unidentified" &&
        e.key !== "Escape" &&
        e.key !== "Delete" &&
        e.key !== "ArrowUp" &&
        e.key !== "ArrowDown" &&
        e.key !== "ArrowLeft" &&
        e.key !== "ArrowRight"
      )
        return;

      // Canvas keys belong to the piece. Let WebKit deliver the real event,
      // then cancel its text/scroll fallback so AppKit does not beep on each
      // unhandled note or repeat. DOM editors and Command shortcuts keep their
      // native editing behavior.
      const editing = e.target?.closest?.('input, textarea, select, [contenteditable]:not([contenteditable="false"])');
      if (Aesthetic && MacOS && !e.metaKey && !e.isComposing && !editing) {
        e.preventDefault();
      }

      // TODO: Debug keyboard prompt on every device again.
      // console.log(piece, e.key, document.activeElement);

      // Remap `Unidentified` to `Backspace` for the Meta Quest Browser. 22.10.24.16.18
      let key = e.key;
      if (e.key === "Unidentified" && e.which === 8) key = "Backspace";
      // if (e.key === "Unidentified" && e.which === 13) key = "Enter";

      // Send a normal keyboard message if we are anywhere else.
      emit({
        name: "keyboard:down:" + parseKey(key),
        key,
        code: e.code,
        repeat: e.repeat || repeat,
        caps: e.getModifierState?.("CapsLock"),
        shift: e.shiftKey,
        alt: e.altKey,
        ctrl: e.ctrlKey,
        meta: e.metaKey,
        velocity: e.velocity ?? 127, // Support velocity from custom events (0-127)
      });

      if (e.key === "ArrowUp" || e.key === "Tab") e.preventDefault();

      // Prevent Alt and Ctrl chrome shortcut.
      if (e.altKey && (e.key.toLowerCase() === "e" || e.key.toLowerCase() === "f" || e.key.toLowerCase() === "d")) e.preventDefault();
      if (e.ctrlKey && (e.key.toLowerCase() === "d" || e.key.toLowerCase() === "n" || e.key.toLowerCase() === "p" || e.key.toLowerCase() === "s")) e.preventDefault();
    });

    window.addEventListener("keyup", (e) => {
      if (this.promptControls && (e.key === "Tab" || e.isComposing)) return;
      if(routeNotepat(e,false,musicalFocus(),emit))return;
      this.#held.delete(e.key);
      emit({
        name: "keyboard:up:" + parseKey(e.key),
        key: e.key, code: e.code, shift: e.shiftKey, caps: e.getModifierState?.("CapsLock"),
      });
      this.#lastKeyCodeDown = null;
    });

    document.addEventListener("visibilitychange", () => {
      if (document.hidden) {
        // Trigger keyup event for each held key
        this.#held.forEach((key) => {
          document.dispatchEvent(
            new KeyboardEvent("keyup", {
              key: key,
              bubbles: true,
              cancelable: true,
            }),
          );
        });
      }
    });
  }
}

function parseKey(key) {
  let parsedKey = key.toLowerCase();
  if (parsedKey === " ") parsedKey = "space";
  return parsedKey;
}

function isMediaKey(key) {
  if (!key) return false;
  return key.startsWith("Media") || key.startsWith("AudioVolume");
}
