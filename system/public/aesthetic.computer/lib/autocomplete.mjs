// Autocomplete, 2026.01.10
// A reusable autocomplete system for text inputs.
// Supports multiple triggers (@handles, $codes, commands, etc.)

/* #region 📚 README
  Usage:
    import { Autocomplete } from "../lib/autocomplete.mjs";
    
    const ac = new Autocomplete({
      triggers: {
        "@": {
          fetch: async (query) => {
            const res = await fetch(`/api/handles?search=${query}&limit=8`);
            const data = await res.json();
            return data.handles.map(h => ({ text: h, display: `@${h}` }));
          },
          minChars: 1,
          color: [255, 100, 180], // pink for handles
        },
        "$": {
          fetch: async (query) => [...], // KidLisp codes
          color: [100, 220, 255],
        },
      },
      maxResults: 8,
    });

    // In paint():
    ac.paint({ ink, write, box, screen });

    // In act():
    const handled = ac.act(event, inputText, cursorPos);
    if (handled) return; // autocomplete consumed the event

    // Get selected completion:
    if (ac.selected) {
      // Replace text with ac.getCompletedText(inputText, cursorPos)
    }
#endregion */

import { rankRoster } from "./mention-roster.mjs";

const { floor, min, max } = Math;

class Autocomplete {
  // Configuration
  triggers = {};
  maxResults = 8;
  debounceMs = 150;

  // State
  visible = false;
  items = [];
  selectedIndex = 0;
  activeTrigger = null;
  triggerPos = -1; // Position of trigger char in text
  query = "";
  loading = false;
  streaming = false; // rows are showing but more sources are still answering
  onRows = null; // (freshRows, allRows) => void — e.g. sonify each arrival

  // The reveal. With `beatMs` set, new rows do not land all at once: each
  // takes the next beat of one steady clock, top row first, and draws itself
  // in from the left over `wipeMs`. `onReveal(row, index, rows)` is called
  // from `tick` on that row's beat, so a sound made there starts with the
  // row it belongs to. With `beatMs` 0 rows show at once, as they always did.
  beatMs = 0;
  wipeMs = 110;
  onReveal = null;
  #born = new Map(); // row key → the time (ms) its beat falls on
  #rung = new Set(); // row keys whose beat has been told to `onReveal`

  // True once the user has explicitly arrowed into the list. Used by the
  // prompt so universal (no-trigger) search does NOT hijack Enter until the
  // user has navigated — typing a command + Enter still runs it.
  navigated = false;

  // Mouse/hover state
  hoveredIndex = -1; // Index of item being hovered (-1 = none)
  #dropdownBounds = null; // { x, y, width, height, itemHeight, padding }

  // Internal
  #fetchTimeout = null;
  #lastQuery = "";
  #pendingQuery = ""; // Track query we're currently fetching/waiting for
  #cache = new Map(); // Cache results by trigger+query

  // Universal (no-trigger) search: when no trigger char matches at the
  // cursor but there is a bare query, fall back to this. `universal` is a
  // normal trigger config ({ fetch, minChars, ... }) whose fetch receives
  // the whole trimmed input. Items may carry their own `color` (per-row
  // namespace tag) and `text` is inserted wholesale on completion.
  universal = null;

  constructor(options = {}) {
    this.triggers = options.triggers || {};
    this.maxResults = options.maxResults || 8;
    this.debounceMs = options.debounceMs || 100; // Faster response
    this.universal = options.universal || null;
    this.onRows = options.onRows || null;
    this.beatMs = options.beatMs || 0;
    this.wipeMs = options.wipeMs || this.wipeMs;
    this.onReveal = options.onReveal || null;
  }

  #key(it) {
    return it.display || it.text;
  }

  // Give each new row a beat. A row already showing keeps the beat it had, so
  // a list that is only refining stays still and silent. A big batch closes
  // up its beats to finish inside `span` ms.
  #schedule(fresh, rows, span = 420) {
    const now = performance.now();
    const live = new Set(rows.map((it) => this.#key(it)));
    for (const k of this.#born.keys()) {
      if (!live.has(k)) (this.#born.delete(k), this.#rung.delete(k));
    }
    let next = now;
    for (const t of this.#born.values()) if (t >= now) next = max(next, t + this.beatMs);
    const step = max(18, min(this.beatMs, span / fresh.length));
    fresh.forEach((it, i) => this.#born.set(this.#key(it), next + i * step));
  }

  // How far a row is into its reveal: under 0 its beat has not come, 0 to 1
  // it is drawing in, 1 it is whole.
  #shown(it, now) {
    const t = this.#born.get(this.#key(it));
    if (t === undefined) return 1;
    return min(1, (now - t) / this.wipeMs);
  }

  // Call every sim tick. Tells `onReveal` each row whose beat has come and
  // returns true while any row is still on its way in (so: keep painting).
  tick(now = performance.now()) {
    if (!this.beatMs || !this.visible || this.#born.size === 0) return false;
    let moving = false;
    this.items.forEach((it, i) => {
      const k = this.#key(it);
      const t = this.#born.get(k);
      if (t === undefined) return;
      if (now < t + this.wipeMs) moving = true;
      if (now >= t && !this.#rung.has(k)) {
        this.#rung.add(k);
        this.onReveal?.(it, i, this.items);
      }
    });
    if (!moving) (this.#born.clear(), this.#rung.clear());
    return moving;
  }

  // Set/replace the universal search config after construction.
  setUniversal(config) {
    this.universal = config || null;
  }

  // Add or update a trigger
  addTrigger(char, config) {
    this.triggers[char] = {
      fetch: config.fetch,
      minChars: config.minChars ?? 1,
      color: config.color || [255, 255, 255],
      prefix: config.prefix ?? char, // What to show before each result
      cache: config.cache ?? true,
      ...config,
    };
  }

  // Update autocomplete state based on text and cursor
  update(text, cursorPos) {
    if (!text || cursorPos < 0) {
      this.hide();
      return;
    }

    // Look backwards from cursor for a trigger character
    let foundTrigger = null;
    let foundPos = -1;

    for (let i = cursorPos - 1; i >= 0; i--) {
      const char = text[i];

      // Stop at whitespace (trigger must be start of "word")
      if (/\s/.test(char)) break;

      // Check if this char is a trigger
      if (this.triggers[char]) {
        // Make sure trigger is at word boundary (start of text or after space)
        if (i === 0 || /\s/.test(text[i - 1])) {
          foundTrigger = char;
          foundPos = i;
          break;
        }
      }
    }

    if (!foundTrigger) {
      // No sigil/@ trigger at the cursor — fall back to universal search
      // over the whole input, if configured.
      if (this.universal) {
        const q = text.trim();
        const minChars = this.universal.minChars ?? 1;
        if (q.length < minChars) {
          this.hide();
          return;
        }
        this.activeTrigger = ""; // sentinel: universal mode
        this.triggerPos = 0;
        this.query = q.toLowerCase();
        this.visible = true;
        const cacheKey = `:${this.query}`;
        // Skip if this query is in flight OR already resolved — otherwise the
        // per-frame update() would re-fetch the same query forever (cache:false),
        // leaving the dropdown stuck on "Loading...".
        if (cacheKey === this.#pendingQuery || cacheKey === this.#lastQuery)
          return;
        this.#fetchResults("", this.query, this.universal);
        return;
      }
      this.hide();
      return;
    }

    // Extract query (text between trigger and cursor)
    const query = text.slice(foundPos + 1, cursorPos).toLowerCase();
    const config = this.triggers[foundTrigger];

    // Check minimum characters
    if (query.length < config.minChars) {
      this.hide();
      return;
    }

    this.activeTrigger = foundTrigger;
    this.triggerPos = foundPos;
    this.query = query;
    this.visible = true;

    // Only fetch if query changed
    const cacheKey = `${foundTrigger}:${query}`;
    if (cacheKey === this.#pendingQuery || cacheKey === this.#lastQuery) {
      return; // Already fetching, or already resolved, this query.
    }

    // Fetch results (debounced)
    this.#fetchResults(foundTrigger, query, config);
  }

  async #fetchResults(trigger, query, config) {
    const cacheKey = `${trigger}:${query}`;

    // New query → user hasn't navigated this result set yet.
    this.navigated = false;

    // Track that we're working on this query
    this.#pendingQuery = cacheKey;

    // Check cache first
    if (config.cache && this.#cache.has(cacheKey)) {
      this.items = this.#cache.get(cacheKey);
      this.selectedIndex = 0;
      this.loading = false;
      this.#lastQuery = cacheKey; // Resolved — don't re-fetch until it changes.
      return;
    }

    // Debounce
    if (this.#fetchTimeout) {
      clearTimeout(this.#fetchTimeout);
    }

    // Keep the rows already showing while the next query streams in, so
    // typing reads as a list refining, not a blank "Loading..." flash.
    this.loading = this.items.length === 0;
    this.streaming = true;

    // A fetch may hand back rows as each source lands: `partial(rows)`.
    // Only the newest query may paint; `onRows` hears each new row (bleeps).
    const partial = (rows) => {
      if (this.#pendingQuery !== cacheKey || !Array.isArray(rows)) return;
      this.#show(rows, config);
    };

    this.#fetchTimeout = setTimeout(async () => {
      try {
        const results = await config.fetch(query, { partial });
        if (this.#pendingQuery !== cacheKey) return; // a newer query owns it
        this.#show(results, config);

        // Cache results
        if (config.cache) {
          this.#cache.set(cacheKey, this.items);
        }
      } catch (err) {
        console.warn("Autocomplete fetch error:", err);
        if (this.#pendingQuery === cacheKey) this.items = [];
      } finally {
        if (this.#pendingQuery === cacheKey) {
          this.loading = false;
          this.streaming = false;
          this.#pendingQuery = ""; // No longer in flight.
          this.#lastQuery = cacheKey; // Resolved — don't re-fetch until it changes.
        }
      }
    }, this.debounceMs);
  }

  // Swap in a (partial or final) result list, keeping the highlighted row on
  // the same entry when it survives, and tell `onRows` which rows are new.
  #show(rows, config) {
    const next = rows.slice(0, this.maxResults);
    const key = (it) => it.display || it.text;
    const before = new Set(this.items.map(key));
    const held = this.navigated ? key(this.items[this.selectedIndex] || {}) : null;
    this.items = next;
    this.loading = false;
    const keep = held ? next.findIndex((it) => key(it) === held) : -1;
    this.selectedIndex = keep >= 0 ? keep : 0;
    if (keep < 0) this.navigated = false;
    const fresh = next.filter((it) => !before.has(key(it)));
    if (this.beatMs) this.#schedule(fresh, next);
    if (fresh.length) (config.onRows || this.onRows)?.(fresh, next);
  }

  hide() {
    this.visible = false;
    this.items = [];
    this.selectedIndex = 0;
    this.navigated = false;
    this.activeTrigger = null;
    this.triggerPos = -1;
    this.query = "";
    this.loading = false;
    this.streaming = false;
    this.#pendingQuery = ""; // Clear pending query
    this.#lastQuery = ""; // Allow a fresh fetch when reopened.
    this.#born.clear(); // No row is left to reveal, and none to sound.
    this.#rung.clear();
    if (this.#fetchTimeout) {
      clearTimeout(this.#fetchTimeout);
      this.#fetchTimeout = null;
    }
  }

  // Handle keyboard events - returns true if event was consumed
  act(event) {
    if (!this.visible || this.items.length === 0) return false;

    if (event.is("keyboard:down:arrowup")) {
      this.selectedIndex = this.selectedIndex > 0
        ? this.selectedIndex - 1
        : this.items.length - 1;
      this.navigated = true;
      return true;
    }

    if (event.is("keyboard:down:arrowdown")) {
      this.selectedIndex = (this.selectedIndex + 1) % this.items.length;
      this.navigated = true;
      return true;
    }

    if (event.is("keyboard:down:tab") || event.is("keyboard:down:enter")) {
      // Return the selected item - caller handles text replacement
      return true; // Signal that selection was made
    }

    if (event.is("keyboard:down:escape")) {
      this.hide();
      return true;
    }

    return false;
  }

  // Handle pointer/mouse events - returns { consumed: bool, clicked: item|null }
  // Call this in act() for touch/pointer events
  handlePointer(event) {
    // Reset hover when not visible
    if (!this.visible || this.items.length === 0 || !this.#dropdownBounds) {
      this.hoveredIndex = -1;
      return { consumed: false, clicked: null };
    }

    const bounds = this.#dropdownBounds;
    // AC can supply the pointer ID separately from its game coordinates.
    const px = event.pointer?.x ?? event.x;
    const py = event.pointer?.y ?? event.y;

    // Check if pointer is within dropdown bounds
    const inBounds = px >= bounds.x && px <= bounds.x + bounds.width &&
                     py >= bounds.y && py <= bounds.y + bounds.height;

    if (!inBounds) {
      this.hoveredIndex = -1;
      return { consumed: false, clicked: null };
    }

    // Calculate which item is being hovered
    const relativeY = py - bounds.y - bounds.padding;
    const itemIndex = floor(relativeY / bounds.itemHeight);
    
    if (itemIndex >= 0 && itemIndex < this.items.length) {
      this.hoveredIndex = itemIndex;

      // Handle click - select and return the clicked item
      if (event.is("touch") || event.is("lift")) {
        this.selectedIndex = itemIndex;
        return { consumed: true, clicked: this.items[itemIndex] };
      }

      // Just hovering - consume to prevent other interactions
      return { consumed: true, clicked: null };
    }

    this.hoveredIndex = -1;
    return { consumed: false, clicked: null };
  }

  // Get the currently selected item
  get selected() {
    if (!this.visible || this.items.length === 0) return null;
    return this.items[this.selectedIndex];
  }

  // Get text with completion applied
  getCompletedText(originalText, cursorPos) {
    const item = this.selected;
    if (!item || this.triggerPos < 0) return originalText;

    // Universal mode: the item carries the full enterable (e.g. "$cow",
    // "@h/abc", "line") — replace the whole input with it.
    if (this.activeTrigger === "") return item.text;

    const before = originalText.slice(0, this.triggerPos);
    const after = originalText.slice(cursorPos);
    const completion = item.text;

    // Include trigger in completion
    const trigger = this.activeTrigger;
    return `${before}${trigger}${completion}${after}`;
  }

  // Get new cursor position after completion
  getCompletedCursorPos(originalText) {
    const item = this.selected;
    if (!item || this.triggerPos < 0) return originalText.length;

    if (this.activeTrigger === "") return item.text.length; // universal

    const before = originalText.slice(0, this.triggerPos);
    const trigger = this.activeTrigger;
    const completion = item.text;

    return before.length + trigger.length + completion.length;
  }

  // Paint the dropdown
  paint({ ink, write, box, screen }, position = {}) {
    if (!this.visible || (this.items.length === 0 && !this.loading)) {
      this.#dropdownBounds = null;
      return;
    }

    const config = this.triggers[this.activeTrigger] || {};
    const inline = position.inline === true; // Render under the typed line, no box.
    // `rich` (optional) draws rows holding emoji as pixel glyphs: { has(text),
    // rowHeight, width(text), fit(text, px), paint(text, x, y, color) }.
    const rich = inline ? position.rich : null;
    const tall = !!rich && this.items.some((it) =>
      rich.has(String(it.title || "") + (it.desc || "") + (it.display || it.text || "")));
    const itemHeight = tall ? rich.rowHeight : inline ? 12 : 14;
    const lift = tall ? floor((itemHeight - 12) / 2) : 0; // centre 12px rows
    const charW = 6; // main font advance
    const padding = inline ? 0 : 4;
    const maxWidth = inline
      ? min(screen.width - (position.x ?? 10) - 4, 320)
      : 120;
    const font = undefined; // rows read in the main font

    // While loading the universal (bare-word) search, surface live per-source
    // fetch state instead of a blank "Loading..." — this is the debug window
    // into what the backend is actually doing.
    let loadingLines = null;
    if (this.loading) {
      const diag =
        this.activeTrigger === "" ? this.universal?.getDiag?.() : null;
      if (diag?.query) {
        const s = diag.sources;
        const tag = (src) =>
          src.state === "ok"
            ? `${src.n}`
            : src.state === "timeout"
              ? "t/o"
              : src.state;
        loadingLines = [
          `"${diag.query}" ${diag.done ? "done" : "..."}`,
          `cmd ${diag.cmds}  wg ${diag.whistlegraphs ?? 0}  $ ${diag.sigil}`,
          `@ ${tag(s.handles)}  pc ${tag(s.pieces)}`,
          `md ${tag(s.mood)}  ch ${tag(s.chat)}`,
        ];
      } else {
        // Nothing to show yet: the query itself, with a dot that breathes.
        const dots = ".".repeat(1 + (Math.floor(performance.now() / 250) % 3));
        loadingLines = [`${config.prefix || ""}${this.query}${dots}`];
      }
    }

    // Calculate dropdown dimensions. While rows stream in, one dim row of
    // dots under them says more is coming.
    const tail = !this.loading && this.streaming ? 1 : 0;
    const itemCount = this.loading
      ? loadingLines.length
      : this.items.length + tail;
    const dropdownHeight = itemCount * itemHeight + padding * 2;
    
    // Position dropdown BELOW cursor
    const x = position.x ?? 10;
    const y = position.y ?? 80;

    // Inline anchors right at the line; boxed mode clamps + flips to fit.
    const dropX = inline ? x : min(x, screen.width - maxWidth - 4);
    const dropY = !inline && y + dropdownHeight > screen.height - 4
      ? max(4, y - dropdownHeight - 16) // flip above cursor
      : y; // below cursor

    // Store bounds for hover/click detection
    this.#dropdownBounds = { x: dropX, y: dropY, width: maxWidth, height: dropdownHeight, itemHeight, padding };

    if (!inline) {
      ink(20, 20, 30, 240).box(dropX, dropY, maxWidth, dropdownHeight); // Background
      ink(80, 80, 100).box(dropX, dropY, maxWidth, dropdownHeight, "outline"); // Border
    }

    if (this.loading) {
      loadingLines.forEach((ln, i) => {
        const c = i === 0 ? [150, 200, 255] : [120, 140, 160];
        ink(...c).write(
          ln,
          { x: dropX + padding, y: dropY + padding + 2 + i * itemHeight },
          undefined,
          undefined,
          false,
          "MatrixChunky8",
        );
      });
      return;
    }

    // Items
    const now = performance.now();
    this.items.forEach((item, i) => {
      const itemY = dropY + padding + i * itemHeight;
      // A row whose beat has not come holds its place with one dim dot.
      const shown = this.beatMs ? this.#shown(item, now) : 1;
      if (shown < 0) {
        ink(255, 255, 255, 40).box(dropX + 2, itemY + 5, 1, 1);
        return;
      }
      const isSelected = i === this.selectedIndex;
      const isHovered = i === this.hoveredIndex && !isSelected;
      // Per-item `color` (namespace tag) wins over the trigger color so
      // universal results stay type-coded row by row.
      // A row comes in white and settles to its own colour as it draws.
      const own = item.color || config.color || [180, 180, 180];
      const baseColor =
        shown < 1 ? own.map((c) => floor(c + (255 - c) * (1 - shown))) : own;
      const color = isSelected
        ? [255, 255, 255]
        : isHovered
          ? [220, 220, 255]
          : baseColor;
      const displayText = item.display || `${config.prefix || ""}${item.text}`;

      if (inline) {
        // Subtle row highlight so each row reads as a tappable button — no
        // enclosing box, just a faint bar behind the selected/hovered row.
        if (isSelected) {
          ink(255, 255, 255, 38).box(dropX - 2, itemY, maxWidth, itemHeight);
        } else if (isHovered) {
          ink(255, 255, 255, 20).box(dropX - 2, itemY, maxWidth, itemHeight);
        }
        // A typed icon leads each row (2026-11-03): a 5x5 pixel mark for the
        // row's kind in its own colour, then the text, then the age of a
        // message or mood at the right edge.
        if (isSelected && position.paintSelectedIcon) {
          position.paintSelectedIcon(ink, dropX, itemY + 2);
        } else {
          const icon = KIND_ICONS[item.kind] || KIND_ICONS.command;
          const iconColor = isSelected ? [255, 255, 255] : baseColor;
          icon.forEach((row, r) => {
            for (let col = 0; col < 5; col++)
              if (row[col] === "#") ink(...iconColor).box(dropX + col, itemY + lift + 3 + r, 1, 1);
          });
        }
        const age = item.when && shown >= 1 ? ago(item.when) : "";
        let cx = dropX + 9;
        let room = Math.max(0, Math.floor((maxWidth - 9 - (age ? age.length * charW + 6 : 0)) / charW));
        if (shown < 1) room = Math.ceil(room * shown); // drawn in from the left
        const seg = (text, c) => {
          text = String(text || "");
          if (!text || room <= 0) return;
          if (rich && rich.has(text)) {
            const t = rich.fit(text, room * charW);
            rich.paint(t, cx, itemY + floor((itemHeight - rich.rowHeight) / 2), c);
            const px = rich.width(t);
            cx += px;
            room -= Math.ceil(px / charW);
            return;
          }
          // Whole code points only: half a surrogate pair draws as garbage.
          const t = Array.from(text).slice(0, room).join("");
          ink(...c).write(t, { x: cx, y: itemY + lift + 1 }, undefined, undefined, false, font);
          const used = Array.from(t).length;
          cx += used * charW;
          room -= used;
        };
        if (item.title) {
          // The title in its kind's colour, the letters typed so far lit
          // white inside it, then the description in grey.
          const title = String(item.title);
          const at = this.query ? title.toLowerCase().indexOf(this.query.toLowerCase()) : -1;
          if (at < 0 || isSelected) seg(title, color);
          else {
            seg(title.slice(0, at), color);
            seg(title.slice(at, at + this.query.length), [255, 255, 255]);
            seg(title.slice(at + this.query.length), color);
          }
          if (item.desc) seg(" " + item.desc, isSelected ? [205, 205, 220] : [125, 125, 145]);
        } else seg(displayText, color);
        if (age) {
          ink(130, 130, 150).write(
            age,
            { x: dropX + maxWidth - 2 - age.length * charW, y: itemY + lift + 1 },
            undefined,
            undefined,
            false,
            font,
          );
        }
      } else {
        if (isSelected) {
          ink(60, 60, 100).box(dropX + 2, itemY - 1, maxWidth - 4, itemHeight);
        } else if (isHovered) {
          ink(45, 45, 70).box(dropX + 2, itemY - 1, maxWidth - 4, itemHeight);
        }
        ink(...color).write(displayText, { x: dropX + padding + 2, y: itemY + 2 });
      }
    });

    // More sources still answering: a dim row of drifting dots.
    if (tail) {
      const tailY = dropY + padding + this.items.length * itemHeight;
      const step = Math.floor(performance.now() / 180) % 4;
      const dots = ["·  ", " · ", "  ·", " · "][step];
      ink(110, 120, 140).write(
        (inline ? "  " : "") + dots,
        { x: inline ? dropX : dropX + padding + 2, y: tailY + (inline ? 1 : 2) },
        undefined, undefined, false, font,
      );
    }

    // Query highlight at bottom (optional, boxed mode only)
    if (!inline && this.query && this.items.length > 0) {
      const hintY = dropY + dropdownHeight + 2;
      if (hintY < screen.height - 10) {
        ink(80).write(`↑↓/click · tab/enter`, { x: dropX, y: hintY });
      }
    }
    // Report only painted options, excluding the streaming indicator.
    if (inline) return { x: dropX, y: dropY, w: maxWidth, h: this.items.length * itemHeight };
  }

  // Clear cache (useful when data changes)
  clearCache(trigger = null) {
    if (trigger) {
      // Clear only entries for this trigger
      for (const key of this.#cache.keys()) {
        if (key.startsWith(`${trigger}:`)) {
          this.#cache.delete(key);
        }
      }
    } else {
      this.#cache.clear();
    }
  }
}

// Typed icons, 5x5, one per row kind.
const KIND_ICONS = {
  command: ["#....", ".#...", "..#..", ".#...", "#...."],
  piece: ["#####", "#...#", "#...#", "#...#", "#####"],
  handle: [".###.", "#..##", "#.#.#", "#..##", ".###."],
  kidlisp: [".###.", "#.#..", ".###.", "..#.#", ".###."],
  painting: [".#.#.", "#####", ".#.#.", "#####", ".#.#."],
  tape: ["..#..", "..#..", "..#..", ".....", "..#.."],
  whistlegraph: [".....", ".##.#", "#..#.", ".....", "....."],
  mood: [".#.#.", "#####", "#####", ".###.", "..#.."],
  chat: ["#####", "#...#", "#####", ".#...", "#...."],
};

// A message's age, short: 12s, 5m, 3h, 2d, 6w.
function ago(when) {
  const t = new Date(when).getTime();
  if (!Number.isFinite(t)) return "";
  const s = Math.max(0, (Date.now() - t) / 1000);
  if (s < 60) return `${Math.floor(s)}s`;
  if (s < 3600) return `${Math.floor(s / 60)}m`;
  if (s < 86400) return `${Math.floor(s / 3600)}h`;
  if (s < 86400 * 7) return `${Math.floor(s / 86400)}d`;
  return `${Math.floor(s / 86400 / 7)}w`;
}

// Pre-configured handle autocomplete helper.
// Pass `extraTriggers` (a { char: triggerConfig } map) to add sigil/command
// triggers alongside `@` without disturbing callers that only want handles
// (e.g. chat.mjs). Each extra trigger is a normal Autocomplete trigger config
// ({ fetch, minChars, color, prefix, cache, ... }).
//
// Pass `room` (a function returning the room's handles, likeliest first; see
// lib/mention-roster.mjs) and a bare "@" opens that list at once. Typing
// narrows it by start, nickname, inside, or letters in order, and the
// AC-wide handle search answers only when nobody in the room matches.
//
// Pass `pieces: true` and "@handle/" lists the pieces that handle has
// published (`@handle/piece`), newest first, narrowed by what follows the
// slash. A handle typed in full shows them too, under its own row.
function createHandleAutocomplete(options = {}) {
  const { extraTriggers = {}, maxResults, room, pieces, ...rest } = options;
  const limit = maxResults || 8;
  const handleRow = (text) => ({ text, display: `@${text}`, kind: "handle" });
  // One request per handle: the whole list is short and is filtered here.
  const published = new Map();
  const publishedBy = (handle) => {
    if (!published.has(handle)) {
      published.set(handle, fetch(`/api/media-collection?for=@${encodeURIComponent(handle)}/piece`)
        .then((res) => (res.ok ? res.json() : { files: [] }))
        .then((data) => (data.files || [])
          .map((url) => String(url).split("/").pop().replace(/\.mjs$/, ""))
          .reverse())
        .catch(() => (published.delete(handle), [])));
    }
    return published.get(handle);
  };
  const pieceRows = async (handle, term, most) => {
    const starts = [], inside = [];
    for (const slug of await publishedBy(handle)) {
      const at = slug.toLowerCase().indexOf(term);
      if (at === 0) starts.push(slug);
      else if (at > 0) inside.push(slug);
    }
    return [...starts, ...inside].slice(0, most).map((slug) => ({
      text: `${handle}/${slug}`, display: `@${handle}/${slug}`,
      kind: "piece", color: [255, 160, 170],
    }));
  };
  // Handles differ by case ("Jeffrey", "jeffrey") and the query arrives
  // lowered, so every handle spelled that way is asked for its pieces.
  const spelled = new Map();
  const spellings = (lowered) => {
    if (!spelled.has(lowered)) {
      spelled.set(lowered, fetch(`/api/handles?search=${encodeURIComponent(lowered)}&limit=20`)
        .then((res) => (res.ok ? res.json() : {}))
        .then((data) => {
          const found = (data.handles || []).filter((h) => String(h).toLowerCase() === lowered);
          return found.length ? found : [lowered];
        })
        .catch(() => (spelled.delete(lowered), [lowered])));
    }
    return spelled.get(lowered);
  };
  const piecesOf = async (handles, term, most) =>
    (await Promise.all(handles.map((h) => pieceRows(h, term, most)))).flat().slice(0, most);
  return new Autocomplete({
    maxResults: limit,
    triggers: {
      "@": {
        fetch: async (query) => {
          const slash = pieces ? query.indexOf("/") : -1;
          if (slash > 0) {
            return piecesOf(await spellings(query.slice(0, slash)), query.slice(slash + 1), limit);
          }
          if (room) {
            const here = rankRoster(query, room()).slice(0, limit).map(handleRow);
            if (here.length || !query) return here;
          }
          console.log("🔍 Handle autocomplete fetch:", query);
          try {
            const url = `/api/handles?search=${encodeURIComponent(query)}&limit=20`;
            const res = await fetch(url);
            if (!res.ok) return [];
            const data = await res.json();
            console.log("🔍 API response:", data);
            // API returns { handles: ["string", ...] } or array of objects
            const handles = Array.isArray(data) ? data : (data.handles || []);
            const queryLower = query.toLowerCase();
            const results = handles
              .map(h => ({
                text: typeof h === 'string' ? h : h.handle,
                display: `@${typeof h === 'string' ? h : h.handle}`,
                kind: "handle",
              }))
              .filter(h => h.text) // Filter out undefined
              .sort((a, b) => {
                // Sort: exact prefix match first, then alphabetical
                const aLower = a.text.toLowerCase();
                const bLower = b.text.toLowerCase();
                const aStartsWith = aLower.startsWith(queryLower);
                const bStartsWith = bLower.startsWith(queryLower);
                if (aStartsWith && !bStartsWith) return -1;
                if (!aStartsWith && bStartsWith) return 1;
                return aLower.localeCompare(bLower);
              });
            console.log("🔍 Sorted results:", results);
            // A handle typed in full: its own row, a few near names, its pieces.
            const whole = pieces ? results.filter((h) => h.text.toLowerCase() === queryLower) : [];
            if (whole.length) {
              const near = results.filter((h) => !whole.includes(h)).slice(0, 3);
              const own = await piecesOf(whole.map((h) => h.text), "", limit - whole.length - near.length);
              return [...whole, ...near, ...own];
            }
            return results;
          } catch (err) {
            console.error("🔍 Fetch error:", err);
            return [];
          }
        },
        minChars: room ? 0 : 1,
        color: [255, 100, 180], // pink
        prefix: "@",
        cache: !room, // a room's roster moves as people speak
      },
      ...extraTriggers,
    },
    ...rest,
  });
}

export { Autocomplete, createHandleAutocomplete };
