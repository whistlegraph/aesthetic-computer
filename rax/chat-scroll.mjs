import { chatLayout } from './chat-label.mjs';
import { externalChat } from './studio-platforms.mjs';

// The last eight messages carry playback state and transient notices. Only
// received chat ages into scrollback. Nothing is sent or written to storage.
export class ChatScroll {
  recent = [];
  older = [];
  received = new WeakSet();
  pageSize = 6;
  bottom = null;
  pending = 0;
  remainder = 0;
  #page = null;

  push(line, received = false) {
    this.#page = null;
    if (received) this.received.add(line);
    this.recent.push(line);
    if (this.recent.length <= 8) return;
    const first = this.recent.shift();
    if (this.received.has(first)) {
      const {handle, name, seat, text, source, colors, receivedAt} = first;
      this.older.push({handle, name, seat, text, source, colors, receivedAt});
    } else if (this.bottom && this.bottom.index > this.older.length) {
      this.bottom.index--;
    }
  }

  muteComments() {
    for (const group of [this.older, this.recent]) {
      let kept = 0;
      for (const line of group) if (!externalChat(line.source)) group[kept++] = line;
      group.length = kept;
    }
    this.end();
  }

  clear() {
    this.older.length = this.recent.length = 0;
    this.end();
  }

  end() {
    this.#page = null;
    this.bottom = null;
    this.remainder = this.pending = 0;
  }

  key(code, editing) {
    if (code === 'ArrowUp') this.pending--;
    else if (code === 'ArrowDown') this.pending++;
    else if (code === 'PageUp') this.pending -= Math.max(1,this.pageSize-1);
    else if (code === 'PageDown') this.pending += Math.max(1,this.pageSize-1);
    else if (!editing && code === 'Home') {
      this.end();
      this.bottom = {index:0, row:0};
    } else if (!editing && code === 'End') this.end();
    else return false;
    return true;
  }

  scroll(delta, mode = 0) {
    if (!Number.isFinite(delta)) return;
    const steps = mode === 2 ? delta*this.pageSize : mode === 1 ? delta : delta/32;
    this.remainder += steps;
    const whole = Math.trunc(this.remainder);
    this.pending += whole;
    this.remainder -= whole;
  }

  // Anchor the bottom *row*, not the distance from the live edge. New
  // messages cannot move the reader, even halfway through a wrapped line.
  // Only wrap the page and the rows crossed by this scroll, even on Home.
  page(columns, height, layoutLine = chatLayout) {
    this.pageSize = Math.max(1,height);
    if (!this.pending && this.#page?.columns===columns && this.#page.height===height &&
        this.#page.layoutLine===layoutLine) return this.#page.rows;
    const count = this.older.length + this.recent.length;
    if (!count) { this.end(); return []; }
    // chatLayout caches by object identity. Let glyphs for earlier pages
    // be collected without dropping the underlying text.
    const lineAt = i => i < this.older.length ? {...this.older[i]} : this.recent[i-this.older.length];
    const at = (index, row = Infinity) => {
      const line = lineAt(index);
      const layout = layoutLine(line, columns);
      return { index, line, layout, row:Math.min(row,layout.rows.length-1) };
    };
    const before = r => r.row ? {...r, row:r.row-1} : r.index ? at(r.index-1) : null;
    const after = r => r.row+1 < r.layout.rows.length ? {...r, row:r.row+1} :
      r.index+1 < count ? at(r.index+1,0) : null;
    let last = this.bottom ? at(Math.min(count-1,this.bottom.index), this.bottom.row) : at(count-1);
    const move = this.pending < 0 ? before : after;
    const steps = Math.min(4*this.pageSize, Math.abs(this.pending));
    this.pending = 0;
    for (let i=0; i<steps; i++) {
      const next = move(last);
      if (!next) break;
      last = next;
    }
    const rows = [last];
    while (rows.length < this.pageSize) {
      const next = before(rows.at(-1));
      if (!next) break;
      rows.push(next);
    }
    // At the beginning, fill the unused space with the following rows.
    while (rows.length < this.pageSize) {
      const next = after(rows[0]);
      if (!next) break;
      rows.unshift(next);
    }
    const {index,row} = rows[0];
    this.bottom = after(rows[0]) ? {index,row} : null;
    this.#page = {columns,height,layoutLine,rows};
    return rows;
  }
}
