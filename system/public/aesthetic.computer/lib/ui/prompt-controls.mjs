// The prompt's DOM lives for one visit. AC owns navigation and the search results.
export function promptControls(form, multiline) {
  const owner = new AbortController(),
    events = { signal: owner.signal };
  const root = document.createElement("main");
  root.id = "ac-prompt-controls";
  root.dataset.nativeControls = "";
  root.setAttribute("aria-label", "Aesthetic Computer");
  root.innerHTML =
    '<div class="actions"></div><ul id="ac-suggestions" role="listbox" aria-label="Suggestions" hidden></ul><span id="ac-command-help">Type a piece or command. Arrow keys choose a suggestion. Enter runs it. Escape closes suggestions. Control Space completes without running.</span><span role="status" aria-atomic="true"></span>';
  const actions = root.querySelector(".actions");
  const list = root.querySelector("ul");
  // Keep long, scrollable result sets out of sequential focus. Arrow keys
  // move the active descendant while DOM focus stays on the combobox.
  list.tabIndex = -1;
  const status = root.querySelector('[role="status"]');
  const command = document.createElement("input");
  command.id = multiline.id;
  command.autocomplete = "off";
  command.autocapitalize = "none";
  command.spellcheck = false;
  command.enterKeyHint = "go";
  command.type = "text";
  command.setAttribute("role", "combobox");
  command.setAttribute("aria-label", "AC prompt");
  command.setAttribute("aria-describedby", "ac-command-help");
  command.setAttribute("aria-autocomplete", "list");
  command.setAttribute("aria-controls", list.id);
  command.setAttribute("aria-expanded", "false");
  const style = document.createElement("style");
  style.textContent = promptStyle;
  root.prepend(style);
  const panel = document.createElement("div");
  panel.id = "ac-prompt-panel";
  panel.hidden = true;
  const complete = document.createElement("button");
  complete.type = "button";
  complete.textContent = "Complete";
  panel.append(list, complete);
  form.before(root);
  root.insertBefore(form, actions.nextSibling);
  form.append(panel);
  const oldLabel = multiline.getAttribute("aria-label");
  multiline.setAttribute("aria-label", "AC multiline prompt");
  const actionNodes = new Map(),
    options = new Map();
  const act = (action, key) => window.signal({ type: "prompt:action", action, key });
  const title = document.getElementById("llm-context");
  const wasHidden = title?.hidden;
  if (title) title.hidden = true;
  let pending = false;
  function hide(message = "") {
    command.removeAttribute("aria-activedescendant");
    command.setAttribute("aria-expanded", "false");
    panel.hidden = list.hidden = true;
    options.clear();
    list.replaceChildren();
    if (status.textContent !== message) status.textContent = message;
  }
  function dismiss() {
    if (list.hidden && !pending) return false;
    pending = false;
    hide();
    act("dismiss");
    return true;
  }
  for (const event of [
    "keydown",
    "keyup",
    "keypress",
    "pointerdown",
    "pointerup",
    "pointermove",
    "mousedown",
    "mouseup",
    "touchstart",
    "touchend",
    "wheel",
    "click",
    "dblclick",
  ]) {
    root.addEventListener(
      event,
      (e) => {
        if (e.target !== command && e.target !== multiline) e.stopPropagation();
      },
      events,
    );
  }
  command.addEventListener(
    "keydown",
    (e) => {
      if (e.isComposing || e.keyCode === 229) return;
      if (!list.hidden && e.ctrlKey && e.code === "Space") {
        e.stopPropagation();
        e.preventDefault();
        act("complete");
      }
      if (e.key === "ArrowDown" || e.key === "ArrowUp") e.preventDefault();
    },
    events,
  );
  command.addEventListener(
    "input",
    (event) => {
      pending = !event.isComposing && !!command.value.trim();
      hide();
    },
    events,
  );
  complete.addEventListener(
    "click",
    () => {
      command.focus({ preventScroll: true });
      act("complete", Number(complete.dataset.key));
    },
    events,
  );
  complete.addEventListener(
    "keydown",
    (e) => {
      if (e.key === "Escape") {
        command.focus({ preventScroll: true });
        dismiss();
      }
    },
    events,
  );
  list.addEventListener("mousedown", (e) => e.preventDefault(), events);
  list.addEventListener(
    "click",
    (e) => {
      const row = e.target.closest('[role="option"]');
      if (row) act("choose", Number(row.dataset.key));
    },
    events,
  );
  function update({
    buttons,
    width,
    height,
    rows,
    selection,
    searching,
    waiting,
    top,
    left,
    dark,
  }) {
    const visible = new Set(buttons.map((b) => b.id));
    for (const [key, node] of actionNodes)
      if (!visible.has(key)) {
        node.remove();
        actionNodes.delete(key);
      }
    buttons.forEach(({ id, label, x, y, w, h }, index) => {
      let button = actionNodes.get(id);
      if (!button) {
        button = document.createElement("button");
        button.type = "button";
        button.dataset.action = id;
        button.addEventListener("click", () => act("press", id));
        actionNodes.set(id, button);
      }
      if (actions.children[index] !== button)
        actions.insertBefore(button, actions.children[index] || null);
      if (button.textContent !== label) button.textContent = label;
      Object.assign(button.style, {
        left: (x / width) * 100 + "%",
        top: (y / height) * 100 + "%",
        width: (w / width) * 100 + "%",
        height: (h / height) * 100 + "%",
      });
    });
    root.classList.toggle("dark", dark);
    form.toggleAttribute("data-ac-command", command.isConnected);
    root.style.setProperty("--x", (left / width) * 100 + "%");
    root.style.setProperty("--y", (top / height) * 100 + "%");
    root.querySelector("#ac-command-help").hidden = !command.isConnected;
    const focused = command.isConnected && form.contains(document.activeElement);
    pending = focused && waiting;
    if (!focused || !rows.length) {
      hide(focused && searching && !waiting ? "No suggestions" : "");
      return;
    }
    const live = new Set(rows.map((r) => r.key));
    if (!selection || !live.has(selection)) command.removeAttribute("aria-activedescendant");
    for (const [key, node] of options)
      if (!live.has(key)) {
        node.remove();
        options.delete(key);
      }
    rows.forEach(({ key, label, description, kind }, i) => {
      let li = options.get(key);
      if (!li) {
        li = document.createElement("li");
        li.setAttribute("role", "option");
        li.id = "ac-result-" + key;
        li.dataset.key = key;
        options.set(key, li);
        li.append(document.createElement("b"), document.createElement("span"));
      }
      if (list.children[i] !== li) list.insertBefore(li, list.children[i] || null);
      const details = [kind, description].filter(Boolean).join(" · ");
      if (li.firstChild.textContent !== label) li.firstChild.textContent = label;
      if (li.lastChild.textContent !== details) li.lastChild.textContent = details;
      li.setAttribute("aria-selected", String(key === selection));
    });
    const suggestion = rows.find((row) => row.key === selection) || rows[0];
    complete.dataset.key = suggestion.key;
    const label = suggestion.isMessage ? "Open message" : "Complete";
    if (complete.textContent !== label) complete.textContent = label;
    complete.setAttribute("aria-label", label + " " + suggestion.label);
    panel.hidden = list.hidden = false;
    command.setAttribute("aria-expanded", "true");
    const selected = options.get(selection);
    if (selected) {
      command.setAttribute("aria-activedescendant", selected.id);
      if (selected.offsetTop < list.scrollTop) list.scrollTop = selected.offsetTop;
      else if (selected.offsetTop + selected.offsetHeight > list.scrollTop + list.clientHeight)
        list.scrollTop = selected.offsetTop + selected.offsetHeight - list.clientHeight;
    }
    const message = waiting
      ? ""
      : rows.length + (rows.length === 1 ? " suggestion" : " suggestions");
    if (status.textContent !== message) status.textContent = message;
  }
  return {
    command,
    dismiss,
    update,
    dispose() {
      owner.abort();
      panel.remove();
      root.before(form);
      root.remove();
      if (title) title.hidden = wasHidden;
      form.removeAttribute("data-ac-command");
      if (oldLabel === null) multiline.removeAttribute("aria-label");
      else multiline.setAttribute("aria-label", oldLabel);
    },
  };
}

const promptStyle = [
  "body:has(#ac-prompt-controls){touch-action:auto}",
  "#ac-prompt-controls{position:absolute;inset:0;z-index:22;pointer-events:none;font:1rem/1.4 ui-monospace,monospace;--fg:#191832;--bg:#fffdf9;--pick:#252257;--ink:#fff}",
  "#ac-prompt-controls.dark{--fg:#fdf6f9;--bg:#191832;--pick:#bcf5f4;--ink:#171628}",
  "#ac-command-help,#ac-prompt-controls [role=status]{position:absolute;width:1px;height:1px;clip-path:inset(50%);overflow:hidden}",
  "#ac-prompt-controls .actions button{position:absolute;pointer-events:none;opacity:0;box-sizing:border-box;font:inherit;border:0;padding:0}",
  "#ac-prompt-controls .actions button:focus-visible{opacity:1;z-index:1;min-width:max-content;height:auto!important;min-height:2rem;background:var(--pick);color:var(--ink);outline:3px solid white;box-shadow:0 0 0 6px black}",
  "#ac-prompt-controls button[data-action=rax]:focus-visible,#ac-prompt-controls button[data-action=commit]:focus-visible{left:auto!important;right:.5rem}",
  "#ac-prompt-controls button[data-action=mimes]:focus-visible{left:50%!important;transform:translateX(-50%);bottom:.5rem;top:auto!important}",
  "#software-keyboard-input-form[data-ac-command]{position:absolute!important;top:0!important;left:0!important;opacity:1!important;width:100%;height:100%;z-index:21;margin:0;pointer-events:none}",
  "#software-keyboard-input-form[data-ac-command] input{position:absolute;left:4px;top:4px;width:min(43rem,100% - 8px);height:max(1.8rem,26px);box-sizing:border-box;opacity:0;pointer-events:none;font-size:1rem}",
  "#software-keyboard-input-form[data-ac-command] input:focus-visible{opacity:1;background:transparent;color:transparent;caret-color:transparent;outline:2px solid white;box-shadow:0 0 0 4px black;border:none;outline-offset:0}",
  "#ac-prompt-panel:not([hidden]){display:flex;flex-direction:column;position:absolute;top:max(2.5rem,var(--y));left:var(--x);width:min(41rem,100% - var(--x) - .35rem);max-height:min(60dvh,100% - max(2.5rem,var(--y)) - .5rem);color:var(--fg);background:var(--bg);border:2px solid currentColor;pointer-events:auto;touch-action:pan-y pinch-zoom;box-sizing:border-box}",
  "#ac-suggestions{position:relative;overflow:auto;overscroll-behavior:contain;list-style:none;margin:0;padding:0;cursor:pointer}",
  "#ac-prompt-panel button{flex:none;background:var(--bg);color:var(--fg);font:inherit;font-weight:bold;text-align:start;min-height:44px;border:0;border-block-start:2px solid currentColor;cursor:pointer;padding-inline:1.5rem}",
  "#ac-prompt-panel button:focus-visible{background:var(--pick);color:var(--ink);outline:3px solid currentColor;outline-offset:-6px}",
  "#ac-suggestions li{position:relative;box-sizing:border-box;display:flex;flex-wrap:wrap;gap:.25rem .85rem;overflow-wrap:anywhere;min-height:44px;padding:.6rem .6rem .6rem 1.5rem;align-items:baseline}",
  "#ac-suggestions li:hover{text-decoration:underline}",
  "#ac-suggestions li[aria-selected=true]{color:var(--ink);background:var(--pick)}",
  "#ac-suggestions li[aria-selected=true]::before{content:'';position:absolute;left:.48rem;top:1rem;border:.32rem solid transparent;border-left:.55rem solid currentColor}",
  "@media(forced-colors:active),(max-width:22rem){#software-keyboard-input-form[data-ac-command] input:focus{font:1rem/1.4 ui-monospace,monospace;background:var(--bg);color:var(--fg);caret-color:auto;padding:0 .35rem}}",
  "@media(forced-colors:active){#ac-suggestions li[aria-selected=true],#ac-prompt-controls button:focus-visible{outline:3px solid Highlight;outline-offset:-3px}}",
].join("\n");
