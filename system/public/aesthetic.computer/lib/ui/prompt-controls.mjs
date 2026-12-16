// The prompt's DOM lives for one visit. AC owns navigation and the search results.
export function promptControls(form, multiline) {
  const owner = new AbortController(),
    events = { signal: owner.signal };
  const root = document.createElement("main");
  root.id = "ac-prompt-controls";
  // Never cover the game, even when focused, zoomed or in forced colors.
  // display:none or aria-hidden would remove the controls from assistive tech.
  root.style.cssText =
    "position:fixed;top:0;left:0;width:1px;height:1px;overflow:clip;clip-path:inset(50%);opacity:0;pointer-events:none";
  root.setAttribute("aria-label", "Aesthetic Computer");
  root.innerHTML =
    '<div class="actions"></div><ul id="ac-suggestions" role="listbox" aria-label="Suggestions" hidden></ul><span id="ac-command-help">Type a piece or command. Arrow keys choose a suggestion. Enter runs it. Escape closes suggestions. Tab completes a command without running it.</span><span role="status" aria-atomic="true"></span>';
  const actions = root.querySelector(".actions");
  const list = root.querySelector("ul");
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
  command.style.cssText = "font-size:16px;width:1px;height:1px;padding:0;border:0";
  form.before(root);
  root.insertBefore(form, list);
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
    list.hidden = true;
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
  // Only non-editor events from assistive technology and keyboard activation
  // need isolation. Ordinary taps, hover, swipes and wheel go straight to AC.
  for (const event of ["keydown", "keyup", "keypress", "click"]) {
    root.addEventListener(
      event,
      (e) => {
        if (e.target !== command && e.target !== multiline) e.stopPropagation();
      },
      events,
    );
  }
  const focus = (key) => window.signal({ type: "prompt:focus", key });
  actions.addEventListener("focusin", (e) => focus(e.target.dataset.action), events);
  actions.addEventListener(
    "focusout",
    (e) => {
      if (!actions.contains(e.relatedTarget)) focus(null);
    },
    events,
  );
  let completion;
  command.addEventListener(
    "keydown",
    (e) => {
      if (e.isComposing || e.keyCode === 229) return;
      const tab = e.key === "Tab" && !e.shiftKey && !e.ctrlKey && !e.metaKey && !e.altKey;
      if (!list.hidden && completion && (tab || (e.ctrlKey && e.code === "Space"))) {
        e.stopPropagation();
        e.preventDefault();
        if (!e.repeat) act("complete", completion);
        return;
      }
      if (e.key === "ArrowDown" || e.key === "ArrowUp") e.preventDefault();
    },
    events,
  );
  command.addEventListener(
    "input",
    (e) => {
      pending = !e.isComposing && !!command.value.trim();
      hide();
    },
    events,
  );
  list.addEventListener(
    "click",
    (e) => {
      const row = e.target.closest('[role="option"]');
      if (row) act("choose", Number(row.dataset.key));
    },
    events,
  );
  function update({ buttons, rows, selection, searching, waiting }) {
    const visible = new Set(buttons.map((b) => b.id));
    for (const [key, node] of actionNodes)
      if (!visible.has(key)) {
        node.remove();
        actionNodes.delete(key);
      }
    buttons.forEach(({ id, label }, index) => {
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
    });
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
      }
      if (list.children[i] !== li) list.insertBefore(li, list.children[i] || null);
      const name = [label, kind, description].filter(Boolean).join(" ");
      if (li.textContent !== name) li.textContent = name;
      li.setAttribute("aria-selected", String(key === selection));
    });
    const suggestion = rows.find((row) => row.key === selection) || rows[0];
    completion = suggestion.isMessage ? null : suggestion.key;
    list.hidden = false;
    command.setAttribute("aria-expanded", "true");
    const selected = options.get(selection);
    if (selected) command.setAttribute("aria-activedescendant", selected.id);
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
      root.before(form);
      root.remove();
      if (title) title.hidden = wasHidden;
      if (oldLabel === null) multiline.removeAttribute("aria-label");
      else multiline.setAttribute("aria-label", oldLabel);
    },
  };
}
