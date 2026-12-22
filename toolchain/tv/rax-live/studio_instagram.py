"""Optional Live Producer controls for the signed-in desktop.

Never dump the accessibility tree or print stream fields. The API-only
path does not import this module or start a browser.
"""
import hmac
import json
import os
from pathlib import Path
import re
import shutil
import signal
import subprocess
import sys
import time
from contextlib import contextmanager

from studio_dashboard import A, click, control, is_page, items, nodes, poll, require

PAGE = "https://www.instagram.com/accounts/edit"
APP = "www.instagram.com__accounts_edit.Google-chrome"
BUS = ["gdbus", "call", "--session", "--dest", "org.a11y.Bus",
       "--object-path", "/org/a11y/bus", "--method"]
PROPERTY = ["org.a11y.Status", "IsEnabled"]


def run(*args, data=None):
    return subprocess.run(args, input=data, capture_output=True, timeout=6, check=True).stdout


@contextmanager
def accessibility():
    prop = "org.freedesktop.DBus.Properties."
    enabled = run(*BUS, prop + "Get", *PROPERTY).strip()
    require(enabled in (b"(<true>,)", b"(<false>,)"), "Check accessibility")
    restore = enabled == b"(<false>,)"
    if restore:
        run(*BUS, prop + "Set", *PROPERTY, "<true>")
    try:
        yield
    finally:
        if restore:
            run(*BUS, prop + "Set", *PROPERTY, "<false>")


def windows():
    rows = (line.split(maxsplit=4) for line in run("wmctrl", "-lpx").decode().splitlines())
    return [{"xid": row[0], "pid": int(row[2])} for row in rows
            if len(row) >= 4 and row[3] == APP and re.fullmatch(r"0x[0-9a-f]{8}", row[0])]


def check():
    require(os.environ.get("DISPLAY") and os.environ.get("WAYLAND_DISPLAY") and
            all(shutil.which(p) for p in ("google-chrome", "wl-paste", "wl-copy",
                                          "xprop", "wmctrl", "gdbus")),
            "Check the operator desktop")
    require(not windows(), "An Instagram operator is already open")
    return True


def document(window):
    require(windows() == [window], "The operator window changed")
    matches = []
    desktop = A.get_desktop(0)
    for i in range(desktop.get_child_count()):
        app = desktop.get_child_at_index(i)
        if app is None or app.get_process_id() != window["pid"]:
            continue
        for j in range(app.get_child_count()):
            frame = app.get_child_at_index(j)
            if frame is None or "instagram" not in (frame.get_name() or "").lower():
                continue
            matches.extend(n for n in nodes(frame, True) if is_page(n, PAGE))
    require(len(matches) <= 1, "Ambiguous Instagram document")
    return matches[0] if matches else None


def open_window():
    check()
    desktops = run("xprop", "-root", "_NET_NUMBER_OF_DESKTOPS").decode()
    last = int(desktops.split("=")[-1]) - 1
    require(last > 0, "Need a spare desktop")
    run(Path(__file__).with_name("studio-chrome"), "--ozone-platform=x11",
        "--force-renderer-accessibility=complete", "--window-size=1260,940", "--app=" + PAGE + "/")
    found = poll(windows, 10)
    require(found and len(found) == 1, "Check Chrome X11")
    window = found[0]
    try:
        run("wmctrl", "-i", "-r", window["xid"], "-t", str(last))
        require(poll(lambda: run("xprop", "-id", window["xid"], "_NET_WM_DESKTOP")
                     .decode().strip().endswith("= " + str(last)), 4), "Check workspace")
        return window
    except BaseException:
        if windows() == [window]:
            run("wmctrl", "-i", "-c", window["xid"])
        raise


def dialog(window):
    doc = document(window)
    matches = items(doc, "dialog")
    require(len(matches) == 1 and items(matches[0], "heading", "Live video"), "Check Live Producer")
    return matches[0]


def text(field):
    return A.Text.get_text(field, 0, -1)


def paste_title(field, title):
    """Use Chrome's own contextual Paste on this field, never global keypresses."""
    require(re.fullmatch(r"[a-zA-Z0-9][a-zA-Z0-9 .!?_-]{1,30}", title), "Invalid title")
    if text(field) == title:
        return
    require(not text(field), "Unexpected existing title")
    if not field.get_state_set().contains(A.StateType.FOCUSED):
        click(field)
    frame = field
    while frame and frame.get_role_name() != "frame":
        frame = frame.get_parent()
    require(frame and "instagram" in frame.get_name().lower(), "Missing operator frame")
    mime = "text/plain;charset=utf-8"
    formats = set(run("wl-paste", "--list-types").decode().splitlines())
    require(mime in formats and not any(f.startswith(("image/", "text/html", "text/uri-list"))
                                        for f in formats), "Need a plain text clipboard")

    def read():
        return run("wl-paste", "-n", "-t", mime)

    def put(value):
        subprocess.run(["wl-copy", "-t", mime], input=value, timeout=3, check=True,
                       stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)

    value = title.encode()
    original = read()
    try:
        put(value)
        time.sleep(.25)
        require(read() == value and A.Action.get_action_name(field, 1) == "showContextMenu" and
                A.Action.do_action(field, 1), "Title entry unavailable")
        menu = poll(lambda: items(frame, "menu item", "Paste Ctrl+V") or
                    items(frame, "menu item", "Paste"), 3)
        require(menu and len(menu) == 1 and read() == value and not text(field) and
                menu[0].get_state_set().contains(A.StateType.ENABLED), "Paste unavailable")
        click(menu[0])
        require(poll(lambda: text(field) == title, 3), "Title verification failed")
    finally:
        if read() == value:
            put(original)


def preset_matches(root, preset):
    expected_server, expected_key = preset
    for label, expected in (("Stream URL", expected_server), ("Stream key", expected_key)):
        fields = items(root, "entry", label)
        if len(fields) != 1 or not hmac.compare_digest(text(fields[0]).encode(), expected.encode()):
            return False
    return True


def prepare(window, title, preset):
    def profile():
        doc = document(window)
        if (items(doc, "heading", "Edit profile") and items(doc, "static", "whistlegraph")
                and (items(doc, "link", "whistlegraph's profile picture") or
                     items(doc, "image", "whistlegraph's profile picture"))):
            return doc

    doc = poll(profile, 18)
    require(doc and not items(doc, "dialog"), "Check the Whistlegraph login")

    def live_links():
        return items(doc, "link", "Live video") + items(doc, "link", "Live video Live video")

    if not live_links():
        click(control(doc, "New post", "link"))
    links = poll(live_links, 4)
    require(links and len(links) == 1, "Check Live video")
    click(links[0])
    require(poll(lambda: items(doc, "entry", "Title"), 8), "Title unavailable")
    root = dialog(window)
    control(root, "Public Audience")
    paste_title(control(root, "Title", "entry"), title)
    root = dialog(window)
    control(root, "Public Audience")
    require(text(control(root, "Title", "entry")) == title, "Wrong title")
    click(control(root, "Next"))
    require(poll(lambda: items(doc, "entry", "Stream key"), 12), "Missing preview")
    return preset_matches(dialog(window), preset)


def buttons(root, label):
    matches = items(root, "button", label)
    # Chrome may expose two responsive layouts for the same dialog. Check
    # both, but perform the mutation exactly once.
    return (matches if 1 <= len(matches) <= 2 and all(
        n.get_state_set().contains(A.StateType.ENABLED) for n in matches) else [])


def viewer_count(root):
    # Only read the number paired with the eye in the Live Producer dialog.
    # There are also numbers in the clock, comments and reaction counts.
    counts = set()
    for row in items(root, "section"):
        if row.get_child_count() != 2:
            continue
        icon, label = row.get_child_at_index(0), row.get_child_at_index(1)
        if not icon or not label or label.get_role_name() != "static":
            continue
        if not label.get_state_set().contains(A.StateType.SHOWING):
            continue
        if not items(icon, "image", "Viewer count icon"):
            continue
        text = (label.get_name() or "").strip()
        if re.fullmatch(r"[0-9]{1,9}|[0-9]{1,3}(?:,[0-9]{3}){1,2}", text):
            counts.add(int(text.replace(",", "")))
    return counts.pop() if len(counts) == 1 else None


def status(window):
    return live_status(dialog(window))


def live_status(root):
    if items(root, "static", "LIVE") and buttons(root, "End live video"):
        return "STARTED"
    if items(root, "entry", "Stream key") and items(root, "button", "Go live"):
        return "PREVIEW"
    return "UNKNOWN"


def end(window):
    state = status(window)
    if state == "PREVIEW":
        # The account was verified separately. Cancel this preview without
        # touching the Go live button or any other producer.
        click(control(dialog(window), "Close"))
    else:
        require(state == "STARTED", "Unknown Live Producer status")
        click(buttons(dialog(window), "End live video")[0])

    def confirm():
        doc = document(window)
        if items(doc, "heading", "Live video ended"):
            return True
        for popup in items(doc, "dialog") + items(doc, "alert dialog"):
            if not items(popup, "button", "Cancel"):
                continue
            choices = [n for n in items(popup, "button") if re.fullmatch(
                r"end( now| live| live video)?|discard( video)?", n.get_name() or "", re.I)]
            if len(choices) == 1:
                return choices[0]

    button = poll(confirm, 4)
    if button and button is not True:
        click(button)
    # The caller independently checks the exact broadcast has left live_media.
    return True


def comment(row):
    """Accept only a named comment row, never a generic dialog label."""
    # Live Producer can expose either a list item or the semantic comment
    # role. A linked public handle and its profile picture must agree.
    if row.get_role_name() not in ("list item", "article", "comment"):
        return
    if not row.get_state_set().contains(A.StateType.SHOWING):
        return
    names = {node.get_name().lstrip("@") for node in items(row, "link")
             if re.fullmatch(r"@?[A-Za-z0-9_.]{1,30}", node.get_name() or "")}
    if len(names) != 1:
        return
    username = names.pop()
    if not any((image.get_name() or "").replace("’", "'").lower() ==
               username.lower() + "'s profile picture" for image in items(row, "image")):
        return
    words = [(n.get_name() or "").strip() for n in items(row, "static")]
    text = [word for word in words if word and word.lstrip("@") != username]
    if len(text) != 1 or len(text[0]) > 500 or re.search(
            r"^(joined\b|has joined\b|requested\b|sent\b|started following\b|"
            r"invited\b|is watching\b|pinned\b|shared\b|liked\b|wave\b|reply$|follow$|"
            r"view profile$|[0-9]+[smh]$)", text[0], re.I):
        return
    return {"username": username, "text": text[0]}


def live_comments(window):
    require(status(window) == "STARTED", "The producer is not live")
    root = dialog(window)
    rows = []
    for node in nodes(root):
        message = comment(node)
        if message:
            rows.append(message)
    # Only this pipe to the local operator can see the public text.
    return rows[-50:]


def main(task, params):
    if task == "check":
        return check()
    if task == "open":
        return open_window()
    window = params["window"]
    if task == "close":
        if window not in windows():
            return True
        require(document(window), "Check the operator")
        run("wmctrl", "-i", "-c", window["xid"])
        return bool(poll(lambda: window not in windows(), 6))
    if task == "prepare":
        return prepare(window, params["title"], params["preset"])
    if task == "sample":
        root = dialog(window)
        state = live_status(root)
        count = None
        if state == "STARTED":
            try:
                count = viewer_count(root)
            except Exception:
                # A refresh can detach the counter without ending the show.
                pass
        return {"status": state, "viewers": count}
    if task == "status":
        return status(window)
    if task == "comments":
        return live_comments(window)
    if task in ("ready", "publish"):
        root = dialog(window)
        require(preset_matches(root, params["preset"]), "Producer preset changed")
        matches = buttons(root, "Go live")
        if task == "ready":
            return bool(matches)
        require(matches, "Preview unavailable")
        click(matches[0])
        return True
    if task == "end":
        return end(window)
    raise ValueError("Unknown producer operation")


if __name__ == "__main__":
    # Unwind the accessibility and clipboard contexts on cancellation.
    signal.signal(signal.SIGTERM, lambda *_: sys.exit(1))
    try:
        with accessibility():
            result = main(sys.argv[1], json.load(sys.stdin))
        print(json.dumps(result))
    except (Exception, SystemExit):
        sys.exit("Check Live Producer. Private details suppressed.")
