"""Operate only the public stream settings in signed-in desktop Chrome.

A stream URL or key never leaves this process except over SSH to its
session on Jasellite. Never print accessibility trees or clipboard data.
"""
import contextlib
import json
import os
from pathlib import Path
import re
import subprocess
import sys
import tempfile
import time
from urllib.parse import urlsplit
import warnings
import gi

gi.require_version("Atspi", "2.0")
from gi.repository import Atspi as A, GLib
warnings.simplefilter("ignore", DeprecationWarning)

PRODUCER = "https://livecenter.tiktok.com/producer"
MANAGER = "https://dashboard.twitch.tv/u/whistlegraph/stream-manager"
STREAM = "https://dashboard.twitch.tv/u/whistlegraph/settings/stream"
PROFILE = "https://www.tiktok.com/@whistlegraph"
INFO = json.loads(os.getenv("RAX_TV_DASHBOARD") or Path(__file__).with_name("studio-info.json").read_text())
TAGS = INFO["tags"]
TITLE = INFO["title"]
if not (isinstance(TAGS, list) and 1 <= len(TAGS) <= 8
        and all(re.fullmatch(r"[a-zA-Z][a-zA-Z0-9]{1,23}", tag) for tag in TAGS)
        and re.fullmatch(r"[a-zA-Z0-9][a-zA-Z0-9 .!?_-]{1,30}", TITLE) and TITLE == TITLE.strip()):
    sys.exit("Invalid studio settings.")


def require(ok, reason):
    if not ok:
        raise SystemExit(reason)


def poll(fn, seconds=15):
    until = time.monotonic() + seconds
    while time.monotonic() < until:
        try:
            result = fn()
            if result:
                return result
        except GLib.Error:
            pass
        time.sleep(.23)
    return None


def nodes(root, stop_at_document=False, depth=0):
    if root is None or depth > 48:
        return
    yield root
    if stop_at_document and root.get_role_name() == "document web":
        return
    for i in range(min(170, root.get_child_count())):
        yield from nodes(root.get_child_at_index(i), stop_at_document, depth + 1)


def is_page(doc, target):
    if doc.get_role_name() != "document web":
        return False
    url = urlsplit(A.Document.get_document_attribute_value(doc, "URI") or "")
    dest = urlsplit(target)
    return (url.scheme == "https" and url.netloc == dest.netloc and
            (url.path.rstrip("/") == dest.path or
             (target == STREAM and url.path.startswith(dest.path + "/"))))


def active(node):
    while node and node.get_role_name() != "frame":
        node = node.get_parent()
    return bool(node and node.get_state_set().contains(A.StateType.ACTIVE))


def documents(target, foreground=True):
    desktop = A.get_desktop(0)
    for i in range(desktop.get_child_count()):
        app = desktop.get_child_at_index(i)
        if not app or not re.search("chrome|chromium", app.get_name() or "", re.I):
            continue
        for j in range(app.get_child_count()):
            window = app.get_child_at_index(j)
            if not window or (foreground and not active(window)):
                continue
            if not re.search("twitch|live center|tiktok|whistlegraph", window.get_name() or "", re.I):
                continue
            for node in nodes(window, True):
                if is_page(node, target):
                    yield node


def tab(target, ready, foreground=True, new=True):
    def find():
        return next((d for d in documents(target, foreground) if ready(d)), None)
    if new:
        subprocess.run([Path(__file__).resolve().with_name("studio-chrome"), "--new-tab", target],
                       stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL, timeout=6, check=True)
    doc = poll(find)
    require(doc, "Open the intended signed-in creator page and keep it in front.")
    return doc


def items(doc, role, name=None):
    return [v for v in nodes(doc) if v.get_role_name() == role and
            (name is None or (v.get_name() or "").casefold() == name.casefold())]


def control(doc, name, role="button"):
    buttons = items(doc, role, name)
    require(len(buttons) == 1 and buttons[0].get_state_set().contains(A.StateType.ENABLED),
            "The expected creator control is unavailable.")
    return buttons[0]


def click(button):
    require(A.Action.get_action_name(button, 0) in ("press", "open", "select", "jump", "click", "clickAncestor")
            and A.Action.do_action(button, 0), "Creator action unavailable.")
    time.sleep(.22)


def editor(doc):
    result = poll(lambda: items(doc, "dialog"), 4)
    require(result and len(result) == 1, "Expected one settings dialog.")
    return result[0]


@contextlib.contextmanager
def input_device():
    # Operate visible metadata and native file chooser controls only.
    with tempfile.TemporaryDirectory() as tmp:
        sock = str(Path(tmp)/"input")
        proc = subprocess.Popen(["ydotoold", "-m", "-p", sock],
                                stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)
        try:
            time.sleep(.65)

            def keys(args):
                subprocess.run(["ydotool", *args], env=dict(os.environ, YDOTOOL_SOCKET=sock),
                               stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL, timeout=3, check=True)
                time.sleep(.16)
            yield keys
        finally:
            proc.terminate()
            proc.wait(timeout=2)


@contextlib.contextmanager
def keyboard():
    with input_device() as keys:
        def fill(field, value):
            require(field.get_name() in ("Tags", "Title", "Category") and
                    field.get_role_name() in ("entry", "combo box") and
                    value in TAGS + [TITLE, "Art"], "Unexpected metadata field.")
            A.Component.grab_focus(field)
            time.sleep(.16)
            for args in (["key","29:1","30:1","30:0","29:0"], ["type","--key-delay","5",value]):
                require(active(field) and field.get_state_set().contains(A.StateType.FOCUSED),
                        "Creator field lost focus.")
                keys(args)
            require(A.Text.get_text(field,0,-1) == value, "Check the creator field.")
        yield fill


def stream_info():
    doc = tab(MANAGER, lambda d: items(d, "button", "Edit Stream Info") and items(d,"image","Offline"))
    click(control(doc, "Edit Stream Info"))
    dlg = editor(doc)
    with keyboard() as fill:
        fill(control(dlg, "Title", "entry"), TITLE)
        if not items(dlg, "image", "Art"):
            if not items(dlg, "combo box", "Category"):
                remove = items(dlg, "button", "Cancel")
                require(len(remove) == 2, "Check Twitch's current category.")
                click(remove[0])
            fill(control(dlg, "Category", "combo box"), "Art")
            require(poll(lambda: items(dlg, "static", "Art"), 6), "Art category unavailable.")
            click(control(dlg, "Art", "static"))
        for tag in ("Ranked", "Arena"):
            if tag not in TAGS and items(dlg, "button", tag):
                click(control(dlg, tag))
        for tag in TAGS:
            if not items(dlg, "button", tag):
                fill(control(dlg, "Tags", "combo box"), tag)
                click(control(dlg, "Add Tag"))
        require(items(dlg, "image", "Art") and all(items(dlg,"button",s) for s in TAGS),
                "Check Twitch category or tags.")
        click(control(dlg, "Done"))
    require(poll(lambda: items(doc,"heading",TITLE) and items(doc,"link","Category, Art"), 6),
            "Twitch metadata unconfirmed.")


def copy_key(doc, button, kind):
    require(active(doc), "Bring the creator tab to the front.")
    click(control(doc, button))
    time.sleep(.18)

    def paste():
        return subprocess.run(["wl-paste", "-n"], capture_output=True, timeout=2).stdout.strip()

    key = paste()
    shape = (rb"live_[0-9]{1,14}_[a-zA-Z0-9_-]{10,180}" if kind == "twitch"
             else rb"stream-[A-Za-z0-9_.-]+\?[^\s/]{1,2048}")
    if key and paste() == key:
        subprocess.run(["wl-copy","--clear"], check=True)
    require(re.fullmatch(shape, key), "Dashboard copy did not return the expected stream key.")
    return key.decode("ascii")


def stage(folder, name, server, key):
    # Inputs are fixed filenames and a validated random show ID.
    dest = "twitch.json" if name == "twitch" else "tiktok/key.json"
    command = ("cd " + folder + " && umask 077 && mkdir -p tiktok && test ! -e health && "
               "test ! -e " + dest + " && cat > " + dest)
    subprocess.run(["ssh","-T","-oBatchMode=yes","jasellite",command],
                   input=json.dumps([server,key]).encode(), timeout=12, check=True,
                   stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)


def prepare(folder):
    producer = tab(PRODUCER, lambda d: items(d,"button","Copy Stream key"))
    click(control(producer,"Open account menu"))
    profiles = [n for n in items(producer,"menu item") if "profile" in (n.get_name() or "").lower()]
    require(len(profiles) == 1, "Select the Whistlegraph TikTok account.")
    click(profiles[0])
    tab(PROFILE, lambda d: True, new=False)
    producer = tab(PRODUCER, lambda d: items(d,"button","Copy Stream key"))
    servers = [(a.get_name() or "").strip() for a in items(producer,"static")
               if (a.get_name() or "").strip().startswith("rtmps://")]
    require(len(servers)==1, "No unique LIVE Center input.")
    stage(folder, "tiktok", servers[0], copy_key(producer,"Copy Stream key","tiktok"))
    stream_info()
    twitch = tab(STREAM, lambda d: items(d,"button","Copy Stream Key"))
    stage(folder, "twitch", "rtmps://ingest.global-contribute.live-video.net:443/app",
          copy_key(twitch,"Copy Stream Key","twitch"))


def publish():
    doc = tab(PRODUCER, lambda d: items(d,"video") and items(d,"static","Ready") and items(d,"button","Go LIVE"))
    click(control(doc,"Go LIVE"))
    dlg = editor(doc)
    with keyboard() as fill:
        fill(control(dlg,"Title","entry"), TITLE)
    click(control(dlg,"Add topic"))
    click(control(doc,"Gaming | Others"))
    require(items(doc,"static","Ready") and A.Text.get_text(control(dlg,"Title","entry"),0,-1)==TITLE,
            "Check the TikTok preview.")
    require(active(doc), "LIVE Center lost focus.")
    click(control(dlg,"Go LIVE"))
    require(poll(lambda: items(doc,"static","LIVE") and items(doc,"static",TITLE), 14),
            "Check the LIVE Center confirmation.")


def live_doc():
    return next((d for d in documents(PRODUCER,False)
                 if items(d,"static",TITLE) and items(d,"static","LIVE") and items(d,"video")),None)


def twitch_state(doc):
    if items(doc, "heading", "Live") and items(doc, "heading", TITLE) and items(doc, "link", "Category, Art"):
        return "live"
    if items(doc, "image", "Offline") and not items(doc, "heading", "Live"):
        return "offline"
    return None


def twitch_status():
    for doc in documents(MANAGER, False):
        state = twitch_state(doc)
        if state:
            return state
    return "unconfirmed"


def stop():
    doc = live_doc()
    if not doc:
        doc = tab(PRODUCER,lambda d: items(d,"static",TITLE) and items(d,"static","LIVE") and items(d,"video"))
    timers = [b for b in items(doc,"button") if re.fullmatch(r"\d{1,2}:\d\d:\d\d",b.get_name() or "")]
    require(len(timers) == 1,"Check the LIVE Center timer.")
    if not items(doc, "dialog"):
        click(timers[0])
    dlg=editor(doc)
    ends=[b for b in items(dlg,"button") if (b.get_name() or "").lower() in ("end","end live","end now")]
    require(len(ends) == 1, "Check LIVE Center to end this broadcast.")
    click(ends[0])


def main():
    if sys.argv[1:] == ["status"]:
        print("LIVE" if live_doc() else "unconfirmed")
    elif sys.argv[1:] == ["twitch-status"]:
        print(twitch_status())
    elif len(sys.argv)==3 and re.fullmatch("[0-9a-f]{20}",sys.argv[2]):
        if sys.argv[1]=="prepare":
            prepare("~/.local/state/rax-tv/studio-"+sys.argv[2])
        elif sys.argv[1]=="publish":
            publish()
        elif sys.argv[1]=="stop":
            stop()
        elif sys.argv[1]=="twitch-live":
            tab(MANAGER,lambda d: twitch_state(d) == "live")
            print("live")
        else:
            raise SystemExit(2)
    else:
        raise SystemExit(2)


if __name__ == "__main__":
    try:
        main()
    except Exception:
        sys.exit("Check the active creator dashboard. Private details suppressed.")
