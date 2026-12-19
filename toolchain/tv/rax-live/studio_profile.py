"""Optional, account-wide profile picture controls for Whistlegraph.

The only path passed into the native picker is a validated, private copy.
No upload, crop or save occurs without an explicit 'set' command.
"""
import io
from pathlib import Path
import re
import sys
import tempfile

from PIL import Image
from studio_dashboard import (
    A, PROFILE, active, click, control, editor, input_device, items, nodes, poll,
    require, tab,
)

TWITCH = "https://www.twitch.tv/settings/profile"


def inspect_image(path):
    file = Path(path)
    require(file.is_absolute() and file.is_file() and 0 < file.stat().st_size <= 4 * 1024**2,
            "Choose an absolute path to a PNG or JPEG of at most 4 MiB.")
    data = file.read_bytes()
    with Image.open(io.BytesIO(data), formats=["PNG", "JPEG"]) as im:
        require(im.width == im.height and 98 <= im.width <= 4096 and
                not getattr(im, "is_animated", False), "Use a square, still picture, 98 to 4096 pixels across.")
        suffix = ".png" if im.format == "PNG" else ".jpg"
        pixels = im.width
        im.verify()
    with Image.open(io.BytesIO(data), formats=["PNG", "JPEG"]) as im:
        require(not im.getexif().get(34853), "Remove location metadata from the image before uploading.")
        im.load()
    return data, pixels, suffix


def chooser():
    desktop = A.get_desktop(0)
    for i in range(desktop.get_child_count()):
        app = desktop.get_child_at_index(i)
        if not app or not re.search("Nautilus|Files|portal", app.get_name() or "", re.I):
            continue
        for j in range(app.get_child_count()):
            w = app.get_child_at_index(j)
            if w and w.get_name() in ("Open File", "Open") and active(w):
                return w


def select_picture(button, path):
    require(active(button) and not chooser(), "Check the active picture control.")
    click(button)
    win = poll(chooser, 6)
    require(win, "No picture chooser.")
    with input_device() as keys:
        require(active(win), "Chooser lost focus.")
        keys(["key", "29:1", "38:1", "38:0", "29:0"])

        def field():
            return next((a for a in nodes(win) if
                         a.get_state_set().contains(A.StateType.FOCUSED) and
                         a.get_state_set().contains(A.StateType.EDITABLE)), None)
        entry = poll(field, 3)
        require(entry and active(win), "Choose the profile picture from the file selector.")
        A.EditableText.set_text_contents(entry, str(path))
        require(active(win) and entry.get_state_set().contains(A.StateType.FOCUSED) and
                A.Text.get_text(entry, 0, -1) == str(path), "Check the selected image.")
        keys(["key", "28:1", "28:0"])
    # On GNOME the first Enter can navigate to the enclosing folder and
    # merely highlight the file. Verify the private folder and exact choice.
    def selected():
        window = chooser()
        if not window:
            return True
        tree = list(nodes(window))
        choices = [a for a in tree if a.get_state_set().contains(A.StateType.SELECTED)]
        buttons = [a for a in tree if a.get_role_name() == "button" and a.get_name() == "Select"]
        if (len(choices) == 1 and len(buttons) == 1 and
                (choices[0].get_name() or "") in (path.name, path.name + ". File") and
                any(a.get_name() == path.parent.name for a in tree) and
                buttons[0].get_state_set().contains(A.StateType.SENSITIVE) and active(window)):
            click(buttons[0])
            return True
    require(poll(selected, 5), "Choose the requested file in the picture selector.")
    require(poll(lambda: not chooser(), 5), "Review the selected image.")


def owner(doc, field):
    entries = items(doc, "entry", field)
    return (len(entries) == 1 and
            A.Text.get_text(entries[0], 0, -1).casefold().lstrip("@") == "whistlegraph")


def disabled(doc, label):
    buttons = items(doc, "button", label)
    return len(buttons) == 1 and not buttons[0].get_state_set().contains(A.StateType.ENABLED)


def crop(doc, labels):
    def choice():
        buttons = [b for dialog in items(doc, "dialog") for b in items(dialog, "button")
                   if (b.get_name() or "").casefold() in labels and
                   b.get_state_set().contains(A.StateType.ENABLED)]
        return buttons[0] if len(buttons) == 1 else None
    button = poll(choice, 12)
    require(button and active(doc), "Review the profile photo crop.")
    click(button)


def twitch(path):
    doc = tab(TWITCH, lambda d: owner(d, "Username") and items(d, "button", "Update Profile Picture"))
    click(control(doc, "Update Profile Picture"))
    dialog = editor(doc)
    require(dialog.get_name() == "Update Profile Picture", "Wrong Twitch image editor.")
    select_picture(control(dialog, "Upload Photo"), path)
    crop(doc, {"save"})
    require(poll(lambda: not items(doc, "dialog") and owner(doc, "Username"), 15),
            "Check the Twitch profile picture.")


def tiktok(path):
    doc = tab(PROFILE, lambda d: items(d, "heading", "whistlegraph") and items(d, "button", "Edit profile"))
    click(control(doc, "Edit profile"))
    dialog = editor(doc)
    require(owner(dialog, "Username") and disabled(dialog, "Save"), "Check the TikTok profile.")
    select_picture(control(dialog, "Profile photo"), path)
    crop(doc, {"apply", "confirm"})
    dialog = editor(doc)
    require(owner(dialog, "Username") and active(doc), "TikTok account changed.")
    click(control(dialog, "Save"))
    require(poll(lambda: not items(doc, "dialog") and items(doc, "button", "Edit profile"), 15),
            "Check the TikTok photo.")


def youtube(path, channel):
    require(re.fullmatch(r"UC[a-zA-Z0-9_-]{22}", channel), "Check the YouTube channel.")
    url = "https://studio.youtube.com/channel/" + channel + "/editing/profile"
    doc = tab(url, lambda d: items(d, "image", "Profile picture") and items(d, "static", "@whistlegraph"))
    require(disabled(doc, "Publish"), "Review pending edits in YouTube Studio.")
    tree = list(nodes(doc))
    index = next(i for i, n in enumerate(tree) if n.get_role_name() == "image" and n.get_name() == "Profile picture")
    changes = [n for n in tree[index:index + 10] if n.get_role_name() == "button" and n.get_name() == "Change"]
    require(len(changes) == 1, "Check the YouTube profile image.")
    select_picture(changes[0], path)
    crop(doc, {"done"})
    require(poll(lambda: items(doc, "static", "@whistlegraph") and not disabled(doc, "Publish"), 10)
            and active(doc), "Check the YouTube channel.")
    click(control(doc, "Publish"))
    require(poll(lambda: disabled(doc, "Publish"), 15), "Check the YouTube profile.")


def main(args):
    require(len(args) in (2, 4), "Expected picture settings.")
    data, pixels, suffix = inspect_image(args[1])
    if args[0] == "check" and len(args) == 2:
        print(f"Image ready, {pixels} × {pixels}. No account changes.")
        return
    require(len(args) == 4 and args[0] == "set", "Expected an explicit profile update.")
    service, channel = args[2:]
    require(service in ("youtube", "tiktok", "twitch"), "Unknown service.")
    with tempfile.TemporaryDirectory(prefix="rax-profile-") as folder:
        target = Path(folder) / ("profile" + suffix)
        target.write_bytes(data)
        if service == "youtube":
            youtube(target, channel)
        elif service == "twitch":
            twitch(target)
        else:
            tiktok(target)
    print(service + " profile submitted. Check the channel for the published picture.")


if __name__ == "__main__":
    try:
        main(sys.argv[1:])
    except Exception:
        sys.exit("Verify the signed-in channel, the picture and its editor.")
