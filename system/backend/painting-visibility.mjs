// A painting code identifies one finished painting. Hiding changes AC listings
// only. Removing an AT Protocol record is a separate, explicitly confirmed act.
export async function changePaintingVisibility(paintings, user, body, removeRecord) {
  if (!user?.sub) return { status: 401 };
  const { code, action } = body;
  if (body.ext !== "png" || typeof code !== "string" || !/^[a-zA-Z0-9]{1,12}$/.test(code) ||
      !["hide", "unhide", "nuke"].includes(action) ||
      (action === "nuke" && body.confirmed !== true)) return { status: 400 };

  const hidden = action !== "unhide";
  const previous = await paintings.findOneAndUpdate(
    { code, user: user.sub, status: { $ne: "wip" } },
    { $set: { nuked: hidden } },
    { returnDocument: "before", projection: { "atproto.rkey": 1 } },
  );
  if (!previous) return { status: 404 };

  const result = { status: 200, code, hidden };
  if (action === "nuke" && previous.atproto?.rkey) {
    // AC has already unlisted it. Never claim a failed external delete worked.
    try {
      const removed = await removeRecord(previous.atproto.rkey);
      result.mirror = removed?.deleted === true ? "removed" : "failed";
    } catch {
      result.mirror = "failed";
    }
  }
  return result;
}
