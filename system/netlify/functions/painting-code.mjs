// Painting Code Lookup API
// Returns painting slug by short code (e.g., "k3d" or "WDv")

import { connect } from "../../backend/database.mjs";
import { publicPaintingQuery } from "../../backend/mime-media.mjs";
import { paintingWipExpired } from "../../backend/painting-wips.mjs";

function respond(statusCode, body) {
  return {
    statusCode,
    headers: {
      "Content-Type": "application/json",
      "Cache-Control": "no-store",
      "Access-Control-Allow-Origin": "*",
      "Access-Control-Allow-Headers": "Content-Type",
      "Access-Control-Allow-Methods": "GET, OPTIONS",
    },
    body: JSON.stringify(body),
  };
}

export async function handler(event) {
  // Handle preflight
  if (event.httpMethod === "OPTIONS") {
    return respond(200, {});
  }

  const { code, scope } = event.queryStringParameters || {};
  const publicOnly = scope === "public";

  if (!code || typeof code !== "string") {
    return respond(400, { error: "Missing code parameter" });
  }

  let database;
  try {
    database = await connect();
    const paintings = database.db.collection("paintings");

    // A stamp lookup must pass the same visibility filter as the media browser.
    // The normal viewer also supports owner actions and unfinished paintings.
    const painting = await paintings.findOne(
      publicOnly ? publicPaintingQuery(code) : { code },
      { projection: { slug: 1, code: 1, user: 1, nuked: 1, status: 1, "wip.steps": 1, "wip.expiresAt": 1, _id: 0 } }
    );

    if (!painting || paintingWipExpired(painting)) {
      await database.disconnect();
      return respond(404, { error: "Painting not found" });
    }

    // Get handle if painting has a user
    let handle = "anon";
    if (painting.user) {
      const handles = database.db.collection("@handles");
      const handleDoc = await handles.findOne(
        { _id: painting.user },
        { projection: { handle: 1, _id: 0 } }
      );
      if (handleDoc) {
        handle = handleDoc.handle;
      }
    }

    await database.disconnect();
    if (publicOnly) return respond(200, {
      public: true, code: painting.code, handle, status: painting.status || "done",
    });
    return respond(200, {
      slug: painting.slug,
      code: painting.code,
      handle: handle,
      status: painting.status || "done",
      nuked: painting.nuked || false,
      discussion: `/mime/#/media/painting/${encodeURIComponent(painting.code)}`,
    });

  } catch (error) {
    console.error("Error looking up painting code:", error);
    if (database) await database.disconnect();
    return respond(500, { error: "Internal server error" });
  }
}
