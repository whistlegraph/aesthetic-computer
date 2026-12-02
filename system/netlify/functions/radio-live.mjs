import { stationFeeds } from "../../public/aesthetic.computer/lib/station-feeds.mjs";

export const config = { path: "/api/radio-live/:station" };

// Hosts without the AC Radio origin still tune to the station's official mount.
export default function handler(request) {
  if (!["GET", "HEAD"].includes(request.method)) return new Response(null, { status: 405 });
  const station = new URL(request.url).pathname.split("/").pop();
  const url = stationFeeds.get(station);
  return url ? Response.redirect(url, 307) : new Response(null, { status: 404 });
}
