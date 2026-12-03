// sky-weather, 26.12.03
// The weather over a named place, as rax draws it (rax/weather.mjs `read`):
// rain, snow and cloud from 0 to 1, the wind, and the day's real sunrise and
// sunset as shares of the place's own day. Asked of Open-Meteo at most every
// ten minutes per place; only the place is sent, nothing about the visitor.
//
// GET /api/sky-weather?place=kbh   → Copenhagen (1050 København K)
// GET /api/sky-weather?place=90026 → Los Angeles (rax's own sky)

import { WEATHER_URL, PLACE as LA, CLEAR, read } from "../../../rax/weather.mjs";
import { respond } from "../../backend/http.mjs";

const PLACES = {
  "90026": { latitude: LA.latitude, longitude: LA.longitude, zone: "America/Los_Angeles" },
  kbh: { zip: "1050", latitude: 55.6786, longitude: 12.585, zone: "Europe/Copenhagen" },
};
const cache = new Map(); // place → { at, weather }
const TEN_MINUTES = 10 * 60 * 1000;

function urlFor(place) {
  return WEATHER_URL
    .replace(`latitude=${LA.latitude}`, `latitude=${place.latitude}`)
    .replace(`longitude=${LA.longitude}`, `longitude=${place.longitude}`)
    .replace("timezone=America%2FLos_Angeles", `timezone=${encodeURIComponent(place.zone)}`);
}

export async function handler(event) {
  if (event.httpMethod === "OPTIONS") return respond(200, {});
  if (event.httpMethod !== "GET") return respond(405, { message: "Method Not Allowed" });
  const name = event.queryStringParameters?.place || "90026";
  const place = PLACES[name];
  if (!place) return respond(404, { message: "Unknown place" });
  const now = Date.now();
  let entry = cache.get(name);
  if (!entry || now - entry.at > TEN_MINUTES) {
    try {
      const r = await fetch(urlFor(place), { signal: AbortSignal.timeout(5000) });
      if (r.ok) entry = { at: now, weather: read(await r.json(), now) };
    } catch {}
    if (!entry) entry = { at: now - TEN_MINUTES + 60_000, weather: { ...CLEAR, at: 0 } }; // retry in a minute
    cache.set(name, entry);
  }
  return respond(200, { ...entry.weather, place: name, zone: place.zone },
    { "Cache-Control": "public, max-age=300" });
}
