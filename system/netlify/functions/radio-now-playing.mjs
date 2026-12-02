// Both stations publish their titles on endpoints that require a same-origin reader.
export const config = { path: "/api/radio-now-playing" };

const feeds = new Map([
  ["kpbj", { url: "https://www.kpbj.fm/api/stream/now-playing", field: "title" }],
  ["r8dio", { url: "https://r8dio.dk/live/now-playing", field: "stream_title" }],
]);

export default async function handler(request) {
  if (request.method !== "GET") return new Response(null, { status: 405, headers: { Allow: "GET" } });
  const feed = feeds.get(new URL(request.url).searchParams.get("station"));
  if (!feed) return new Response(null, { status: 404 });
  try {
    const response = await fetch(feed.url, { signal: AbortSignal.timeout(5000) });
    if (!response.ok) return new Response(null, { status: 502 });
    const title = (await response.json())[feed.field];
    return Response.json({ title: typeof title === "string" ? title : "" }, {
      headers: { "Cache-Control": "public, max-age=15" },
    });
  } catch {
    return new Response(null, { status: 502 });
  }
}
