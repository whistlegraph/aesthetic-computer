// Read the same public releases and audio variants as the NELA CC player.
// Only the release page and track IDs belong in the station manifest.
const origin = "https://netlabel.nela.computer";
const fields = `
  id slug title labels pline
  artist { slug displayName }
  credits { name role }
  tracks { id title sequence playable credits { name role } }
`;

async function query(fetchImpl, query, variables = {}) {
  const response = await fetchImpl(origin + "/graphql", {
    method: "POST", headers: { "Content-Type": "application/json" },
    body: JSON.stringify({ query, variables }), redirect: "error", signal: AbortSignal.timeout(15000),
  });
  if (!response.ok) throw Error("NELA request failed (HTTP " + response.status + ")");
  const { data, errors } = await response.json();
  if (errors?.length || !data) throw Error("NELA could not resolve the public request");
  return data;
}

function mainArtists(credits) {
  return credits?.filter(c => c.role === "MainArtist").map(c => c.name).join(" & ");
}

// Catalog strings can never supply voice directions or additional script lines.
function spoken(text) {
  return text.replace(/[[\]<>]/g, "").replace(/\s+/g, " ").trim();
}

export async function nelaTracks(row, fetchImpl = fetch) {
  const { nela, sequence, limit, cue, mix } = row;
  const latest = nela === "latest";
  if (Object.keys(row).some(key => !["nela", "sequence", "limit", "cue", "mix"].includes(key)) ||
      typeof nela !== "string" || (!latest && !/^[\w-]+\/[\w-]+$/.test(nela)) ||
      (sequence !== undefined && (latest || !Number.isSafeInteger(sequence) || sequence < 1)) ||
      (limit !== undefined && (!latest || !Number.isSafeInteger(limit) || limit < 1 || limit > 20)) ||
      (cue !== undefined && (!sequence || typeof cue !== "string" || !cue.trim()))) {
    throw Error("Invalid NELA playlist entry");
  }
  const [artistSlug, slug] = nela.split("/");
  const data = latest
    ? await query(fetchImpl, `query RadioLatest { downloadFormats releases(limit: 200) { ${fields} } }`)
    : await query(fetchImpl, `query RadioRelease($artistSlug: String!, $slug: String!) {
        downloadFormats release(artistSlug: $artistSlug, slug: $slug) { ${fields} }
      }`, { artistSlug, slug });
  const items = [];
  for (const release of latest ? data.releases : [data.release]) {
    if (!release) continue;
    const releaseUrl = origin + "/artists/" + encodeURIComponent(release.artist.slug) + "/" + encodeURIComponent(release.slug);
    for (const track of release.tracks) {
      if (track.playable !== true || (sequence !== undefined && track.sequence !== sequence)) continue;
      const artist = mainArtists(track.credits) || mainArtists(release.credits) || release.artist.displayName;
      const title = track.title;
      if (!track.id || !release.id || !title?.trim() || !artist?.trim()) throw Error("Incomplete NELA track");
      const credits = [release.title !== title && "From " + release.title,
        release.labels?.join(", ") || "NELA Computer Club", release.pline].filter(Boolean).join(" · ");
      const name = spoken(title), by = spoken(artist);
      const lines = [
        `From NELA Computer Club, here's ${name} by ${by}!`,
        `${by} on Rax Radio! This is ${name}, from NELA Computer Club!`,
        `Back to NELA Computer Club! Here's ${by} with ${name}!`,
      ];
      const dj = lines[items.length % lines.length] + (cue ? " " + cue.trim() : "");
      if (!name || !by || dj.length > 300) throw Error("Invalid NELA announcement for " + releaseUrl);
      items.push({
        intro: { title: "Jeffrey · Station ID", dj, delivery: "shout" },
        item: { title, artist, credits, releaseUrl, mix,
          nela: { releaseId: release.id, trackId: track.id, original: data.downloadFormats.includes("ORIGINAL") } },
      });
      if (latest && items.length >= (limit ?? 3)) return items;
    }
  }
  if (!items.length) throw Error("No playable NELA tracks for " + nela);
  return items;
}

// Signed links expire. Resolve them just before use, never in the broadcast loop.
export async function nelaMaster({ releaseId, trackId, original }, fetchImpl = fetch) {
  const field = original ? "trackDownloadUrl" : "trackStreamUrl";
  const format = original ? ", format: ORIGINAL" : "";
  const data = await query(fetchImpl, `query RadioAudio($releaseId: ID!, $trackId: ID!) {
    ${field}(releaseId: $releaseId, trackId: $trackId${format}) { url }
  }`, { releaseId, trackId });
  const raw = data[field]?.url;
  if (!URL.canParse(raw)) throw Error("Missing NELA audio URL");
  const url = new URL(raw);
  if (url.protocol !== "https:" || url.username || url.password || (url.origin !== origin &&
      !/^https:\/\/[a-f0-9]{32}\.r2\.cloudflarestorage\.com$/.test(url.origin))) {
    throw Error("Unexpected NELA audio host");
  }
  const sha256 = url.pathname.match(/\/sha256\/\w{2}\/\w{2}\/([a-f0-9]{64})$/)?.[1];
  return { url, sha256 };
}
