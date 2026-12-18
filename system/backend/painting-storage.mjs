// Legacy records may store a bare timestamp, a folder-relative slug, or the
// complete account key (including chat uploads). Preserve the stored folder.
export function paintingStorageUrl(painting, extension = "png") {
  if (extension !== "png" && extension !== "zip") throw new Error("Invalid painting extension");
  // Anonymous uploads pair two different object names. Account uploads
  // normally share the same timestamp and differ only by extension.
  const [image, recording = image] = String(painting.slug || "").split(":");
  const slug = extension === "zip" ? recording : image;
  if (!slug || slug.split("/").some((part) => !part || part === "." || part === "..")) {
    throw new Error("Invalid painting slug");
  }
  const user = painting.user;
  const key = user && !slug.startsWith(`${user}/`)
    ? `${user}/${slug.includes("/") ? "" : "painting/"}${slug}` : slug;
  const bucket = user ? "user-aesthetic-computer" : "art-aesthetic-computer";
  return `https://${bucket}.sfo3.digitaloceanspaces.com/${key.split("/").map(encodeURIComponent).join("/")}.${extension}`;
}
