// One ordered set for the signed camera, incoming comments and audience tiles.
export const studioNames = Object.freeze({
  tiktok: 'TikTok', youtube: 'YouTube', twitch: 'Twitch', instagram: 'Instagram',
});
export const studioPlatforms = Object.freeze(Object.keys(studioNames));
export const externalChat = source => typeof source === 'string' && Object.hasOwn(studioNames, source);

// A service mark replaces the prefix in both the HUD and the spoken name.
export function viewerLabel(source, name) {
  if (!externalChat(source)) return name;
  const prefix = studioNames[source] + ' ';
  return name.startsWith(prefix + '@') ? name.slice(prefix.length) : name;
}
