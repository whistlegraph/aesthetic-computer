// Auth0 adds the strategy and connection name to our random, non-recycled
// provider identifier. Only use this test on a server-authenticated subject.
export const providerSub = id => "oauth2|bluesky|" + id;
export const isBlueskySubject = sub => typeof sub === "string" && /^oauth2\|bluesky\|[a-f0-9]{32}$/.test(sub);
