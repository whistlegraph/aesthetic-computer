// Authorization, 23.04.30.17.47

// Authenticates a user to make sure they are logged in
// and their local keys match the user database.
// 🧠 (And so they can run authorized server functions.)

import { connect } from "./database.mjs";
import * as KeyValue from "./kv.mjs";
import { shell } from "./shell.mjs";
import { accountLocked } from "./account-lock.mjs";
import { isBlueskySubject } from "./bluesky/subjects.mjs";
import { sotceBanned } from "../../shared/sotce-ban.mjs";
import { recordRefusal } from "./auth-refusals.mjs";

async function sotceAccessDenied(user) {
  try {
    const { db } = await connect();
    return await sotceBanned(db, user);
  } catch {
    return true;
  }
}
const dev = process.env.CONTEXT === "dev";

const aestheticBaseURI = "https://aesthetic.us.auth0.com";
const sotceBaseURI = "https://sotce.us.auth0.com";

// 🚀 Userinfo cache — the same bearer token arrives with every API call a
// client makes, so hitting Auth0's /userinfo (and its rate limit) each time
// is pure latency. Successful lookups are held briefly; failures never are.
const userinfoCache = new Map(); // sha256(tenant|authorization) -> { user, at }
const USERINFO_CACHE_MS = 10 * 60 * 1000; // 10 minutes
const USERINFO_CACHE_MAX = 500;

export async function authorize({ authorization }, tenant = "aesthetic") {
  if (!authorization) return undefined;

  const { createHash } = await import("node:crypto");
  const cacheKey = createHash("sha256")
    .update(tenant + "|" + authorization)
    .digest("hex");

  const cached = userinfoCache.get(cacheKey);
  if (cached && Date.now() - cached.at < USERINFO_CACHE_MS) {
    // A lock can land after a token was cached, in this or another process.
    if (tenant === "aesthetic" && (await accountLocked(cached.user?.sub))) {
      userinfoCache.delete(cacheKey);
      recordRefusal({ tenant, user: cached.user, reason: "account-locked" });
      return undefined;
    }
    if (tenant === "sotce" && (await sotceAccessDenied(cached.user))) {
      userinfoCache.delete(cacheKey);
      recordRefusal({ tenant, user: cached.user, reason: "sotce-ban" });
      return undefined;
    }
    return { ...cached.user }; // Shallow copy so callers can't mutate the cache.
  }
  if (cached) userinfoCache.delete(cacheKey);

  try {
    const { got } = await import("got");
    const baseURI = tenant === "aesthetic" ? aestheticBaseURI : sotceBaseURI;
    shell.log(`🔐 Attempting to authorize \`${tenant}\` user...`);
    const result = (
      await got(`${baseURI}/userinfo`, {
        headers: { Authorization: authorization },
        responseType: "json",
      })
    ).body;
    shell.log(`✅ Authorization successful for \`${tenant}\` user: ${result?.sub}`);
    // An account waiting to be deleted is locked (account-lock.mjs).
    if (tenant === "aesthetic" && (await accountLocked(result?.sub))) {
      recordRefusal({ tenant, user: result, reason: "account-locked" });
      return undefined;
    }
    if (tenant === "sotce" && (await sotceAccessDenied(result))) {
      recordRefusal({ tenant, user: result, reason: "sotce-ban" });
      return undefined;
    }
    if (result?.sub) {
      if (userinfoCache.size >= USERINFO_CACHE_MAX) {
        userinfoCache.delete(userinfoCache.keys().next().value); // Drop oldest.
      }
      userinfoCache.set(cacheKey, { user: result, at: Date.now() });
    }
    return result;
  } catch (err) {
    shell.error("❌ Authorization failed:", err?.message || err, err?.code);
    return undefined;
  }
}

// Drop every cached authorization for an account, so a lock or deletion
// takes effect on the next request instead of after the cache expires.
export function forgetAuthorizations(sub) {
  for (const [key, entry] of userinfoCache) {
    if (entry.user?.sub === sub) userinfoCache.delete(key);
  }
}

export async function hasAdmin(user, tenant = "aesthetic") {
  if (tenant === "aesthetic") {
    const handle = await handleFor(user.sub);
    return (
      user &&
      user.email_verified &&
      handle === "jeffrey" &&
      user.sub === process.env.ADMIN_SUB
    );
  } else if (tenant === "sotce") {
    const subs = process.env.SOTCE_ADMIN_SUBS?.split(",");
    if (!subs || subs.length === 0) {
      // Fallback: check if user email is in admin list
      const adminEmails = ["me@jas.life", "sotce.net@gmail.com"];
      return user && user.email && adminEmails.includes(user.email.toLowerCase());
    }
    const handle = await handleFor(user.sub, "sotce");
    return (
      user &&
      user.email_verified &&
      ((user.sub === subs[0] && handle === "jeffrey") ||
        (user.sub === subs[1] && (handle === "amelia" || handle === "sotce")))
    );
  }
}

// Get the user ID via their email, allowing a valid user ID as input also.
export async function userIDFromEmail(email, tenant = "aesthetic", got, token) {
  if (email.indexOf("|") !== -1 && email.indexOf("@") === -1) {
    return email; // Simply return a user sub (the input) if no email is detected.
  }

  try {
    if (!got) got = (await import("got")).got;
    if (!token) token = await getAccessToken(got, tenant);
    const baseURI = tenant === "aesthetic" ? aestheticBaseURI : sotceBaseURI;

    const userResponse = await got(`${baseURI}/api/v2/users-by-email`, {
      searchParams: { email },
      headers: { Authorization: `Bearer ${token}` },
      responseType: "json",
    });

    const user = userResponse.body[0];
    const userID = user?.user_id;
    return { userID, email_verified: user?.email_verified, tenant };
  } catch (error) {
    shell.error(`Error retrieving user ID from Auth0: ${error}`);
    return undefined;
  }
}

// Every verified `aesthetic` account on an address. A code or social sign-in
// that Auth0 links into an older account shares its address with it, and the
// handle is on the older one (backend/signup-handle.mjs).
export async function verifiedSubsForEmail(email) {
  try {
    const got = (await import("got")).got;
    const token = await getAccessToken(got, "aesthetic");
    const response = await got(`${aestheticBaseURI}/api/v2/users-by-email`, {
      searchParams: { email },
      headers: { Authorization: `Bearer ${token}` },
      responseType: "json",
    });
    return (response.body || []).filter((user) => user.email_verified === true).map((user) => user.user_id);
  } catch (error) {
    shell.error(`Error retrieving accounts by email from Auth0: ${error}`);
    return [];
  }
}

// Pick between the below functions based on sub prefix.
export async function findSisterSub(sub, options) {
  if (isBlueskySubject(sub)) return undefined;
  if (sub.startsWith("sotce-")) {
    return await aestheticSubFromSotceSub(sub);
  } else {
    return await sotceSubFromAestheticSub(sub, options);
  }
}

// Get `aesthetic` user id from a sotce user, if it exists.
// TODO: Cache this in redis to be faster? 24.09.01.00.40
export async function aestheticSubFromSotceSub(sotceSub) {
  const emailRes = await userEmailFromID(sotceSub, "sotce");
  if (emailRes?.email && emailRes?.email_verified) {
    const idRes = await userIDFromEmail(emailRes.email, "aesthetic");
    if (idRes?.userID && idRes?.email_verified) {
      return idRes.userID;
    }
  }
  return undefined;
}

// Get `sotce` user id from an aesthetic user, if it exists.
// TODO: Cache this in redis to be faster? 24.09.01.00.40
export async function sotceSubFromAestheticSub(aestheticSub, options) {
  const emailRes = await userEmailFromID(aestheticSub, "aesthetic");
  if (emailRes?.email && emailRes?.email_verified) {
    const idRes = await userIDFromEmail(emailRes.email, "sotce");
    if (idRes?.userID && idRes?.email_verified) {
      return (options?.prefixed ? "sotce-" : "") + idRes.userID;
    }
  }
  return undefined;
}

// Get the user email via their user ID.
export async function userEmailFromID(sub, tenant = "aesthetic", got, token) {
  try {
    if (!got) got = (await import("got")).got;
    if (sub.startsWith("sotce-")) tenant = "sotce"; // Switch tenant based on prefix.
    if (tenant === "sotce") sub = sub.replace("sotce-", "");
    const baseURI = tenant === "aesthetic" ? aestheticBaseURI : sotceBaseURI;
    if (!token) token = await getAccessToken(got, tenant);

    const userResponse = await got(`${baseURI}/api/v2/users/${sub}`, {
      headers: { Authorization: `Bearer ${token}` },
      responseType: "json",
    });

    const user = userResponse.body;
    const email = user?.email;
    return { email, email_verified: user?.email_verified };
  } catch (error) {
    shell.error(`Error retrieving user email from Auth0 (${tenant}): ${error}`);
    return undefined;
  }
}

// Takes in a user ID (sub) and returns the user's @handle (preferred) or email.
export async function getHandleOrEmail(sub) {
  try {
    // Attempt to get the user's handle.
    const handle = await handleFor(sub);
    if (handle) return "@" + handle;

    // If no handle is found, fetch the user's email from Auth0.
    const { got } = await import("got");
    const token = await getAccessToken(got); // Get access token for auth0.
    const userResponse = await got(
      `https://aesthetic.us.auth0.com/api/v2/users/${encodeURIComponent(sub)}`,
      { headers: { Authorization: `Bearer ${token}` }, responseType: "json" },
    );

    return userResponse.body.email;
  } catch (error) {
    shell.error(`Error retrieving user handle or email: ${error}`);
    return undefined;
  }
}

// Connects to the Redis cache or MongoDB database to obtain a user's handle
// from their ID (across tenants).
export async function handleFor(id, tenant = "aesthetic", includeColors = false) {
  // const time = performance.now();

  if (id === "all") {
    // 📖 Get an aggregate list of all handles.
    const database = await connect();
    try {
      const projection = includeColors ? { _id: 0, handle: 1, colors: 1 } : { _id: 0, handle: 1 };
      const rows = await database.db.collection("@handles")
        .aggregate([{ $sample: { size: 100 } }, { $project: projection }])
        .toArray();
      const handles = rows.map((doc) => "@" + doc.handle);
      if (!includeColors) return handles;
      const colors = {};
      for (const row of rows) {
        if (Array.isArray(row.colors) && row.colors.length) {
          colors["@" + row.handle] = row.colors.map(c => c && { r: c.r, g: c.g, b: c.b });
        }
      }
      return { handles, colors };
    } finally {
      await database.disconnect();
    }
  } else {
    // 🙆 Get a specific user handle.
    if (tenant === "sotce" && !id.startsWith("sotce-")) id = "sotce-" + id;
    shell.log("Retrieving handle for...", id);

    await KeyValue.connect();
    const cachedHandle = await KeyValue.get("userIDs", id);

    if (cachedHandle) {
      // await KeyValue.disconnect();
      return cachedHandle;
    }

    const database = await connect();
    const collection = database.db.collection("@handles");
    let existingUser = await collection.findOne({ _id: id });

    // If no handle was found then try again on the sister tenant.
    if (!existingUser) {
      const sisterSub = await findSisterSub(id, { prefixed: true });

      if (sisterSub) {
        let foundHandle = await KeyValue.get("userIDs", sisterSub);
        if (foundHandle) {
          // Make sure to cache the original id for this handle.
          await KeyValue.set("userIDs", id, foundHandle);
          await KeyValue.disconnect();
          await database.disconnect();
          return foundHandle;
        } else {
          // Then in the database.
          existingUser = await collection.findOne({ _id: sisterSub });
          id = sisterSub;
        }
      }
    }

    // Cache the handle in redis for quick look up.
    if (existingUser?.handle) {
      await KeyValue.set("userIDs", existingUser._id, existingUser.handle);
    }

    await database.disconnect();
    await KeyValue.disconnect();

    // console.log("Time taken...", performance.now() - time);
    return existingUser?.handle;
  }
}

// Connects to the MongoDB database to obtain a user ID from a handle.
// Handle should not be prefixed with "@".

// ❤️‍🔥
// TODO: This could return a "sotce-" prefixed id which
//       would be incompatible with aesthetic computer if
//       an account does not exist / this function may need a
//       `tenant` parameter.
export async function userIDFromHandle(
  handle,
  database,
  keepKV,
  tenant = "aesthetic",
) {
  // Read from redis, otherwise check the database, and store in redis after.
  let userID;
  // const time = performance.now();
  await KeyValue.connect();
  const cachedUserID = await KeyValue.get("@handles", handle);

  if (tenant === "aesthetic" && cachedUserID?.startsWith("sotce-")) {
    return await aestheticSubFromSotceSub(cachedUserID);
  }

  if (!cachedUserID) {
    // Look in database.
    // if (dev) console.log("Handle: Looking in database...");
    const keepOpen = database; // Keep the db connection if database is defined.
    // if (dev) console.log("Handle: Connecting...", time);
    if (!database) database = await connect();
    const collection = database.db.collection("@handles");
    const user = await collection.findOne({ handle });
    userID = user?._id;
    if (!keepOpen) database.disconnect();
    if (tenant === "aesthetic" && userID?.startsWith("sotce-")) {
      return await aestheticSubFromSotceSub(userID);
    }
  } else {
    // if (dev) console.log("Handle: Found in redis...");
    userID = cachedUserID;
  }

  // Cache userID in redis...
  if (!cachedUserID && userID) {
    if (dev) shell.log("Caching primary handle key in redis...", handle);
    await KeyValue.set("@handles", handle, userID);
    if (!keepKV) await KeyValue.disconnect();
  }

  // console.log("Time taken...", performance.now() - time);
  return userID;
}

// Connects to MongoDB to find a user's handle from their permahandle (code).
// Permahandle format: ac25xxxxx (9 characters)
// Returns: { handle, sub } or undefined if not found
export async function handleFromPermahandle(code, database) {
  if (!code || typeof code !== "string") return undefined;
  
  // Permahandles are exactly 9 chars and start with "ac"
  if (code.length !== 9 || !code.startsWith("ac")) return undefined;
  
  // Check redis cache first
  await KeyValue.connect();
  const cachedHandle = await KeyValue.get("permahandles", code);
  if (cachedHandle) {
    await KeyValue.disconnect();
    return JSON.parse(cachedHandle);
  }
  
  // Look in database
  const keepOpen = database;
  if (!database) database = await connect();
  
  const usersCollection = database.db.collection("users");
  const user = await usersCollection.findOne({ code });
  
  if (!user) {
    if (!keepOpen) await database.disconnect();
    await KeyValue.disconnect();
    return undefined;
  }
  
  // Get the handle from @handles collection using the user's _id
  const handlesCollection = database.db.collection("@handles");
  const handleDoc = await handlesCollection.findOne({ _id: user._id });
  
  if (!keepOpen) await database.disconnect();
  
  const result = handleDoc ? { handle: handleDoc.handle, sub: user._id } : undefined;
  
  // Cache the result in redis
  if (result) {
    await KeyValue.set("permahandles", code, JSON.stringify(result));
  }
  await KeyValue.disconnect();
  
  return result;
}

// Assume prefixed handle.
// ⚠️ TODO: Make sure we are knowing what id we want from what network... 24.08.31.01.21
export async function userIDFromHandleOrEmail(handleOrEmail, database, tenant) {
  if (!handleOrEmail) return;
  if (handleOrEmail.startsWith("@") || handleOrEmail.indexOf("|") === -1) {
    const sub = await userIDFromHandle(
      handleOrEmail.startsWith("@") ? handleOrEmail.slice(1) : handleOrEmail,
      database,
      undefined,
      tenant,
    );
    return sub;
  } else {
    return await userIDFromEmail(handleOrEmail, tenant); // Assume email.
  }
}

// Sets the user's email and triggers a re-verification email.
export async function setEmailAndReverify(
  id,
  email,
  name,
  tenant = "aesthetic",
) {
  try {
    const { got } = await import("got");
    const baseURI = tenant === "aesthetic" ? aestheticBaseURI : sotceBaseURI;

    const token = await getAccessToken(got, tenant);

    shell.log(
      "👮 📧 Setting and re-verifying email for:",
      email,
      "on:",
      tenant,
      "via:",
      id,
    );

    // 1. Update the user's email and ('name' which is equivalent to email
    //    in auth0 but generally unused by Aesthetic Computer.)
    let updateEmailResponse;
    try {
      updateEmailResponse = await got(
        `${baseURI}/api/v2/users/${encodeURIComponent(id)}`,
        {
          method: "PATCH",
          headers: {
            Authorization: `Bearer ${token}`,
            "Content-Type": "application/json",
          },
          json: { name, email, email_verified: false },
          responseType: "json",
        },
      );
    } catch (err) {
      shell.error("🔴 Error:", err);
    }

    if (!updateEmailResponse.body) {
      throw new Error("Failed to update user email");
    }

    // 2. Trigger the verification email
    const verificationResponse = await got(
      `${baseURI}/api/v2/jobs/verification-email`,
      {
        method: "POST",
        headers: {
          Authorization: `Bearer ${token}`,
          "Content-Type": "application/json",
        },
        json: { user_id: id },
        responseType: "json",
      },
    );

    if (!verificationResponse.body) {
      throw new Error("Failed to send verification email");
    }

    return {
      success: true,
      message: "Email updated and verification email sent successfully!",
    };
  } catch (error) {
    shell.error(`Error setting email and sending verification: ${error}`);
    return {
      success: false,
      message: error.message,
    };
  }
}

// Blocks or unblocks sign-in for a user in auth0.
export async function setUserBlocked(userId, blocked, tenant = "aesthetic") {
  try {
    const { got } = await import("got");
    const token = await getAccessToken(got, tenant);
    const baseURI = tenant === "aesthetic" ? aestheticBaseURI : sotceBaseURI;
    await got(`${baseURI}/api/v2/users/${encodeURIComponent(userId)}`, {
      method: "PATCH",
      headers: { Authorization: `Bearer ${token}` },
      json: { blocked },
    });
    return true;
  } catch (error) {
    shell.error(`⚠️  Could not ${blocked ? "block" : "unblock"} user in Auth0: ${error}`);
    return false;
  }
}

// Deletes a user from auth0. A user that is already gone counts as deleted,
// so a retried account deletion can finish.
export async function deleteUser(userId, tenant = "aesthetic") {
  try {
    const { got } = await import("got");
    const token = await getAccessToken(got, tenant);
    const baseURI = tenant === "aesthetic" ? aestheticBaseURI : sotceBaseURI;

    const response = await got(`${baseURI}/api/v2/users/${encodeURIComponent(userId)}`, {
      method: "DELETE",
      headers: { Authorization: `Bearer ${token}` },
      throwHttpErrors: false,
    });
    if (response.statusCode >= 400 && response.statusCode !== 404) {
      throw new Error(`Auth0 answered ${response.statusCode}`);
    }

    shell.log(
      `❌ User with ID ${userId} deleted from Auth0. Tenant: ${tenant}`,
    );
    return { success: true, message: "User deleted successfully from Auth0." };
  } catch (error) {
    shell.error(`⚠️  Error deleting user from Auth0: ${error}`);
    return { success: false, message: error.message };
  }
}

// Queries the total number of signed-up users by including totals in the response.
export async function querySignups(tenant = "aesthetic") {
  try {
    const { got } = await import("got");
    const baseURI = tenant === "aesthetic" ? aestheticBaseURI : sotceBaseURI;
    const token = await getAccessToken(got, tenant);

    const response = await got(`${baseURI}/api/v2/users`, {
      searchParams: {
        page: 0,
        per_page: 1, // Fetch minimal data to reduce overhead.
        include_totals: true, // Include the total user count.
      },
      headers: { Authorization: `Bearer ${token}` },
      responseType: "json",
    });

    return response.body.total || 0; // Return the total user count.
  } catch (error) {
    shell.error(`Error querying signups from Auth0: ${error}`);
    return undefined;
  }
}

// Retrieves daily stats for logins and signups from the Auth0 stats endpoint.
//
export async function activeUsers(tenant = "aesthetic") {
  try {
    const { got } = await import("got");
    const baseURI = tenant === "aesthetic" ? aestheticBaseURI : sotceBaseURI;
    const token = await getAccessToken(got, tenant);

    const response = await got(`${baseURI}/api/v2/stats/active-users`, {
      headers: { Authorization: `Bearer ${token}` },
      responseType: "json",
    });

    return response.body; // Returns an array of daily stats.
  } catch (error) {
    shell.error(`Error fetching daily stats from Auth0: ${error}`);
    return undefined;
  }
}

// Retrieves the total count of verified users in the specified tenant.
// export async function verifiedUsers(tenant = "aesthetic") {
//   try {
//     const { got } = await import("got");
//     const baseURI = tenant === "aesthetic" ? aestheticBaseURI : sotceBaseURI;
//     const token = await getAccessToken(got, tenant);
//
//     let page = 0;
//     let perPage = 100;
//     let verifiedCount = 0;
//
//     while (true) {
//       const response = await got(`${baseURI}/api/v2/users`, {
//         searchParams: {
//           q: "email_verified:true",
//           search_engine: "v3",
//           page,
//           per_page: perPage,
//         },
//         headers: { Authorization: `Bearer ${token}` },
//         responseType: "json",
//       });
//
//       const users = response.body;
//       verifiedCount += users.length;
//
//
//       if (users.length < perPage) break; // No more pages to fetch.
//       page++;
//       console.log("Verified users so far:", verifiedCount, "Page:", page);
//     }
//
//     shell.log(`✅ Verified users count for tenant ${tenant}: ${verifiedCount}`);
//     return verifiedCount;
//   } catch (error) {
//     shell.error(
//       `Error retrieving verified users count from ${tenant}: ${error}`,
//     );
//     return undefined;
//   }
// }

// Helper function to introduce a delay (in milliseconds).
const delay = (ms) => new Promise((resolve) => setTimeout(resolve, ms));

// � Token cache for M2M tokens (added 2026.01.28 for boot speed)
// Auth0 M2M tokens are valid for 24 hours, we cache for 23 hours to be safe
const tokenCache = {
  aesthetic: { token: null, expiry: 0 },
  sotce: { token: null, expiry: 0 }
};
const TOKEN_CACHE_MS = 23 * 60 * 60 * 1000; // 23 hours

// 📚 Library (Useful functions used throughout the file.)
// Resend verification without changing an address or touching a sister tenant.
export async function resendVerificationEmail(sub) {
  const { got } = await import("got");
  const token = await getAccessToken(got, "aesthetic");
  await got(`${aestheticBaseURI}/api/v2/jobs/verification-email`, {
    method: "POST", headers: { Authorization: `Bearer ${token}` },
    json: { user_id: sub }, timeout: { request: 10000 },
  });
}

// Obtain an auth0 access token for our M2M API.
export async function getAccessToken(got, tenant = "aesthetic") {
  // 🚀 Check in-memory token cache first
  const cached = tokenCache[tenant];
  if (cached && cached.token && Date.now() < cached.expiry) {
    shell.log(`🚀 Using cached M2M token for ${tenant} (expires in ${Math.round((cached.expiry - Date.now()) / 1000 / 60)} min)`);
    return cached.token;
  }

  let baseURI, client_id, client_secret;
  if (tenant === "aesthetic") {
    baseURI = aestheticBaseURI;
    client_id = process.env.AUTH0_M2M_CLIENT_ID;
    client_secret = process.env.AUTH0_M2M_SECRET;
  } else {
    // assume tenant is `sotce`.
    baseURI = sotceBaseURI;
    client_id = process.env.SOTCE_AUTH0_M2M_CLIENT_ID;
    client_secret = process.env.SOTCE_AUTH0_M2M_SECRET;
  }

  shell.log(`🔑 Getting fresh access token for ${tenant}`);
  shell.log(`   Client ID: ${client_id?.substring(0, 10)}...`);
  shell.log(`   Secret length: ${client_secret?.length || 0}`);

  const tokenResponse = await got(`${baseURI}/oauth/token`, {
    method: "POST",
    headers: { "Content-Type": "application/json" },
    json: {
      client_id,
      client_secret,
      audience: `${baseURI}/api/v2/`,
      grant_type: "client_credentials", // Use "client_credentials" for M2M
    },
    responseType: "json",
  });

  const token = tokenResponse.body.access_token;
  
  // 🚀 Cache the token
  tokenCache[tenant] = {
    token,
    expiry: Date.now() + TOKEN_CACHE_MS
  };
  shell.log(`💾 Cached M2M token for ${tenant}`);

  return token;
}

// Passwordless email sign-in makes its own `email|…` account, apart from the
// password or social account that already holds a person's @handle. Same
// tenant, same verified email: find the sibling that owns the handle.
// Returns { sub, handle } or null. Both accounts must have a verified email.
export async function handleBySharedEmail(user, database) {
  if (!user?.email || !user.email_verified) return null;
  const { got } = await import("got");
  const token = await getAccessToken(got);
  const siblings = (await got(`${aestheticBaseURI}/api/v2/users-by-email`, {
    searchParams: { email: user.email, fields: "user_id,email_verified", include_fields: true },
    headers: { Authorization: `Bearer ${token}` }, responseType: "json",
  })).body;
  const handles = database.db.collection("@handles");
  for (const s of siblings) {
    if (s.user_id === user.sub || !s.email_verified) continue;
    const row = await handles.findOne({ _id: s.user_id });
    if (row?.handle) return { sub: s.user_id, handle: row.handle };
  }
  return null;
}
