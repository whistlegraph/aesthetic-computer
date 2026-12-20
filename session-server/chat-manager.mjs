// Chat Manager, 25.11.28
// Multi-instance chat support for session-server
// Adapted from nanos/chat.mjs to run multiple chat instances in one process

import { WebSocket } from "ws";
import { promises as fs } from "fs";
import fetch from "node-fetch";
import https from "https";
import { createHmac, timingSafeEqual } from "crypto";

import { chatFont, chatName, chatText } from "../shared/chat-filter.mjs";
import { redact, unredact } from "./redact.mjs";
import { ensureIndexes as ensureHeartsIndexes, toggleHeart, countHearts } from "./hearts.mjs";

import { MongoClient, ObjectId } from "mongodb";
import { sotceBanned } from "../shared/sotce-ban.mjs";
import { broadcastToTopic } from "../shared/push.mjs"; // Standard push (no Firebase).
import { mediaFor } from "../shared/push-media.mjs"; // A picture for each notification.
import {
  MAX_CHARS,
  chatCapabilities,
} from "../shared/chat-capabilities.mjs";

const MAX_MESSAGES = 500;

// A dead or unreachable Mongo should cost a chat connection seconds, not the
// driver's default 30s of server selection — several awaits sit on the path
// between a socket opening and its `connected` handshake.
const mongoClientOptions = { serverSelectionTimeoutMS: 8000 };

// Chat instance configurations
export const chatInstances = {
  "chat-system.aesthetic.computer": {
    name: "chat-system",
    allowedHost: "chat-system.aesthetic.computer",
    userInfoEndpoint: "https://aesthetic.us.auth0.com/userinfo",
    topic: "mood",
  },
  "chat.sotce.net": {
    name: "chat-sotce",
    allowedHost: "chat.sotce.net",
    userInfoEndpoint: "https://sotce.us.auth0.com/userinfo",
    // Dedicated topic — sotce chat pings must never fan out to the shared
    // "mood" topic that aesthetic.computer devices subscribe to.
    topic: "chat-sotce",
    // And its own face in the notification, not the aesthetic.computer mark.
    icon: "https://assets.aesthetic.computer/sotce-net/cookie-192.png",
  },
  "chat-clock.aesthetic.computer": {
    name: "chat-clock",
    allowedHost: "chat-clock.aesthetic.computer",
    userInfoEndpoint: "https://aesthetic.us.auth0.com/userinfo",
    topic: "mood",
  },
};

// Development host mappings (localhost ports)
const devHostMappings = {
  "localhost:8083": "chat-system.aesthetic.computer",
  "localhost:8084": "chat.sotce.net",
  "localhost:8085": "chat-clock.aesthetic.computer",
};

export class ChatManager {
  constructor(options = {}) {
    this.dev = options.dev || false;
    this.filterDebug = options.filterDebug || false;
    this.loggerKey = options.loggerKey || process.env.LOGGER_KEY;
    this.activityEmitter = options.activityEmitter || null;
    
    // MongoDB
    this.mongoClient = null;
    this.db = null;
    this.mongoConnectionString = options.mongoConnectionString || process.env.MONGODB_CONNECTION_STRING;
    this.mongoDbName = options.mongoDbName || process.env.MONGODB_NAME || "aesthetic";
    
    // HTTPS agent for dev mode
    this.agent = this.dev ? new https.Agent({ rejectUnauthorized: false }) : null;
    
    // Per-instance state
    this.instances = {};
    for (const [host, config] of Object.entries(chatInstances)) {
      this.instances[host] = {
        config,
        messages: [],
        connections: {},
        connectionId: 0,
        authorizedConnections: {},
        subsToHandles: {},
        mutedUsers: new Set(),
        subsToSubscribers: {},
      };
    }
    
    console.log("💬 ChatManager initialized with instances:", Object.keys(chatInstances).join(", "));
  }

  setActivityEmitter(emitter) {
    this.activityEmitter = typeof emitter === "function" ? emitter : null;
  }

  emitActivity(payload) {
    if (!this.activityEmitter) return;
    try {
      this.activityEmitter(payload);
    } catch (err) {
      console.error("💬 Activity emitter failure:", err);
    }
  }

  async init() {
    // Connect to MongoDB
    if (this.mongoConnectionString) {
      try {
        console.log("💬 Connecting to MongoDB...");
        this.mongoClient = new MongoClient(this.mongoConnectionString, mongoClientOptions);
        await this.mongoClient.connect();
        this.db = this.mongoClient.db(this.mongoDbName);
        console.log("💬 MongoDB connected!");

        // Ensure hearts indexes exist
        await ensureHeartsIndexes(this.db);

        // Load messages for each instance
        for (const [host, instance] of Object.entries(this.instances)) {
          await this.loadMessages(instance);
        }
      } catch (err) {
        console.error("💬 MongoDB connection failed:", err);
      }
    } else {
      console.log("💬 No MongoDB connection string, running without persistence");
    }

    // Chat must outlive its database: messages that fail to persist stay in
    // memory (`sub`, no `id`) and this flush retries them until Mongo returns.
    // Without it, recovery only happened at shutdown — a whole outage's worth
    // of messages rode on the process exiting cleanly.
    if (!this.dev && this.mongoConnectionString) {
      this.persistTimer = setInterval(async () => {
        const stranded = Object.values(this.instances).reduce(
          (n, instance) => n + instance.messages.filter((m) => m.sub && !m.id).length,
          0,
        );
        if (stranded === 0) return;
        console.log(`💬 Retrying persistence for ${stranded} stranded message(s)...`);
        try {
          await this.persistAllMessages();
        } catch (err) {
          console.error("💬 Persistence retry failed:", err.message);
        }
      }, 60000);
    }
  }

  async loadMessages(instance) {
    if (!this.db) return;
    
    const collectionName = instance.config.name;
    console.log(`💬 Loading messages for ${collectionName}...`);
    
    try {
      const chatCollection = this.db.collection(collectionName);
      let combinedMessages;

      if (collectionName === "chat-sotce") {
        combinedMessages = (await chatCollection
          .find({})
          .sort({ when: -1 })
          .limit(MAX_MESSAGES)
          .toArray()).reverse();
      } else if (collectionName !== "chat-system") {
        combinedMessages = (await chatCollection
          .find({})
          .sort({ when: -1 })
          .limit(MAX_MESSAGES)
          .toArray()).reverse();
      } else {
        // chat-system includes logs
        combinedMessages = (
          await chatCollection
            .aggregate([
              {
                $unionWith: {
                  coll: "logs",
                  // New handles are recorded but no longer greeted in chat.
                  pipeline: [{ $match: { action: { $ne: "handle:create" } } }],
                },
              },
              { $sort: { when: -1 } },
              { $limit: MAX_MESSAGES },
            ])
            .toArray()
        ).reverse();
      }

      // Deduplicate messages (removes duplicates caused by persist-on-shutdown bug)
      {
        const seen = new Set();
        combinedMessages = combinedMessages.filter((msg) => {
          const key = `${msg.user || msg.from}:${msg.text}:${msg.when?.getTime?.() ?? msg.when}`;
          if (seen.has(key)) return false;
          seen.add(key);
          return true;
        });
      }

      instance.messages = [];
      for (const message of combinedMessages) {
        let from;
        if (message.user) {
          from = (await this.getHandleFromSub(instance, message.user)) || "@unknown";
        } else {
          from = chatName(message.from) || "deleted";
        }

        const msg = {
          from,
          text: message.deleted
            ? "[deleted]"
            : chatText(collectionName, message.text, this.filterDebug) || "message forgotten",
          when: message.when,
          sub: message.user || undefined,
          font: chatFont(message.font),
        };
        if (message.via) msg.via = message.via; // 📺 e.g. "youtube" — service relays
        if (message.link) msg.link = message.link; // 📺 walk-back to the live chat
        if (message._id) msg.id = message._id.toString();
        if (message.deleted) msg.deleted = true;
        // Unmuting may restore only the filtered version. Keep it server-side.
        if (!msg.deleted && collectionName === "chat-system" && await this.isMuted(instance, msg.sub)) {
          redact(msg);
        }
        instance.messages.push(msg);
      }
      
      console.log(`💬 Loaded ${instance.messages.length} messages for ${collectionName}`);
    } catch (err) {
      console.error(`💬 Failed to load messages for ${collectionName}:`, err);
    }
  }

  // Check if a host should be handled by chat manager
  isChatHost(host) {
    // Direct match
    if (chatInstances[host]) return true;
    // Dev mapping
    if (this.dev && devHostMappings[host]) return true;
    return false;
  }

  // Get the instance for a host
  getInstance(host) {
    // Direct match
    if (this.instances[host]) return this.instances[host];
    // Dev mapping
    if (this.dev && devHostMappings[host]) {
      return this.instances[devHostMappings[host]];
    }
    return null;
  }

  // Handle a new WebSocket connection
  async handleConnection(ws, req) {
    const host = req.headers.host;
    const instance = this.getInstance(host);
    
    if (!instance) {
      console.log("💬 Unknown chat host:", host);
      ws.close(1008, "Unknown host");
      return;
    }

    // Validate host in production
    if (!this.dev && host !== instance.config.allowedHost) {
      ws.close(1008, "Policy violation");
      return;
    }

    const id = instance.connectionId++;
    instance.connections[id] = ws;
    
    const ip = req.socket.remoteAddress || "localhost";
    ws.isAlive = true;

    ws.on("pong", () => {
      ws.isAlive = true;
    });

    console.log(
      `💬 [${instance.config.name}] Connection ${id} from ${ip}, online: ${Object.keys(instance.connections).length}`
    );

    // Set up ping interval for this connection
    const pingInterval = setInterval(() => {
      if (ws.isAlive === false) {
        clearInterval(pingInterval);
        return ws.terminate();
      }
      ws.isAlive = false;
      ws.ping();
    }, 15000);

    ws.on("message", async (data) => {
      await this.handleMessage(instance, ws, id, data);
    });

    ws.on("close", () => {
      clearInterval(pingInterval);
      delete instance.connections[id];
      delete instance.authorizedConnections[id];

      console.log(
        `💬 [${instance.config.name}] Connection ${id} closed, online: ${Object.keys(instance.connections).length}`
      );

      // Broadcast updated online handles after removing this connection
      this.broadcastOnlineHandles(instance);
      
      this.broadcast(instance, this.pack("left", { 
        chatters: Object.keys(instance.connections).length,
        handles: this.getOnlineHandles(instance)
      }, id));
    });

    // Load heart counts for current message window. This await sits between
    // the socket opening and the `connected` packet — if it throws, the client
    // never finishes its handshake and chat reads as offline (the 2026-08-12
    // credential-rotation outage). Hearts are decoration; degrade to none.
    let heartCounts = {};
    if (this.db) {
      try {
        const messageIds = instance.messages.filter((m) => m.id).map((m) => m.id);
        heartCounts = await countHearts(this.db, instance.config.name, messageIds);
      } catch (err) {
        console.error(`💬 [${instance.config.name}] Heart counts unavailable, connecting without:`, err.message);
      }
    }

    // Send welcome message
    ws.send(
      this.pack(
        "connected",
        {
          message: `Joined \`${instance.config.name}\` • 🧑‍🤝‍🧑 ${Object.keys(instance.connections).length}`,
          chatters: Object.keys(instance.connections).length,
          handles: this.getOnlineHandles(instance),
          messages: instance.messages.map(({ redactedText, ...visible }) => visible),
          heartCounts,
          // The handshake: what this channel accepts. Clients read their limit
          // and syntax from here instead of hardcoding a copy of it.
          capabilities: chatCapabilities(instance.config.name),
          id,
        },
        id,
      ),
    );

    // Notify others
    this.broadcastOthers(instance, ws, this.pack(
      "joined",
      {
        text: `${id} has joined. Connections open: ${Object.keys(instance.connections).length}`,
        chatters: Object.keys(instance.connections).length,
        handles: this.getOnlineHandles(instance),
      },
      id,
    ));
  }

  async handleMessage(instance, ws, id, data) {
    let msg;
    try {
      msg = JSON.parse(data.toString());
    } catch (err) {
      console.log("💬 Failed to parse message:", err);
      return;
    }

    if (!msg || typeof msg !== "object") return;
    msg.id = id;

    // Check the authoritative identity on every Sotce mutation, including
    // sockets authorized before a ban. Never trust the client-supplied sub.
    if (instance.config.name === "chat-sotce" &&
        ["chat:message", "chat:delete", "chat:edit", "chat:heart"].includes(msg.type)) {
      const token = msg.content?.token;
      const cached = instance.authorizedConnections[id];
      const user = typeof token === "string" && token
        ? (cached?.token === token ? cached.user : await this.authorize(instance, token))
        : undefined;
      if (!user?.sub || (msg.content?.sub !== undefined && msg.content.sub !== user.sub) ||
          (await sotceBanned(this.db, user)) || (await this.accountLocked(user.sub))) {
        delete instance.authorizedConnections[id];
        if (user?.sub) delete instance.subsToSubscribers[user.sub];
        ws.send(this.pack("unauthorized", { message: "Access unavailable." }, id));
        return;
      }
      msg.content.sub = user.sub;
      instance.authorizedConnections[id] = { ...cached, token, user };
    }

    if (msg.type === "logout") {
      console.log(`💬 [${instance.config.name}] User logged out`);
      delete instance.authorizedConnections[id];
    } else if (msg.type === "chat:message") {
      await this.handleChatMessage(instance, ws, id, msg);
    } else if (msg.type === "chat:service-message") {
      await this.handleServiceMessage(instance, ws, id, msg);
    } else if (msg.type === "chat:delete") {
      await this.handleDeleteMessage(instance, ws, id, msg);
    } else if (msg.type === "chat:edit") {
      await this.handleEditMessage(instance, ws, id, msg);
    } else if (msg.type === "chat:heart") {
      await this.handleChatHeart(instance, ws, id, msg);
    }
  }

  // 📺 Service relays (the TV chat bridge) post on behalf of off-AC visitors —
  // e.g. YouTube live-chat viewers of the always-on broadcasts. They authorize
  // with a shared secret (CHAT_SERVICE_SECRET env), not a user token, and their
  // messages carry `via` (e.g. "youtube") + the visitor's display name as
  // `from`, so clients can render them as televised guests rather than handles.
  // No activity feed, no push notifications — guests are heard, not amplified.
  async handleServiceMessage(instance, ws, id, msg) {
    const secret = process.env.CHAT_SERVICE_SECRET;
    if (!secret || msg.content?.secret !== secret) {
      console.error(`💬 [${instance.config.name}] Service message rejected (bad secret)`);
      ws.send(this.pack("unauthorized", { message: "Bad service secret." }, id));
      return;
    }

    const via = String(msg.content.via || "youtube").slice(0, 16);
    // Visitor names are foreign input: strip control chars and our color-code
    // delimiter, clamp, and fall back rather than ever posting an empty name.
    const name = chatName(
      String(msg.content.name || "")
        .replace(/[\u0000-\u001f\\@]/g, "")
        .trim()
        .slice(0, 24)) || "viewer";
    let text = String(msg.content.text || "").trim();
    if (!text) return;
    if (text.length > MAX_CHARS) text = text.slice(0, MAX_CHARS);
    text = chatText(instance.config.name, text, this.filterDebug);

    // Optional walk-back link (the broadcast's popout chat) — YouTube only.
    let link;
    const rawLink = String(msg.content.link || "").slice(0, 160);
    if (/^https:\/\/(www\.youtube\.com|youtu\.be)\//.test(rawLink)) link = rawLink;

    let when = new Date();
    if (!this.dev) {
      try {
        const clockResponse = await fetch("https://aesthetic.computer/api/clock");
        if (clockResponse.ok) when = new Date(await clockResponse.text());
      } catch (err) {
        console.log("💬 Clock fetch failed, using local time");
      }
    }

    let insertedId;
    if (!this.dev && this.db) {
      try {
        const collection = this.db.collection(instance.config.name);
        const result = await collection.insertOne({ from: name, via, text, when, font: "font_1", ...(link ? { link } : {}) });
        insertedId = result.insertedId?.toString();
      } catch (err) {
        console.error(`💬 [${instance.config.name}] Service message store failed, broadcasting anyway:`, err.message);
      }
    }

    const out = { from: name, via, text, when, font: "font_1" };
    if (link) out.link = link;
    if (insertedId) out.id = insertedId;
    instance.messages.push(out);
    if (instance.messages.length > MAX_MESSAGES) instance.messages.shift();
    this.broadcast(instance, this.pack("message", out));
    console.log(`💬 [${instance.config.name}] Service message (${text.length} chars)`);
  }

  async handleChatMessage(instance, ws, id, msg) {
    const message = msg.content;
    if (typeof message?.text !== "string" || !message.text.trim()) {
      ws.send(this.pack("error", { message: "Nothing to say." }));
      return;
    }
    if (typeof message.token !== "string" || !message.token) {
      ws.send(this.pack("unauthorized", { message: "Please login." }, id));
      return;
    }

    // Length limit. Counted in UTF-16 code units — see shared/chat-capabilities.
    if (message.text.length > MAX_CHARS) {
      ws.send(
        this.pack("too-long", {
          message: `Please limit to ${MAX_CHARS} characters.`,
          maxChars: MAX_CHARS,
          countedAs: "utf16-code-units",
          was: message.text.length,
        }),
      );
      return;
    }

    // Authorization (Auth0 token or AC device token)
    let authorized;
    if (instance.authorizedConnections[id]?.token === message.token) {
      authorized = instance.authorizedConnections[id].user;
    } else {
      authorized = await this.authorize(instance, message.token);
      // Fallback: AC device token (from ac-native device-token API)
      if (!authorized && typeof message.handle === "string" && message.handle) {
        authorized = await this.authorizeDeviceToken(instance, message.handle, message.token);
      }
      // An account waiting to be deleted is locked out of chat too
      // (system/backend/account-deletion.mjs).
      if (authorized?.sub && (await this.accountLocked(authorized.sub))) {
        console.log("💬 Refused locked account");
        authorized = undefined;
      }
      if (authorized) {
        instance.authorizedConnections[id] = {
          token: message.token,
          user: authorized,
        };
      }
    }

    // Bind moderation, persistence, and attribution to the authenticated
    // subject. Device clients may omit sub, but cannot choose another one.
    const fromSub = authorized?.sub;
    if (!fromSub || (message.sub !== undefined && message.sub !== fromSub)) {
      ws.send(this.pack("unauthorized", { message: "Please login." }, id));
      return;
    }
    if (await this.isMuted(instance, fromSub)) {
      ws.send(this.pack("muted", { message: "Your user has been muted." }));
      return;
    }
    const handle = await this.getHandleFromSub(instance, fromSub);
    if (!handle) {
      ws.send(this.pack("unauthorized", { message: "Please choose a handle." }, id));
      return;
    }
    if (instance.config.name === "chat-sotce" &&
        !(await this.checkSubscription(instance, fromSub, message.token))) {
      ws.send(this.pack("unauthorized", { message: "Please login and/or subscribe." }, id));
      return;
    }
    const connection = instance.authorizedConnections[id];
    if (connection?.user?.sub !== fromSub) return;
    connection.handle = handle;
    this.broadcastOnlineHandles(instance);

    // Process and store message
    try {
      const filteredText = chatText(instance.config.name, message.text, this.filterDebug);
      const font = chatFont(message.font);

      // Get server time
      let when = new Date();
      if (!this.dev) {
        try {
          const clockResponse = await fetch("https://aesthetic.computer/api/clock");
          if (clockResponse.ok) {
            const serverTimeISO = await clockResponse.text();
            when = new Date(serverTimeISO);
          }
        } catch (err) {
          console.log("💬 Clock fetch failed, using local time");
        }
      }

      // Store in MongoDB (production only, non-muted users). Persistence is
      // best-effort: a failure here must not stop the broadcast below — the
      // message stays in memory with `sub` and no `id`, which is exactly what
      // the periodic persistAllMessages flush looks for once Mongo recovers.
      let insertedId;
      if (!this.dev && this.db) {
        try {
          const dbmsg = {
            user: fromSub,
            text: message.text,
            when,
            font,
          };
          const collection = this.db.collection(instance.config.name);
          await collection.createIndex({ when: 1 });
          const result = await collection.insertOne(dbmsg);
          insertedId = result.insertedId?.toString();
          console.log("💬 Message stored");
        } catch (err) {
          console.error(`💬 [${instance.config.name}] Message store failed, broadcasting anyway:`, err.message);
        }
      }

      // A strip, mute or logout may have arrived during the clock/DB calls.
      const current = instance.authorizedConnections[id];
      if (current?.user?.sub !== fromSub || current.handle !== handle || instance.mutedUsers.has(fromSub)) return;
      const out = {
        from: handle,
        text: filteredText,
        when,
        sub: fromSub,
        font,
      };
      if (insertedId) out.id = insertedId;

      // Duplicate detection
      const lastMsg = instance.messages[instance.messages.length - 1];
      if (lastMsg && lastMsg.sub === out.sub && lastMsg.text === out.text && !lastMsg.count) {
        lastMsg.count = (lastMsg.count || 1) + 1;
        this.broadcast(instance, this.pack("message:update", { index: instance.messages.length - 1, count: lastMsg.count }));
      } else {
        instance.messages.push(out);
        if (instance.messages.length > MAX_MESSAGES) instance.messages.shift();
        this.broadcast(instance, this.pack("message", out));
      }

      if (handle && handle.startsWith("@")) {
        const compactText = `${filteredText || ""}`.replace(/\s+/g, " ").trim();
        const preview =
          compactText.length > 80 ? `${compactText.slice(0, 77)}...` : compactText;

        this.emitActivity({
          handle,
          event: {
            type: "chat",
            when: when?.getTime?.() || Date.now(),
            label: `Chat ${instance.config.name.replace("chat-", "")}: ${preview}`,
            piece: instance.config.name,
            ref: insertedId || null,
            text: compactText,
          },
          countsDelta: { chats: 1 },
        });
      }

      // Push notification (production only, non-muted). chat-sotce rides its
      // own "chat-sotce" topic, which only sotce.net readers opt into.
      if (!this.dev) {
        this.notify(instance, handle, filteredText, when);
      }
    } catch (err) {
      console.error("💬 Message handling error:", err);
    }
  }

  async handleDeleteMessage(instance, ws, id, msg) {
    const { token, sub, id: messageId } = msg.content || {};
    console.log(
      `💬 [${instance.config.name}] Delete request from ${sub} for message ${messageId}`
    );

    if (!token || typeof token !== "string" || typeof sub !== "string") {
      ws.send(this.pack("unauthorized", { message: "Please login." }, id));
      return;
    }
    if (!messageId) {
      ws.send(this.pack("error", { message: "Missing message id." }));
      return;
    }

    // Authorize the user
    let authorized;
    if (instance.authorizedConnections[id]?.token === token) {
      authorized = instance.authorizedConnections[id].user;
    } else {
      authorized = await this.authorize(instance, token);
      if (authorized?.sub && (await this.accountLocked(authorized.sub))) authorized = undefined;
      if (authorized) {
        instance.authorizedConnections[id] = { token, user: authorized };
      }
    }

    if (!authorized || authorized.sub !== sub) {
      ws.send(this.pack("unauthorized", { message: "Please login." }, id));
      return;
    }

    // Find the message in memory and verify ownership
    const message = instance.messages.find((m) => m.id === messageId);
    if (!message) {
      ws.send(this.pack("error", { message: "Message not found." }));
      return;
    }
    if (message.sub !== sub) {
      ws.send(this.pack("error", { message: "You can only delete your own messages." }));
      return;
    }

    // Already deleted
    if (message.deleted) return;

    // Soft-delete in MongoDB
    if (this.db) {
      try {
        const collection = this.db.collection(instance.config.name);
        await collection.updateOne(
          { _id: new ObjectId(messageId) },
          { $set: { deleted: true } }
        );
        console.log("💬 Message soft-deleted in DB");
      } catch (err) {
        console.error("💬 Failed to delete message in DB:", err);
      }
    }

    // Update in-memory
    message.text = "[deleted]";
    message.deleted = true;
    delete message.redactedText;

    // Broadcast deletion to all clients
    this.broadcast(instance, this.pack("message:delete", { id: messageId }));
  }

  // ✏️ Re-edit your own message in place. Mirrors delete's auth + ownership
  // checks and message-send's length/profanity rules; DB keeps the raw text
  // (like handleChatMessage) while the broadcast carries the filtered copy.
  async handleEditMessage(instance, ws, id, msg) {
    const { token, sub, id: messageId } = msg.content || {};
    let text = msg.content?.text;
    console.log(
      `💬 [${instance.config.name}] Edit request from ${sub} for message ${messageId}`
    );

    if (!messageId || typeof text !== "string") {
      ws.send(this.pack("error", { message: "Missing message id or text." }));
      return;
    }

    text = text.replace(/\s+$/, "");
    if (text.length === 0) {
      ws.send(this.pack("error", { message: "Nothing to say." }));
      return;
    }
    if (text.length > MAX_CHARS) {
      ws.send(
        this.pack("too-long", {
          message: `Please limit to ${MAX_CHARS} characters.`,
          maxChars: MAX_CHARS,
          countedAs: "utf16-code-units",
          was: text.length,
        }),
      );
      return;
    }

    if (!token || typeof token !== "string" || typeof sub !== "string") {
      ws.send(this.pack("unauthorized", { message: "Please login." }, id));
      return;
    }

    // Authorize the user
    let authorized;
    if (instance.authorizedConnections[id]?.token === token) {
      authorized = instance.authorizedConnections[id].user;
    } else {
      authorized = await this.authorize(instance, token);
      if (authorized?.sub && (await this.accountLocked(authorized.sub))) authorized = undefined;
      if (authorized) {
        instance.authorizedConnections[id] = { token, user: authorized };
      }
    }

    if (!authorized || authorized.sub !== sub) {
      ws.send(this.pack("unauthorized", { message: "Please login." }, id));
      return;
    }

    // Find the message in memory and verify ownership
    const message = instance.messages.find((m) => m.id === messageId);
    if (!message) {
      ws.send(this.pack("error", { message: "Message not found." }));
      return;
    }
    if (message.sub !== sub) {
      ws.send(this.pack("error", { message: "You can only edit your own messages." }));
      return;
    }
    if (message.deleted) {
      ws.send(this.pack("error", { message: "Deleted messages can't be edited." }));
      return;
    }

    if (await this.isMuted(instance, authorized.sub)) {
      ws.send(this.pack("muted", { message: "Your user has been muted." }));
      return;
    }
    if (!(await this.getHandleFromSub(instance, authorized.sub))) {
      ws.send(this.pack("unauthorized", { message: "Please choose a handle." }, id));
      return;
    }
    const filteredText = chatText(instance.config.name, text, this.filterDebug);
    const editedWhen = new Date();

    // Update MongoDB (raw text, matching how sends are stored)
    if (this.db) {
      try {
        const collection = this.db.collection(instance.config.name);
        await collection.updateOne(
          { _id: new ObjectId(messageId) },
          { $set: { text, edited: true, editedWhen } }
        );
        console.log("💬 Message edited in DB");
      } catch (err) {
        console.error("💬 Failed to edit message in DB:", err);
      }
    }

    // Update in-memory
    message.text = filteredText;
    message.edited = true;
    message.editedWhen = editedWhen;
    delete message.redactedText;

    // Broadcast the edit to all clients
    this.broadcast(
      instance,
      this.pack("message:edit", {
        id: messageId,
        text: filteredText,
        edited: true,
        editedWhen,
      }),
    );
  }

  async handleChatHeart(instance, ws, id, msg) {
    const { for: forId, token } = msg.content || {};
    if (!forId || !token) return;

    // Reuse cached auth or re-authorize
    let authorized;
    if (instance.authorizedConnections[id]?.token === token) {
      authorized = instance.authorizedConnections[id].user;
    } else {
      authorized = await this.authorize(instance, token);
      if (authorized?.sub && (await this.accountLocked(authorized.sub))) authorized = undefined;
      if (authorized) {
        instance.authorizedConnections[id] = { token, user: authorized };
      }
    }

    if (!authorized) {
      ws.send(this.pack("unauthorized", { message: "Please login." }, id));
      return;
    }

    if (!this.db) return;

    try {
      const { hearted, count } = await toggleHeart(this.db, {
        user: authorized.sub,
        type: instance.config.name,
        for: forId,
      });
      console.log(`💬 [${instance.config.name}] Heart ${hearted ? "+" : "-"} on ${forId} → ${count}`);
      this.broadcast(instance, this.pack("message:hearts", { for: forId, count }));
    } catch (err) {
      console.error("💬 Heart error:", err);
    }
  }

  async authorizeDeviceToken(instance, handle, token) {
    // AC device tokens are "hmac.timestamp", signed by
    // system/netlify/functions/device-token.mjs with JWT_SECRET over
    // "sub:timestamp" (JWT_SECRET, else AC_DEVICE_SECRET — lith's key).
    // Without the secret nothing can be verified, so device tokens are
    // refused rather than trusted.
    const secret = process.env.JWT_SECRET || process.env.AC_DEVICE_SECRET;
    const parts = /^([0-9a-f]{32})\.([0-9a-z]+)$/.exec(token || "");
    if (!secret || !parts || !handle) return undefined;
    try {
      const cleanHandle = handle.replace("@", "");
      const doc = await this.db.collection("@handles").findOne({ handle: cleanHandle });
      const expected = doc?._id
        ? createHmac("sha256", secret).update(`${doc._id}:${parts[2]}`).digest("hex").slice(0, 32)
        : "";
      if (expected && timingSafeEqual(Buffer.from(expected), Buffer.from(parts[1]))) {
        console.log("💬 Device token authorized for @" + cleanHandle + " (sub: " + doc._id + ")");
        return { sub: doc._id };
      }
      console.log("💬 Device token: handle @" + cleanHandle + " not found in DB");
      return undefined;
    } catch (err) {
      console.error("💬 Device token auth error:", err);
      return undefined;
    }
  }

  async accountLocked(sub) {
    try {
      const pending = await this.db?.collection("account-deletions").findOne(
        { _id: sub, state: { $in: ["scheduled", "running", "failed"] } },
        { projection: { _id: 1 } },
      );
      return !!pending;
    } catch {
      return false;
    }
  }

  async authorize(instance, token) {
    try {
      const response = await fetch(instance.config.userInfoEndpoint, {
        headers: {
          Authorization: "Bearer " + token,
          "Content-Type": "application/json",
        },
      });

      if (response.status === 200) {
        return response.json();
      }
      return undefined;
    } catch (err) {
      console.error("💬 Authorization error:", err);
      return undefined;
    }
  }

  async getHandleFromSub(instance, fromSub) {
    if (instance.subsToHandles[fromSub]) {
      return chatName("@" + instance.subsToHandles[fromSub]);
    }

    try {
      let prefix = instance.config.name === "chat-sotce" ? "sotce-" : "";
      let host = this.dev ? "https://localhost:8888" : 
        (instance.config.name === "chat-sotce" ? "https://sotce.net" : "https://aesthetic.computer");

      const options = {};
      if (this.dev) options.agent = this.agent;

      const response = await fetch(`${host}/handle?for=${prefix}${fromSub}`, options);
      if (response.status === 200) {
        const data = await response.json();
        if (data.handle) {
          instance.subsToHandles[fromSub] = data.handle;
          return chatName("@" + data.handle);
        }
      }
    } catch (err) {
      console.error("💬 Handle lookup error:", err);
    }

    return null;
  }

  async checkSubscription(instance, sub, token) {
    if (instance.subsToSubscribers[sub] !== undefined) {
      return instance.subsToSubscribers[sub];
    }

    const host = this.dev ? "https://localhost:8888" : "https://sotce.net";
    const options = {
      method: "POST",
      body: JSON.stringify({ retrieve: "subscription" }),
      headers: {
        Authorization: "Bearer " + token,
        "Content-Type": "application/json",
      },
    };

    if (this.dev) options.agent = this.agent;

    try {
      const response = await fetch(`${host}/sotce-net/subscribed`, options);
      if (response.status === 200) {
        const data = await response.json();
        instance.subsToSubscribers[sub] = data.subscribed;
        return data.subscribed;
      }
    } catch (err) {
      console.error("💬 Subscription check error:", err);
    }

    instance.subsToSubscribers[sub] = false;
    return false;
  }

  async isMuted(instance, sub) {
    if (!sub) return false;
    // A temporary database outage must not lift a known mute.
    if (!this.db) return instance.mutedUsers.has(sub);
    try {
      const mutesCollection = this.db.collection(instance.config.name + "-mutes");
      const mute = await mutesCollection.findOne({ user: sub });
      if (mute) instance.mutedUsers.add(sub);
      else instance.mutedUsers.delete(sub);
      return !!mute;
    } catch (err) {
      return instance.mutedUsers.has(sub);
    }
  }

  notify(instance, handle, text, when) {
    let title = handle + " 💬";
    
    if (instance.config.name === "chat-clock") {
      const getClockEmoji = (date) => {
        let hour = date.getHours() % 12 || 12;
        const minutes = date.getMinutes();
        const emojiCode = minutes < 30 ? (0x1f550 + hour - 1) : (0x1f55c + hour - 1);
        return String.fromCodePoint(emojiCode);
      };
      title = handle + " " + getClockEmoji(when);
    }

    if (!this.db) return;
    // The room names the notification's second line, groups its stack on the
    // lock screen, and is where a tap lands.
    const room = { "chat-clock": "laklok", "chat-system": "chat" }[instance.config.name];
    mediaFor(this.db, handle, text).then((image) => broadcastToTopic(this.db, instance.config.topic, {
      title,
      ...(room ? { subtitle: room, thread: room } : {}),
      body: text,
      icon: instance.config.icon, // undefined keeps the default mark
      ...(image ? { image } : {}), // the message's media, or the sender's newest painting
      urgent: true, // time-sensitive on iOS, Urgency: high on web
      ttl: 0, // don't store undelivered chat pings
      data: { piece: room || "chat" },
    })).then((summary) => {
      console.log("💬 Notification sent:", summary);
    }).catch((err) => {
      console.log("💬 Notification error:", err);
    });
  }

  // Handle HTTP log endpoint
  async handleLog(instance, body, authHeader) {
    const token = authHeader?.split(" ")[1];
    if (!this.loggerKey || token !== this.loggerKey) {
      return { status: 403, body: { status: "error", message: "Forbidden" } };
    }

    try {
      const parsed = typeof body === "string" ? JSON.parse(body) : body;
      console.log(`💬 [${instance.config.name}] Log received from: ${parsed.from || 'unknown'}`);

      // A deleted account (system/backend/account-deletion.mjs) is not a log
      // line: drop its messages from memory instead of posting anything.
      if (parsed.action === "account:erase") {
        this.eraseAccount(instance, parsed.users?.[0]);
        return { status: 200, body: { status: "success", message: "Account erased" } };
      }

      if (parsed.action) await this.handleLogAction(instance, parsed);
      // Control values belong to their action, never to the chat transcript.
      const { value, redactedText, ...visible } = parsed;
      visible.from = chatName(parsed.from) || "log";
      visible.text = chatText(instance.config.name, parsed.text, this.filterDebug);
      instance.messages.push(visible);
      if (instance.messages.length > MAX_MESSAGES) instance.messages.shift();

      this.broadcast(instance, this.pack("message", visible));
      if (instance.config.name === "chat-system") {
        this.notify(instance, "log 🪵", visible.text, new Date());
      }

      return { status: 200, body: { status: "success", message: "Log received" } };
    } catch (err) {
      return { status: 400, body: { status: "error", message: "Malformed log JSON" } };
    }
  }

  eraseAccount(instance, sub) {
    if (!sub) return;
    instance.messages = instance.messages.filter(
      (msg) => msg.sub !== sub && !(msg.users || []).includes(sub),
    );
    delete instance.subsToHandles[sub];
    // Connected clients redact a muted user's messages; reuse that so the
    // erased text leaves open screens too.
    this.broadcast(instance, this.pack("chat-system:mute", { user: sub }));
  }

  async handleLogAction(instance, parsed) {
    let [object, behavior] = (parsed.action || "").split(":");
    if (!behavior) {
      behavior = object;
      object = null;
    }

    if (object === "chat-system" && (behavior === "mute" || behavior === "unmute")) {
      const user = parsed.users[0];
      if (behavior === "mute") {
        instance.mutedUsers.add(user);
        instance.messages.forEach((msg) => {
          if (msg.sub === user && !msg.deleted && msg.redactedText === undefined) redact(msg);
        });
      } else {
        instance.mutedUsers.delete(user);
        instance.messages.forEach((msg) => {
          if (msg.sub === user) {
            unredact(msg);
            delete msg.redactedText;
          }
        });
      }
      this.broadcast(instance, this.pack(parsed.action, { user }));
    }

    if (object === "handle") {
      const user = parsed.users[0];
      if (behavior === "colors") {
        const data = JSON.parse(parsed.value);
        this.broadcast(instance, this.pack("handle:colors", { user, handle: chatName(data.handle), colors: data.colors }));
        return;
      }
      // A strip is a missing handle, not a valid cached name like "???".
      if (behavior === "strip") delete instance.subsToHandles[user];
      else if (parsed.value) instance.subsToHandles[user] = parsed.value;
      if (behavior === "update" || behavior === "strip") {
        const handle = behavior === "update" ? chatName("@" + parsed.value) : null;
        for (const auth of Object.values(instance.authorizedConnections)) {
          if (auth.user?.sub === user) auth.handle = handle;
        }
        const from = handle || "nohandle";
        for (const msg of instance.messages) {
          if (msg.sub === user) msg.from = from;
        }
        this.broadcast(instance, this.pack(parsed.action, { user, handle: from }));
        this.broadcastOnlineHandles(instance);
      }
    }
  }

  pack(type, content, id) {
    if (typeof content === "object") content = JSON.stringify(content);
    return JSON.stringify({ type, content, id });
  }

  broadcast(instance, message) {
    Object.values(instance.connections).forEach((c) => {
      if (c?.readyState === WebSocket.OPEN) c.send(message);
    });
  }

  broadcastOthers(instance, exclude, message) {
    Object.values(instance.connections).forEach((c) => {
      if (c !== exclude && c?.readyState === WebSocket.OPEN) c.send(message);
    });
  }

  // Set the presence resolver function (called from session.mjs)
  // This allows us to query which users are on a specific piece
  setPresenceResolver(resolver) {
    this.presenceResolver = resolver;
  }

  // Get list of online handles for an instance (all connected & authorized)
  getOnlineHandles(instance) {
    const handles = [];
    for (const [id, auth] of Object.entries(instance.authorizedConnections)) {
      if (auth.handle && instance.connections[id]) {
        handles.push(auth.handle);
      }
    }
    return [...new Set(handles)]; // Remove duplicates
  }

  // Get handles of users actually viewing the chat piece right now
  getHereHandles(instance) {
    if (!this.presenceResolver) return [];
    // Get all users on "chat" piece from session server
    const onChatPiece = this.presenceResolver("chat");
    // Intersect with authorized handles for this chat instance
    const onlineHandles = this.getOnlineHandles(instance);
    return onChatPiece.filter(h => onlineHandles.includes(h));
  }

  // Broadcast presence data (online + here) to all clients
  broadcastOnlineHandles(instance) {
    const online = this.getOnlineHandles(instance);
    const here = this.getHereHandles(instance);
    // Send both for backwards compatibility and new "here" feature
    this.broadcast(instance, this.pack("presence", { 
      handles: online,  // backwards compat with old "online-handles"
      online,           // all authorized chat connections
      here              // only those actually on chat piece
    }));
  }

  // Get status for a specific instance or all
  getStatus(host = null) {
    if (host) {
      const instance = this.getInstance(host);
      if (!instance) return null;
      return {
        name: instance.config.name,
        connections: Object.keys(instance.connections).length,
        messages: instance.messages.length,
      };
    }

    return Object.entries(this.instances).map(([host, instance]) => ({
      host,
      name: instance.config.name,
      connections: Object.keys(instance.connections).length,
      messages: instance.messages.length,
    }));
  }

  // The same handshake the `connected` packet carries, for callers with no
  // socket. `host` may be a chat host or a bare channel name; without one you
  // get every channel, since the profanity policy differs between them.
  getCapabilities(host = null) {
    if (host) {
      const instance =
        this.getInstance(host) ||
        Object.values(this.instances).find((i) => i.config.name === host);
      if (!instance) return null;
      return {
        host: instance.config.allowedHost,
        ...chatCapabilities(instance.config.name),
      };
    }

    return Object.values(this.instances).map((instance) => ({
      host: instance.config.allowedHost,
      ...chatCapabilities(instance.config.name),
    }));
  }

  // Get recent messages for a specific instance (for dashboard)
  getRecentMessages(host, count = 10) {
    const instance = this.getInstance(host);
    if (!instance) return [];
    
    // Return the most recent messages, but don't expose sensitive data
    return instance.messages.slice(-count).map(msg => ({
      from: msg.from || 'unknown',
      text: msg.text || '',
      when: msg.when
    })).reverse(); // Most recent first
  }

  // Persist any in-memory messages that weren't saved to MongoDB.
  // Messages received while this.db was null (broken env) have a `sub` field
  // but were never inserted. Messages loaded from DB on startup do not have `sub`.
  async persistAllMessages() {
    // Establish a connection if we don't have one
    if (!this.db && this.mongoConnectionString) {
      try {
        console.log("💬 Connecting to MongoDB for message persistence...");
        this.mongoClient = new MongoClient(this.mongoConnectionString, mongoClientOptions);
        await this.mongoClient.connect();
        this.db = this.mongoClient.db(this.mongoDbName);
        console.log("💬 MongoDB connected for persistence!");
      } catch (err) {
        console.error("💬 Failed to connect to MongoDB for persistence:", err);
        return 0;
      }
    }

    if (!this.db) {
      console.error("💬 No MongoDB connection available, cannot persist messages");
      return 0;
    }

    let totalPersisted = 0;

    for (const [, instance] of Object.entries(this.instances)) {
      const collectionName = instance.config.name;
      // Only persist messages that were never saved to DB.
      // DB-loaded and successfully-stored messages have an `id` (from MongoDB _id).
      // Messages received while DB was unavailable have `sub` but no `id`.
      const unpersisted = instance.messages.filter(msg => msg.sub && !msg.id);

      if (unpersisted.length === 0) {
        console.log(`💬 [${collectionName}] No unpersisted messages`);
        continue;
      }

      try {
        const collection = this.db.collection(collectionName);
        const docs = unpersisted.map(msg => ({
          user: msg.sub,
          text: msg.text,
          when: msg.when,
          font: msg.font || "font_1",
        }));

        const result = await collection.insertMany(docs, { ordered: false });
        totalPersisted += result.insertedCount;
        // Stamp each message with its new id so it stops matching the
        // unpersisted filter — this runs on a timer now, and without the
        // stamp every pass would insert the same messages again.
        for (const [i, insertedId] of Object.entries(result.insertedIds)) {
          if (unpersisted[i]) unpersisted[i].id = insertedId.toString();
        }
        console.log(`💬 [${collectionName}] Persisted ${result.insertedCount} messages`);
      } catch (err) {
        // insertMany with ordered:false continues on duplicate errors
        if (err.insertedCount) totalPersisted += err.insertedCount;
        if (err.result?.insertedIds) {
          for (const [i, insertedId] of Object.entries(err.result.insertedIds)) {
            if (unpersisted[i]) unpersisted[i].id = insertedId.toString();
          }
        }
        console.error(`💬 [${collectionName}] Persistence error:`, err.message);
      }
    }

    return totalPersisted;
  }

  async shutdown() {
    console.log("💬 ChatManager shutting down...");
    if (this.persistTimer) clearInterval(this.persistTimer);
    const count = await this.persistAllMessages();
    console.log(`💬 Persisted ${count} total messages`);

    if (this.mongoClient) {
      await this.mongoClient.close();
      console.log("💬 MongoDB connection closed");
    }
  }
}
