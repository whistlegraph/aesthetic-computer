// Chat Tests, 25.11.28
// Tests for the ChatManager multi-instance chat system

import { describe, it, expect, beforeAll, afterAll, vi } from "vitest";
import { EventEmitter } from "node:events";
import { WebSocket } from "ws";
import { ChatManager, chatInstances } from "../chat-manager.mjs";

describe("ChatManager", () => {
  let chatManager;

  beforeAll(async () => {
    // Create ChatManager without MongoDB for testing
    chatManager = new ChatManager({
      dev: true,
      mongoConnectionString: null, // Explicitly disable MongoDB
    });
    // Don't call init() - it would try to connect to MongoDB
  });

  describe("Instance Configuration", () => {
    it("should have three chat instances configured", () => {
      const instances = Object.keys(chatInstances);
      expect(instances).toContain("chat-system.aesthetic.computer");
      expect(instances).toContain("chat-clock.aesthetic.computer");
      expect(instances).toContain("chat.sotce.net");
    });

    it("should identify chat hosts correctly", () => {
      expect(chatManager.isChatHost("chat-system.aesthetic.computer")).toBe(true);
      expect(chatManager.isChatHost("chat-clock.aesthetic.computer")).toBe(true);
      expect(chatManager.isChatHost("chat.sotce.net")).toBe(true);
      expect(chatManager.isChatHost("session-server.aesthetic.computer")).toBe(false);
      expect(chatManager.isChatHost("random.com")).toBe(false);
    });

    it("should get correct instance for host", () => {
      const instance = chatManager.getInstance("chat-system.aesthetic.computer");
      expect(instance).toBeDefined();
      expect(instance.config.name).toBe("chat-system");
    });
  });

  describe("Message Packing", () => {
    it("should pack messages with type and content", () => {
      const packed = chatManager.pack("test", { hello: "world" }, 1);
      const parsed = JSON.parse(packed);
      expect(parsed.type).toBe("test");
      expect(parsed.id).toBe(1);
      expect(JSON.parse(parsed.content)).toEqual({ hello: "world" });
    });

    it("should handle string content", () => {
      const packed = chatManager.pack("test", "hello", 1);
      const parsed = JSON.parse(packed);
      expect(parsed.content).toBe("hello");
    });
  });

  describe("Chat Status", () => {
    it("should return status for all instances", () => {
      const status = chatManager.getStatus();
      expect(Array.isArray(status)).toBe(true);
      expect(status.length).toBe(3);
      
      const names = status.map(s => s.name);
      expect(names).toContain("chat-system");
      expect(names).toContain("chat-clock");
      expect(names).toContain("chat-sotce");
    });

    it("should return status for specific host", () => {
      const status = chatManager.getStatus("chat-system.aesthetic.computer");
      expect(status).toBeDefined();
      expect(status.name).toBe("chat-system");
      expect(status.connections).toBe(0);
      expect(status.messages).toBe(0);
    });
  });
});

describe("Chat moderation", () => {
  function start(channel = "chat-system") {
    const host = channel + ".aesthetic.computer";
    const activity = vi.fn();
    const manager = new ChatManager({ dev: true, loggerKey: "test", activityEmitter: activity });
    manager.notify = vi.fn();
    const room = manager.getInstance(host);
    room.subsToHandles = { me: "tulip" };
    room.authorizedConnections.c1 = { user: { sub: "me" }, token: "valid" };
    const packets = [];
    const send = (raw) => {
      const packet = JSON.parse(raw);
      packets.push({ type: packet.type, content: JSON.parse(packet.content) });
    };
    const ws = { readyState: WebSocket.OPEN, send };
    room.connections.c1 = ws;
    const post = (content, type = "chat:message") =>
      manager.handleMessage(room, ws, "c1", JSON.stringify({ type, content: { token: "valid", ...content } }));
    return { manager, room, host, post, packets, activity, send };
  }

  it("filters live text, edits, old handles, presence and activity under the signed-in identity", async () => {
    const { room, post, packets, activity } = start();
    room.subsToHandles.me = "www.ph4g07";
    await post({ text: "hey Ph4g07", redactedText: "hidden original", handle: "someone", font: { text: "hidden original" } });
    const message = packets.find((p) => p.type === "message").content;
    expect(message).toMatchObject({ from: "@www.______", text: "hey ______", sub: "me" });
    expect(message).not.toHaveProperty("redactedText");
    expect(message.font).toBe("font_1");
    expect(activity.mock.calls[0][0].event.text).toBe("hey ______");
    room.messages[0].id = "m1";
    await post({ id: "m1", sub: "me", text: "new f.a.g.g.0.t" }, "chat:edit");
    expect(packets.at(-1).content.text).toBe("new ___________");
    expect(JSON.stringify(packets)).not.toMatch(/ph4g07|hidden original/i);
    expect(room.messages[0].text).toBe("new ___________");
  });

  it("refuses a different sub, missing credentials and a muted account with an omitted sub", async () => {
    const { manager, room, post, packets } = start();
    manager.isMuted = vi.fn(async (instance, sub) => sub === "me");
    await post({ text: "attempt", sub: "someone" });
    await post({ text: "attempt", token: null });
    await post({ text: "attempt" });
    expect(packets.map((p) => p.type)).toEqual(["unauthorized", "unauthorized", "muted"]);
    expect(room.messages).toEqual([]);
  });

  it("keeps known mutes during a database outage and refuses unsigned moderation events", async () => {
    const { manager, room, post, packets } = start();
    const action = { action: "chat-system:mute", users: ["me"] };
    manager.loggerKey = undefined;
    expect((await manager.handleLog(room, action)).status).toBe(403);
    expect(packets).toEqual([]);
    await manager.handleLogAction(room, action);
    room.messages.push({ id: "m1", text: "original", sub: "me" });
    manager.db = { collection: () => ({ findOne: async () => { throw Error("offline"); } }) };
    await post({ text: "attempt" });
    await post({ id: "m1", sub: "me", text: "attempt" }, "chat:edit");
    expect(packets.slice(-2).map((p) => p.type)).toEqual(["muted", "muted"]);
    expect(room.messages.map((m) => m.text)).toEqual(["original"]);
    manager.db = null;
    await manager.handleLogAction(room, { ...action, action: "chat-system:unmute" });
    await post({ text: "back" });
    expect(room.messages.at(-1).text).toBe("back");
  });

  it("drops stripped handles from presence and requires a new name for sends and edits", async () => {
    const { manager, room, post, packets } = start();
    await post({ text: "first" });
    room.messages[0].id = "m1";
    expect(manager.getOnlineHandles(room)).toEqual(["@tulip"]);
    await manager.handleLogAction(room, { action: "handle:strip", users: ["me"], value: "???" });
    expect(room.subsToHandles.me).toBeUndefined();
    expect(manager.getOnlineHandles(room)).toEqual([]);
    expect(room.messages[0].from).toBe("nohandle");
    const lookup = vi.spyOn(manager, "getHandleFromSub").mockResolvedValue(null);
    await post({ text: "attempt" });
    await post({ text: "attempt", id: "m1", sub: "me" }, "chat:edit");
    expect(packets.slice(-2).map((p) => p.type)).toEqual(["unauthorized", "unauthorized"]);
    expect(room.messages.map((m) => m.text)).toEqual(["first"]);
    lookup.mockRestore();
    await manager.handleLogAction(room, { action: "handle:update", users: ["me"], value: "iris" });
    await post({ text: "back" });
    expect(room.messages.at(-1)).toMatchObject({ from: "@iris", text: "back" });
  });

  it("keeps a muted original off the wire and restores only filtered text on unmute", async () => {
    const { manager, room, packets, send, host } = start();
    manager.db = { collection: () => ({
      aggregate: () => ({ toArray: async () => [
        { _id: 1, user: "me", text: "hey Ph4g07" },
        { _id: 2, user: "me", deleted: true, text: "deleted original" },
        { _id: 3, from: "www.ph4g07", text: "hey f.a.g.g.0.t" },
      ] }),
      findOne: async ({ user }) => user === "me",
    }) };
    await manager.loadMessages(room);
    manager.db = null;
    const ws = Object.assign(new EventEmitter(), { send, readyState: WebSocket.OPEN });
    try {
      await manager.handleConnection(ws, { headers: { host }, socket: {} });
      const visible = packets.find((p) => p.type === "connected").content.messages;
      expect(visible.map((m) => m.text)).toEqual(["hey ___________", "[deleted]", "___ ______"]);
      expect(visible[0].from).toBe("www.______");
      expect(JSON.stringify(visible)).not.toMatch(/redactedText|ph4g07|deleted original/i);
      await manager.handleLogAction(room, { action: "chat-system:unmute", users: ["me"] });
      expect(room.messages.at(-1).text).toBe("hey ______");
    } finally {
      ws.emit("close");
    }
  });

  it("filters service names, announcements and push previews", async () => {
    const { manager, room, post, packets } = start();
    vi.stubEnv("CHAT_SERVICE_SECRET", "test");
    try {
      await post({ secret: "test", name: "www.ph4g07", text: "hey Ph4g07" }, "chat:service-message");
    } finally {
      vi.unstubAllEnvs();
    }
    expect(packets.at(-1).content).toMatchObject({ from: "www.______", text: "hey ______" });
    await manager.handleLog(room, {
      action: "handle:update", users: ["me"], text: "@Ph4g07 is now @iris", value: "iris",
    }, "Bearer test");
    expect(manager.notify.mock.calls[0][2]).toBe("@______ is now @iris");
    expect(JSON.stringify(packets)).not.toMatch(/ph4g07/i);
  });

  it("keeps the clock room's language policy", async () => {
    const { room, post } = start("chat-clock");
    await post({ text: "fuck" });
    expect(room.messages.at(-1).text).toBe("fuck");
  });
});

describe("Redact Module", () => {
  it("should redact message text", async () => {
    const { redact, unredact } = await import("../redact.mjs");
    
    const msg = { text: "hello world", from: "@user" };
    redact(msg);
    
    expect(msg.text).toBe("_____ _____");
    expect(msg.redactedText).toBe("hello world");
  });

  it("should unredact message text", async () => {
    const { redact, unredact } = await import("../redact.mjs");
    
    const msg = { text: "hello world", from: "@user" };
    redact(msg);
    unredact(msg);
    
    expect(msg.text).toBe("hello world");
  });
});

describe("Message Editing", () => {
  // A ChatManager with no MongoDB: auth comes from the pre-authorized
  // connection cache, and every DB write is skipped by its own guard.
  const manager = new ChatManager({ dev: true, mongoConnectionString: null });
  const instance = manager.getInstance("chat-clock.aesthetic.computer");

  function seed() {
    instance.messages.length = 0;
    instance.messages.push({
      id: "m1",
      sub: "user1",
      from: "@klok",
      text: "goddag klok",
      when: new Date("2026-08-14T12:00:00Z"),
    });
    instance.connections = {};
    instance.subsToHandles = { user1: "klok", user2: "other" };
    instance.authorizedConnections = {
      c1: { token: "tok1", user: { sub: "user1" } },
      c2: { token: "tok2", user: { sub: "user2" } },
    };
  }

  function wsFor() {
    return { send: vi.fn() };
  }

  it("edits your own message in place and broadcasts message:edit", async () => {
    seed();
    const ws = wsFor();
    const listener = { readyState: WebSocket.OPEN, send: vi.fn() };
    instance.connections = { c9: listener };

    await manager.handleEditMessage(instance, ws, "c1", {
      content: { token: "tok1", sub: "user1", id: "m1", text: "farvel klok  " },
    });

    expect(instance.messages[0].text).toBe("farvel klok"); // trailing space trimmed
    expect(instance.messages[0].edited).toBe(true);
    expect(ws.send).not.toHaveBeenCalled(); // no error packets back

    expect(listener.send).toHaveBeenCalledTimes(1);
    const packet = JSON.parse(listener.send.mock.calls[0][0]);
    expect(packet.type).toBe("message:edit");
    const content = JSON.parse(packet.content);
    expect(content).toMatchObject({ id: "m1", text: "farvel klok", edited: true });
  });

  it("refuses to edit someone else's message", async () => {
    seed();
    const ws = wsFor();
    await manager.handleEditMessage(instance, ws, "c2", {
      content: { token: "tok2", sub: "user2", id: "m1", text: "hijacked" },
    });
    expect(instance.messages[0].text).toBe("goddag klok");
    const packet = JSON.parse(ws.send.mock.calls[0][0]);
    expect(packet.type).toBe("error");
  });

  it("refuses a token/sub mismatch", async () => {
    seed();
    const ws = wsFor();
    await manager.handleEditMessage(instance, ws, "c2", {
      content: { token: "tok2", sub: "user1", id: "m1", text: "spoofed" },
    });
    expect(instance.messages[0].text).toBe("goddag klok");
    const packet = JSON.parse(ws.send.mock.calls[0][0]);
    expect(packet.type).toBe("unauthorized");
  });

  it("refuses to edit a deleted message", async () => {
    seed();
    instance.messages[0].deleted = true;
    const ws = wsFor();
    await manager.handleEditMessage(instance, ws, "c1", {
      content: { token: "tok1", sub: "user1", id: "m1", text: "necromancy" },
    });
    expect(instance.messages[0].text).toBe("goddag klok");
    const packet = JSON.parse(ws.send.mock.calls[0][0]);
    expect(packet.type).toBe("error");
  });

  it("rejects over-length and empty edits", async () => {
    seed();
    const ws = wsFor();
    await manager.handleEditMessage(instance, ws, "c1", {
      content: { token: "tok1", sub: "user1", id: "m1", text: "x".repeat(129) },
    });
    expect(JSON.parse(ws.send.mock.calls[0][0]).type).toBe("too-long");

    await manager.handleEditMessage(instance, ws, "c1", {
      content: { token: "tok1", sub: "user1", id: "m1", text: "   " },
    });
    expect(JSON.parse(ws.send.mock.calls[1][0]).type).toBe("error");
    expect(instance.messages[0].text).toBe("goddag klok");
  });
});
