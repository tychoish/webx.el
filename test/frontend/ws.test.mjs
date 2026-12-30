import assert from "node:assert/strict";
import { describe, test } from "node:test";
import {
  computeBackoff,
  createWSClient,
  isControlMessage,
  parseWSMessage,
  wsUrlForLocation,
} from "../../assets/dist/ws.mjs";

function makeFakeSocket() {
  const sent = [];
  return {
    readyState: 0,
    sent,
    onopen: null,
    onmessage: null,
    onclose: null,
    onerror: null,
    send(data) {
      sent.push(data);
    },
    close() {
      this.readyState = 3;
      if (this.onclose) this.onclose();
    },
    open() {
      this.readyState = 1;
      if (this.onopen) this.onopen();
    },
  };
}

describe("webx.ws", () => {
  test("computeBackoff grows exponentially and caps", () => {
    assert.strictEqual(computeBackoff(0, 100, 1000), 100);
    assert.strictEqual(computeBackoff(2, 100, 1000), 400);
    assert.strictEqual(computeBackoff(10, 100, 1000), 1000);
  });

  test("queues sends before open and replays topic subscriptions", async () => {
    const sockets = [];
    const states = [];
    const received = [];
    const client = createWSClient("ws://example/ws", {
      baseDelayMs: 10,
      maxDelayMs: 20,
      maxAttempts: 2,
      createSocket() {
        const s = makeFakeSocket();
        sockets.push(s);
        return s;
      },
      onState(s) {
        states.push(s);
      },
      onMessage(data) {
        received.push(data);
      },
    });

    client.connect();
    client.subscribe("news");
    client.send({ type: "hello" });
    assert.strictEqual(client.getQueueSize(), 2);

    sockets[0].open();
    assert.strictEqual(client.getState(), "open");
    assert.strictEqual(client.getQueueSize(), 0);
    assert.strictEqual(sockets[0].sent.some((m) => m.includes("subscribe")), true);
    assert.strictEqual(sockets[0].sent.some((m) => m.includes("hello")), true);

    sockets[0].onmessage({ data: "ping" });
    assert.deepStrictEqual(received, ["ping"]);

    // Drop triggers reconnect and replays subscribed topics.
    sockets[0].onclose();
    assert.strictEqual(client.getState(), "reconnecting");
    await new Promise((r) => setTimeout(r, 30));
    assert.strictEqual(sockets.length, 2);
    sockets[1].open();
    assert.deepStrictEqual(sockets[1].sent, [
      JSON.stringify({ type: "subscribe", topic: "news" }),
    ]);

    // Manual close does not reconnect.
    client.close();
    await new Promise((r) => setTimeout(r, 30));
    assert.strictEqual(sockets.length, 2);
    assert.ok(states.includes("open"));
  });

  test("wsUrlForLocation, parseWSMessage, and isControlMessage helpers", () => {
    assert.strictEqual(
      wsUrlForLocation({ protocol: "http:", host: "127.0.0.1:8080" }),
      "ws://127.0.0.1:8080/ws",
    );
    assert.strictEqual(
      wsUrlForLocation({ protocol: "https:", host: "box.ts.net" }, "/custom/ws"),
      "wss://box.ts.net/custom/ws",
    );

    assert.deepStrictEqual(parseWSMessage('{"type":"pong"}'), { type: "pong" });
    assert.deepStrictEqual(parseWSMessage({ type: "ok" }), { type: "ok" });
    assert.strictEqual(parseWSMessage("{bad json"), null);
    assert.strictEqual(parseWSMessage("42"), null);
    assert.strictEqual(parseWSMessage(null), null);

    assert.strictEqual(isControlMessage({ type: "subscribed" }), true);
    assert.strictEqual(isControlMessage({ type: "unsubscribed" }), true);
    assert.strictEqual(isControlMessage({ type: "pong" }), true);
    assert.strictEqual(isControlMessage({ type: "shell:output" }), false);
    assert.strictEqual(isControlMessage(null), false);
  });
});
