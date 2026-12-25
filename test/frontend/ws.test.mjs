import { describe, expect, test } from "bun:test";
import { computeBackoff, createWSClient } from "../../assets/dist/ws.mjs";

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
    expect(computeBackoff(0, 100, 1000)).toBe(100);
    expect(computeBackoff(2, 100, 1000)).toBe(400);
    expect(computeBackoff(10, 100, 1000)).toBe(1000);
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
    expect(client.getQueueSize()).toBe(2);

    sockets[0].open();
    expect(client.getState()).toBe("open");
    expect(client.getQueueSize()).toBe(0);
    expect(sockets[0].sent.some((m) => m.includes("subscribe"))).toBe(true);
    expect(sockets[0].sent.some((m) => m.includes("hello"))).toBe(true);

    sockets[0].onmessage({ data: "ping" });
    expect(received).toEqual(["ping"]);

    // Drop triggers reconnect and replays subscribed topics.
    sockets[0].onclose();
    expect(client.getState()).toBe("reconnecting");
    await new Promise((r) => setTimeout(r, 30));
    expect(sockets.length).toBe(2);
    sockets[1].open();
    expect(sockets[1].sent).toEqual([
      JSON.stringify({ type: "subscribe", topic: "news" }),
    ]);

    // Manual close does not reconnect.
    client.close();
    await new Promise((r) => setTimeout(r, 30));
    expect(sockets.length).toBe(2);
    expect(states).toContain("open");
  });
});
