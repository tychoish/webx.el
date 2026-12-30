import assert from "node:assert/strict";
import { afterEach, describe, test } from "node:test";
import {
  fetchJson,
  postJson,
  readQueryParam,
  updateQueryParams,
} from "../../assets/dist/http.mjs";

const origFetch = globalThis.fetch;

afterEach(() => {
  globalThis.fetch = origFetch;
});

describe("webx.http", () => {
  test("fetchJson parses ok JSON and returns null on empty body", async () => {
    globalThis.fetch = async () => ({
      ok: true,
      status: 200,
      async text() {
        return JSON.stringify({ hello: "world" });
      },
    });
    assert.deepStrictEqual(await fetchJson("/api/ok"), { hello: "world" });

    globalThis.fetch = async () => ({
      ok: true,
      status: 204,
      async text() {
        return "";
      },
    });
    assert.strictEqual(await fetchJson("/api/empty"), null);
  });

  test("fetchJson throws JSON error/message or HTTP status fallback", async () => {
    globalThis.fetch = async () => ({
      ok: false,
      status: 400,
      async text() {
        return JSON.stringify({ error: "bad input" });
      },
    });
    await assert.rejects(() => fetchJson("/api/err"), /bad input/);

    globalThis.fetch = async () => ({
      ok: false,
      status: 422,
      async text() {
        return JSON.stringify({ message: "invalid" });
      },
    });
    await assert.rejects(() => fetchJson("/api/msg"), /invalid/);

    globalThis.fetch = async () => ({
      ok: false,
      status: 502,
      async text() {
        return "<html>Bad Gateway</html>";
      },
    });
    await assert.rejects(() => fetchJson("/api/raw"), /HTTP 502/);
  });

  test("postJson sends POST with JSON content-type and body", async () => {
    let captured = null;
    globalThis.fetch = async (url, options) => {
      captured = { url, options };
      return {
        ok: true,
        status: 200,
        async text() {
          return JSON.stringify({ saved: true });
        },
      };
    };

    const res = await postJson(
      "/api/save",
      { title: "Note" },
      { headers: { "X-Custom": "1" } },
    );
    assert.deepStrictEqual(res, { saved: true });
    assert.strictEqual(captured.url, "/api/save");
    assert.strictEqual(captured.options.method, "POST");
    assert.strictEqual(captured.options.headers["Content-Type"], "application/json");
    assert.strictEqual(captured.options.headers["X-Custom"], "1");
    assert.strictEqual(captured.options.body, JSON.stringify({ title: "Note" }));
  });

  test("readQueryParam reads params and tolerates missing search", () => {
    assert.strictEqual(readQueryParam("view", "?view=dc&span=week"), "dc");
    assert.strictEqual(readQueryParam("missing", "?view=dc"), null);
    assert.strictEqual(readQueryParam("view", ""), null);
    assert.strictEqual(readQueryParam("view", null), null);
  });

  test("updateQueryParams sets/deletes params and calls replaceState or pushState", () => {
    const calls = [];
    const history = {
      replaceState(_s, _t, url) {
        calls.push({ kind: "replace", url });
      },
      pushState(_s, _t, url) {
        calls.push({ kind: "push", url });
      },
    };
    const location = { pathname: "/agenda/", search: "?view=a&q=old", hash: "#top" };

    const next = updateQueryParams(
      { view: "dc", q: "", span: "week" },
      { history, location },
    );
    assert.strictEqual(next, "/agenda/?view=dc&span=week#top");
    assert.deepStrictEqual(calls, [{ kind: "replace", url: "/agenda/?view=dc&span=week#top" }]);

    const pushed = updateQueryParams(
      { view: "t", span: null },
      { history, location: { pathname: "/agenda/", search: "?view=dc&span=week", hash: "" }, replace: false },
    );
    assert.strictEqual(pushed, "/agenda/?view=t");
    assert.deepStrictEqual(calls[1], { kind: "push", url: "/agenda/?view=t" });

    // Headless runtime without history still computes the next URL safely.
    assert.strictEqual(
      updateQueryParams({ view: "m" }, { location: { pathname: "/agenda/", search: "", hash: "" } }),
      "/agenda/?view=m",
    );
  });
});
