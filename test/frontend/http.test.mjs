import { afterEach, describe, expect, test } from "bun:test";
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
    expect(await fetchJson("/api/ok")).toEqual({ hello: "world" });

    globalThis.fetch = async () => ({
      ok: true,
      status: 204,
      async text() {
        return "";
      },
    });
    expect(await fetchJson("/api/empty")).toBeNull();
  });

  test("fetchJson throws JSON error/message or HTTP status fallback", async () => {
    globalThis.fetch = async () => ({
      ok: false,
      status: 400,
      async text() {
        return JSON.stringify({ error: "bad input" });
      },
    });
    await expect(fetchJson("/api/err")).rejects.toThrow("bad input");

    globalThis.fetch = async () => ({
      ok: false,
      status: 422,
      async text() {
        return JSON.stringify({ message: "invalid" });
      },
    });
    await expect(fetchJson("/api/msg")).rejects.toThrow("invalid");

    globalThis.fetch = async () => ({
      ok: false,
      status: 502,
      async text() {
        return "<html>Bad Gateway</html>";
      },
    });
    await expect(fetchJson("/api/raw")).rejects.toThrow("HTTP 502");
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
    expect(res).toEqual({ saved: true });
    expect(captured.url).toBe("/api/save");
    expect(captured.options.method).toBe("POST");
    expect(captured.options.headers["Content-Type"]).toBe("application/json");
    expect(captured.options.headers["X-Custom"]).toBe("1");
    expect(captured.options.body).toBe(JSON.stringify({ title: "Note" }));
  });

  test("readQueryParam reads params and tolerates missing search", () => {
    expect(readQueryParam("view", "?view=dc&span=week")).toBe("dc");
    expect(readQueryParam("missing", "?view=dc")).toBeNull();
    expect(readQueryParam("view", "")).toBeNull();
    expect(readQueryParam("view", null)).toBeNull();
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
    expect(next).toBe("/agenda/?view=dc&span=week#top");
    expect(calls).toEqual([{ kind: "replace", url: "/agenda/?view=dc&span=week#top" }]);

    const pushed = updateQueryParams(
      { view: "t", span: null },
      { history, location: { pathname: "/agenda/", search: "?view=dc&span=week", hash: "" }, replace: false },
    );
    expect(pushed).toBe("/agenda/?view=t");
    expect(calls[1]).toEqual({ kind: "push", url: "/agenda/?view=t" });

    // Headless runtime without history still computes the next URL safely.
    expect(
      updateQueryParams({ view: "m" }, { location: { pathname: "/agenda/", search: "", hash: "" } }),
    ).toBe("/agenda/?view=m");
  });
});
