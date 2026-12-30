import assert from "node:assert/strict";
import { describe, test } from "node:test";
import { createTabs, createViewTabStore } from "../../assets/dist/tabs.mjs";

class FakeNode {
  constructor(doc, tag = "div") {
    this.ownerDocument = doc;
    this.tagName = tag;
    this.attrs = {};
    this.listeners = new Map();
    this.children = [];
    this.hidden = false;
    this.parentNode = null;
  }
  setAttribute(k, v) {
    this.attrs[k] = String(v);
  }
  getAttribute(k) {
    return this.attrs[k] ?? null;
  }
  removeAttribute(k) {
    delete this.attrs[k];
  }
  addEventListener(k, f) {
    if (!this.listeners.has(k)) this.listeners.set(k, new Set());
    this.listeners.get(k).add(f);
  }
  removeEventListener(k, f) {
    this.listeners.get(k)?.delete(f);
  }
  emit(k, event = {}) {
    const ev = {
      key: "",
      defaultPrevented: false,
      preventDefault() {
        this.defaultPrevented = true;
      },
      ...event,
    };
    for (const f of [...(this.listeners.get(k) || [])]) f(ev);
    return ev;
  }
  append(...nodes) {
    for (const node of nodes) node.parentNode = this;
    this.children.push(...nodes);
  }
  closest(selector) {
    const key = selector.slice(1, -1);
    return this.getAttribute(key) !== null
      ? this
      : this.parentNode?.closest(selector) || null;
  }
  focus() {
    this.ownerDocument.activeElement = this;
  }
  querySelectorAll(s) {
    const all = this.children.flatMap((n) => [n, ...n.querySelectorAll("*")]);
    if (s === "*") return all;
    const match = s.match(/^\[([^=\]]+)(?:=([^\]]+))?\]$/);
    if (!match) return [];
    return all.filter((n) =>
      match[2]
        ? n.getAttribute(match[1]) === match[2]
        : n.getAttribute(match[1]) !== null,
    );
  }
}

function makeDoc() {
  const doc = new FakeNode(null, "document");
  doc.ownerDocument = doc;
  doc.activeElement = null;
  return doc;
}

function makeStorage() {
  const map = new Map();
  return {
    getItem: (k) => map.get(k) ?? null,
    setItem: (k, v) => map.set(k, v),
    removeItem: (k) => map.delete(k),
    map,
  };
}

describe("webx.tabs", () => {
  test("createTabs handles role=tab aria-selected and arrow/Home/End navigation", () => {
    const doc = makeDoc();
    const root = new FakeNode(doc);
    const tabs = ["a", "b", "c"].map((id) => {
      const btn = new FakeNode(doc, "button");
      btn.setAttribute("role", "tab");
      btn.setAttribute("data-webx-tab", id);
      const panel = new FakeNode(doc, "section");
      panel.setAttribute("data-webx-panel", id);
      root.append(btn, panel);
      return { btn, panel, id };
    });

    const activated = [];
    const ctrl = createTabs({
      root,
      onActivate: (id) => activated.push(id),
    });
    ctrl.activate("a");
    assert.strictEqual(tabs[0].btn.getAttribute("aria-selected"), "true");
    assert.strictEqual(tabs[1].btn.getAttribute("aria-selected"), "false");
    assert.strictEqual(tabs[0].panel.hidden, false);
    assert.strictEqual(tabs[1].panel.hidden, true);

    tabs[0].btn.emit("keydown", { key: "ArrowRight" });
    assert.strictEqual(doc.activeElement, tabs[1].btn);
    assert.strictEqual(tabs[1].btn.getAttribute("aria-selected"), "true");

    tabs[1].btn.emit("keydown", { key: "End" });
    assert.strictEqual(doc.activeElement, tabs[2].btn);
    assert.strictEqual(tabs[2].btn.getAttribute("aria-selected"), "true");

    tabs[2].btn.emit("keydown", { key: "ArrowRight" });
    assert.strictEqual(doc.activeElement, tabs[0].btn);

    tabs[0].btn.emit("keydown", { key: "ArrowLeft" });
    assert.strictEqual(doc.activeElement, tabs[2].btn);

    tabs[2].btn.emit("keydown", { key: "Home" });
    assert.strictEqual(doc.activeElement, tabs[0].btn);

    // Composing events should be ignored.
    tabs[0].btn.emit("keydown", { key: "ArrowRight", isComposing: true });
    assert.strictEqual(doc.activeElement, tabs[0].btn);

    ctrl.destroy();
  });

  test("createTabs syncs URL query param and supports onUrlSync", () => {
    const doc = makeDoc();
    const root = new FakeNode(doc);
    const a = new FakeNode(doc, "a");
    a.setAttribute("data-webx-tab", "dc");
    root.append(a);

    const historyCalls = [];
    const syncCalls = [];
    const ctrl = createTabs({
      root,
      urlParam: "view",
      location: { pathname: "/agenda/", search: "?span=week", hash: "" },
      history: {
        replaceState(_s, _t, url) {
          historyCalls.push(url);
        },
      },
      onUrlSync: (id) => syncCalls.push(id),
    });

    ctrl.activate("dc");
    assert.deepStrictEqual(syncCalls, ["dc"]);
    assert.deepStrictEqual(historyCalls, ["/agenda/?span=week&view=dc"]);

    ctrl.activate("dc", { skipUrl: true });
    assert.deepStrictEqual(syncCalls, ["dc"]);
    assert.strictEqual(historyCalls.length, 1);
    ctrl.destroy();
  });

  test("createViewTabStore seeds defaults, pins/unpins/reorders/opens/closes and persists", () => {
    const localStorage = makeStorage();
    const opts = {
      window: { localStorage },
      storageKey: "agenda:tabs",
      defaults: ["a", "dc", "dt", "dq"],
      validKeys: ["a", "t", "m", "s", "dc", "dt", "dq", "invalid"],
    };

    const store = createViewTabStore(opts);
    assert.deepStrictEqual(store.getPinned(), ["a", "dc", "dt", "dq"]);
    assert.deepStrictEqual(store.getOpen(), []);
    assert.strictEqual(store.isPinned("dc"), true);

    store.ensureOpen("m");
    store.ensureOpen("nope");
    assert.deepStrictEqual(store.getOpen(), ["m"]);
    assert.deepStrictEqual(store.list().tabs, ["a", "dc", "dt", "dq", "m"]);

    store.pin("m");
    assert.deepStrictEqual(store.getPinned(), ["a", "dc", "dt", "dq", "m"]);
    assert.deepStrictEqual(store.getOpen(), []);

    store.reorder("m", "dc");
    assert.deepStrictEqual(store.getPinned(), ["a", "m", "dc", "dt", "dq"]);

    store.unpin("dt");
    assert.deepStrictEqual(store.getPinned(), ["a", "m", "dc", "dq"]);

    store.togglePin("s");
    assert.strictEqual(store.isPinned("s"), true);
    store.togglePin("s");
    assert.strictEqual(store.isPinned("s"), false);

    store.ensureOpen("t");
    store.close("t");
    assert.deepStrictEqual(store.getOpen(), []);

    // Rehydrates from storage and drops invalid keys.
    const reloaded = createViewTabStore({
      ...opts,
      validKeys: ["a", "m", "dc"],
    });
    assert.deepStrictEqual(reloaded.getPinned(), ["a", "m", "dc"]);

    reloaded.reset();
    assert.deepStrictEqual(reloaded.getPinned(), ["a", "dc"]);
  });

  test("createViewTabStore degrades gracefully without localStorage or with bad JSON", () => {
    const throwing = createViewTabStore({
      window: {
        get localStorage() {
          throw new Error("blocked");
        },
      },
      defaults: ["a", "t"],
    });
    assert.deepStrictEqual(throwing.getPinned(), ["a", "t"]);
    throwing.pin("m");
    assert.deepStrictEqual(throwing.getPinned(), ["a", "t", "m"]);

    const corruptStorage = makeStorage();
    corruptStorage.setItem("bad", "{not json");
    const corrupt = createViewTabStore({
      window: { localStorage: corruptStorage },
      storageKey: "bad",
      defaults: ["a"],
    });
    assert.deepStrictEqual(corrupt.getPinned(), ["a"]);
  });
});
