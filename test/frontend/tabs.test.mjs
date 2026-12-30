import { describe, expect, test } from "bun:test";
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
    expect(tabs[0].btn.getAttribute("aria-selected")).toBe("true");
    expect(tabs[1].btn.getAttribute("aria-selected")).toBe("false");
    expect(tabs[0].panel.hidden).toBe(false);
    expect(tabs[1].panel.hidden).toBe(true);

    tabs[0].btn.emit("keydown", { key: "ArrowRight" });
    expect(doc.activeElement).toBe(tabs[1].btn);
    expect(tabs[1].btn.getAttribute("aria-selected")).toBe("true");

    tabs[1].btn.emit("keydown", { key: "End" });
    expect(doc.activeElement).toBe(tabs[2].btn);
    expect(tabs[2].btn.getAttribute("aria-selected")).toBe("true");

    tabs[2].btn.emit("keydown", { key: "ArrowRight" });
    expect(doc.activeElement).toBe(tabs[0].btn);

    tabs[0].btn.emit("keydown", { key: "ArrowLeft" });
    expect(doc.activeElement).toBe(tabs[2].btn);

    tabs[2].btn.emit("keydown", { key: "Home" });
    expect(doc.activeElement).toBe(tabs[0].btn);

    // Composing events should be ignored.
    tabs[0].btn.emit("keydown", { key: "ArrowRight", isComposing: true });
    expect(doc.activeElement).toBe(tabs[0].btn);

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
    expect(syncCalls).toEqual(["dc"]);
    expect(historyCalls).toEqual(["/agenda/?span=week&view=dc"]);

    ctrl.activate("dc", { skipUrl: true });
    expect(syncCalls).toEqual(["dc"]);
    expect(historyCalls).toHaveLength(1);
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
    expect(store.getPinned()).toEqual(["a", "dc", "dt", "dq"]);
    expect(store.getOpen()).toEqual([]);
    expect(store.isPinned("dc")).toBe(true);

    store.ensureOpen("m");
    store.ensureOpen("nope");
    expect(store.getOpen()).toEqual(["m"]);
    expect(store.list().tabs).toEqual(["a", "dc", "dt", "dq", "m"]);

    store.pin("m");
    expect(store.getPinned()).toEqual(["a", "dc", "dt", "dq", "m"]);
    expect(store.getOpen()).toEqual([]);

    store.reorder("m", "dc");
    expect(store.getPinned()).toEqual(["a", "m", "dc", "dt", "dq"]);

    store.unpin("dt");
    expect(store.getPinned()).toEqual(["a", "m", "dc", "dq"]);

    store.togglePin("s");
    expect(store.isPinned("s")).toBe(true);
    store.togglePin("s");
    expect(store.isPinned("s")).toBe(false);

    store.ensureOpen("t");
    store.close("t");
    expect(store.getOpen()).toEqual([]);

    // Rehydrates from storage and drops invalid keys.
    const reloaded = createViewTabStore({
      ...opts,
      validKeys: ["a", "m", "dc"],
    });
    expect(reloaded.getPinned()).toEqual(["a", "m", "dc"]);

    reloaded.reset();
    expect(reloaded.getPinned()).toEqual(["a", "dc"]);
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
    expect(throwing.getPinned()).toEqual(["a", "t"]);
    throwing.pin("m");
    expect(throwing.getPinned()).toEqual(["a", "t", "m"]);

    const corruptStorage = makeStorage();
    corruptStorage.setItem("bad", "{not json");
    const corrupt = createViewTabStore({
      window: { localStorage: corruptStorage },
      storageKey: "bad",
      defaults: ["a"],
    });
    expect(corrupt.getPinned()).toEqual(["a"]);
  });
});
