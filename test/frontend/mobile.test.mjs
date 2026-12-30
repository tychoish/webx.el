import assert from "node:assert/strict";
import { describe, test } from "node:test";
import {
  initDisplayMenu,
  initMobileShell,
  installKeyboardInset,
  isMobileViewport,
  selectTabState,
  setTheme,
} from "../../assets/dist/mobile.mjs";

function makeEl(attrs = {}) {
  const map = { ...attrs };
  const listeners = {};
  const styleProps = {};
  return {
    hidden: false,
    style: {
      setProperty(k, v) {
        styleProps[k] = v;
      },
      _props: styleProps,
    },
    getAttribute(k) {
      return map[k] ?? null;
    },
    setAttribute(k, v) {
      map[k] = v;
    },
    removeAttribute(k) {
      delete map[k];
    },
    addEventListener(ev, fn) {
      (listeners[ev] ||= []).push(fn);
    },
    removeEventListener(ev, fn) {
      if (!listeners[ev]) return;
      listeners[ev] = listeners[ev].filter((h) => h !== fn);
    },
    click() {
      for (const fn of [...(listeners.click || [])]) fn();
    },
  };
}

describe("webx.mobile", () => {
  test("viewport, tab state, and theme attribute helpers", () => {
    assert.strictEqual(isMobileViewport(390, 768), true);
    assert.strictEqual(isMobileViewport(1024, 768), false);
    assert.deepStrictEqual(
      selectTabState([{ id: "a" }, { id: "b" }], "b"),
      [
        { id: "a", active: false },
        { id: "b", active: true },
      ],
    );

    const root = makeEl();
    setTheme("dark", root);
    assert.strictEqual(root.getAttribute("data-theme"), "dark");
    setTheme("auto", root);
    assert.strictEqual(root.getAttribute("data-theme"), null);
  });

  test("initMobileShell switches tabs, toggles drawer, and updates kb inset", () => {
    const tabA = makeEl({ "data-webx-tab": "a" });
    const tabB = makeEl({ "data-webx-tab": "b" });
    const panelA = makeEl({ "data-webx-panel": "a" });
    const panelB = makeEl({ "data-webx-panel": "b" });
    const drawer = makeEl({ "data-webx-drawer": "nav", "data-open": "false" });
    const docEl = makeEl();
    const doc = {
      documentElement: docEl,
      querySelectorAll(sel) {
        if (sel === "[data-webx-tab]") return [tabA, tabB];
        if (sel === "[data-webx-panel]") return [panelA, panelB];
        return [];
      },
      querySelector(sel) {
        return sel.includes("nav") ? drawer : null;
      },
    };
    const win = {
      innerHeight: 800,
      visualViewport: {
        height: 500,
        offsetTop: 0,
        addEventListener() {},
      },
    };

    const api = initMobileShell({ document: doc, window: win });
    assert.strictEqual(docEl.style._props["--webx-kb-inset"], "300px");

    tabB.click();
    assert.strictEqual(tabB.getAttribute("aria-current"), "page");
    assert.strictEqual(tabA.getAttribute("aria-current"), null);
    assert.strictEqual(panelA.hidden, true);
    assert.strictEqual(panelB.hidden, false);

    assert.strictEqual(api.toggleDrawer("nav"), true);
    assert.strictEqual(drawer.getAttribute("data-open"), "true");
    assert.strictEqual(api.toggleDrawer("nav", false), false);
    assert.strictEqual(drawer.getAttribute("data-open"), "false");
  });

  test("installKeyboardInset updates CSS var and removes listeners on destroy", () => {
    const docEl = makeEl();
    const doc = { documentElement: docEl };
    const vvListeners = {};
    const vv = {
      height: 600,
      offsetTop: 0,
      addEventListener(ev, fn) {
        (vvListeners[ev] ||= []).push(fn);
      },
      removeEventListener(ev, fn) {
        vvListeners[ev] = (vvListeners[ev] || []).filter((h) => h !== fn);
      },
    };
    const win = { innerHeight: 800, visualViewport: vv };

    const destroy = installKeyboardInset(win, doc);
    assert.strictEqual(docEl.style._props["--webx-kb-inset"], "200px");
    assert.strictEqual(vvListeners.resize.length, 1);
    assert.strictEqual(vvListeners.scroll.length, 1);

    vv.height = 500;
    vv.offsetTop = 50;
    vvListeners.resize[0]();
    assert.strictEqual(docEl.style._props["--webx-kb-inset"], "250px");

    destroy();
    assert.strictEqual(vvListeners.resize.length, 0);
    assert.strictEqual(vvListeners.scroll.length, 0);
  });

  test("initMobileShell supports keepPanelsVisible, onActivate, and destroy", () => {
    const tabA = makeEl({ "data-webx-tab": "a" });
    const tabB = makeEl({ "data-webx-tab": "b" });
    const panelA = makeEl({ "data-webx-panel": "a" });
    const panelB = makeEl({ "data-webx-panel": "b" });
    const docEl = makeEl();
    const vvListeners = {};
    const vv = {
      height: 800,
      offsetTop: 0,
      addEventListener(ev, fn) {
        (vvListeners[ev] ||= []).push(fn);
      },
      removeEventListener(ev, fn) {
        vvListeners[ev] = (vvListeners[ev] || []).filter((h) => h !== fn);
      },
    };
    const doc = {
      documentElement: docEl,
      querySelectorAll(sel) {
        if (sel === "[data-webx-tab]") return [tabA, tabB];
        if (sel === "[data-webx-panel]") return [panelA, panelB];
        return [];
      },
      querySelector() {
        return null;
      },
    };
    const win = { innerHeight: 800, visualViewport: vv };
    const activated = [];

    const api = initMobileShell({
      document: doc,
      window: win,
      keepPanelsVisible: true,
      onActivate(id) {
        activated.push(id);
      },
    });

    tabB.click();
    assert.strictEqual(panelA.hidden, false);
    assert.strictEqual(panelB.hidden, false);
    assert.deepStrictEqual(activated, ["b"]);

    api.destroy();
    tabA.click();
    assert.deepStrictEqual(activated, ["b"]);
    assert.strictEqual(vvListeners.resize.length, 0);
    assert.strictEqual(vvListeners.scroll.length, 0);
  });

  test("initDisplayMenu supports extraRoot, custom restore, and onChange", () => {
    const root = makeEl({ "data-controls-display": "icons" });
    const docEl = makeEl();
    const menu = makeEl();
    menu.open = false;
    menu.contains = () => true;
    const darkBtn = makeEl({ "data-webx-theme-choice": "dark" });
    const lightBtn = makeEl({ "data-webx-theme-choice": "light" });
    const iconsBtn = makeEl({ "data-webx-controls-choice": "icons" });
    const bothBtn = makeEl({ "data-webx-controls-choice": "both" });
    const changes = [];
    const doc = {
      documentElement: docEl,
      querySelector(sel) {
        return sel === ".webx-display-menu" ? menu : null;
      },
      querySelectorAll(sel) {
        if (sel === "[data-webx-theme-choice]") return [lightBtn, darkBtn];
        if (sel === "[data-webx-controls-choice]") return [iconsBtn, bothBtn];
        return [];
      },
      addEventListener() {},
    };
    initDisplayMenu({
      document: doc,
      window: {},
      root,
      extraRoot: docEl,
      menu,
      restore: (attr) => (attr === "data-theme" ? "dark" : null),
      onChange: (attr, val) => changes.push([attr, val]),
    });
    assert.strictEqual(root.getAttribute("data-theme"), "dark");
    assert.strictEqual(docEl.getAttribute("data-theme"), "dark");
    assert.strictEqual(darkBtn.getAttribute("aria-checked"), "true");
    assert.strictEqual(root.getAttribute("data-controls-display"), "icons");
    assert.strictEqual(iconsBtn.getAttribute("aria-checked"), "true");
    bothBtn.click();
    assert.deepStrictEqual(changes, [["data-controls-display", "both"]]);
    assert.strictEqual(bothBtn.getAttribute("aria-checked"), "true");
  });
});
