import { describe, expect, test } from "bun:test";
import {
  initMobileShell,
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
    click() {
      for (const fn of listeners.click || []) fn();
    },
  };
}

describe("webx.mobile", () => {
  test("viewport, tab state, and theme attribute helpers", () => {
    expect(isMobileViewport(390, 768)).toBe(true);
    expect(isMobileViewport(1024, 768)).toBe(false);
    expect(
      selectTabState([{ id: "a" }, { id: "b" }], "b"),
    ).toEqual([
      { id: "a", active: false },
      { id: "b", active: true },
    ]);

    const root = makeEl();
    setTheme("dark", root);
    expect(root.getAttribute("data-theme")).toBe("dark");
    setTheme("auto", root);
    expect(root.getAttribute("data-theme")).toBeNull();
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
    expect(docEl.style._props["--webx-kb-inset"]).toBe("300px");

    tabB.click();
    expect(tabB.getAttribute("aria-current")).toBe("page");
    expect(tabA.getAttribute("aria-current")).toBeNull();
    expect(panelA.hidden).toBe(true);
    expect(panelB.hidden).toBe(false);

    expect(api.toggleDrawer("nav")).toBe(true);
    expect(drawer.getAttribute("data-open")).toBe("true");
    expect(api.toggleDrawer("nav", false)).toBe(false);
    expect(drawer.getAttribute("data-open")).toBe("false");
  });
});
