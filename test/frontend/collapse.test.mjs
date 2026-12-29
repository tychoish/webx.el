import { describe, expect, test } from "bun:test";
import {
  createCollapseStore,
  cycleNextState,
  cycleStateMeta,
  effectiveCycleState,
} from "../../assets/dist/collapse.mjs";

function makeMemoryStorage() {
  const data = new Map();
  return {
    getItem(k) {
      return data.has(k) ? data.get(k) : null;
    },
    setItem(k, v) {
      data.set(k, v);
    },
  };
}

describe("webx.collapse", () => {
  test("persists toggles, bulk operations, and depth collapse", () => {
    const storage = makeMemoryStorage();
    const store = createCollapseStore({ key: "k1", storage });

    expect(store.isOpen("a", true)).toBe(true);
    expect(store.toggle("a", true)).toBe(false);
    expect(store.isOpen("a", true)).toBe(false);

    store.expandAll(["a", "b"]);
    expect(store.isOpen("b", false)).toBe(true);

    store.collapseAll(["a", "b"]);
    expect(store.isOpen("a", true)).toBe(false);

    store.collapseToDepth(
      [
        { id: "root", depth: 0 },
        { id: "child", depth: 1 },
        { id: "deep", depth: 2 },
      ],
      2,
    );
    expect(store.isOpen("root", false)).toBe(true);
    expect(store.isOpen("child", false)).toBe(true);
    expect(store.isOpen("deep", true)).toBe(false);

    const reloaded = createCollapseStore({ key: "k1", storage });
    expect(reloaded.isOpen("root", false)).toBe(true);
    expect(reloaded.isOpen("deep", true)).toBe(false);
    expect(reloaded.snapshot().child).toBe(true);
  });

  test("computes cycle transitions, effective state, and metadata", () => {
    expect(cycleNextState("collapsed", 0)).toBe("expanded");
    expect(cycleNextState("expanded", 0)).toBe("collapsed");
    expect(cycleNextState("collapsed", 2)).toBe("children");
    expect(cycleNextState("children", 2)).toBe("expanded");
    expect(cycleNextState("expanded", 2)).toBe("collapsed");

    const entries = [
      { id: "r1", depth: 0 },
      { id: "c1", depth: 1 },
    ];
    expect(effectiveCycleState([], () => true)).toBe("collapsed");
    expect(effectiveCycleState(entries, () => false)).toBe("collapsed");
    expect(effectiveCycleState(entries, () => true)).toBe("expanded");
    expect(effectiveCycleState(entries, (_id, depth) => depth === 0)).toBe("children");
    expect(effectiveCycleState(entries, (_id, depth) => depth === 1)).toBe("mixed");

    expect(cycleStateMeta("collapsed", 2).next).toBe("children");
    expect(cycleStateMeta("collapsed", 0).next).toBe("expanded");
    expect(cycleStateMeta("children", 2).label).toBe("Level 1");
    expect(cycleStateMeta("expanded", 2).icon).toBe("−");
    expect(cycleStateMeta("mixed", 2).label).toBe("Mixed");
  });
});
