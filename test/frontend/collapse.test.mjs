import assert from "node:assert/strict";
import { describe, test } from "node:test";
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

    assert.strictEqual(store.isOpen("a", true), true);
    assert.strictEqual(store.toggle("a", true), false);
    assert.strictEqual(store.isOpen("a", true), false);

    store.expandAll(["a", "b"]);
    assert.strictEqual(store.isOpen("b", false), true);

    store.collapseAll(["a", "b"]);
    assert.strictEqual(store.isOpen("a", true), false);

    store.collapseToDepth(
      [
        { id: "root", depth: 0 },
        { id: "child", depth: 1 },
        { id: "deep", depth: 2 },
      ],
      2,
    );
    assert.strictEqual(store.isOpen("root", false), true);
    assert.strictEqual(store.isOpen("child", false), true);
    assert.strictEqual(store.isOpen("deep", true), false);

    const reloaded = createCollapseStore({ key: "k1", storage });
    assert.strictEqual(reloaded.isOpen("root", false), true);
    assert.strictEqual(reloaded.isOpen("deep", true), false);
    assert.strictEqual(reloaded.snapshot().child, true);
  });

  test("computes cycle transitions, effective state, and metadata", () => {
    assert.strictEqual(cycleNextState("collapsed", 0), "expanded");
    assert.strictEqual(cycleNextState("expanded", 0), "collapsed");
    assert.strictEqual(cycleNextState("collapsed", 2), "children");
    assert.strictEqual(cycleNextState("children", 2), "expanded");
    assert.strictEqual(cycleNextState("expanded", 2), "collapsed");

    const entries = [
      { id: "r1", depth: 0 },
      { id: "c1", depth: 1 },
    ];
    assert.strictEqual(effectiveCycleState([], () => true), "collapsed");
    assert.strictEqual(effectiveCycleState(entries, () => false), "collapsed");
    assert.strictEqual(effectiveCycleState(entries, () => true), "expanded");
    assert.strictEqual(effectiveCycleState(entries, (_id, depth) => depth === 0), "children");
    assert.strictEqual(effectiveCycleState(entries, (_id, depth) => depth === 1), "mixed");

    assert.strictEqual(cycleStateMeta("collapsed", 2).next, "children");
    assert.strictEqual(cycleStateMeta("collapsed", 0).next, "expanded");
    assert.strictEqual(cycleStateMeta("children", 2).label, "Level 1");
    assert.strictEqual(cycleStateMeta("expanded", 2).icon, "−");
    assert.strictEqual(cycleStateMeta("mixed", 2).label, "Mixed");
  });
});
