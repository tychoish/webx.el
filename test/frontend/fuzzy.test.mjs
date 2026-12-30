import assert from "node:assert/strict";
import { describe, test } from "node:test";
import { fuzzyFilter, fuzzyScore } from "../../assets/dist/fuzzy.mjs";

describe("webx.fuzzy", () => {
  test("scores empty query, non-match, and boundary preference", () => {
    assert.strictEqual(fuzzyScore("", "alpha").matched, true);
    assert.strictEqual(fuzzyScore("zzz", "alpha").matched, false);
    assert.strictEqual(fuzzyScore("xyz", "ab").matched, false);

    const exact = fuzzyScore("web", "web-server");
    const boundary = fuzzyScore("ws", "web-server");
    const middle = fuzzyScore("ws", "blowfish");
    assert.strictEqual(exact.matched, true);
    assert.strictEqual(boundary.matched, true);
    assert.strictEqual(middle.matched, true);
    assert.ok(boundary.score > middle.score);
    assert.deepStrictEqual(boundary.indices, [0, 4]);
  });

  test("filters and sorts descending by score", () => {
    const items = [
      { name: "x_alpha_note" },
      { name: "alpha-note" },
      { name: "unrelated" },
    ];
    const results = fuzzyFilter("an", items, (it) => it.name);
    assert.deepStrictEqual(results.map((r) => r.item.name), [
      "alpha-note",
      "x_alpha_note",
    ]);
  });
});
