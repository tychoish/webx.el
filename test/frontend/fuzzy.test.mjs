import { describe, expect, test } from "bun:test";
import { fuzzyFilter, fuzzyScore } from "../../assets/dist/fuzzy.mjs";

describe("webx.fuzzy", () => {
  test("scores empty query, non-match, and boundary preference", () => {
    expect(fuzzyScore("", "alpha").matched).toBe(true);
    expect(fuzzyScore("zzz", "alpha").matched).toBe(false);
    expect(fuzzyScore("xyz", "ab").matched).toBe(false);

    const exact = fuzzyScore("web", "web-server");
    const boundary = fuzzyScore("ws", "web-server");
    const middle = fuzzyScore("ws", "blowfish");
    expect(exact.matched).toBe(true);
    expect(boundary.matched).toBe(true);
    expect(middle.matched).toBe(true);
    expect(boundary.score).toBeGreaterThan(middle.score);
    expect(boundary.indices).toEqual([0, 4]);
  });

  test("filters and sorts descending by score", () => {
    const items = [
      { name: "x_alpha_note" },
      { name: "alpha-note" },
      { name: "unrelated" },
    ];
    const results = fuzzyFilter("an", items, (it) => it.name);
    expect(results.map((r) => r.item.name)).toEqual([
      "alpha-note",
      "x_alpha_note",
    ]);
  });
});
