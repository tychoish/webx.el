import assert from "node:assert/strict";
import { describe, test } from "node:test";
import { bindToggleGroup, copyText, el, element, showToast } from "../../assets/dist/dom.mjs";

function makeFakeNode(tag, attrs = {}) {
  const attrMap = { ...attrs };
  const listeners = {};
  return {
    tagName: tag,
    className: "",
    textContent: "__unset__",
    getAttribute(k) {
      return attrMap[k] ?? null;
    },
    setAttribute(k, v) {
      attrMap[k] = v;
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

function makeFakeDoc() {
  return {
    createElement(tag) {
      return makeFakeNode(tag);
    },
  };
}

describe("webx.dom", () => {
  test("el and element avoid rendering null/undefined as text", () => {
    const doc = makeFakeDoc();
    const undefNode = el(doc, "span", "cls", undefined);
    assert.strictEqual(undefNode.className, "cls");
    assert.strictEqual(undefNode.textContent, "__unset__");

    const nullNode = el(doc, "span", null, null);
    assert.strictEqual(nullNode.className, "");
    assert.strictEqual(nullNode.textContent, "__unset__");

    const emptyNode = el(doc, "span", "cls", "");
    assert.strictEqual(emptyNode.textContent, "");

    const zeroNode = element(doc, "span", 0);
    assert.strictEqual(zeroNode.textContent, 0);

    const textNode = element(doc, "p", "hello");
    assert.strictEqual(textNode.textContent, "hello");

    const plain = element(doc, "div", undefined);
    assert.strictEqual(plain.textContent, "__unset__");
  });

  test("bindToggleGroup updates aria-pressed, aria-checked, and cleans up", () => {
    const btnA = makeFakeNode("button", { "data-filter": "open" });
    const btnB = makeFakeNode("button", { "data-filter": "all" });
    const changes = [];

    const destroy = bindToggleGroup(
      [btnA, btnB],
      "data-filter",
      (val, node) => changes.push([val, node]),
      { ariaChecked: true },
    );

    btnA.click();
    assert.strictEqual(btnA.getAttribute("aria-pressed"), "true");
    assert.strictEqual(btnA.getAttribute("aria-checked"), "true");
    assert.strictEqual(btnB.getAttribute("aria-pressed"), "false");
    assert.strictEqual(btnB.getAttribute("aria-checked"), "false");
    assert.deepStrictEqual(changes, [["open", btnA]]);

    btnB.click();
    assert.strictEqual(btnA.getAttribute("aria-pressed"), "false");
    assert.strictEqual(btnB.getAttribute("aria-pressed"), "true");
    assert.strictEqual(changes.length, 2);

    destroy();
    btnA.click();
    assert.strictEqual(changes.length, 2);
    assert.strictEqual(btnB.getAttribute("aria-pressed"), "true");
  });

  test("bindToggleGroup supports allowDeselect restoring defaultValue", () => {
    const btnAll = makeFakeNode("button", { "data-filter": "all", "aria-pressed": "true" });
    const btnTodo = makeFakeNode("button", { "data-filter": "todo", "aria-pressed": "false" });
    const changes = [];
    bindToggleGroup(
      [btnAll, btnTodo],
      "data-filter",
      (val) => changes.push(val),
      { allowDeselect: true, defaultValue: "all" },
    );

    btnTodo.click();
    assert.deepStrictEqual(changes, ["todo"]);
    assert.strictEqual(btnTodo.getAttribute("aria-pressed"), "true");
    assert.strictEqual(btnAll.getAttribute("aria-pressed"), "false");

    btnTodo.click();
    assert.deepStrictEqual(changes, ["todo", "all"]);
    assert.strictEqual(btnTodo.getAttribute("aria-pressed"), "false");
    assert.strictEqual(btnAll.getAttribute("aria-pressed"), "true");

    btnAll.click();
    assert.deepStrictEqual(changes, ["todo", "all", "all"]);
    assert.strictEqual(btnAll.getAttribute("aria-pressed"), "true");
  });

  test("showToast creates accessible toast region and dismisses", () => {
    const nodesById = {};
    const bodyChildren = [];
    const makeRichNode = (tag) => {
      const node = makeFakeNode(tag);
      node.children = [];
      node.appendChild = (child) => {
        node.children.push(child);
        if (child.getAttribute("id")) nodesById[child.getAttribute("id")] = child;
      };
      node.remove = () => {
        node.removed = true;
      };
      return node;
    };
    const doc = {
      body: {
        appendChild(child) {
          bodyChildren.push(child);
          if (child.getAttribute("id")) nodesById[child.getAttribute("id")] = child;
        },
      },
      getElementById(id) {
        return nodesById[id] || null;
      },
      createElement: makeRichNode,
    };
    const t = showToast(doc, "Agenda cancelled", { kind: "error" });
    assert.strictEqual(bodyChildren.length, 1);
    assert.strictEqual(t.element.getAttribute("role"), "alert");
    assert.strictEqual(t.element.getAttribute("data-kind"), "error");
    assert.strictEqual(t.element.children[0].textContent, "Agenda cancelled");
    t.element.children[1].click();
    assert.strictEqual(t.element.removed, true);
  });

  test("copyText uses clipboard API and falls back to execCommand", async () => {
    let wrote = null;
    const clipDoc = {
      defaultView: {
        navigator: {
          clipboard: {
            writeText: async (text) => {
              wrote = text;
            },
          },
        },
      },
    };
    await copyText(clipDoc, "https://example.test/note");
    assert.strictEqual(wrote, "https://example.test/note");

    let appended = null;
    let removed = false;
    let execCmd = null;
    const makeFallbackDoc = (execOk, clipboard) => ({
      defaultView: { navigator: clipboard ? { clipboard } : {} },
      body: {
        append(node) {
          appended = node;
        },
      },
      createElement(tag) {
        const node = makeFakeNode(tag);
        node.style = {};
        node.select = () => {};
        node.remove = () => {
          removed = true;
        };
        return node;
      },
      execCommand(cmd) {
        execCmd = cmd;
        return execOk;
      },
    });

    await copyText(makeFallbackDoc(true, null), "fallback-1");
    assert.strictEqual(appended.value, "fallback-1");
    assert.strictEqual(execCmd, "copy");
    assert.strictEqual(removed, true);

    removed = false;
    const rejectingClip = {
      writeText: async () => {
        throw new Error("denied");
      },
    };
    await copyText(makeFallbackDoc(true, rejectingClip), "fallback-2");
    assert.strictEqual(appended.value, "fallback-2");
    assert.strictEqual(removed, true);

    await assert.rejects(
      () => copyText(makeFallbackDoc(false, null), "nope"),
      /Copy command failed/,
    );
  });
});
