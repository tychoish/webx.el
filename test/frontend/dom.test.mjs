import { describe, expect, test } from "bun:test";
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
    expect(undefNode.className).toBe("cls");
    expect(undefNode.textContent).toBe("__unset__");

    const nullNode = el(doc, "span", null, null);
    expect(nullNode.className).toBe("");
    expect(nullNode.textContent).toBe("__unset__");

    const emptyNode = el(doc, "span", "cls", "");
    expect(emptyNode.textContent).toBe("");

    const zeroNode = element(doc, "span", 0);
    expect(zeroNode.textContent).toBe(0);

    const textNode = element(doc, "p", "hello");
    expect(textNode.textContent).toBe("hello");

    const plain = element(doc, "div", undefined);
    expect(plain.textContent).toBe("__unset__");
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
    expect(btnA.getAttribute("aria-pressed")).toBe("true");
    expect(btnA.getAttribute("aria-checked")).toBe("true");
    expect(btnB.getAttribute("aria-pressed")).toBe("false");
    expect(btnB.getAttribute("aria-checked")).toBe("false");
    expect(changes).toEqual([["open", btnA]]);

    btnB.click();
    expect(btnA.getAttribute("aria-pressed")).toBe("false");
    expect(btnB.getAttribute("aria-pressed")).toBe("true");
    expect(changes.length).toBe(2);

    destroy();
    btnA.click();
    expect(changes.length).toBe(2);
    expect(btnB.getAttribute("aria-pressed")).toBe("true");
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
    expect(changes).toEqual(["todo"]);
    expect(btnTodo.getAttribute("aria-pressed")).toBe("true");
    expect(btnAll.getAttribute("aria-pressed")).toBe("false");

    btnTodo.click();
    expect(changes).toEqual(["todo", "all"]);
    expect(btnTodo.getAttribute("aria-pressed")).toBe("false");
    expect(btnAll.getAttribute("aria-pressed")).toBe("true");

    btnAll.click();
    expect(changes).toEqual(["todo", "all", "all"]);
    expect(btnAll.getAttribute("aria-pressed")).toBe("true");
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
    expect(bodyChildren.length).toBe(1);
    expect(t.element.getAttribute("role")).toBe("alert");
    expect(t.element.getAttribute("data-kind")).toBe("error");
    expect(t.element.children[0].textContent).toBe("Agenda cancelled");
    t.element.children[1].click();
    expect(t.element.removed).toBe(true);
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
    expect(wrote).toBe("https://example.test/note");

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
    expect(appended.value).toBe("fallback-1");
    expect(execCmd).toBe("copy");
    expect(removed).toBe(true);

    removed = false;
    const rejectingClip = {
      writeText: async () => {
        throw new Error("denied");
      },
    };
    await copyText(makeFallbackDoc(true, rejectingClip), "fallback-2");
    expect(appended.value).toBe("fallback-2");
    expect(removed).toBe(true);

    await expect(copyText(makeFallbackDoc(false, null), "nope")).rejects.toThrow(
      "Copy command failed",
    );
  });
});
