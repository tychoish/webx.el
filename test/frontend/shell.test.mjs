import assert from "node:assert/strict";
import { describe, test } from "node:test";
import { createShellState, detectSlashPrefix, mountShell } from "../../assets/dist/shell.mjs";

describe("webx.shell", () => {
  test("detectSlashPrefix matches active command tokens only", () => {
    assert.strictEqual(detectSlashPrefix("/tar"), "/tar");
    assert.strictEqual(detectSlashPrefix("/"), "/");
    assert.strictEqual(detectSlashPrefix("/target foo"), null);
    assert.strictEqual(detectSlashPrefix("plain text"), null);
  });

  test("tracks transcript, prompt/status, history, and frames", () => {
    const state = createShellState("s1");
    assert.strictEqual(state.getSession(), "s1");
    state.appendEntry({ kind: "output", text: "hi", prompt: "cap> ", status: "busy" });
    assert.strictEqual(state.getPrompt(), "cap> ");
    assert.strictEqual(state.getStatus(), "busy");
    assert.strictEqual(state.getTranscript().length, 1);

    state.recordHistory("first");
    state.recordHistory("second");
    assert.strictEqual(state.prevHistory(), "second");
    assert.strictEqual(state.prevHistory(), "first");
    assert.strictEqual(state.nextHistory(), "second");
    assert.strictEqual(state.nextHistory(), "");

    assert.deepStrictEqual(state.buildSubmitFrame("ping"), {
      type: "shell:submit",
      session: "s1",
      input: "ping",
    });
    assert.deepStrictEqual(state.buildCompleteFrame("/t"), {
      type: "shell:complete",
      id: 1,
      session: "s1",
      prefix: "/t",
    });
    assert.deepStrictEqual(state.buildSwitchFrame("s2"), {
      type: "shell:switch",
      session: "s2",
    });
    assert.deepStrictEqual(state.buildCreateFrame("Inbox"), {
      type: "shell:create",
      title: "Inbox",
    });
    assert.deepStrictEqual(state.buildSessionsFrame(), {
      type: "shell:sessions",
    });

    state.replaceTranscript([]);
    assert.deepStrictEqual(state.getTranscript(), []);
  });

  test("mountShell auto-scrolls renderEntry and clears transcript", () => {
    const origDoc = globalThis.document;
    const rows = [];
    const transcriptEl = {
      textContent: "old",
      scrollTop: 0,
      scrollHeight: 0,
      appendChild(node) {
        rows.push(node);
        this.scrollHeight = rows.length * 24;
      },
    };
    const formEl = {
      querySelector() {
        return null;
      },
      addEventListener() {},
    };
    const wsClient = { send() {} };
    const state = createShellState("s1");

    globalThis.document = {
      createElement(tag) {
        return { tagName: tag, className: "", textContent: "" };
      },
    };
    try {
      const api = mountShell(formEl, transcriptEl, wsClient, state);
      api.renderEntry({ kind: "output", text: "first" });
      api.renderEntry({ kind: "error", text: "oops" });
      assert.strictEqual(rows.length, 2);
      assert.strictEqual(rows[0].className, "webx-shell-line webx-shell-output");
      assert.strictEqual(rows[1].className, "webx-shell-line webx-shell-error");
      assert.strictEqual(transcriptEl.scrollTop, 48);

      api.clearTranscript();
      assert.strictEqual(transcriptEl.textContent, "");
    } finally {
      globalThis.document = origDoc;
    }
  });
});
