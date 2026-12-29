import { describe, expect, test } from "bun:test";
import { createShellState, detectSlashPrefix, mountShell } from "../../assets/dist/shell.mjs";

describe("webx.shell", () => {
  test("detectSlashPrefix matches active command tokens only", () => {
    expect(detectSlashPrefix("/tar")).toBe("/tar");
    expect(detectSlashPrefix("/")).toBe("/");
    expect(detectSlashPrefix("/target foo")).toBeNull();
    expect(detectSlashPrefix("plain text")).toBeNull();
  });

  test("tracks transcript, prompt/status, history, and frames", () => {
    const state = createShellState("s1");
    expect(state.getSession()).toBe("s1");
    state.appendEntry({ kind: "output", text: "hi", prompt: "cap> ", status: "busy" });
    expect(state.getPrompt()).toBe("cap> ");
    expect(state.getStatus()).toBe("busy");
    expect(state.getTranscript().length).toBe(1);

    state.recordHistory("first");
    state.recordHistory("second");
    expect(state.prevHistory()).toBe("second");
    expect(state.prevHistory()).toBe("first");
    expect(state.nextHistory()).toBe("second");
    expect(state.nextHistory()).toBe("");

    expect(state.buildSubmitFrame("ping")).toEqual({
      type: "shell:submit",
      session: "s1",
      input: "ping",
    });
    expect(state.buildCompleteFrame("/t")).toEqual({
      type: "shell:complete",
      id: 1,
      session: "s1",
      prefix: "/t",
    });
    expect(state.buildSwitchFrame("s2")).toEqual({
      type: "shell:switch",
      session: "s2",
    });
    expect(state.buildCreateFrame("Inbox")).toEqual({
      type: "shell:create",
      title: "Inbox",
    });
    expect(state.buildSessionsFrame()).toEqual({
      type: "shell:sessions",
    });

    state.replaceTranscript([]);
    expect(state.getTranscript()).toEqual([]);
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
      expect(rows.length).toBe(2);
      expect(rows[0].className).toBe("webx-shell-line webx-shell-output");
      expect(rows[1].className).toBe("webx-shell-line webx-shell-error");
      expect(transcriptEl.scrollTop).toBe(48);

      api.clearTranscript();
      expect(transcriptEl.textContent).toBe("");
    } finally {
      globalThis.document = origDoc;
    }
  });
});
