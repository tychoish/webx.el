import { describe, expect, test } from "bun:test";
import { createShellState, detectSlashPrefix } from "../../assets/dist/shell.mjs";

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

    state.replaceTranscript([]);
    expect(state.getTranscript()).toEqual([]);
  });
});
