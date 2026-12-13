// SPDX-License-Identifier: GPL-3.0-or-later
const test = require("node:test");
const assert = require("node:assert/strict");
const { previewStatementExpansion } = require("../out/statementExpansion");

const textDocument = { uri: "file:///main.s", version: 3 };
const request = { textDocument, line: 2 };
const range = { start: { line: 2, character: 1 }, end: { line: 2, character: 5 } };
const newText = ".fill byte, $ & 1, 0";
const preview = {
  before: " EVEN ; 🦀",
  after: " " + newText + " ; 🦀",
  edit: { documentChanges: [{ textDocument, edits: [{ range, newText }] }] },
};

async function run(choice, refreshed = preview, initial = preview) {
  const events = [];
  const document = { ...textDocument, lineAt: () => ({ text: initial.before }) };
  const editor = {
    document,
    edit: async callback => {
      callback({ replace: (target, text) => events.push([target.positions, text]) });
      return true;
    },
  };
  const api = {
    Range: class { constructor(...positions) { this.positions = positions; } },
    window: {
      activeTextEditor: editor,
      showInformationMessage: async (_, options, button) => {
        events.push([options, button]);
        return choice(document);
      },
      showWarningMessage: () => events.push("warning"),
    },
  };
  let reads = 0;
  await previewStatementExpansion(api, request, async () => ++reads === 1 ? initial : refreshed);
  assert.deepEqual(events.shift(), [
    { modal: true, detail: "Before\n" + initial.before + "\n\nAfter\n" + initial.after },
    "Apply",
  ]);
  return { reads, events };
}

test("dismissing the preview leaves the document alone", async () => {
  assert.deepEqual(await run(() => undefined), { reads: 1, events: [] });
});

test("Apply rechecks and replaces just the invocation", async () => {
  assert.deepEqual(await run(() => "Apply"), { reads: 2, events: [[[2, 1, 2, 5], newText]] });
});

test("an edit while the dialog is open invalidates the preview", async () => {
  const response = await run(doc => { doc.version++; return "Apply"; });
  assert.deepEqual(response, { reads: 1, events: ["warning"] });
});

test("a changed dependency prevents application", async () => {
  const response = await run(() => "Apply", { disabled: { reason: "Changed module" } });
  assert.deepEqual(response, { reads: 2, events: ["warning"] });
});

test("Apply keeps a guarded block together as one undoable edit", async () => {
  const block = '.if $ & 1\r\n     .error "alignment"\r\n .endif\r\n .word 7';
  const edit = { range: { start: range.start, end: { line: 2, character: 7 } }, newText: block };
  const proposal = {
    before: " DC.W 7 ; 🦀",
    after: " " + block + " ; 🦀",
    edit: { documentChanges: [{ textDocument, edits: [edit] }] },
  };
  const result = await run(() => "Apply", proposal, proposal);
  assert.deepEqual(result, { reads: 2, events: [[[2, 1, 2, 7], block]] });
});
