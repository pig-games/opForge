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

test("batch preview applies all checked edits in one transaction", async () => {
  const before = " EVEN ; 🦀\r\n DCB.B 2,1";
  const edits = [
    { range: { start: { line: 0, character: 1 }, end: { line: 0, character: 5 } }, newText },
    { range: { start: { line: 1, character: 1 }, end: { line: 1, character: 10 } }, newText: ".fill byte, 2, 1" },
  ];
  const after = " " + newText + " ; 🦀\r\n .fill byte, 2, 1";
  const proposal = { before, after, edit: { documentChanges: [{ textDocument, edits }] } };
  const lines = before.split("\r\n");
  const events = [];
  let transactions = 0;
  const document = { ...textDocument, lineCount: 2, getText: () => before,
    lineAt: n => ({ text: lines[n] }), offsetAt: p => p.line === 0 ? p.character : lines[0].length + 2 + p.character };
  const editor = { document, edit: async callback => {
    transactions++; callback({ replace: (range, value) => events.push([range.positions, value]) }); return true;
  }};
  const api = { Position: class { constructor(line, character) { Object.assign(this, { line, character }); } },
    Range: class { constructor(...positions) { this.positions = positions; } },
    window: { activeTextEditor: editor, showInformationMessage: async () => "Apply",
      showWarningMessage: message => { throw new Error(message); } }};
  await previewStatementExpansion(api, { textDocument, wholeFile: true }, async () => proposal);
  assert.equal(transactions, 1);
  assert.deepEqual(events, [[[0,1,0,5], newText], [[1,1,1,10], ".fill byte, 2, 1"]]);
});

async function reviewRows(count, choice, mutate = false) {
  const lines = ["; 🦀 banner", ...Array.from({ length: count }, (_, n) => "\tXREF _Vec" + n),
    "    jsr _Vec0(a6)", "; end"];
  const before = lines.join("\r\n");
  const after = before.replace(/XREF (_Vec\d+)/g, ".extern $1, allow_absolute");
  const edits = lines.slice(1, count + 1).map((text, i) => ({
    range: { start: { line: i + 1, character: 1 }, end: { line: i + 1, character: text.length } },
    newText: ".extern _Vec" + i + ", allow_absolute",
  }));
  const proposal = { before, after, edit: { documentChanges: [{ textDocument, edits }] } };
  const doc = { ...textDocument, fileName: "/tmp/vectors.s", lineCount: lines.length,
    getText: () => before, lineAt: n => ({ text: lines[n] }),
    offsetAt: p => lines.slice(0, p.line).join("\r\n").length + 2 + p.character };
  const result = { changes: [], warnings: [], closed: false, disposed: false };
  const editor = { document: doc, edit: async callback => {
    callback({ replace: (_, text) => result.changes.push(text) }); return true;
  }};
  let provider;
  const tabs = [];
  class Diff { constructor(modified) { this.modified = modified; } }
  const api = {
    Range: class {}, Position: class { constructor(line, character) { Object.assign(this, { line, character }); } },
    Uri: { from: value => value }, TabInputTextDiff: Diff,
    workspace: { registerTextDocumentContentProvider(_, value) {
      provider = value; return { dispose() { result.disposed = true; } };
    } },
    commands: { executeCommand: async (name, left, right) => {
      assert.equal(name, "vscode.diff");
      assert.equal(provider.provideTextDocumentContent(left), before);
      assert.equal(provider.provideTextDocumentContent(right), after);
      tabs.push({ input: new Diff(right), isActive: true });
    } },
    window: { activeTextEditor: editor, showTextDocument: async () => editor,
      tabGroups: { all: [{ tabs }], close: async () => { result.closed = true; },
        onDidChangeTabs: () => ({ dispose() {} }) },
      showInformationMessage: async (_, options) => {
        result.detail = options.detail;
        if (mutate) { doc.version++; }
        return choice;
      },
      showWarningMessage: msg => result.warnings.push(msg) },
  };
  await previewStatementExpansion(api, { textDocument, wholeFile: true }, async () => proposal);
  return result;
}

test("four edits show only the affected rows in a CRLF buffer", async () => {
  const r = await reviewRows(4, "Apply");
  assert.doesNotMatch(r.detail, /banner|jsr|; end/);
  assert.equal(r.detail.match(/XREF/g).length, 4);
  assert.equal(r.detail.match(/\.extern/g).length, 4);
  assert.equal(r.changes.length, 4);
  assert.deepEqual(r.warnings, []);
});

test("large diffs are scrollable and dispose both snapshots on Apply or Cancel", async () => {
  for (const choice of ["Apply", "Cancel"]) {
    const r = await reviewRows(12, choice);
    assert.deepEqual(r.warnings, []);
    assert.equal(r.detail, undefined);
    assert.ok(r.closed && r.disposed);
    assert.equal(r.changes.length, choice === "Apply" ? 12 : 0);
  }
});

test("a stale diff cannot edit the document", async () => {
  const r = await reviewRows(12, "Apply", true);
  assert.equal(r.warnings.length, 1);
  assert.equal(r.changes.length, 0);
  assert.ok(r.closed && r.disposed);
});
