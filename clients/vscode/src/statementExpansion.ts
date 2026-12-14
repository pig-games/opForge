// SPDX-License-Identifier: GPL-3.0-or-later
import { randomUUID } from "node:crypto";
import { basename } from "node:path";
import { isDeepStrictEqual } from "node:util";
import type * as vscode from "vscode";
import type { TextEdit, VersionedTextDocumentIdentifier } from "vscode-languageclient/node";

export interface ExpansionRequest {
  textDocument: VersionedTextDocumentIdentifier;
  line?: number;
  range?: { start: { line: number; character: number }; end: { line: number; character: number } };
  wholeFile?: boolean;
}

interface Preview {
  before: string;
  after: string;
  edit: {
    documentChanges: [{ textDocument: VersionedTextDocumentIdentifier; edits: TextEdit[] }];
  };
}

type Response = Preview | { disabled: { reason: string } };

// Keep the modal small even on macOS, where its detail cannot scroll.
// Crop only unchanged outer text. Never truncate a replacement or its guard.
function compactDetail(preview: Preview, edits: (TextEdit & { start: number; end: number })[], batch: boolean) {
  let { before, after } = preview;
  if (batch) {
    const first = edits[0], last = edits[edits.length - 1];
    if (last.range.end.line - first.range.start.line >= 5) { return; }
    const start = first.start - first.range.start.character;
    const newline = before.indexOf("\n", last.end);
    const suffix = newline < 0 ? 0 : before.length - newline;
    before = before.slice(start, before.length - suffix).replace(/\r$/, "");
    after = after.slice(start, after.length - suffix).replace(/\r$/, "");
  }
  const lines = (before + "\n" + after).split(/\r?\n/);
  if (lines.length > 10 || lines.some(line => line.replace(/\t/g, "    ").length > 68)) {
    return;
  }
  return "Before\n" + before + "\n\nAfter\n" + after;
}

// Each review owns two immutable snapshots. No source path is opened for
// writing and no request can replace the content of an earlier preview.
async function reviewDiff(api: typeof vscode, doc: vscode.TextDocument, preview: Preview, count: number) {
  const scheme = "opforge-expansion-" + randomUUID();
  const snapshot = (side: string) => api.Uri.from({ scheme, path: "/" + side + "/" + basename(doc.fileName) });
  const left = snapshot("before"), right = snapshot("after");
  const provider = api.workspace.registerTextDocumentContentProvider(scheme, {
    provideTextDocumentContent: uri => uri.path === left.path ? preview.before : preview.after,
  });
  const tabs = api.window.tabGroups;
  const findTab = () => tabs.all.flatMap(group => group.tabs).find(tab =>
    tab.input instanceof api.TabInputTextDiff && tab.input.modified.scheme === scheme);
  let listener: vscode.Disposable | undefined;
  try {
    await api.commands.executeCommand("vscode.diff", left, right,
      basename(doc.fileName) + " — Expand statements", { preview: false });
    const closed = new Promise<undefined>(resolve => {
      listener = tabs.onDidChangeTabs(event => {
        if (event.closed.some(tab => tab.input instanceof api.TabInputTextDiff &&
            tab.input.modified.scheme === scheme)) { resolve(undefined); }
      });
    });
    const choice = await Promise.race([closed, api.window.showInformationMessage(
      "Apply " + count + (count === 1 ? " expansion" : " expansions") + " to " + basename(doc.fileName) + "?",
      "Apply", "Cancel",
    )]);
    return choice === "Apply" && findTab()?.isActive === true;
  } finally {
    listener?.dispose();
    const tab = findTab();
    if (tab) { await tabs.close(tab, true); }
    provider.dispose();
  }
}

export async function previewStatementExpansion(
  api: typeof vscode,
  request: ExpansionRequest,
  fetchPreview: () => Promise<Response>,
): Promise<void> {
  let editor = api.window.activeTextEditor;
  const stale = "Statement or document changed. Request a new preview.";
  if (!editor || !request?.textDocument) {
    return;
  }
  const doc = editor.document;
  const { uri, version } = request.textDocument;
  const current = () =>
    editor === api.window.activeTextEditor && !doc.isClosed &&
    doc.uri.toString() === uri && doc.version === version;

  try {
    if (!current()) {
      throw new Error(stale);
    }
    const preview = await fetchPreview();
    if ("disabled" in preview) {
      throw new Error(preview.disabled.reason);
    }
    const [change] = preview.edit.documentChanges;
    const batch = request.wholeFile === true || request.range !== undefined;
    const before = batch ? doc.getText() : doc.lineAt(request.line!).text;
    const offset = (position: { line: number; character: number }) => {
      if (!Number.isInteger(position.line) || !Number.isInteger(position.character) ||
          position.character < 0 || position.line < 0 || position.line >= doc.lineCount ||
          position.character > doc.lineAt(position.line).text.length) {
        throw new Error(stale);
      }
      if (!batch && position.line !== request.line) { throw new Error(stale); }
      return batch ? doc.offsetAt(new api.Position(position.line, position.character)) : position.character;
    };
    const edits = change.edits.map(edit => ({
      ...edit, start: offset(edit.range.start), end: offset(edit.range.end),
    })).sort((a, b) => a.start - b.start);
    let updated = before;
    for (let index = edits.length - 1; index >= 0; index--) {
      const edit = edits[index];
      if (edit.end < edit.start || edit.end > before.length ||
          (index > 0 && edits[index - 1].end > edit.start)) { throw new Error(stale); }
      updated = updated.slice(0, edit.start) + edit.newText + updated.slice(edit.end);
    }
    if (!current() || preview.edit.documentChanges.length !== 1 || edits.length === 0 ||
        change.textDocument.uri !== uri || change.textDocument.version !== version ||
        before !== preview.before || updated !== preview.after) { throw new Error(stale); }
    const detail = compactDetail(preview, edits, batch);
    if (detail !== undefined) {
      const choice = await api.window.showInformationMessage(
        edits.length === 1 ? "Expand statement in place?" : "Expand statements in place?",
        { modal: true, detail }, "Apply",
      );
      if (choice !== "Apply") { return; }
    } else {
      const viewColumn = editor.viewColumn;
      if (!await reviewDiff(api, doc, preview, edits.length)) { return; }
      if (doc.isClosed || doc.version !== version) { throw new Error(stale); }
      editor = await api.window.showTextDocument(doc, { viewColumn });
    }
    // A module or project setting can change without advancing this buffer.
    if (!current()) {
      throw new Error(stale);
    }
    const refreshed = await fetchPreview();
    if (!current() || !isDeepStrictEqual(preview, refreshed)) {
      throw new Error(stale);
    }
    if (!await editor.edit(builder => {
      for (const edit of edits) {
        const { start, end } = edit.range;
        builder.replace(new api.Range(start.line, start.character, end.line, end.character), edit.newText);
      }
    })) {
      throw new Error(stale);
    }
  } catch (error) {
    void api.window.showWarningMessage(error instanceof Error ? error.message : String(error));
  }
}
