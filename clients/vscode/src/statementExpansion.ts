// SPDX-License-Identifier: GPL-3.0-or-later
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

export async function previewStatementExpansion(
  api: typeof vscode,
  request: ExpansionRequest,
  fetchPreview: () => Promise<Response>,
): Promise<void> {
  const editor = api.window.activeTextEditor;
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
    const choice = await api.window.showInformationMessage(
      batch ? "Expand statements in place?" : "Expand statement in place?",
      { modal: true, detail: "Before\n" + preview.before + "\n\nAfter\n" + preview.after },
      "Apply",
    );
    if (choice !== "Apply") {
      return;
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
