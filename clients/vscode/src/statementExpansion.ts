// SPDX-License-Identifier: GPL-3.0-or-later
import { isDeepStrictEqual } from "node:util";
import type * as vscode from "vscode";
import type { TextEdit, VersionedTextDocumentIdentifier } from "vscode-languageclient/node";

export interface ExpansionRequest {
  textDocument: VersionedTextDocumentIdentifier;
  line: number;
}

interface Preview {
  before: string;
  after: string;
  edit: {
    documentChanges: [{ textDocument: VersionedTextDocumentIdentifier; edits: [TextEdit] }];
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
    const [{ range: { start, end }, newText }] = change.edits;
    const line = request.line;
    const updated = preview.before.slice(0, start.character) + newText + preview.before.slice(end.character);
    if (
      !current() ||
      preview.edit.documentChanges.length !== 1 || change.edits.length !== 1 ||
      change.textDocument.uri !== uri || change.textDocument.version !== version ||
      start.line !== line || end.line !== line ||
      start.character < 0 || end.character < start.character || end.character > preview.before.length ||
      doc.lineAt(line).text !== preview.before || updated !== preview.after
    ) {
      throw new Error(stale);
    }
    const choice = await api.window.showInformationMessage(
      "Expand statement in place?",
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
    const range = new api.Range(line, start.character, line, end.character);
    if (!await editor.edit(builder => builder.replace(range, newText))) {
      throw new Error(stale);
    }
  } catch (error) {
    void api.window.showWarningMessage(error instanceof Error ? error.message : String(error));
  }
}
