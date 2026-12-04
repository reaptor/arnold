/**
 * The worktrees of the open repository, for the repository menu: every
 * checkout `git worktree list` knows, switched to by opening it, and linked
 * ones removed (`git worktree remove`) once the user confirms; with
 * uncommitted changes the confirmation says they are thrown away.
 */

import { createSignal } from "solid-js";
import * as ipc from "../ipc/commands";
import type { WorktreeEntry } from "../ipc/commands";
import { setState, state } from "./review";

const [worktrees, setWorktrees] = createSignal<WorktreeEntry[]>([]);
export { worktrees };

const samePath = (a: string, b: string) => a.replace(/[\\/]+$/, "") === b.replace(/[\\/]+$/, "");

/** Reads the open repository's worktrees again. */
export async function loadWorktrees() {
  const repo = state.repo;
  if (!repo) return setWorktrees([]);
  try {
    const listed = await ipc.listWorktrees(repo.root);
    if (state.repo === repo) setWorktrees(listed);
  } catch (error) {
    setState("error", String(error));
  }
}

/** The open folder. */
export const isOpen = (entry: WorktreeEntry) => !!state.repo && samePath(entry.path, state.repo.root);

/**
 * Why `entry` cannot be removed, or null when it can: the main checkout,
 * the open folder, a locked one, or one Arnold is working in (Commit mode's
 * checkout, the compared branch's, the pull request's).
 */
export function cannotRemove(entry: WorktreeEntry): string | null {
  if (entry.main) return "The main checkout cannot be removed";
  if (isOpen(entry)) return "The open folder cannot be removed";
  if (entry.locked) return "Locked: git worktree unlock first";
  const used = [state.source === "commit" ? state.checkout : null, state.comparison?.checkout, state.prWorktree?.path];
  if (used.some((path) => path && samePath(path, entry.path))) return "In use: pick another branch or checkout first";
  return null;
}

/** The worktree the Remove worktree dialog asks about, with its uncommitted changes as last read. */
export interface RemoveQuestion {
  entry: WorktreeEntry;
  files: number;
  untracked: number | null;
}

const [removeQuestion, setRemoveQuestion] = createSignal<RemoveQuestion | null>(null);
/** Set while the Remove worktree dialog is open. */
export { removeQuestion };

/** Asks before removing `entry`. */
export function askRemove(entry: WorktreeEntry) {
  if (cannotRemove(entry)) return;
  setRemoveQuestion({ entry, files: entry.changes, untracked: null });
}

/** The answer to the Remove worktree dialog. */
export async function answerRemove(remove: boolean) {
  const asked = removeQuestion();
  const repo = state.repo;
  if (!asked || !repo) return setRemoveQuestion(null);
  if (!remove) return setRemoveQuestion(null);
  try {
    // Uncommitted changes are thrown away only when the dialog said so.
    const result = await ipc.removeWorktree(repo.root, asked.entry.path, asked.files > 0);
    if (result.kind === "changes") {
      // Changed since the list was read: asked again, with the changes.
      setRemoveQuestion({ ...asked, files: result.files, untracked: result.untracked });
      return;
    }
    setRemoveQuestion(null);
  } catch (error) {
    setRemoveQuestion(null);
    setState("error", String(error));
  }
  await loadWorktrees();
}
