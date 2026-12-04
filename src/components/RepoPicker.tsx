import { createMemo, createSignal, For, onCleanup, Show } from "solid-js";
import { showDashboard } from "../state/dashboard";
import { favorites, folderName, isFavorite, sortFavorites, toggleFavorite } from "../state/favorites";
import { chooseRepo, openRepoAt, state } from "../state/review";
import { askRemove, cannotRemove, isOpen, loadWorktrees, worktrees } from "../state/worktrees";
import type { WorktreeEntry } from "../ipc/commands";
import { ChevronDownIcon, TrashIcon, WorktreeIcon } from "./icons";

const parentPath = (path: string) => path.replace(/[\\/]+$/, "").replace(/[\\/][^\\/]*$/, "");

const worktreeName = (entry: WorktreeEntry) => entry.branch ?? `detached at ${entry.head.slice(0, 7) || "no commit"}`;

/**
 * The repository button: starred repositories, starring the open one, the
 * open repository's worktrees (to switch to or remove), and "Open repository…".
 */
export function RepoPicker() {
  const [open, setOpen] = createSignal(false);
  const [active, setActive] = createSignal(0);
  let root!: HTMLDivElement;
  let popup!: HTMLDivElement;

  const starred = createMemo(() => sortFavorites(favorites()));
  // Only a repository with linked worktrees lists them.
  const trees = createMemo(() => (state.repo && worktrees().length > 1 ? worktrees() : []));
  // Keyboard-reachable rows: each favorite, each worktree, then "Open repository…".
  const openRow = () => starred().length + trees().length;
  const rowCount = () => openRow() + 1;

  const close = () => setOpen(false);
  const toggle = () => {
    // With nothing to pick from, the menu would only hold "Open repository…".
    if (!state.repo && starred().length === 0) return void chooseRepo();
    setOpen(!open());
    setActive(Math.max(starred().indexOf(state.repo?.root ?? ""), 0));
    if (open()) {
      void loadWorktrees();
      queueMicrotask(() => popup.focus());
    }
  };
  const choose = (index: number) => {
    close();
    // Picking a repository (the open one too) leaves the dashboard for it.
    showDashboard(false);
    const tree = trees()[index - starred().length];
    if (tree) {
      // Switching worktree: it opens as the repository folder.
      if (!isOpen(tree) && !tree.missing) void openRepoAt(tree.path);
      return;
    }
    const path = starred()[index];
    if (path === undefined) void chooseRepo();
    else if (path !== state.repo?.root) void openRepoAt(path);
  };

  const remove = (entry: WorktreeEntry | undefined) => {
    if (!entry || cannotRemove(entry)) return;
    close();
    askRemove(entry);
  };

  const onOutside = (event: PointerEvent) => {
    if (!root.contains(event.target as Node)) close();
  };
  document.addEventListener("pointerdown", onOutside);
  onCleanup(() => document.removeEventListener("pointerdown", onOutside));

  const onKeyDown = (event: KeyboardEvent) => {
    if (event.key === "Escape") close();
    else if (event.key === "Enter") choose(active());
    else if (event.key === "Delete") remove(trees()[active() - starred().length]);
    else if (event.key === "ArrowDown") setActive(Math.min(active() + 1, rowCount() - 1));
    else if (event.key === "ArrowUp") setActive(Math.max(active() - 1, 0));
    else return;
    event.preventDefault();
  };

  return (
    <div class="picker" ref={root}>
      <button class="picker-button" onClick={toggle} title={state.repo?.root ?? "Open a git repository"}>
        <Show when={state.repo} fallback={<span class="picker-value">Open repository…</span>}>
          {(repo) => (
            <>
              <span class="picker-value">{folderName(repo().root)}</span>
              <Show when={isFavorite(repo().root)}>
                <span class="star on" title="In favorites">★</span>
              </Show>
            </>
          )}
        </Show>
        <ChevronDownIcon />
      </button>
      <Show when={open()}>
        <div class="picker-popup repo-popup" ref={popup} data-tauri-drag-region="false" tabIndex={-1} onKeyDown={onKeyDown}>
          <Show when={state.repo}>
            {(repo) => (
              <button class="repo-star-current" onClick={() => toggleFavorite(repo().root)}>
                <span class="star" classList={{ on: isFavorite(repo().root) }}>
                  {isFavorite(repo().root) ? "★" : "☆"}
                </span>
                {isFavorite(repo().root) ? "Remove from favorites" : "Add to favorites"}
              </button>
            )}
          </Show>
          <div class="picker-heading">Favorites</div>
          <ul class="picker-list">
            <For each={starred()} fallback={<li class="picker-empty">Star a repository to keep it here.</li>}>
              {(path, index) => (
                <li
                  classList={{ active: index() === active(), current: path === state.repo?.root }}
                  title={path}
                  onPointerEnter={() => setActive(index())}
                  onClick={() => choose(index())}
                >
                  <span class="picker-name">
                    {folderName(path)}
                    <span class="repo-path">{parentPath(path)}</span>
                  </span>
                  <button
                    class="star on"
                    title="Remove from favorites"
                    onClick={(event) => {
                      event.stopPropagation();
                      toggleFavorite(path);
                      setActive(Math.min(active(), rowCount() - 1));
                    }}
                  >
                    ★
                  </button>
                </li>
              )}
            </For>
          </ul>
          <Show when={trees().length > 0}>
            <div class="picker-heading">Worktrees</div>
            <ul class="picker-list worktree-list">
              <For each={trees()}>
                {(entry, index) => {
                  const row = () => starred().length + index();
                  return (
                    <li
                      classList={{ active: row() === active(), current: isOpen(entry), missing: entry.missing }}
                      title={entry.missing ? `${entry.path} (folder missing)` : entry.path}
                      onPointerEnter={() => setActive(row())}
                      onClick={() => choose(row())}
                    >
                      <WorktreeIcon />
                      <span class="picker-name">
                        {worktreeName(entry)}
                        <span class="repo-path">{entry.main ? "main checkout" : folderName(entry.path)}</span>
                      </span>
                      <Show when={entry.changes > 0}>
                        <span class="worktree-changes" title={`${entry.changes} uncommitted`}>
                          ● {entry.changes}
                        </span>
                      </Show>
                      <Show when={entry.locked}>
                        <span class="worktree-tag">locked</span>
                      </Show>
                      <Show when={entry.missing}>
                        <span class="worktree-tag">missing</span>
                      </Show>
                      <Show when={!entry.main && !isOpen(entry)}>
                        <button
                          class="worktree-remove"
                          title={cannotRemove(entry) ?? "Remove worktree (Delete)"}
                          disabled={cannotRemove(entry) !== null}
                          onClick={(event) => {
                            event.stopPropagation();
                            remove(entry);
                          }}
                        >
                          <TrashIcon />
                        </button>
                      </Show>
                    </li>
                  );
                }}
              </For>
            </ul>
          </Show>
          <ul class="picker-list repo-actions">
            <li
              classList={{ active: active() === openRow() }}
              onPointerEnter={() => setActive(openRow())}
              onClick={() => choose(openRow())}
            >
              <span class="picker-name">Open repository…</span>
            </li>
          </ul>
        </div>
      </Show>
    </div>
  );
}
