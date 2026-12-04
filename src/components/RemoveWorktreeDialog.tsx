import { onMount, Show } from "solid-js";
import { answerRemove, removeQuestion } from "../state/worktrees";
import { BackIcon, TrashIcon } from "./icons";

const plural = (count: number, word: string) => `${count} ${word}${count === 1 ? "" : "s"}`;

/**
 * Removing a worktree from the repository menu: its folder is deleted, its
 * branch and commits stay. With uncommitted changes, which go with it, the
 * Remove button is red.
 */
export function RemoveWorktreeDialog() {
  const asked = () => removeQuestion()!;
  const what = () => asked().entry.branch ?? `the detached ${asked().entry.head.slice(0, 7)}`;
  let keep: HTMLButtonElement | undefined;
  onMount(() => keep?.focus());
  return (
    <div
      class="modal-backdrop"
      data-tauri-drag-region="false"
      onPointerDown={(event) => event.target === event.currentTarget && void answerRemove(false)}
      onKeyDown={(event) => event.key === "Escape" && void answerRemove(false)}
    >
      <div class="modal complete-dialog checkout-dialog" role="alertdialog" aria-label="Remove worktree">
        <h2>
          <TrashIcon class={asked().files > 0 ? "danger-icon" : undefined} />
          <Show when={asked().files > 0} fallback={<>Remove the worktree of {what()}?</>}>
            Remove the worktree and {plural(asked().files, "uncommitted change")}?
          </Show>
        </h2>
        <p>
          <Show
            when={!asked().entry.missing}
            fallback={
              <>
                The folder <span class="checkout-folder">{asked().entry.path}</span> is gone already; git forgets the
                worktree.
              </>
            }
          >
            The folder <span class="checkout-folder">{asked().entry.path}</span> is deleted (
            <code class="checkout-code">git worktree remove</code>).
          </Show>{" "}
          <Show when={asked().entry.branch} fallback={<>Its commit stays in the repository.</>}>
            The branch {asked().entry.branch} and its commits stay, to check out again.
          </Show>
        </p>
        <Show when={asked().files > 0}>
          <p>
            Its {plural(asked().files, "uncommitted change")}
            <Show when={(asked().untracked ?? 0) > 0}>, {plural(asked().untracked!, "new file")} included,</Show> are
            thrown away with it. Git keeps no copy: this cannot be undone.
          </p>
        </Show>
        <div class="committed-choices">
          <button ref={keep} class="committed-choice" onClick={() => void answerRemove(false)}>
            <BackIcon />
            <span>
              Keep the worktree
              <small>Nothing is removed</small>
            </span>
          </button>
          <button
            class="committed-choice"
            classList={{ danger: asked().files > 0 }}
            onClick={() => void answerRemove(true)}
          >
            <TrashIcon />
            <span>
              {asked().files > 0 ? "Remove the worktree and its changes" : "Remove the worktree"}
              <small>{asked().files > 0 ? "The changes are gone for good" : `Deletes ${asked().entry.path}`}</small>
            </span>
          </button>
        </div>
      </div>
    </div>
  );
}
