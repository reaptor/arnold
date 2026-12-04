import { createSignal, For, onCleanup, onMount, Show } from "solid-js";
import { AiPanel } from "./components/AiPanel";
import { AllFilesView } from "./components/AllFilesView";
import { WorkingFilesView } from "./components/WorkingFilesView";
import { CheckoutDialog } from "./components/CheckoutDialog";
import { RemoveWorktreeDialog } from "./components/RemoveWorktreeDialog";
import { ProtectedBranchDialog, UnformattedDialog } from "./components/CommitPanel";
import { checkoutQuestion } from "./state/checkoutChoice";
import { EditStatus } from "./components/EditStatus";
import { SuggestDialog } from "./components/SuggestDialog";
import { FileDock } from "./components/FileDock";
import { LanguageStatus, TrustDialog } from "./components/LanguageStatus";
import { LicensesDialog } from "./components/LicensesDialog";
import { ProblemsPanel, ProblemsStatus, problemsOpen, toggleProblems } from "./components/ProblemsPanel";
import { ThemeStatus } from "./components/ThemeStatus";
import { UpdateStatus } from "./components/UpdateStatus";
import { activities, followClicks, isBusy } from "./state/activity";
import { startBuild } from "./state/build";
import { PullRequestDashboard } from "./components/PullRequestDashboard";
import { PullRequestOverview } from "./components/PullRequestOverview";
import { NotifyDialog, PullRequestPanel, TokenDialog } from "./components/PullRequestPanel";
import { Toolbar } from "./components/Toolbar";
import { ViewBar } from "./components/ViewBar";
import { WorkingDock } from "./components/WorkingDock";
import { LINE_ACTION_KEYS, type LineAction } from "./editor/diffEditor";
import { startupPath, type WorkingSide } from "./ipc/commands";
import { fileManager, isMac, revealLabel } from "./platform";
import { prs } from "./state/pullRequests";
import { dashboard } from "./state/dashboard";
import { licensesOpen } from "./state/licenses";
import { ai, explainFromMenu, saveWidth as saveAiWidth, setWidth as setAiWidth, toggleOpen as toggleAi } from "./state/ai";
import { startUpdateChecks } from "./state/updates";
import { notifyQuestion, startNotifications } from "./state/prNotifications";
import { removeQuestion } from "./state/worktrees";
import { deletable, type FileAction, filesAction, lineAction, listOf, shownFile } from "./state/commitMode";
import {
  addComment,
  addToGitignore,
  attachEditor,
  collapseUnchangedLines,
  goBack,
  goForward,
  goToDefinition,
  removeUnusedOpensInFile,
  renameSymbol,
  revealInFileManager,
  shownCheckout,
  showQuickFixes,
  openRepoAt,
  overviewShown,
  setState,
  startWatching,
  state,
  stopTracking,
  suggestionPlan,
  undoFileEdits,
  undoLineEdits,
} from "./state/review";

/** Opens or closes the Problems panel: Ctrl+Shift+M, and Cmd+Shift+M on macOS, as in VS Code. */
const isProblemsShortcut = (event: KeyboardEvent) =>
  (event.ctrlKey || (isMac && event.metaKey)) && event.shiftKey && !event.altKey && event.key.toLowerCase() === "m";

/** Builds the solution: Ctrl+Shift+B as in Visual Studio and VS Code, and Cmd+Shift+B on macOS. */
const isBuildShortcut = (event: KeyboardEvent) =>
  (event.ctrlKey || (isMac && event.metaKey)) && event.shiftKey && !event.altKey && event.key.toLowerCase() === "b";

/** "Go back" as editors have it: Ctrl+- on macOS, Alt+Left elsewhere. */
const isBackShortcut = (event: KeyboardEvent) =>
  isMac
    ? event.ctrlKey && !event.metaKey && event.key === "-"
    : event.altKey && !event.ctrlKey && event.key === "ArrowLeft";

/** "Go forward": Ctrl+Shift+- on macOS, Alt+Right elsewhere. */
const isForwardShortcut = (event: KeyboardEvent) =>
  isMac
    ? event.ctrlKey && event.shiftKey && !event.metaKey && (event.key === "_" || event.key === "-")
    : event.altKey && !event.ctrlKey && event.key === "ArrowRight";

/** The back and forward buttons on the side of a mouse. */
const MOUSE_BACK = 3;
const MOUSE_FORWARD = 4;

/** Hides or shows the files dock: Ctrl+B, and on macOS Cmd+B too, as in VS Code. */
const isDockShortcut = (event: KeyboardEvent) =>
  (event.ctrlKey || (isMac && event.metaKey)) &&
  !(event.ctrlKey && event.metaKey) &&
  !event.altKey &&
  !event.shiftKey &&
  event.key.toLowerCase() === "b";

/** Opens or closes the AI panel: Ctrl+Shift+A, and Cmd+Shift+A on macOS. */
const isAiShortcut = (event: KeyboardEvent) =>
  (event.ctrlKey || (isMac && event.metaKey)) && event.shiftKey && !event.altKey && event.key.toLowerCase() === "a";

/**
 * The webview's own context menu (Reload, Inspect, Back...) is not the app's.
 * Text fields keep it, for cut, copy and paste.
 */
function suppressBrowserMenu(event: MouseEvent) {
  const target = event.target;
  const textField =
    (target instanceof HTMLInputElement && !["checkbox", "radio", "button", "submit"].includes(target.type)) ||
    target instanceof HTMLTextAreaElement;
  if (!textField) event.preventDefault();
}

const MIN_DOCK = 160;
const MAX_DOCK = 640;
/** Room the diff keeps when the Problems panel is made taller. */
const MIN_DIFF_HEIGHT = 120;
/** The Problems panel: its header and a line or two. */
const MIN_PROBLEMS_HEIGHT = 80;

/** Reviewing pull requests, and none is picked yet: the main area lists them instead. */
const choosingPullRequest = () => state.repo !== null && state.source === "pullRequest" && state.pullRequest === null;

/** The main area shows a list (the dashboard, or the pull requests to pick from) in place of the files. */
const listShown = () => dashboard.open || choosingPullRequest();

export function App() {
  const [dockWidth, setDockWidth] = createSignal(Number(localStorage.getItem("arnold.dockWidth")) || 280);
  const [dockHidden, setDockHidden] = createSignal(localStorage.getItem("arnold.dockHidden") === "true");
  const toggleDock = () => {
    setDockHidden(!dockHidden());
    localStorage.setItem("arnold.dockHidden", String(dockHidden()));
  };
  let editorHost!: HTMLDivElement;
  let contentColumn!: HTMLDivElement;

  const [problemsHeight, setProblemsHeight] = createSignal(Number(localStorage.getItem("arnold.problemsHeight")) || 180);

  const startProblemsResize = (down: PointerEvent) => {
    const startY = down.clientY;
    const startHeight = problemsHeight();
    const most = Math.max(contentColumn.clientHeight - MIN_DIFF_HEIGHT, MIN_PROBLEMS_HEIGHT);
    const onMove = (move: PointerEvent) =>
      setProblemsHeight(Math.min(Math.max(startHeight - (move.clientY - startY), MIN_PROBLEMS_HEIGHT), most));
    const onUp = () => {
      window.removeEventListener("pointermove", onMove);
      window.removeEventListener("pointerup", onUp);
      localStorage.setItem("arnold.problemsHeight", String(problemsHeight()));
    };
    window.addEventListener("pointermove", onMove);
    window.addEventListener("pointerup", onUp);
    down.preventDefault();
  };

  onMount(() => {
    attachEditor(editorHost);
    void startWatching();
    startUpdateChecks();
    startNotifications();
    void startupPath().then((fromCommandLine) => {
      const path = fromCommandLine ?? localStorage.getItem("arnold.lastRepo");
      if (path) void openRepoAt(path);
    });
  });

  const onKeyDown = (event: KeyboardEvent) => {
    if (event.key === "Escape") {
      setState("menu", null);
    } else if (isBackShortcut(event) && state.backCount > 0) {
      event.preventDefault();
      event.stopPropagation();
      void goBack();
    } else if (isForwardShortcut(event) && state.forwardCount > 0) {
      event.preventDefault();
      event.stopPropagation();
      void goForward();
    } else if (isDockShortcut(event)) {
      event.preventDefault();
      event.stopPropagation();
      toggleDock();
    } else if (isAiShortcut(event)) {
      event.preventDefault();
      event.stopPropagation();
      toggleAi();
    } else if (isProblemsShortcut(event) && state.repo) {
      event.preventDefault();
      event.stopPropagation();
      toggleProblems();
    } else if (isBuildShortcut(event) && state.repo) {
      event.preventDefault();
      event.stopPropagation();
      // The panel lists what the build reports.
      if (state.languageSetup) toggleProblems(true);
      void startBuild();
    }
  };
  const closeMenu = () => setState("menu", null);
  // The webview would otherwise go back in its own history on these buttons.
  const onMouseButton = (event: MouseEvent) => {
    if (event.button !== MOUSE_BACK && event.button !== MOUSE_FORWARD) return;
    event.preventDefault();
    if (event.type !== "mouseup") return;
    if (event.button === MOUSE_BACK) void goBack();
    else void goForward();
  };
  // Capture phase: the editor would otherwise use these shortcuts itself (Ctrl+B moves the cursor on macOS).
  window.addEventListener("keydown", onKeyDown, true);
  window.addEventListener("pointerdown", closeMenu);
  window.addEventListener("mousedown", onMouseButton);
  window.addEventListener("mouseup", onMouseButton);
  window.addEventListener("contextmenu", suppressBrowserMenu);
  const stopFollowingClicks = followClicks();
  onCleanup(() => {
    stopFollowingClicks();
    window.removeEventListener("contextmenu", suppressBrowserMenu);
    window.removeEventListener("keydown", onKeyDown, true);
    window.removeEventListener("pointerdown", closeMenu);
    window.removeEventListener("mousedown", onMouseButton);
    window.removeEventListener("mouseup", onMouseButton);
  });

  const startResize = (down: PointerEvent) => {
    const startX = down.clientX;
    const startWidth = dockWidth();
    const onMove = (move: PointerEvent) =>
      setDockWidth(Math.min(Math.max(startWidth + move.clientX - startX, MIN_DOCK), MAX_DOCK));
    const onUp = () => {
      window.removeEventListener("pointermove", onMove);
      window.removeEventListener("pointerup", onUp);
      localStorage.setItem("arnold.dockWidth", String(dockWidth()));
    };
    window.addEventListener("pointermove", onMove);
    window.addEventListener("pointerup", onUp);
    down.preventDefault();
  };

  const startAiResize = (down: PointerEvent) => {
    const startX = down.clientX;
    const startWidth = ai.width;
    const onMove = (move: PointerEvent) => setAiWidth(startWidth - (move.clientX - startX));
    const onUp = () => {
      window.removeEventListener("pointermove", onMove);
      window.removeEventListener("pointerup", onUp);
      saveAiWidth();
    };
    window.addEventListener("pointermove", onMove);
    window.addEventListener("pointerup", onUp);
    down.preventDefault();
  };

  return (
    <div class="app" classList={{ busy: isBusy() }}>
      <Toolbar />
      <Show when={state.error}>
        <div class="banner error">
          <span>{state.error}</span>
          <button onClick={() => setState("error", null)}>Dismiss</button>
        </div>
      </Show>
      <div class="main">
        <Show when={dashboard.open}>
          <PullRequestDashboard />
        </Show>
        <Show when={!dashboard.open && choosingPullRequest()}>
          <PullRequestPanel />
        </Show>
        <Show when={!listShown()}>
          {/* Hidden rather than removed, so the explorer keeps its open folders and scroll position. */}
          <Show when={state.source === "commit"} fallback={<FileDock width={dockWidth()} hidden={dockHidden()} />}>
            <WorkingDock width={dockWidth()} hidden={dockHidden()} />
          </Show>
          <div class="splitter" classList={{ hidden: dockHidden() }} onPointerDown={startResize} />
        </Show>
        <div class="content-column" classList={{ hidden: listShown() }} ref={contentColumn}>
        <Show when={state.repo && (state.source !== "pullRequest" || state.pullRequest)}>
          <ViewBar />
        </Show>
        {/* The overview covers the files rather than replacing them, which keep their places. */}
        <section class="content" classList={{ overview: overviewShown() }}>
          <Show when={overviewShown()}>
            <PullRequestOverview />
          </Show>
          <div
            class="editor-host diff-host"
            classList={{ hidden: state.view === "all" || state.placeholder !== null }}
            ref={editorHost}
          />
          <Show when={state.view === "file" && state.placeholder}>
            <div class="placeholder">{state.placeholder}</div>
          </Show>
          <Show when={state.view === "all" && state.source !== "commit"}>
            <AllFilesView />
          </Show>
          <Show when={state.view === "all" && state.source === "commit"}>
            <WorkingFilesView />
          </Show>
        </section>
        {/* Under everything else, as Rider's tool windows. */}
        <Show when={problemsOpen() && state.repo}>
          <div class="content-sash" onPointerDown={startProblemsResize} />
          <section class="problems-island" style={{ height: `${problemsHeight()}px` }}>
            <ProblemsPanel />
          </section>
        </Show>
        </div>
        <Show when={ai.open && state.repo && !dashboard.open}>
          <div class="splitter" onPointerDown={startAiResize} />
          <div class="ai-column" style={{ width: `${ai.width}px` }}>
            <AiPanel />
          </div>
        </Show>
      </div>
      <StatusBar />
      <Show when={prs.tokenDialog}>
        <TokenDialog />
      </Show>
      <Show when={state.unformatted}>
        <UnformattedDialog />
      </Show>
      <Show when={state.protectedBranch}>
        <ProtectedBranchDialog />
      </Show>
      <Show when={checkoutQuestion()}>
        <CheckoutDialog />
      </Show>
      <Show when={removeQuestion()}>
        <RemoveWorktreeDialog />
      </Show>
      <Show when={state.languageSetup?.phase === "consent" && !checkoutQuestion()}>
        <TrustDialog />
      </Show>
      <Show when={notifyQuestion()}>
        <NotifyDialog />
      </Show>
      <Show when={licensesOpen()}>
        <LicensesDialog />
      </Show>
      <Show when={suggestionPlan()} keyed>
        {(plan) => <SuggestDialog plan={plan} />}
      </Show>
      <Show when={state.menu}>
        {(menu) => (
          <ul
            class="menu"
            style={{ left: `${menu().x}px`, top: `${menu().y}px` }}
            ref={(list) =>
              // Inside the window, also when opened near its right or bottom edge.
              queueMicrotask(() => {
                const box = list.getBoundingClientRect();
                if (box.right > window.innerWidth - 4) list.style.left = `${Math.max(4, window.innerWidth - box.width - 4)}px`;
                if (box.bottom > window.innerHeight - 4) list.style.top = `${Math.max(4, window.innerHeight - box.height - 4)}px`;
              })
            }
            onPointerDown={(event) => event.stopPropagation()}
          >
            <Show when={menu().explain}>
              {(explain) => (
                <>
                  <Show when={explain().code}>
                    {(label) => (
                      <li onClick={() => explainFromMenu("code")}>
                        <span>{label()}</span>
                      </li>
                    )}
                  </Show>
                  <li onClick={() => explainFromMenu("files")}>
                    <span>{explain().files}</span>
                  </li>
                  <Show when={hasOtherItems(menu())}>
                    <li class="menu-separator" />
                  </Show>
                </>
              )}
            </Show>
            <Show when={!menu().file}>
              <li classList={{ disabled: !menu().definition }} onClick={() => menu().definition && goToDefinition()}>
                <span>Go to definition</span>
                <kbd>F12</kbd>
              </li>
              <Show when={menu().fixes}>
                <li onClick={(event) => showQuickFixes({ x: event.clientX, y: event.clientY })}>
                  <span>Quick fixes…</span>
                  <kbd>{isMac ? "⌥↩" : "Alt+Enter"}</kbd>
                </li>
                <li onClick={() => renameSymbol()}>
                  <span>Rename…</span>
                  <kbd>F2</kbd>
                </li>
                <li
                  classList={{ disabled: !menu().unusedOpens }}
                  title={menu().unusedOpens ? undefined : "The file has no unused opens"}
                  onClick={() => menu().unusedOpens && removeUnusedOpensInFile()}
                >
                  <span>{menu().unusedOpens ? `Remove unused opens (${menu().unusedOpens})` : "Remove unused opens"}</span>
                </li>
              </Show>
              <Show when={menu().unchanged}>
                {(unchanged) => (
                  <>
                    <li class="menu-separator" />
                    <li
                      classList={{ disabled: !unchanged().collapsible }}
                      title={unchanged().collapsible ? undefined : "The unchanged lines are collapsed already"}
                      onClick={() => unchanged().collapsible && collapseUnchangedLines()}
                    >
                      <span>Collapse unchanged lines</span>
                    </li>
                  </>
                )}
              </Show>
            </Show>
            <Show when={menu().undo}>
              {(undo) => (
                <>
                  <Show when={!menu().file}>
                    <li class="menu-separator" />
                    <li
                      classList={{ disabled: !undo().lines }}
                      title={undo().lines ? undefined : "The selected lines have no uncommitted edits"}
                      onClick={() => undo().lines && undoLineEdits()}
                    >
                      <span>Undo edits in selected lines</span>
                    </li>
                  </Show>
                  <li
                    classList={{ disabled: !undo().file }}
                    title={undo().file ? undefined : "The file has no uncommitted edits"}
                    onClick={() => undo().file && void undoFileEdits(undo().path)}
                  >
                    <span>{menu().file ? "Undo edits to file…" : "Undo all edits to file"}</span>
                  </li>
                </>
              )}
            </Show>
            <Show when={menu().lines?.length}>
              <Show when={!menu().file}>
                <li class="menu-separator" />
              </Show>
              <For each={menu().lines}>
                {(action) => (
                  <li onClick={() => runMenuAction(action)}>
                    <span>{actionLabel(action, menu().file ? (menu().files?.length ?? 1) : 0)}</span>
                    <kbd>{menu().editable ? `${isMac ? "⌥" : "Alt+"}${LINE_ACTION_KEYS[action]}` : LINE_ACTION_KEYS[action]}</kbd>
                  </li>
                )}
              </For>
            </Show>
            <Show when={menu().side && menu().files}>
              {(paths) => {
                const onDisk = () => deletable(menuFiles(menu().side!, paths())).length;
                return (
                  <li
                    classList={{ disabled: onDisk() === 0 }}
                    title={onDisk() === 0 ? (paths().length === 1 ? "The file is already deleted" : "The files are already deleted") : "Delete from disk"}
                    onClick={() => onDisk() > 0 && runMenuAction("delete")}
                  >
                    <span>{paths().length === 1 ? "Delete file…" : `Delete ${onDisk() || paths().length} files…`}</span>
                    <kbd>{isMac ? "⌫" : "Del"}</kbd>
                  </li>
                );
              }}
            </Show>
            <Show when={menu().ignore}>
              {(ignore) => (
                <>
                  <Show when={menu().undo || menu().lines?.length}>
                    <li class="menu-separator" />
                  </Show>
                  <li
                    classList={{ disabled: !ignore().checkout }}
                    title={ignore().checkout ? undefined : "Only for a branch checked out on disk: its .gitignore is the one to change"}
                    onClick={() => ignore().checkout && void addToGitignore()}
                  >
                    <span>{ignore().folder ? "Add folder to .gitignore" : "Add to .gitignore"}</span>
                  </li>
                  {/* Not on the untracked files of Unstaged. */}
                  <Show when={ignore().checkout && !menu().side}>
                    <li
                      classList={{ disabled: !ignore().tracked }}
                      title={
                        ignore().tracked === undefined
                          ? "Checking whether git tracks it…"
                          : ignore().tracked
                            ? "Take it out of the repository, keeping it on disk"
                            : ignore().folder
                              ? "Git tracks no file in this folder"
                              : "Git does not track this file"
                      }
                      onClick={() => ignore().tracked && void stopTracking()}
                    >
                      <span>{ignore().folder ? "Stop tracking folder…" : "Stop tracking…"}</span>
                    </li>
                  </Show>
                </>
              )}
            </Show>
            <Show when={menu().comment !== undefined}>
              <li
                classList={{ disabled: !menu().comment }}
                onClick={() => menu().comment && addComment()}
                title={menu().comment ? undefined : "Comments go on the pull request's files, with all of its changes shown"}
              >
                <span>{menu().file ? "Add comment on file" : "Add comment"}</span>
                <Show when={!menu().file}>
                  <kbd>{menu().comment ?? ""}</kbd>
                </Show>
              </li>
            </Show>
            <Show when={revealable(menu())}>
              <Show when={hasActions(menu())}>
                <li class="menu-separator" />
              </Show>
              <li onClick={() => void revealInFileManager(menu().reveal ?? menu().file!)}>
                <span>{revealLabel}</span>
              </li>
            </Show>
          </ul>
        )}
      </Show>
    </div>
  );
}

/** Whether a context menu has items besides "Explain…" and "Reveal in Finder". */
const hasActions = (menu: NonNullable<typeof state.menu>) =>
  !menu.file || !!(menu.undo || menu.lines?.length || (menu.side && menu.files) || menu.ignore || menu.comment !== undefined);

/** Whether a file's or folder's menu has "Reveal in Finder": its files are on disk. */
const revealable = (menu: NonNullable<typeof state.menu>) => !!menu.file && !!shownCheckout();

/** Whether a context menu has items besides "Explain…". */
const hasOtherItems = (menu: NonNullable<typeof state.menu>) => hasActions(menu) || revealable(menu);

const ACTION_LABELS: Record<LineAction, string> = { stage: "Stage", unstage: "Unstage", reset: "Reset" };

/**
 * "Stage selected lines" in an editor's menu, "Stage file" (or "Stage 3
 * files", `files` being how many) in a list's. A reset asks first ("…"),
 * except of unstaged lines: that is an edit, undone like any other.
 */
const actionLabel = (action: LineAction, files: number) =>
  `${ACTION_LABELS[action]} ${files > 1 ? `${files} files` : files ? "file" : "selected lines"}${action === "reset" && (files || state.workSide === "staged") ? "…" : ""}`;

/** The files of a list of the dock a menu was opened on, as the list has them now. */
const menuFiles = (side: WorkingSide, paths: readonly string[]) => {
  const wanted = new Set(paths);
  return listOf(side).filter((file) => wanted.has(file.path));
};

/** A line or file action of a context menu. */
function runMenuAction(action: FileAction) {
  const menu = state.menu;
  setState("menu", null);
  if (!menu) return;
  if (menu.file && menu.side) {
    void filesAction(action, menu.side, menuFiles(menu.side, menu.files ?? [menu.file]));
  } else if (action !== "delete") {
    void lineAction(action);
  }
}

function StatusBar() {
  const totals = () => {
    let added = 0;
    let removed = 0;
    for (const file of state.comparison?.files ?? []) {
      added += file.additions ?? 0;
      removed += file.deletions ?? 0;
    }
    return { added, removed };
  };
  return (
    <footer class="statusbar">
      <Show when={state.source !== "commit"} fallback={<CommitStatus />}>
      <Show when={state.comparison} fallback={<span>{state.busy ? "Loading…" : ""}</span>}>
        {(comparison) => (
          <>
            <span>
              {comparison().files.length} files <span class="added">+{totals().added}</span>{" "}
              <span class="removed">−{totals().removed}</span>
            </span>
            <Show when={state.source === "branches" || (state.source === "pullRequest" && state.pullRequest)}>
              <EditStatus />
            </Show>
            <Show when={state.source === "pullRequest" && state.pullRequest}>
              {(pullRequest) => (
                <span title={pullRequest().url}>
                  Pull request !{pullRequest().id} by {pullRequest().author}
                </span>
              )}
            </Show>
            <Show
              when={comparison().checkout}
              fallback={
                <span title={`Commits only: ${comparison().mergeBase} to ${comparison().headCommit}`}>
                  from {comparison().mergeBase.slice(0, 8)} to {comparison().headCommit.slice(0, 8)}
                </span>
              }
            >
              {(checkout) => (
                <span class="status-path" title={`From ${comparison().mergeBase} to the files of ${checkout()}, uncommitted edits included`}>
                  from {comparison().mergeBase.slice(0, 8)} to <CheckoutLink path={checkout()} />
                </span>
              )}
            </Show>
            <span class="toolbar-space" />
            <Show when={state.notice} fallback={<span class="hint">F12 go to definition · F7 next change · Ctrl+B files</span>}>
              <span class="notice">{state.notice}</span>
            </Show>
            <ProblemsStatus />
            <LanguageStatus />
          </>
        )}
      </Show>
      </Show>
      <ActivityStatus />
      <UpdateStatus />
      <ThemeStatus />
    </footer>
  );
}

/** What the app is busy with, while a slow action runs. */
function ActivityStatus() {
  const label = () => {
    const [latest, ...others] = activities();
    return others.length ? `${latest.label}… (+${others.length})` : `${latest.label}…`;
  };
  return (
    <Show when={isBusy()}>
      <span class="activity-status" role="status" title={activities().map((item) => `${item.label}…`).join("\n")}>
        <span class="spinner" aria-hidden="true" />
        <span class="activity-label">{label()}</span>
      </span>
    </Show>
  );
}

/** A checkout's folder in the status bar: a click opens it in Finder (File Explorer, the file manager). */
function CheckoutLink(props: { path: string }) {
  return (
    <button class="checkout-link" title={`Open ${props.path} in ${fileManager}`} onClick={() => void revealInFileManager()}>
      {props.path}
    </button>
  );
}

/** The status bar in Commit mode: the checkout, how much is uncommitted, what the keys do. */
function CommitStatus() {
  const hint = () => {
    if (state.workSide === null) return "Against the last commit · stage and reset in Unstaged and Staged · F7 next change";
    if (state.workSide === "staged") return "U unstage · R reset lines · S/U/R in the lists · F7 next change";
    if (shownFile()?.status === "conflicted") return "Accept current, incoming or both on each conflict, or edit · S in the list stages it resolved · F7 next change";
    return `S stage · R reset selected lines (${isMac ? "⌥" : "Alt+"}S/R: the cursor's line) · F7 next change`;
  };
  return (
    <Show when={state.work} fallback={<span>{state.checkout ? "Reading the uncommitted changes…" : ""}</span>}>
      {(work) => (
        <>
          <span>
            {work().unstaged.length} unstaged · {work().staged.length} staged
          </span>
          <span class="status-path" title="The checkout whose changes are listed">
            <CheckoutLink path={state.checkout!} />
          </span>
          <span class="toolbar-space" />
          <Show
            when={state.notice}
            fallback={<span class="hint">{hint()}</span>}
          >
            <span class="notice">{state.notice}</span>
          </Show>
          <ProblemsStatus />
          <LanguageStatus />
        </>
      )}
    </Show>
  );
}
