import * as Compact from "./compact.js";
import * as Api from "./api.js";
import * as Util from "./util.js";
import * as Cof from "./cof.js";
import * as Workspace from "./workspace.js";
import * as Unfolding from "./unfolding.js";

enum EditorCommands {
    CREATE_EXPRESSION = "Create expression",
    CREATE_TYPE = "Create type",

    OPEN_SEARCH_BAR = "Open search bar",
    OPEN_EXTRA_INFO_WINDOW = "Open extra info window",
    OPEN_COMPARE_WINDOW = "Open compare window",

    TOGGLE_SIDEBAR = "Toggle sidebar",
    GOTO_ROOT = "Go to root",

    IMPORT_PROJECT = "Import project",
    EXPORT_PROJECT = "Export project",
}

const TYPE_HINT_DELAY_MS = 80;
const EDITOR_LAYOUT_STORAGE_KEY = "alonzo-editor.layout.v1";
const LEFT_PANE_DEFAULT_WIDTH = 240;
const LEFT_PANE_MIN_WIDTH = 160;
const RIGHT_PANE_MIN_WIDTH = 240;
const MIDDLE_PANE_MIN_WIDTH = 320;
const PANE_RESIZER_WIDTH = 8;
const PANE_KEYBOARD_STEP = 10;
const NARROW_PANE_MEDIA_QUERY = "(max-width: 900px)";

type PaneSide = "left" | "right";

type PaneLayout = {
    leftWidthPx: number;
    rightWidthPx: number;
};

type PaneResizeState = {
    side: PaneSide;
    pointerId: number;
    startX: number;
    startWidth: number;
    resizer: HTMLElement;
};
const EDIT_RENDER_DEBOUNCE_MS = 100;

type ExprKind = Compact.Expr["kind"];
type TypeKind = Compact.Type["kind"];

type ExprRecord = {
    kind: "expr";
    name: string;
    expr: Compact.Expr;
};

type TypeRecord = {
    kind: "type";
    name: string;
    type: Compact.Type;
};

type ExprOrType = Compact.ExprOrType;
type ExprOrTypeRecord = ExprRecord | TypeRecord;

type AliasEnvironment = {
    aliases: Api.AliasApiEntry[];
    typeAliases: Api.TypeAliasApiEntry[];
};

interface NavigationEntry {
    root: ExprOrTypeRecord;
    path: string;
};

class NavigationHistory {
    frontStack: NavigationEntry[] = [];
    backStack: NavigationEntry[] = [];

    goBack(current: NavigationEntry): NavigationEntry | undefined {
        const entry = this.backStack.pop();
        if (!entry) return undefined;
        this.frontStack.push(current);
        return entry;
    }

    goForward(current: NavigationEntry): NavigationEntry | undefined {
        const entry = this.frontStack.pop();
        if (!entry) return undefined;
        this.backStack.push(current);
        return entry;
    }

    addPrevious(oldRoot: ExprOrTypeRecord, oldPath: string): void {
        const entry = {
            root: oldRoot,
            path: oldPath,
        }
        this.backStack.push(entry);
        this.frontStack = [];
    }

    clear(): void {
        this.frontStack = [];
        this.backStack = [];
    }
}

function isExpr(et: ExprOrType | undefined): et is { kind: "expr", expr: Compact.Expr } {
    return et !== undefined && et.kind === "expr";
}

function isType(et: ExprOrType | undefined): et is { kind: "type", type: Compact.Type } {
    return et !== undefined && et.kind === "type";
}

function replaceObjectContents<T extends object>(target: T, source: T): void {
    for (const key of Object.keys(target)) {
        delete (target as Record<string, unknown>)[key];
    }
    Object.assign(target, source);
}

function restrictInputToAscii(input: HTMLInputElement): void {
    input.addEventListener("input", () => {
        input.value = Util.asciiOnly(input.value);
    });
}

function exprPathSelector(path: string): string {
    return `[data-expr-path="${CSS.escape(path)}"]`;
}

class Clipboard {
    expr: Compact.Expr | undefined = undefined;
    type: Compact.Type | undefined = undefined;
};

class Editor {
    root: ExprOrTypeRecord | undefined = undefined;
    selected: ExprOrType | undefined = undefined;
    selectedPath = "root";

    expressionRenderVersion = 0;
    formalRenderVersion = 0;
    formalLatexRenderVersion = 0;
    typeRenderVersion = 0;
    compactPanelRenderVersion = 0;
    typeCheckVersion = 0;
    typeHintVersion = 0;
    compareRequestVersion = 0;
    compareWindowVersion = 0;
    extraInfoWindowVersion = 0;

    hoveredExpressionOutput: HTMLElement | undefined = undefined;
    hoveredSidebarParameter: HTMLElement | undefined = undefined;

    expressionList: ExprOrTypeRecord[] = [];

    readonly aliasRefsByName = new Map<string, Set<Compact.AliasRef>>();
    readonly typeAliasRefsByName = new Map<string, Set<Compact.TyAliasRef>>();

    panelCopyButtonState = {
        formalLatex: "",
        compactHaskell: "",
        formalHaskell: "",
        typeValue: "",
    };

    extraInfoWindowOpen = false;
    searchWindowOpen = false;
    compareWindowOpen = false;
    commandWindowOpen = false;

    rightClickMenuOpen = false;
    errorMessageCollapsed = false;

    rootUnfoldNode: Unfolding.UnfoldTraceNode | undefined = undefined;

    renameState = {
        stopRename: () => { },
    };

    clipboard = new Clipboard();

    sidebarRefresh = new Map<Compact.Expr | Compact.Type, () => void>();

    editorElementsEnabled = false;
    autosaveTimer: number | undefined = undefined;
    editRenderTimer: number | undefined = undefined;
    analysisAbortController: AbortController | undefined = undefined;
    suspendAutosave = false;

    navigationHistory = new NavigationHistory();

    paneLayout: PaneLayout = {
        leftWidthPx: LEFT_PANE_DEFAULT_WIDTH,
        rightWidthPx: RIGHT_PANE_MIN_WIDTH,
    };
    appliedPaneLayout: PaneLayout = { ...this.paneLayout };
    paneResizeState: PaneResizeState | undefined = undefined;
    readonly expressionListMediaQuery = window.matchMedia(NARROW_PANE_MEDIA_QUERY);
    desktopExprListVisible = true;

    constructor() {
        this.initExpressionOutputHover();
        this.initSidebarParameterHover();
        this.initCopyButtons();
        this.initGotoRootButton();
        this.initCompareButton();
        this.initExtraInfoWindow();
        this.initErrorMessageCollapseButton();
        this.initExpressionList();
        this.initPaneResizers();
        this.initCommandWindow();

        this.expressionListMediaQuery.addEventListener("change", (event) => {
            this.setExprListVisible(event.matches ? false : this.desktopExprListVisible);
        });
        if (this.expressionListMediaQuery.matches) {
            this.setExprListVisible(false);
        }

        Util.waitForMathJax().then((mathJax) => {
            if (mathJax === undefined) {
                this.setErrorMessage("Math rendering failed to load (the MathJax script is missing or blocked). Reload the page to try again.");
            }
        });

        window.addEventListener("beforeunload", () => {
            if (this.autosaveTimer !== undefined) this.saveWorkspaceNow();
        });
    }

    enableEditorElements() {
        if (this.editorElementsEnabled) return;
        this.editorElementsEnabled = true;

        const expressionOutput = document.getElementById("editor-expression-output");
        if (expressionOutput !== null) expressionOutput.style.display = "flex";

        const extraInfoBtn = document.getElementById("editor-extra-info-btn");
        if (extraInfoBtn !== null) extraInfoBtn.style.display = "block";

        const leftPane = document.getElementById("editor-left-pane");
        if (leftPane !== null) leftPane.classList.remove("hidden");
        this.applyPaneLayout();

        this.setupKeybinds();
        this.initRightClickMenu();
        this.initLongPressContextMenu();
    }

    // so the menu never fires twice.
    initLongPressContextMenu(): void {
        const LONG_PRESS_MS = 600;
        const MOVE_TOLERANCE_PX = 10;
        let timer: number | undefined;
        let startX = 0;
        let startY = 0;
        let suppressNextClick = false;

        const cancel = () => {
            if (timer !== undefined) {
                window.clearTimeout(timer);
                timer = undefined;
            }
        };

        document.addEventListener("pointerdown", (event) => {
            suppressNextClick = false;
            if (event.pointerType === "mouse" || !event.isPrimary) return;
            cancel();
            const target = event.target;
            if (target instanceof Element && target.closest(".editor-pane-resizer") !== null) return;
            startX = event.clientX;
            startY = event.clientY;
            timer = window.setTimeout(() => {
                timer = undefined;
                suppressNextClick = true;
                target?.dispatchEvent(new MouseEvent("contextmenu", {
                    bubbles: true,
                    cancelable: true,
                    clientX: startX,
                    clientY: startY,
                }));
            }, LONG_PRESS_MS);
        }, true);

        document.addEventListener("pointermove", (event) => {
            if (timer === undefined) return;
            if (Math.abs(event.clientX - startX) > MOVE_TOLERANCE_PX
                || Math.abs(event.clientY - startY) > MOVE_TOLERANCE_PX) {
                cancel();
            }
        }, true);

        document.addEventListener("pointerup", cancel, true);
        document.addEventListener("pointercancel", cancel, true);
        document.addEventListener("contextmenu", cancel, true);

        // Swallow the click that follows the long-press release so it does
        // not activate the element under the finger (e.g. selecting a row).
        document.addEventListener("click", (event) => {
            if (!suppressNextClick) return;
            suppressNextClick = false;
            event.preventDefault();
            event.stopPropagation();
        }, true);
    }

    isDesktopPaneLayout(): boolean {
        return !window.matchMedia("(max-width: 900px)").matches;
    }

    defaultPaneLayout(): PaneLayout {
        const editorWindow = document.getElementById("editor-window");
        const width = editorWindow?.clientWidth || window.innerWidth;
        const remainingWidth = Math.max(
            RIGHT_PANE_MIN_WIDTH,
            width - LEFT_PANE_DEFAULT_WIDTH - (PANE_RESIZER_WIDTH * 2),
        );
        const rightWidth = Math.min(
            Math.max(RIGHT_PANE_MIN_WIDTH, remainingWidth * 0.3),
            Math.max(RIGHT_PANE_MIN_WIDTH, remainingWidth - MIDDLE_PANE_MIN_WIDTH),
        );
        return {
            leftWidthPx: LEFT_PANE_DEFAULT_WIDTH,
            rightWidthPx: rightWidth,
        };
    }

    loadPaneLayout(): void {
        const fallback = this.defaultPaneLayout();
        let raw: string | null = null;
        try {
            raw = localStorage.getItem(EDITOR_LAYOUT_STORAGE_KEY);
        } catch (err) {
            console.warn("could not read editor layout preferences:", err);
        }

        if (raw === null) {
            this.paneLayout = fallback;
            return;
        }

        try {
            const value: unknown = JSON.parse(raw);
            if (typeof value !== "object" || value === null) throw new Error("layout is not an object");
            const layout = value as Record<string, unknown>;
            if (typeof layout.leftWidthPx !== "number"
                || !Number.isFinite(layout.leftWidthPx)
                || typeof layout.rightWidthPx !== "number"
                || !Number.isFinite(layout.rightWidthPx)
                || layout.leftWidthPx <= 0
                || layout.rightWidthPx <= 0) {
                throw new Error("layout has invalid widths");
            }
            this.paneLayout = {
                leftWidthPx: layout.leftWidthPx,
                rightWidthPx: layout.rightWidthPx,
            };
        } catch (err) {
            console.warn("ignoring invalid editor layout preferences:", err);
            this.paneLayout = fallback;
        }
    }

    persistPaneLayout(): void {
        try {
            localStorage.setItem(EDITOR_LAYOUT_STORAGE_KEY, JSON.stringify(this.paneLayout));
        } catch (err) {
            console.warn("could not save editor layout preferences:", err);
        }
    }

    applyPaneLayout(): void {
        if (!this.isDesktopPaneLayout()) return;

        const editorWindow = document.getElementById("editor-window");
        const leftPane = document.getElementById("editor-left-pane");
        const leftResizer = document.getElementById("editor-left-pane-resizer");
        const rightResizer = document.getElementById("editor-right-pane-resizer");
        if (editorWindow === null || leftPane === null || leftResizer === null || rightResizer === null) return;

        const leftPaneVisible = !leftPane.classList.contains("hidden");
        const leftPaneExpanded = leftPaneVisible && !leftPane.classList.contains("collapsed");
        const activeResizerCount = leftPaneVisible ? (leftPaneExpanded ? 2 : 1) : 1;
        const sidebarsAvailable = Math.max(
            LEFT_PANE_MIN_WIDTH + RIGHT_PANE_MIN_WIDTH,
            (editorWindow.clientWidth || window.innerWidth)
            - MIDDLE_PANE_MIN_WIDTH
            - (activeResizerCount * PANE_RESIZER_WIDTH),
        );
        const leftMaxWidth = Math.max(
            LEFT_PANE_MIN_WIDTH,
            sidebarsAvailable - RIGHT_PANE_MIN_WIDTH,
        );
        const appliedLeftWidth = leftPaneExpanded
            ? Math.min(Math.max(LEFT_PANE_MIN_WIDTH, this.paneLayout.leftWidthPx), leftMaxWidth)
            : this.paneLayout.leftWidthPx;
        const effectiveLeftWidth = leftPaneExpanded
            ? appliedLeftWidth
            : leftPaneVisible ? 44 : 0;
        const rightMaxWidth = Math.max(
            RIGHT_PANE_MIN_WIDTH,
            sidebarsAvailable - effectiveLeftWidth,
        );
        const appliedRightWidth = Math.min(
            Math.max(RIGHT_PANE_MIN_WIDTH, this.paneLayout.rightWidthPx),
            rightMaxWidth,
        );

        this.appliedPaneLayout = {
            leftWidthPx: appliedLeftWidth,
            rightWidthPx: appliedRightWidth,
        };
        editorWindow.style.setProperty("--editor-left-pane-width", `${appliedLeftWidth}px`);
        editorWindow.style.setProperty("--editor-right-pane-width", `${appliedRightWidth}px`);

        leftResizer.setAttribute("aria-valuemin", `${LEFT_PANE_MIN_WIDTH}`);
        leftResizer.setAttribute("aria-valuemax", `${Math.round(leftMaxWidth)}`);
        leftResizer.setAttribute("aria-valuenow", `${Math.round(appliedLeftWidth)}`);
        leftResizer.setAttribute("aria-valuetext", `Expression list sidebar ${Math.round(appliedLeftWidth)} pixels wide`);
        rightResizer.setAttribute("aria-valuemin", `${RIGHT_PANE_MIN_WIDTH}`);
        rightResizer.setAttribute("aria-valuemax", `${Math.round(rightMaxWidth)}`);
        rightResizer.setAttribute("aria-valuenow", `${Math.round(appliedRightWidth)}`);
        rightResizer.setAttribute("aria-valuetext", `Selected expression sidebar ${Math.round(appliedRightWidth)} pixels wide`);
    }

    commitPaneLayout(): void {
        this.paneLayout = { ...this.appliedPaneLayout };
        this.persistPaneLayout();
    }

    setPaneWidth(side: PaneSide, width: number): void {
        if (side === "left") {
            this.paneLayout.leftWidthPx = width;
        } else {
            this.paneLayout.rightWidthPx = width;
        }
        this.applyPaneLayout();
    }

    initPaneResizers(): void {
        const leftResizer = document.getElementById("editor-left-pane-resizer");
        const rightResizer = document.getElementById("editor-right-pane-resizer");
        if (leftResizer === null || rightResizer === null) return;

        this.loadPaneLayout();

        const attach = (resizer: HTMLElement, side: PaneSide): void => {
            resizer.addEventListener("pointerdown", (event) => {
                if (event.button !== 0 || !event.isPrimary || !this.isDesktopPaneLayout() || this.windowOpen()) return;
                const leftPane = document.getElementById("editor-left-pane");
                if (side === "left" && (leftPane === null
                    || leftPane.classList.contains("hidden")
                    || leftPane.classList.contains("collapsed"))) return;

                this.paneResizeState = {
                    side,
                    pointerId: event.pointerId,
                    startX: event.clientX,
                    startWidth: side === "left"
                        ? this.appliedPaneLayout.leftWidthPx
                        : this.appliedPaneLayout.rightWidthPx,
                    resizer,
                };
                resizer.classList.add("editor-pane-resizer-dragging");
                document.body.classList.add("editor-pane-resizing");
                resizer.setPointerCapture(event.pointerId);
                event.preventDefault();
                event.stopPropagation();
            });

            resizer.addEventListener("pointermove", (event) => {
                const state = this.paneResizeState;
                if (state === undefined || state.resizer !== resizer || state.pointerId !== event.pointerId) return;
                const delta = event.clientX - state.startX;
                const width = state.startWidth + (side === "left" ? delta : -delta);
                this.setPaneWidth(side, width);
                event.preventDefault();
            });

            const stopResize = (event: PointerEvent): void => {
                const state = this.paneResizeState;
                if (state === undefined || state.resizer !== resizer || state.pointerId !== event.pointerId) return;
                this.paneResizeState = undefined;
                resizer.classList.remove("editor-pane-resizer-dragging");
                document.body.classList.remove("editor-pane-resizing");
                if (resizer.hasPointerCapture(event.pointerId)) resizer.releasePointerCapture(event.pointerId);
                this.commitPaneLayout();
            };

            resizer.addEventListener("pointerup", stopResize);
            resizer.addEventListener("pointercancel", stopResize);
            resizer.addEventListener("lostpointercapture", (event) => {
                if (event.pointerId === this.paneResizeState?.pointerId) stopResize(event);
            });

            resizer.addEventListener("keydown", (event) => {
                if (!this.isDesktopPaneLayout() || this.windowOpen()) return;
                let delta: number;
                const step = event.shiftKey ? PANE_KEYBOARD_STEP * 4 : PANE_KEYBOARD_STEP;
                if (side === "left") {
                    if (event.key === "ArrowLeft") delta = -step;
                    else if (event.key === "ArrowRight") delta = step;
                    else return;
                } else {
                    if (event.key === "ArrowLeft") delta = step;
                    else if (event.key === "ArrowRight") delta = -step;
                    else return;
                }
                this.setPaneWidth(side, (side === "left"
                    ? this.appliedPaneLayout.leftWidthPx
                    : this.appliedPaneLayout.rightWidthPx) + delta);
                this.commitPaneLayout();
                event.preventDefault();
            });
        };

        attach(leftResizer, "left");
        attach(rightResizer, "right");
        this.applyPaneLayout();
        window.addEventListener("resize", () => this.applyPaneLayout());
    }

    // ---- Workspace persistence ----
    addReference<T extends { name: string }>(map: Map<string, Set<T>>, reference: T): void {
        let aliasSet = map.get(reference.name);
        if (aliasSet === undefined) {
            aliasSet = new Set<T>();
            map.set(reference.name, aliasSet);
        }
        aliasSet.add(reference);
    }

    removeReference<T extends { name: string }>(map: Map<string, Set<T>>, reference: T): void {
        const aliasSet = map.get(reference.name);
        if (aliasSet === undefined) return;
        aliasSet.delete(reference);
        if (aliasSet.size === 0) map.delete(reference.name);
    }

    indexSubtree(value: Compact.Expr | Compact.Type): void {
        Compact.forEachAliasReference(value, (reference) => {
            if (reference.kind === "AliasRef") {
                this.addReference(this.aliasRefsByName, reference);
            } else {
                this.addReference(this.typeAliasRefsByName, reference);
            }
        });
    }

    unindexSubtree(value: Compact.Expr | Compact.Type): void {
        Compact.forEachAliasReference(value, (reference) => {
            if (reference.kind === "AliasRef") {
                this.removeReference(this.aliasRefsByName, reference);
            } else {
                this.removeReference(this.typeAliasRefsByName, reference);
            }
        });
    }

    mutateIndexedSubtree<T>(subtree: Compact.Expr | Compact.Type, mutation: () => T): T {
        this.unindexSubtree(subtree);
        try {
            return mutation();
        } finally {
            this.indexSubtree(subtree);
        }
    }

    rebuildReferenceIndexes(): void {
        this.aliasRefsByName.clear();
        this.typeAliasRefsByName.clear();
        for (const record of this.expressionList) {
            this.indexSubtree(record.kind === "expr" ? record.expr : record.type);
        }
    }

    retargetReference<T extends { name: string }>(map: Map<string, Set<T>>, reference: T, newName: string): void {
        if (reference.name === newName) return;
        this.removeReference(map, reference);
        reference.name = newName;
        this.addReference(map, reference);
    }

    renameReferenceSet<T extends { name: string }>(map: Map<string, Set<T>>, oldName: string, newName: string): void {
        if (oldName === newName) return;
        const oldAliasSet = map.get(oldName);
        if (oldAliasSet === undefined) return;

        let newAliasSet = map.get(newName);
        if (newAliasSet === undefined) {
            newAliasSet = new Set<T>();
            map.set(newName, newAliasSet);
        }
        for (const reference of oldAliasSet) {
            reference.name = newName;
            newAliasSet.add(reference);
        }
        map.delete(oldName);
    }

    scheduleAutosave(): void {
        if (this.suspendAutosave) return;
        if (this.autosaveTimer !== undefined) window.clearTimeout(this.autosaveTimer);
        this.autosaveTimer = window.setTimeout(() => this.saveWorkspaceNow(), 400);
    }

    saveWorkspaceNow(): void {
        if (this.autosaveTimer !== undefined) {
            window.clearTimeout(this.autosaveTimer);
            this.autosaveTimer = undefined;
        }
        try {
            if (this.expressionList.length === 0) {
                localStorage.removeItem(Workspace.WORKSPACE_STORAGE_KEY);
                return;
            }
            localStorage.setItem(Workspace.WORKSPACE_STORAGE_KEY, JSON.stringify(this.buildWorkspaceFile()));
        } catch (err) {
            console.error("autosave failed:", err);
            this.setErrorMessage("Autosave failed: could not write to browser storage. Export your project to avoid losing work.");
        }
    }

    buildWorkspaceFile(): Workspace.WorkspaceFile {
        const file: Workspace.WorkspaceFile = {
            fileType: Workspace.WORKSPACE_FILE_TYPE,
            version: Workspace.WORKSPACE_VERSION,
            savedAt: new Date().toISOString(),
            records: this.expressionList,
        };

        const rootRecord = this.root;
        if (rootRecord === undefined) return file;

        file.root = { kind: rootRecord.kind, name: rootRecord.name };

        if (this.selected !== undefined) {
            const subject = this.selected.kind === "expr" ? this.selected.expr : this.selected.type;
            const tree = rootRecord.kind === "expr" ? rootRecord.expr : rootRecord.type;
            const path = Workspace.findPathTo(tree, subject);
            if (path !== undefined) {
                file.selected = {
                    rootKind: rootRecord.kind,
                    rootName: rootRecord.name,
                    subjectKind: this.selected.kind,
                    path,
                };
            }
        }

        return file;
    }

    loadAutosavedWorkspace(): boolean {
        let raw: string | null = null;
        try {
            raw = localStorage.getItem(Workspace.WORKSPACE_STORAGE_KEY);
        } catch (err) {
            console.error("could not read autosave:", err);
            return false;
        }
        if (raw === null) return false;

        let parsed: unknown;
        try {
            parsed = JSON.parse(raw);
        } catch {
            console.warn("Ignoring autosaved workspace: not valid JSON.");
            this.setErrorMessage("Your last session could not be restored because the autosave is corrupt. It will be overwritten once you start editing.");
            return false;
        }

        const result = Workspace.validateWorkspaceFile(parsed, Cof.COF_PREDEFINED_CONSTANT_NAMES);
        if (!result.ok) {
            console.warn(`Ignoring autosaved workspace: ${result.error}`);
            this.setErrorMessage(`Your last session could not be restored: ${result.error}`);
            return false;
        }

        this.applyWorkspace(result.workspace);
        return true;
    }

    importWorkspaceText(text: string): boolean {
        let parsed: unknown;
        try {
            parsed = JSON.parse(text);
        } catch {
            this.setErrorMessage("Import failed: the file is not valid JSON. The current workspace was left unchanged.");
            return false;
        }

        const result = Workspace.validateWorkspaceFile(parsed, Cof.COF_PREDEFINED_CONSTANT_NAMES);
        if (!result.ok) {
            this.setErrorMessage(`Import failed: ${result.error} The current workspace was left unchanged.`);
            return false;
        }

        this.applyWorkspace(result.workspace);
        this.saveWorkspaceNow();
        return true;
    }

    exportWorkspace(): void {
        if (this.expressionList.length === 0) {
            this.setErrorMessage("Nothing to export yet. Create an expression first.");
            return;
        }
        const json = JSON.stringify(this.buildWorkspaceFile(), null, 2);
        const blob = new Blob([json], { type: "application/json" });
        const url = URL.createObjectURL(blob);
        const link = document.createElement("a");
        link.href = url;
        link.download = "alonzo-project.alonzo";
        link.click();
        URL.revokeObjectURL(url);
    }

    // `workspace` must come from Workspace.validateWorkspaceFile, so every reference
    // below is known to resolve.
    applyWorkspace(workspace: Workspace.WorkspaceFile): void {
        this.suspendAutosave = true;
        try {
            this.enableEditorElements();

            this.navigationHistory.clear();
            this.expressionList = workspace.records;
            this.rebuildReferenceIndexes();
            this.root = undefined;
            this.selected = undefined;
            this.selectedPath = "root";
            this.clearUnfoldOutput();
            this.renderExpressionList();

            const rootRef = workspace.root ?? { kind: workspace.records[0].kind, name: workspace.records[0].name };
            const rootRecord = this.expressionList.find((r) => r.kind === rootRef.kind && r.name === rootRef.name);
            if (rootRecord === undefined) return;
            this.setRoot(rootRecord, false);

            if (workspace.selected !== undefined) {
                const tree = rootRecord.kind === "expr" ? rootRecord.expr : rootRecord.type;
                const subject = Workspace.resolveWorkspacePath(tree, workspace.selected.path);
                if (subject !== undefined) {
                    if (workspace.selected.subjectKind === "expr" && Util.isCompactExpr(subject)) {
                        this.setSelected({ kind: "expr", expr: subject }, workspace.selected.path, undefined, false);
                    } else if (workspace.selected.subjectKind === "type" && Util.isCompactType(subject)) {
                        this.setSelected({ kind: "type", type: subject }, workspace.selected.path, undefined, false);
                    }
                }
            }

        } finally {
            this.suspendAutosave = false;
        }
    }

    setupKeybinds(): void {
        document.addEventListener("keydown", (e) => {
            if (e.repeat) return;

            if ((e.ctrlKey || e.metaKey) && e.key.toLowerCase() === "s") {
                e.preventDefault();
                e.stopPropagation();
                this.toggleExprList();
            }

            if ((e.ctrlKey || e.metaKey) && e.shiftKey && e.key.toLowerCase() === "n") {
                e.preventDefault();
                e.stopPropagation();
                this.startInlineAdd("expr");
            }

            if ((e.ctrlKey || e.metaKey) && e.shiftKey && e.key.toLowerCase() === "t") {
                e.preventDefault();
                e.stopPropagation();
                this.startInlineAdd("type");
            }

            if ((e.ctrlKey || e.metaKey) && e.key.toLowerCase() === "k") {
                e.preventDefault();
                e.stopPropagation();
                this.openSearchWindow();
            }

            if ((e.ctrlKey || e.metaKey) && e.key.toLowerCase() === "p") {
                e.preventDefault();
                e.stopPropagation();
                this.openCommandWindow();
            }

            if ((e.ctrlKey || e.metaKey) && e.shiftKey && e.key.toLowerCase() === "g") {
                e.preventDefault();
                e.stopPropagation();

                if (this.root !== undefined) {
                    this.setSelected(this.root, "root");
                }
            }

            // On macOS, adding Cmd keeps Ctrl+Left/Right from switching Spaces.
            // The Ctrl check also accepts Cmd+Ctrl+Left/Right.
            const goHistoryForward = e.ctrlKey && e.key === "ArrowRight";
            const goHistoryBack = e.ctrlKey && e.key === "ArrowLeft";

            if (goHistoryForward || goHistoryBack) {
                e.preventDefault();
                e.stopPropagation();

                if (this.root === undefined || this.selected === undefined) return;

                const current = { root: this.root, path: this.selectedPath };
                const entry = goHistoryForward
                    ? this.navigationHistory.goForward(current)
                    : this.navigationHistory.goBack(current);
                if (entry) {
                    this.restoreNavigationEntry(entry);
                }
            }

            if (e.key === "Escape") {
                if (!this.windowOpen()) return;
                e.preventDefault();
                e.stopPropagation();
                this.closeOpenWindow();
            }
        }, { capture: true });
    }

    async render(): Promise<void> {
        this.cancelEditRender();
        this.clearErrorMessage();
        this.clearErrorExpr();
        this.clearUnfoldOutput();
        this.resetSidebar();
        if (this.selected === undefined) {
            this.setSidebarEmpty();
        } else {
            this.renderSidebar();
        }

        const expressionOutput = document.getElementById("editor-expression-output-notation");
        if (!expressionOutput) return;

        await this.renderSelectedOutput(expressionOutput);
    }

    addExpr(name: string, expr: Compact.Expr): ExprRecord {
        const record: ExprRecord = { kind: "expr", name, expr };
        this.expressionList.push(record);
        this.indexSubtree(record.expr);
        this.renderExpressionList();
        this.scheduleAutosave();
        return record;
    }

    addType(name: string, type: Compact.Type): TypeRecord {
        const record: TypeRecord = { kind: "type", name, type };
        this.expressionList.push(record);
        this.indexSubtree(record.type);
        this.renderExpressionList();
        this.scheduleAutosave();
        return record;
    }

    aliasApiEnvironmentFor(...roots: ExprOrType[]): AliasEnvironment {
        const exprRecords = new Map<string, ExprRecord>();
        const typeRecords = new Map<string, TypeRecord>();
        for (const record of this.expressionList) {
            if (record.kind === "expr") {
                exprRecords.set(record.name, record);
            } else {
                typeRecords.set(record.name, record);
            }
        }

        const requiredExprNames = new Set<string>();
        const requiredTypeNames = new Set<string>();

        const collect = (value: Compact.Expr | Compact.Type): void => {
            Compact.forEachAliasReference(value, (reference) => {
                if (reference.kind === "AliasRef") {
                    const record = exprRecords.get(reference.name);
                    if (record === undefined || requiredExprNames.has(record.name)) return;
                    requiredExprNames.add(record.name);
                    collect(record.expr);
                    return;
                }

                const record = typeRecords.get(reference.name);
                if (record === undefined || requiredTypeNames.has(record.name)) return;
                requiredTypeNames.add(record.name);
                collect(record.type);
            });
        };

        for (const root of roots) {
            collect(root.kind === "expr" ? root.expr : root.type);
        }

        const aliases: Api.AliasApiEntry[] = [];
        const typeAliases: Api.TypeAliasApiEntry[] = [];
        for (const record of this.expressionList) {
            if (record.kind === "expr" && requiredExprNames.has(record.name)) {
                aliases.push({
                    name: record.name,
                    expr: Compact.exprToHaskell(record.expr),
                });
            } else if (record.kind === "type" && requiredTypeNames.has(record.name)) {
                typeAliases.push({
                    name: record.name,
                    type: Compact.typeToHaskell(record.type),
                });
            }
        }

        return { aliases, typeAliases };
    }

    isUniqueName(name: string, except?: ExprOrTypeRecord): boolean {
        return name !== "" &&
            Util.isAscii(name) &&
            !Cof.COF_PREDEFINED_CONSTANT_NAMES.has(name) &&
            this.expressionList.every((record) => record === except || record.name !== name);
    }

    cascadeAliasRename(renamedRecord: ExprOrTypeRecord, oldName: string, newName: string): void {
        if (renamedRecord.kind === "expr") {
            this.renameReferenceSet(this.aliasRefsByName, oldName, newName);
        } else {
            this.renameReferenceSet(this.typeAliasRefsByName, oldName, newName);
        }
        this.clearUnfoldOutput();
        this.render();
        this.scheduleAutosave();
    }

    findRecord(name: string): number {
        for (let i = 0; i < this.expressionList.length; i++) {
            if (this.expressionList[i].name === name) {
                return i;
            }
        }
        return -1;
    }

    deleteRecord(recordIndex: number): void {
        if (recordIndex < 0) return;
        const record = this.expressionList[recordIndex];

        const exprRows = document.getElementById("editor-expression-list-rows");
        if (!exprRows) return;

        const recordNode = exprRows.children.item(recordIndex);
        if (!recordNode) return;

        const value = record.kind === "expr" ? record.expr : record.type;
        const referencesByName = record.kind === "expr" ? this.aliasRefsByName : this.typeAliasRefsByName;
        this.unindexSubtree(value);

        const references = referencesByName.get(record.name);
        if (references !== undefined && references.size > 0) {
            this.indexSubtree(value);
            const rect = recordNode.getBoundingClientRect();
            const x = rect.right + 10;
            const y = rect.top + rect.height / 2;
            this.createErrorBox(x, y, `Cannot delete ${record.name}; it is referenced by an alias.`);

            return;
        }

        this.expressionList.splice(recordIndex, 1);
        this.navigationHistory.clear();
        // Rerender so row handlers don't capture stale indices.
        this.renderExpressionList();

        if (record === this.root) {
            const next = this.expressionList[recordIndex - 1] ?? this.expressionList[recordIndex];
            if (next) {
                this.setRoot(next, false);
            } else {
                this.root = undefined;
                this.selected = undefined;
                this.selectedPath = "root";
                this.render();
            }
        }
        this.scheduleAutosave();
    }

    setRoot(record: ExprOrTypeRecord, updateNav: boolean = true): void {
        const previousRoot = this.root;
        this.root = record;
        this.updateRootHighlight();
        this.setSelected(record, "root", previousRoot, updateNav);
        this.setExpressionTitle(record.name);
        this.scheduleAutosave();
    }

    restoreNavigationEntry(entry: NavigationEntry): void {
        if (!this.expressionList.includes(entry.root)) return;

        this.setRoot(entry.root, false);
        const root = entry.root.kind === "expr" ? entry.root.expr : entry.root.type;
        const selected = Workspace.resolveWorkspacePath(root, entry.path);
        if (Util.isCompactExpr(selected)) {
            this.setSelected({ kind: "expr", expr: selected }, entry.path, undefined, false);
        } else if (Util.isCompactType(selected)) {
            this.setSelected({ kind: "type", type: selected }, entry.path, undefined, false);
        }
    }

    renderExpressionList(): void {
        const exprRows = document.getElementById("editor-expression-list-rows");
        if (!exprRows) return;

        exprRows.replaceChildren();

        for (let i = 0; i < this.expressionList.length; i++) {
            this.addRecordNode(exprRows, i);
        }

    }

    addRecordNode(node: HTMLElement, recordIndex: number): void {
        if (recordIndex < 0) return;
        const rec = this.expressionList[recordIndex];

        const isRoot = rec === this.root;

        const row = document.createElement("div");
        row.className = isRoot
            ? "editor-expression-list-row editor-expression-list-row-selected"
            : "editor-expression-list-row";

        const btn = document.createElement("button");
        btn.className = "editor-expression-list-element";
        this.setRecordButtonLabel(btn, rec);

        btn.addEventListener("click", () => {
            this.setRoot(rec);
        });

        btn.addEventListener("contextmenu", (event) => {
            event.preventDefault();
            this.openRightClickMenu(event.clientX, event.clientY, ["Rename", "Delete"], async (opt: string) => {
                switch (opt) {
                    case "Rename":
                        this.renameRecordNode(row, btn, recordIndex);
                        break;
                    case "Delete":
                        this.deleteRecord(recordIndex);
                        break;
                }
            })
        });

        row.appendChild(btn);
        node.appendChild(row);
    }

    setRecordButtonLabel(btn: HTMLElement, record: ExprOrTypeRecord): void {
        const kindIndicator = document.createElement("span");
        kindIndicator.className = "editor-expression-list-kind";
        kindIndicator.textContent = record.kind === "expr" ? "E" : "T";
        btn.replaceChildren(`${record.name} `, kindIndicator);
    }

    renameRecordNode(row: HTMLElement, btn: HTMLElement, recordIndex: number): void {
        if (recordIndex < 0) return;
        const record = this.expressionList[recordIndex];

        this.renameState.stopRename();

        const renameInput = document.createElement("input");
        renameInput.className = "editor-expression-list-rename-input";
        renameInput.value = record.name;
        restrictInputToAscii(renameInput);

        row.replaceChildren(renameInput);

        renameInput.focus()
        renameInput.select()

        this.renameState.stopRename = () => {
            this.setRecordButtonLabel(btn, record);
            row.replaceChildren(btn);
        }

        renameInput.addEventListener("keydown", (event) => {
            switch (event.key) {
                case "Escape": this.renameState.stopRename(); return;

                case "Enter":
                    const newName = renameInput.value.trim();
                    if (newName === "") return;
                    if (!this.isUniqueName(newName, record)) {
                        const rect = renameInput.getBoundingClientRect();
                        const x = rect.right + 10;
                        const y = rect.top + rect.height / 2;
                        this.createErrorBox(x, y, "Not a unique name, choose something else");
                        return;
                    }
                    const oldName = record.name;
                    record.name = newName;
                    this.cascadeAliasRename(record, oldName, newName);

                    this.renameState.stopRename();
                    break;
            }
        })
    }

    startInlineAdd(kind: "expr" | "type"): void {
        const exprRows = document.getElementById("editor-expression-list-rows");
        if (exprRows === null) return;

        // The gutter "+" is reachable while the list sidebar is collapsed.
        this.setExprListVisible(true);

        this.renameState.stopRename();

        const row = document.createElement("div");
        row.className = "editor-expression-list-row";
        const input = document.createElement("input");
        input.className = "editor-expression-list-rename-input";
        input.placeholder = kind === "expr" ? "expression name" : "type name";
        restrictInputToAscii(input);
        row.appendChild(input);
        exprRows.appendChild(row);

        let done = false;
        const remove = () => {
            done = true;
            this.renameState.stopRename = () => { };
            row.remove();
        };
        const commit = () => {
            const name = input.value.trim();
            if (name === "" || !this.isUniqueName(name)) return false;
            remove();
            let record;
            if (kind === "expr") {
                record = this.addExpr(name, Compact.createDefaultExpr("Var"));
            } else {
                record = this.addType(name, Compact.createDefaultType("BaseTy"));
            }
            this.setRoot(record);
            return true;
        };
        // Fired on outside pointerdown (see initRightClickMenu) and blur.
        this.renameState.stopRename = () => {
            if (!done && !commit()) remove();
        };

        input.addEventListener("keydown", (event) => {
            switch (event.key) {
                case "Escape": remove(); return;
                case "Enter":
                    if (input.value.trim() !== "" && !commit()) {
                        const rect = input.getBoundingClientRect();
                        this.createErrorBox(rect.right + 10, rect.top + rect.height / 2, "Not a unique name, choose something else");
                    }
                    return;
            }
        });
        input.addEventListener("blur", () => this.renameState.stopRename());

        input.focus();
        row.scrollIntoView({ block: "nearest" });
    }

    setErrorMessage(msg: string): void {
        const errorContainer = document.getElementById("editor-error-message-container");
        const errorMessage = document.getElementById("editor-error-message");
        if (!errorContainer || !errorMessage) return;

        this.clearErrorDetails();
        errorContainer.classList.remove("hidden");
        errorMessage.innerText = msg;
    }

    clearErrorMessage(): void {
        const errorContainer = document.getElementById("editor-error-message-container");
        if (!errorContainer) return;
        this.clearErrorDetails();
        errorContainer.classList.add("hidden");
    }

    initErrorMessageCollapseButton(): void {
        const errorContainer = document.getElementById("editor-error-message-container");
        const btn = document.getElementById("editor-error-message-toggle");
        if (!errorContainer || !btn) return;

        btn.addEventListener("click", () => {
            this.errorMessageCollapsed = !this.errorMessageCollapsed;
            errorContainer.classList.toggle("collapsed", this.errorMessageCollapsed);
        });
        errorContainer.classList.toggle("collapsed", this.errorMessageCollapsed);
    }

    clearErrorDetails(): void {
        const details = document.getElementById("editor-error-details");
        if (!details) return;
        details.replaceChildren();
        details.classList.add("hidden");
    }

    async renderTypeErrorDetails(result: Api.TypeCheckResponse, expectedVersion: number): Promise<void> {
        const details = document.getElementById("editor-error-details");
        if (!details || expectedVersion !== this.typeCheckVersion) return;
        details.replaceChildren();

        const addTypeRow = (label: string, latex: string | null | undefined, expanded: string | null | undefined) => {
            if (!latex) return;
            const row = document.createElement("div");
            row.className = "editor-error-type-row";

            const labelNode = document.createElement("span");
            labelNode.className = "editor-error-type-label";
            labelNode.textContent = label;
            row.appendChild(labelNode);

            const math = document.createElement("span");
            math.className = "editor-math-output";
            math.textContent = expanded ? `\\(${latex} \\;=\\; ${expanded}\\)` : `\\(${latex}\\)`;
            row.appendChild(math);

            details.appendChild(row);
        };
        addTypeRow("Expected", result.expectedType, result.expectedTypeExpanded);
        addTypeRow("Actual", result.actualType, result.actualTypeExpanded);

        const addJumpButton = (label: string, jump: () => void) => {
            const button = document.createElement("button");
            button.type = "button";
            button.className = "editor-error-jump-btn";
            button.textContent = label;
            button.addEventListener("click", jump);
            details.appendChild(button);
        };

        const aliasTrace = result.aliasTrace ?? [];
        if (result.path !== "" && result.path !== "root") {
            addJumpButton("Go to error", () => {
                if (this.selected?.kind !== "expr") return;
                const target = this.traceExprFrom(this.selected.expr, result.path);
                if (target !== undefined) {
                    this.setSelected({ kind: "expr", expr: target }, this.pathFromSelected(result.path));
                }
            });
        } else if (result.path === "" && aliasTrace.length === 0) {
            const match = /: ([^:]+)$/.exec(result.error);
            const name = match?.[1].split(" -> ")[0].trim();
            const recordIndex = name === undefined ? -1 : this.findRecord(name);
            if (recordIndex >= 0) {
                addJumpButton(`Go to ${name}`, () => {
                    this.setRoot(this.expressionList[recordIndex]);
                });
            }
        }

        for (const trace of aliasTrace) {
            addJumpButton(`Go to ${trace.name}`, () => {
                const record = this.expressionList.find(
                    (candidate): candidate is ExprRecord => candidate.kind === "expr" && candidate.name === trace.name,
                );
                if (record === undefined) return;
                const path = trace.path === "" ? "root" : trace.path;
                const target = this.traceExprOrTypeFrom({ kind: "expr", expr: record.expr }, path);
                this.setRoot(record);
                if (target !== undefined && path !== "root") {
                    this.setSelected(target, path, undefined, false);
                }
            });
        }

        if (details.childElementCount === 0) return;
        details.classList.remove("hidden");

        const mathJax = await Util.waitForMathJax();
        if (mathJax === undefined || expectedVersion !== this.typeCheckVersion) return;
        await mathJax.typesetPromise([details]);
    }

    // Rows map 1:1 to expressionList entries, so a root change only needs to
    // move the highlight, not rebuild the list.
    updateRootHighlight(): void {
        const exprRows = document.getElementById("editor-expression-list-rows");
        if (!exprRows) return;
        for (let i = 0; i < exprRows.children.length; i++) {
            exprRows.children[i].classList.toggle(
                "editor-expression-list-row-selected",
                this.expressionList[i] === this.root,
            );
        }
    }

    setExpressionTitle(newTitle: string): void {
        const title = document.getElementById("editor-selected-expr-title");
        if (title === null) return;

        title.replaceChildren();
        const strong = document.createElement("strong");
        strong.textContent = newTitle;
        title.appendChild(strong);
    }

    setSelected(et: ExprOrType, path: string, previousRoot: ExprOrTypeRecord | undefined = undefined, updateNav: boolean = true): void {
        if (this.root && this.selected && updateNav) {
            this.navigationHistory.addPrevious(previousRoot ?? this.root, this.selectedPath);
        }

        if (et.kind === "expr") {
            this.selected = { kind: "expr", expr: et.expr };
        } else {
            this.selected = { kind: "type", type: et.type };
        }
        this.selectedPath = path === "" ? "root" : path;

        this.render();

        if (this.root === undefined || this.selectedPath === "root") {
            this.setExpressionTitle(this.root?.name ?? "N/A");
        } else {
            // skip the "root."
            const strippedPath = this.selectedPath.substring(5);
            this.setExpressionTitle(`${this.root.name}.${strippedPath}`);
        }

        this.scheduleAutosave();
    }

    pathFromSelected(path: string): string {
        if (path === "" || path === "root") return this.selectedPath;
        return `${this.selectedPath}.${path.substring(5)}`;
    }

    cancelEditRender(): void {
        if (this.editRenderTimer === undefined) return;
        window.clearTimeout(this.editRenderTimer);
        this.editRenderTimer = undefined;
    }

    cancelExpressionAnalysis(): void {
        this.typeCheckVersion++;
        this.analysisAbortController?.abort();
        this.analysisAbortController = undefined;
        document.getElementById("editor-expression-output-notation")?.removeAttribute("aria-busy");
    }

    async renderSelectedOutput(expressionOutput: HTMLElement): Promise<void> {
        const renderVersion = ++this.expressionRenderVersion;
        this.cancelExpressionAnalysis();

        const selected = this.selected;
        if (selected === undefined) {
            expressionOutput.textContent = "";
            return;
        }
        if (selected.kind === "type") {
            await this.renderCompactLatex(expressionOutput, selected, () => this.expressionRenderVersion, (err) => {
                this.setErrorMessage(err);
            });
            return;
        }

        await this.analyzeSelectedExpression(expressionOutput, selected.expr, renderVersion);
    }

    async analyzeSelectedExpression(
        expressionOutput: HTMLElement,
        expr: Compact.Expr,
        renderVersion: number,
    ): Promise<void> {
        this.clearExpressionOutputHover();
        const analysisVersion = this.typeCheckVersion;
        const controller = new AbortController();
        this.analysisAbortController = controller;
        const environment = this.aliasApiEnvironmentFor({ kind: "expr", expr });
        const isCurrent = (): boolean => renderVersion === this.expressionRenderVersion
            && analysisVersion === this.typeCheckVersion
            && this.selected?.kind === "expr"
            && this.selected.expr === expr;

        expressionOutput.setAttribute("aria-busy", "true");
        let result: Api.TypeCheckResponse;
        try {
            result = await Api.analyzeCompactWithAliases(
                expr,
                environment.aliases,
                environment.typeAliases,
                controller.signal,
            );
        } catch (err: unknown) {
            if (controller.signal.aborted) return;
            const message = err instanceof Error ? err.message : String(err);
            result = { message: "", error: message, path: "" };
        } finally {
            if (this.analysisAbortController === controller) {
                this.analysisAbortController = undefined;
                expressionOutput.removeAttribute("aria-busy");
            }
        }
        if (!isCurrent()) return;

        if (result.message === "") {
            expressionOutput.textContent = "";
        } else {
            expressionOutput.textContent = `\\(${result.message}\\)`;
            const mathJax = await Util.waitForMathJax();
            if (!isCurrent()) return;
            if (mathJax !== undefined) {
                mathJax.typesetClear([expressionOutput]);
                await mathJax.typesetPromise([expressionOutput]);
            }
            if (!isCurrent()) return;
        }

        if (result.error === "") {
            this.clearErrorMessage();
            return;
        }

        this.setErrorMessage(result.error);
        await this.renderTypeErrorDetails(result, analysisVersion);
        if (!isCurrent() || result.path === "") return;

        const exprNode = expressionOutput.querySelector(exprPathSelector(result.path)) as HTMLElement | null;
        if (exprNode === null) {
            console.error("Couldn't find expression with path:", result.path);
            return;
        }
        this.highlightErrorExpr(exprNode);
    }

    async renderCompactLatex(
        expressionOutput: HTMLElement,
        record: ExprOrType | undefined,
        exprRenderVersion: () => number,
        reportError: (err: string) => void,
    ): Promise<void> {
        if (!record) return;
        const renderVersion = exprRenderVersion();

        this.clearExpressionOutputHover();

        if (record === undefined) {
            expressionOutput.textContent = "";
            return;
        }

        let renderLatex: Api.ApiMessage;
        if (isExpr(record)) {
            const environment = this.aliasApiEnvironmentFor(record);
            renderLatex = await Util.whileBusy(expressionOutput, Api.convertToSelectableLatex(record.expr, environment.aliases, environment.typeAliases).catch((err: unknown): Api.ApiMessage => {
                const message = err instanceof Error ? err.message : String(err);
                return { message: "", error: message };
            }));
        } else {
            const environment = this.aliasApiEnvironmentFor(record);
            renderLatex = await Util.whileBusy(expressionOutput, Api.convertTypeToSelectableLatex(record.type, environment.typeAliases).catch((err: unknown): Api.ApiMessage => {
                const message = err instanceof Error ? err.message : String(err);
                return { message: "", error: message };
            }));
        }
        if (renderVersion !== exprRenderVersion()) return;

        if (renderLatex.error !== "") {
            reportError(renderLatex.error);
        }

        if (renderLatex.message === "") {
            expressionOutput.textContent = "";
            return;
        }

        expressionOutput.textContent = `\\(${renderLatex.message}\\)`;

        const mathJax = await Util.waitForMathJax();
        if (mathJax === undefined) return;
        if (renderVersion !== exprRenderVersion()) return;

        mathJax.typesetClear([expressionOutput]);
        await mathJax.typesetPromise([expressionOutput]);
    }

    async renderCompactLatexSource(
        sourceOutput: HTMLElement,
        record: ExprOrType | undefined,
        exprRenderVersion: () => number,
        reportError: (err: string) => void,
    ): Promise<string> {
        if (record === undefined) {
            sourceOutput.textContent = "";
            return "";
        }
        const renderVersion = exprRenderVersion();
        const environment = this.aliasApiEnvironmentFor(record);
        const request = isExpr(record)
            ? Api.convertToCompactLatex(record.expr, environment.aliases, environment.typeAliases)
            : Api.convertTypeToLatexWithAliases(record.type, environment.typeAliases);
        const result = await Util.whileBusy(sourceOutput, request.catch((err: unknown): Api.ApiMessage => {
            const message = err instanceof Error ? err.message : String(err);
            return { message: "", error: message };
        }));

        if (renderVersion !== exprRenderVersion()) return "";
        sourceOutput.textContent = result.message;
        if (result.error !== "") reportError(result.error);
        return result.message;
    }

    renderCompactHaskell(expressionOutput: HTMLElement): string {
        const selected = this.selected;
        if (selected === undefined) {
            expressionOutput.textContent = "";
            return "";
        }

        const haskellString = isExpr(selected)
            ? Compact.exprToHaskell(selected.expr)
            : Compact.typeToHaskell(selected.type);

        expressionOutput.textContent = haskellString;
        return haskellString;
    }

    async renderFormalHaskell(expressionOutput: HTMLElement): Promise<string> {
        const renderVersion = ++this.formalRenderVersion;
        const selected = this.selected;

        if (!isExpr(selected)) {
            expressionOutput.textContent = "Selected element is not an expression. Cannot generate formal haskell notation";
            return "";
        }

        const environment = this.aliasApiEnvironmentFor(selected);
        const result = await Util.whileBusy(expressionOutput, Api.convertToFormal(selected.expr, environment.aliases, environment.typeAliases).catch((err: unknown): Api.ApiMessage => {
            const message = err instanceof Error ? err.message : String(err);
            return { message: "", error: message };
        }));

        if (renderVersion !== this.formalRenderVersion) return "";

        if (result.error !== "") {
            expressionOutput.textContent = result.error;
            return "";
        }

        expressionOutput.textContent = result.message;
        return result.message;
    }

    async renderFormalLatex(expressionOutput: HTMLElement): Promise<string> {
        const renderVersion = ++this.formalLatexRenderVersion;
        const selected = this.selected;

        window.MathJax?.typesetClear?.([expressionOutput]);

        if (!isExpr(selected)) {
            expressionOutput.textContent = "The selected element is not an expression. Cannot generate formal latex.";
            return "";
        }

        const environment = this.aliasApiEnvironmentFor(selected);
        const result = await Util.whileBusy(expressionOutput, Api.convertToFormalLatex(selected.expr, environment.aliases, environment.typeAliases).catch((err: unknown): Api.ApiMessage => {
            const message = err instanceof Error ? err.message : String(err);
            return { message: "", error: message };
        }));

        if (renderVersion !== this.formalLatexRenderVersion) return "";

        if (result.error !== "") {
            expressionOutput.textContent = result.error;
            return "";
        }

        if (result.message === "") {
            expressionOutput.textContent = "";
            return "";
        }

        expressionOutput.textContent = `\\(${result.message}\\)`;

        const mathJax = await Util.waitForMathJax();
        if (mathJax === undefined) return "";
        if (renderVersion !== this.formalLatexRenderVersion) return "";

        mathJax.typesetClear([expressionOutput]);
        await mathJax.typesetPromise([expressionOutput]);
        return result.message;
    }

    async renderTypeValue(expressionOutput: HTMLElement): Promise<string> {
        const renderVersion = ++this.typeRenderVersion;
        const selected = this.selected;

        if (!isExpr(selected)) {
            expressionOutput.textContent = "The selected element is not an expression. Cannot generate type value.";
            return "";
        }

        const environment = this.aliasApiEnvironmentFor(selected);
        const result = await Util.whileBusy(expressionOutput, Api.getCompactTypeHaskell(selected.expr, environment.aliases, environment.typeAliases).catch((err: unknown): Api.ApiMessage => {
            const message = err instanceof Error ? err.message : String(err);
            return { message: "", error: message };
        }));

        if (renderVersion !== this.typeRenderVersion) return "";

        if (result.error !== "") {
            this.setErrorMessage(result.error);
        }

        expressionOutput.textContent = result.message;
        return result.message;
    }

    clearExpressionOutputHover(): void {
        document
            .querySelectorAll(".expr-output-hovered")
            .forEach(hover => hover.classList.remove("expr-output-hovered"));
        this.hoveredExpressionOutput = undefined;
    }

    setExpressionOutputHover(path: string): void {
        this.clearExpressionOutputHover();

        const expressionOutput = document.getElementById("editor-expression-output-notation");
        if (expressionOutput === null) return;

        const match = expressionOutput.querySelector(exprPathSelector(path));
        match?.classList.add("expr-output-hovered");
    }

    setSidebarEmpty(): void {
        const sidebarEmpty = document.getElementById("sidebar-empty-state")!;
        const sidebarSelected = document.getElementById("sidebar-selected-state")!;

        sidebarEmpty.classList.remove("hidden");
        sidebarSelected.classList.add("hidden");
        this.setExpressionTitle("N/A");
    }

    renderSidebar(): void {
        if (this.selected === undefined) return;

        const sidebarEmpty = document.getElementById("sidebar-empty-state")!;
        const sidebarSelected = document.getElementById("sidebar-selected-state")!;
        const selectedContent = document.getElementById("sidebar-selected-content")!;

        sidebarEmpty.classList.add("hidden");
        sidebarSelected.classList.remove("hidden");

        if (this.selected.kind === "expr") {
            this.addExprParameter(selectedContent, this.selected.expr, "root");
        }
        else {
            this.addTypeParameter(selectedContent, this.selected.type, "root");
        }
    }

    resetSidebar(): void {
        this.sidebarRefresh.clear();
        const selectedContent = document.getElementById("sidebar-selected-content")!;
        selectedContent.replaceChildren();
        selectedContent.innerHTML = `<code id="sidebar-selected-content-expr"></code>`
    }

    async updateSelected(): Promise<void> {
        this.scheduleAutosave();
        this.clearErrorMessage();
        this.clearErrorExpr();
        this.clearUnfoldOutput();
        this.cancelEditRender();
        this.cancelExpressionAnalysis();
        this.expressionRenderVersion++;
        this.editRenderTimer = window.setTimeout(() => {
            this.editRenderTimer = undefined;
            const expressionOutput = document.getElementById("editor-expression-output-notation");
            if (expressionOutput !== null) void this.renderSelectedOutput(expressionOutput);
        }, EDIT_RENDER_DEBOUNCE_MS);
    }

    clearUnfoldOutput(): void {
        const unfoldOutput = document.getElementById("editor-unfolding-output");
        if (!unfoldOutput) return;

        unfoldOutput.replaceChildren();
        unfoldOutput.classList.add("hidden");
        this.rootUnfoldNode = undefined;

        this.removeNodeHighlight(document);
    }

    initGotoRootButton(): void {
        const button = document.getElementById("goto-root-btn") as HTMLButtonElement | null;
        if (button === null) return;

        button.addEventListener("click", () => {
            if (this.root !== undefined) {
                this.setSelected(this.root, "root");
            }
        });
    }

    initCopyButtons(): void {
        const compactLatex = async (): Promise<string> => {
            if (this.selected === undefined) return "";
            const selected = this.selected;
            const environment = this.aliasApiEnvironmentFor(selected);
            const latex = isExpr(selected)
                ? await Api.convertToCompactLatex(selected.expr, environment.aliases, environment.typeAliases)
                : await Api.convertTypeToLatexWithAliases(selected.type, environment.typeAliases);
            if (latex.error !== "") {
                this.setErrorMessage(latex.error);
                console.error("failed to fetch latex:", latex.error);
            }
            if (latex.message === "") {
                return "";
            }
            return latex.message;
        };
        this.initCopyButton("copy-compact-notation-btn", compactLatex);
        this.initCopyButton("copy-compact-notation-panel-btn", compactLatex);
        this.initCopyButton("copy-formal-notation-panel-btn", async (): Promise<string> => {
            return this.panelCopyButtonState.formalLatex;
        });
        this.initCopyButton("copy-compact-haskell-notation-panel-btn", async (): Promise<string> => {
            return this.panelCopyButtonState.compactHaskell;
        });
        this.initCopyButton("copy-formal-haskell-notation-panel-btn", async (): Promise<string> => {
            return this.panelCopyButtonState.formalHaskell;
        });
        this.initCopyButton("copy-type-value-btn", async (): Promise<string> => {
            return this.panelCopyButtonState.typeValue;
        });
    }

    initCopyButton(buttonId: string, getText: () => Promise<string>): void {
        const button = document.getElementById(buttonId) as HTMLButtonElement | null;
        if (button === null) return;

        button.addEventListener("click", async () => {
            const text = await getText();
            if (text === "") return;

            button.disabled = true;
            try {
                await Util.copyTextToClipboard(text);
                button.textContent = "Copied";
                window.setTimeout(() => {
                    button.textContent = "Copy";
                }, 1200);
            } catch (err: unknown) {
                console.error(err);
                button.textContent = "Failed";
                window.setTimeout(() => {
                    button.textContent = "Copy";
                }, 1200);
            } finally {
                button.disabled = false;
            }
        });
    }

    windowOpen(): boolean {
        return this.extraInfoWindowOpen || this.searchWindowOpen || this.compareWindowOpen || this.commandWindowOpen;
    }

    initExtraInfoWindow(): void {
        const button = document.getElementById("editor-extra-info-btn");
        const closeButton = document.getElementById("editor-extra-info-close-btn");
        const backdrop = document.getElementById("editor-backdrop");
        if (button === null || closeButton === null) return;

        button.addEventListener("click", () => {
            this.openExtraInfoWindow();
        });
        closeButton.addEventListener("click", () => this.closeExtraInfoWindow());
        backdrop?.addEventListener("click", () => this.closeOpenWindow());
    }

    async openExtraInfoWindow(): Promise<void> {
        if (this.windowOpen()) return;

        const backdrop = document.getElementById("editor-backdrop");
        const extraInfoWindow = document.getElementById("editor-extra-info-window");
        const leftPane = document.getElementById("editor-left-pane");
        const rightPane = document.getElementById("editor-right-pane");
        const compactNotationOut = document.getElementById("editor-compact-notation-out");
        const compactLatexSource = document.getElementById("editor-compact-latex-source");
        const formalNotationOut = document.getElementById("editor-formal-notation-out");
        const compactHaskellNotationOut = document.getElementById("editor-compact-haskell-notation-out");
        const formalHaskellNotationOut = document.getElementById("editor-formal-haskell-notation-out");
        const typeValueNotationOut = document.getElementById("editor-type-value-out");
        if (backdrop === null || extraInfoWindow === null || leftPane === null || rightPane === null ||
            compactNotationOut === null || compactLatexSource === null || formalNotationOut === null || compactHaskellNotationOut === null ||
            formalHaskellNotationOut === null || typeValueNotationOut === null) return;

        this.extraInfoWindowOpen = true;
        const windowVersion = ++this.extraInfoWindowVersion;

        if (document.activeElement instanceof HTMLElement) document.activeElement.blur();
        backdrop.classList.remove("hidden");
        extraInfoWindow.classList.remove("hidden");
        rightPane.inert = true;
        leftPane.inert = true;

        const compactRenderVersion = ++this.compactPanelRenderVersion;
        this.panelCopyButtonState.compactHaskell = this.renderCompactHaskell(compactHaskellNotationOut);

        const [, , formalLatex, formalHaskell, typeValue] = await Promise.all([
            this.renderCompactLatex(compactNotationOut, this.selected, () => {
                return compactRenderVersion === this.compactPanelRenderVersion ? compactRenderVersion : -1;
            }, (err) => {
                if (windowVersion === this.extraInfoWindowVersion && this.extraInfoWindowOpen) this.setErrorMessage(err);
            }),
            this.renderCompactLatexSource(compactLatexSource, this.selected, () => {
                return compactRenderVersion === this.compactPanelRenderVersion ? compactRenderVersion : -1;
            }, (err) => {
                if (windowVersion === this.extraInfoWindowVersion && this.extraInfoWindowOpen) this.setErrorMessage(err);
            }),
            this.renderFormalLatex(formalNotationOut),
            this.renderFormalHaskell(formalHaskellNotationOut),
            this.renderTypeValue(typeValueNotationOut),
        ]);
        if (windowVersion !== this.extraInfoWindowVersion || !this.extraInfoWindowOpen) return;
        this.panelCopyButtonState.formalLatex = formalLatex;
        this.panelCopyButtonState.formalHaskell = formalHaskell;
        this.panelCopyButtonState.typeValue = typeValue;
    }

    closeExtraInfoWindow(): void {
        if (!this.extraInfoWindowOpen) return;

        this.extraInfoWindowOpen = false;
        this.extraInfoWindowVersion++;
        this.compactPanelRenderVersion++;
        this.formalRenderVersion++;
        this.formalLatexRenderVersion++;
        this.typeRenderVersion++;

        const backdrop = document.getElementById("editor-backdrop");
        const extraInfoWindow = document.getElementById("editor-extra-info-window");
        const leftPane = document.getElementById("editor-left-pane");
        const rightPane = document.getElementById("editor-right-pane");
        backdrop?.classList.add("hidden");
        extraInfoWindow?.classList.add("hidden");
        if (rightPane !== null) rightPane.inert = false;
        if (leftPane !== null) leftPane.inert = false;
    }

    setExprListVisible(visible: boolean): void {
        const sidebar = document.getElementById("editor-expression-list-sidebar");
        if (sidebar === null) return;
        if (!this.expressionListMediaQuery.matches) {
            this.desktopExprListVisible = visible;
        }
        sidebar.classList.toggle("hidden", !visible);
        document.getElementById("editor-left-pane")?.classList.toggle("collapsed", !visible);
        this.applyPaneLayout();
    }

    toggleExprList(): void {
        const sidebar = document.getElementById("editor-expression-list-sidebar");
        if (sidebar === null) return;
        this.setExprListVisible(sidebar.classList.contains("hidden"));
    }

    initExpressionList(): void {
        const showExprListBtn = document.getElementById("show-expression-list-sidebar");
        if (showExprListBtn === null) return;

        showExprListBtn.addEventListener("click", () => this.toggleExprList());

        const addExprShortcutBtn = document.getElementById("add-expr-shortcut-btn");
        if (!addExprShortcutBtn) return;
        this.initMenuButton(addExprShortcutBtn, ["Expression", "Type"], (opt) => {
            this.startInlineAdd(opt === "Type" ? "type" : "expr");
        });
    }

    initCommandWindow(): void {
        const commandWindow = document.getElementById("editor-command-window");
        if (!commandWindow) return;
    }

    openCommandWindow(): void {
        if (this.windowOpen()) return;

        const commandWindow = document.getElementById("editor-command-window");
        const leftPane = document.getElementById("editor-left-pane");
        const backdrop = document.getElementById("editor-backdrop");
        const rightPane = document.getElementById("editor-right-pane");
        if (backdrop === null || leftPane === null || rightPane === null || commandWindow === null) return;

        this.commandWindowOpen = true;

        const container = document.createElement("div");
        container.className = "editor-picker-window-content";

        const commandInput = document.createElement("input");
        commandInput.type = "text";
        commandInput.setAttribute("aria-label", "Search commands");
        commandInput.className = "editor-picker-window-input";

        const dropdown = document.createElement("div");
        dropdown.className = "editor-picker-window-options hidden";

        container.appendChild(commandInput);
        container.appendChild(dropdown);
        commandWindow.replaceChildren(container);

        this.attachSearch(commandInput, dropdown, Object.values(EditorCommands), (opt) => {
            this.closeCommandWindow();

            const command = opt as EditorCommands;

            switch (command) {
                case EditorCommands.CREATE_EXPRESSION:
                    this.startInlineAdd("expr");
                    break;
                case EditorCommands.CREATE_TYPE:
                    this.startInlineAdd("type");
                    break;
                case EditorCommands.OPEN_SEARCH_BAR:
                    this.openSearchWindow();
                    break;
                case EditorCommands.OPEN_EXTRA_INFO_WINDOW:
                    this.openExtraInfoWindow();
                    break;
                case EditorCommands.OPEN_COMPARE_WINDOW:
                    this.openCompareWindow();
                    break;
                case EditorCommands.TOGGLE_SIDEBAR:
                    this.toggleExprList();
                    break;
                case EditorCommands.GOTO_ROOT:
                    if (this.root !== undefined) {
                        this.setSelected(this.root, "root");
                    }
                    break;
                case EditorCommands.IMPORT_PROJECT:
                    const importInput = document.getElementById("import-project-input") as HTMLInputElement | null;
                    importInput?.click();
                    break;
                case EditorCommands.EXPORT_PROJECT:
                    this.exportWorkspace();
                    break;
            }
        });

        backdrop.classList.remove("hidden");
        commandWindow.classList.remove("hidden");
        rightPane.inert = true;
        leftPane.inert = true;
        commandInput.focus();
    }

    closeCommandWindow(): void {
        if (!this.commandWindowOpen) return;

        this.commandWindowOpen = false;

        const leftPane = document.getElementById("editor-left-pane");
        const backdrop = document.getElementById("editor-backdrop");
        const rightPane = document.getElementById("editor-right-pane");
        const commandWindow = document.getElementById("editor-command-window");

        commandWindow?.classList.add("hidden");
        commandWindow?.replaceChildren();
        backdrop?.classList.add("hidden");
        if (rightPane !== null) rightPane.inert = false;
        if (leftPane !== null) leftPane.inert = false;
    }


    openSearchWindow(): void {
        if (this.windowOpen()) return;

        const leftPane = document.getElementById("editor-left-pane");
        const backdrop = document.getElementById("editor-backdrop");
        const rightPane = document.getElementById("editor-right-pane");
        const searchWindow = document.getElementById("editor-search-window");
        if (backdrop === null || leftPane === null || rightPane === null || searchWindow === null) return;

        this.searchWindowOpen = true;

        const container = document.createElement("div");
        container.className = "editor-picker-window-content";

        const searchInput = document.createElement("input");
        searchInput.type = "text";
        searchInput.setAttribute("aria-label", "Search expressions and types");
        searchInput.className = "editor-picker-window-input";

        const dropdown = document.createElement("div");
        dropdown.className = "editor-picker-window-options hidden";

        container.appendChild(searchInput);
        container.appendChild(dropdown);
        searchWindow.replaceChildren(container);

        const options = this.expressionList.map(rec => rec.name);
        this.attachSearch(searchInput, dropdown, options, (name) => {
            const record = this.expressionList.find((record) => record.name === name);
            if (record === undefined) return;

            this.setRoot(record);
            this.closeSearchWindow();
        });

        backdrop.classList.remove("hidden");
        searchWindow.classList.remove("hidden");
        rightPane.inert = true;
        leftPane.inert = true;
        searchInput.focus();
    }

    closeSearchWindow(): void {
        if (!this.searchWindowOpen) return;

        this.searchWindowOpen = false;

        const leftPane = document.getElementById("editor-left-pane");
        const backdrop = document.getElementById("editor-backdrop");
        const rightPane = document.getElementById("editor-right-pane");
        const searchWindow = document.getElementById("editor-search-window");

        searchWindow?.classList.add("hidden");
        searchWindow?.replaceChildren();
        backdrop?.classList.add("hidden");
        if (rightPane !== null) rightPane.inert = false;
        if (leftPane !== null) leftPane.inert = false;
    }

    closeOpenWindow(): void {
        if (this.extraInfoWindowOpen) {
            this.closeExtraInfoWindow();
        } else if (this.searchWindowOpen) {
            this.closeSearchWindow();
        } else if (this.compareWindowOpen) {
            this.closeCompareWindow();
        } else if (this.commandWindowOpen) {
            this.closeCommandWindow();
        }
    }

    initCompareButton(): void {
        const button = document.getElementById("compare-btn") as HTMLButtonElement | null;
        if (button === null) return;

        button.addEventListener("click", () => {
            this.openCompareWindow();
        });
    }

    openCompareWindow(): void {
        if (this.windowOpen()) return;

        const leftPane = document.getElementById("editor-left-pane");
        const backdrop = document.getElementById("editor-backdrop");
        const rightPane = document.getElementById("editor-right-pane");
        const compareWindow = document.getElementById("editor-compare-window");
        const result = document.getElementById("editor-compare-window-result");
        const compareButton = document.getElementById("editor-compare-window-btn") as HTMLButtonElement;
        const aValueSearch = document.getElementById("editor-compare-window-value-a-search");
        const aValueName = document.getElementById("editor-compare-window-value-a-name");
        const aValueOutput = document.getElementById("editor-compare-window-value-a-output");
        const bValueSearch = document.getElementById("editor-compare-window-value-b-search");
        const bValueName = document.getElementById("editor-compare-window-value-b-name");
        const bValueOutput = document.getElementById("editor-compare-window-value-b-output");
        if (!leftPane || !backdrop || !rightPane || !compareWindow || !result || !compareButton
            || !aValueSearch || !aValueName || !aValueOutput || !bValueSearch || !bValueName || !bValueOutput) return;

        this.compareWindowOpen = true;
        this.compareRequestVersion++;
        const compareWindowVersion = ++this.compareWindowVersion;

        const options = this.expressionList.map(rec => rec.name);

        let leftSelection: Api.ComparableApiValue | undefined = undefined;
        let rightSelection: Api.ComparableApiValue | undefined = undefined;

        compareButton.disabled = true;

        const updateEnabled = () => {
            compareButton.disabled = leftSelection === undefined || rightSelection === undefined;
        };

        let aValue: ExprOrTypeRecord | undefined;
        let bValue: ExprOrTypeRecord | undefined;

        let aValueRenderVersion = 0;
        let bValueRenderVersion = 0;

        this.addSearch(aValueSearch, options, async (opt) => {
            const i = this.findRecord(opt);
            if (i === - 1) return;
            this.compareRequestVersion++;
            aValue = this.expressionList[i]!;
            leftSelection = aValue.kind === "expr"
                ? { kind: "expr", value: aValue.expr }
                : { kind: "type", value: aValue.type };
            updateEnabled();
            aValueName.textContent = opt;

            aValueRenderVersion += 1;
            this.renderCompactLatex(aValueOutput, aValue, () => {
                return compareWindowVersion === this.compareWindowVersion ? aValueRenderVersion : -1;
            }, (err) => {
                console.error("err:", err);
            });
        }, "Value A");

        this.addSearch(bValueSearch, options, async (opt) => {
            const i = this.findRecord(opt);
            if (i === - 1) return;
            this.compareRequestVersion++;
            bValue = this.expressionList[i]!;
            rightSelection = bValue.kind === "expr"
                ? { kind: "expr", value: bValue.expr }
                : { kind: "type", value: bValue.type };
            updateEnabled();
            bValueName.textContent = opt;

            bValueRenderVersion += 1;
            this.renderCompactLatex(bValueOutput, bValue, () => {
                return compareWindowVersion === this.compareWindowVersion ? bValueRenderVersion : -1;
            }, (err) => {
                console.error("err:", err);
            });
        }, "Value B");

        compareButton.onclick = async () => {
            if (leftSelection === undefined || rightSelection === undefined) return;
            const requestVersion = ++this.compareRequestVersion;
            const requestLeft = leftSelection;
            const requestRight = rightSelection;
            compareButton.disabled = true;
            result.classList.remove("editor-compare-window-error", "hidden");
            try {
                const environment = this.aliasApiEnvironmentFor(
                    requestLeft.kind === "expr"
                        ? { kind: "expr", expr: requestLeft.value }
                        : { kind: "type", type: requestLeft.value },
                    requestRight.kind === "expr"
                        ? { kind: "expr", expr: requestRight.value }
                        : { kind: "type", type: requestRight.value },
                );
                const message = await Api.valuesIdentical(
                    requestLeft,
                    requestRight,
                    environment.aliases,
                    environment.typeAliases,
                );
                if (requestVersion !== this.compareRequestVersion || !this.compareWindowOpen) return;
                if (message.error !== "") {
                    result.textContent = message.error;
                    result.classList.add("editor-compare-window-error");
                } else {
                    result.textContent = message.identical ? "Identical." : "Not identical.";
                    result.classList.remove("editor-compare-window-error");
                }
            } catch (err) {
                if (requestVersion !== this.compareRequestVersion || !this.compareWindowOpen) return;
                result.textContent = err instanceof Error ? err.message : "Comparison failed.";
                result.classList.add("editor-compare-window-error");
            } finally {
                if (requestVersion === this.compareRequestVersion && this.compareWindowOpen) {
                    updateEnabled();
                }
            }
        };

        backdrop.classList.remove("hidden");
        compareWindow.classList.remove("hidden");
        rightPane.inert = true;
        leftPane.inert = true;
    }

    closeCompareWindow(): void {
        if (!this.compareWindowOpen) return;

        this.compareWindowOpen = false;
        this.compareRequestVersion++;
        this.compareWindowVersion++;

        const leftPane = document.getElementById("editor-left-pane");
        const backdrop = document.getElementById("editor-backdrop");
        const rightPane = document.getElementById("editor-right-pane");
        const result = document.getElementById("editor-compare-window-result");
        const compareWindow = document.getElementById("editor-compare-window");
        const aValueSearch = document.getElementById("editor-compare-window-value-a-search");
        const aValueName = document.getElementById("editor-compare-window-value-a-name");
        const aValueOutput = document.getElementById("editor-compare-window-value-a-output");
        const bValueSearch = document.getElementById("editor-compare-window-value-b-search");
        const bValueName = document.getElementById("editor-compare-window-value-b-name");
        const bValueOutput = document.getElementById("editor-compare-window-value-b-output");
        if (!aValueOutput || !bValueOutput || !result) return;

        const compareButton = document.getElementById("editor-compare-window-btn") as HTMLButtonElement | null;
        if (compareButton !== null) compareButton.onclick = null;

        const mathjax = window.MathJax;
        if (Util.isReadyMathJax(mathjax)) {
            mathjax.typesetClear([aValueOutput, bValueOutput]);
        }

        aValueSearch?.replaceChildren();
        bValueSearch?.replaceChildren();
        if (aValueName) aValueName.textContent = "";
        if (bValueName) bValueName.textContent = "";

        aValueOutput.replaceChildren();
        bValueOutput.replaceChildren();

        result.classList.add("hidden");
        result.textContent = "";

        compareWindow?.classList.add("hidden");
        backdrop?.classList.add("hidden");
        if (rightPane !== null) rightPane.inert = false;
        if (leftPane !== null) leftPane.inert = false;
    }

    // `rightClickListener` is only meant to handle options other than "Copy" and "Paste"
    // A listener will automatically handle those
    addExprParameter(
        node: HTMLElement,
        expr: Compact.Expr,
        path: string,
        label: string = "",
        lockType: boolean = false,
        collapsed: boolean = false,
        rightClickOptions: string[] = [
            "Copy",
            "Paste",
        ],
        rightClickListener: ((opt: string) => void) | undefined = undefined,
    ): HTMLDivElement {
        const isChildExpression = label !== "";

        const exprDiv = document.createElement("div");
        exprDiv.className = isChildExpression
            ? "editor-parameter editor-expression-parameter editor-expression-child"
            : "editor-expression";
        if (isChildExpression && path !== "" && path !== "root") {
            exprDiv.dataset.editorExprPath = path;
        }


        let collapseButton: HTMLButtonElement | undefined;

        if (isChildExpression) {
            this.addClickableLabel(exprDiv, label, () => {
                this.setSelected({ kind: "expr", expr: expr }, this.pathFromSelected(path));
            });
        }

        const row = document.createElement("div");
        row.className = isChildExpression
            ? "editor-expression-row editor-expression-child-row"
            : "editor-expression-row";

        const expressionKind = document.createElement("p")
        expressionKind.className = "editor-expression-kind";
        expressionKind.innerText = expr.kind;
        row.appendChild(expressionKind);

        const parameterList = document.createElement("div");
        parameterList.className = "editor-parameter-list";

        this.addExprParameters(parameterList, expr, path);

        const refreshNode = () => {
            parameterList.replaceChildren();
            this.addExprParameters(parameterList, expr, path);
            expressionKind.innerText = expr.kind;
        };
        this.sidebarRefresh.set(expr, refreshNode);

        exprDiv.addEventListener("contextmenu", (event) => {
            event.preventDefault();
            event.stopPropagation();
            const listener = async (opt: string) => {
                if (rightClickListener !== undefined) {
                    rightClickListener(opt);
                }
                switch (opt) {
                    case "Copy":
                        this.clipboard.expr = Compact.cloneCompactExpr(expr);
                        break;
                    case "Paste":
                        if (!this.clipboard.expr) return;
                        if (lockType && this.clipboard.expr.kind !== "Var") {
                            this.createMessageBox(event.clientX, event.clientY, "This slot only holds a variable");
                            return;
                        }
                        const replacement = Compact.cloneCompactExpr(this.clipboard.expr);
                        this.mutateIndexedSubtree(expr, () => {
                            replaceObjectContents(expr, replacement);
                        });
                        refreshNode();
                        this.updateSelected();
                        break;
                }
            }
            this.openRightClickMenu(event.clientX, event.clientY, rightClickOptions, listener);
        });

        if (!lockType) {
            this.addSearch(row, Util.COMPACT_KINDS_ALL, (exprKind) => {
                const nextExpr = Compact.createDefaultExpr(exprKind as ExprKind);
                let firstExpr: ExprRecord | undefined;
                for (const rec of this.expressionList) {
                    if (rec.kind === "expr") {
                        firstExpr = rec;
                        break;
                    }
                }

                if (nextExpr.kind === "AliasRef" && firstExpr !== undefined) {
                    nextExpr.name = firstExpr.name;
                }
                this.mutateIndexedSubtree(expr, () => {
                    replaceObjectContents(expr, nextExpr);
                });
                refreshNode();
                this.updateSelected();
            })
        }

        if (isChildExpression) {
            const exprBody = document.createElement("div");
            exprBody.className = "editor-expression-child-body";

            collapseButton = document.createElement("button");
            collapseButton.className = "editor-child-expression-collapse";

            if (collapsed) {
                collapseButton.innerText = "Expand";
                exprDiv.classList.add("collapsed");
                exprBody.classList.add("hidden");
            } else {
                collapseButton.innerText = "Collapse";
            }

            collapseButton.addEventListener("click", () => {
                const isCollapsed = exprDiv.classList.toggle("collapsed");
                exprBody.classList.toggle("hidden", isCollapsed);
                collapseButton!.innerText = isCollapsed ? "Expand" : "Collapse";
            });
            row.appendChild(collapseButton);

            exprBody.appendChild(parameterList);
            exprDiv.appendChild(row);
            exprDiv.appendChild(exprBody);
            node.appendChild(exprDiv);

            return exprDiv;
        }

        exprDiv.appendChild(row);
        exprDiv.appendChild(parameterList);
        node.appendChild(exprDiv);

        return exprDiv;
    }

    addListParameter(
        node: HTMLElement,
        expressions: { kind: "expr", list: Compact.Expr[] } | { kind: "type", list: Compact.Type[] },
        path: string,
        addExpr: () => { index: number, expr: Compact.Expr | Compact.Type },
        moveExpr: (startIndex: number, endIndex: number) => void,
        deleteExpr: (index: number) => void,
        minimumLength: number = 0,
    ): void {
        const exprList = document.createElement("div");
        exprList.className = "editor-expression-list-parameter";

        const dropIndicator = document.createElement("div");
        dropIndicator.className = "editor-expression-list-drop-indicator";

        let exprNodes: HTMLElement[] = [];

        let dragging: HTMLElement | undefined = undefined;
        let dropIndex = -1;
        let startX = 0;
        let startY = 0;

        const rightClickOpts = (): string[] => expressions.list.length > minimumLength
            ? ["Copy", "Paste", "Delete"]
            : ["Copy", "Paste"];

        const rightClickListener = (exprIndex: number) => {
            return (opt: string) => {
                switch (opt) {
                    case "Delete":
                        if (expressions.list.length <= minimumLength) return;
                        deleteExpr(exprIndex);
                        exprList.removeChild(exprNodes[exprIndex]);
                        renderExprNodes();
                        this.updateSelected();
                        break;
                    default:
                        console.log("clicked:", opt);
                        break;
                }
            };
        };

        const hideDropIndicator = (): void => {
            dropIndicator.classList.remove("visible");
            dropIndicator.style.top = "";
        };

        const rawDropIndexAt = (clientY: number): number => {
            const listTop = exprList.getBoundingClientRect().top;
            for (let i = 0; i < exprNodes.length; i += 1) {
                const exprNode = exprNodes[i];
                const midpoint = listTop + exprNode.offsetTop + exprNode.offsetHeight / 2;
                if (clientY < midpoint) return i;
            }
            return exprNodes.length;
        };

        const showDropIndicator = (rawDropIndex: number, finalDropIndex: number, startIndex: number): void => {
            if (exprNodes.length < 2 || finalDropIndex === startIndex) {
                hideDropIndicator();
                return;
            }

            const top = rawDropIndex >= exprNodes.length
                ? exprNodes[exprNodes.length - 1].offsetTop + exprNodes[exprNodes.length - 1].offsetHeight
                : exprNodes[rawDropIndex].offsetTop;
            dropIndicator.style.top = `${top}px`;
            dropIndicator.classList.add("visible");
        };

        const makeDraggable = (exprNode: HTMLElement, index: number): void => {
            exprNode.addEventListener("pointerdown", (event) => {
                if (event.button !== 0) return;

                const target = event.target;
                // we want to ignore drag events if the user is trying to edit something
                if (target instanceof Element && target.closest("button, input, select, textarea, label, [contenteditable='true']") !== null) return;
                if (dragging && dragging !== exprNode) return;

                const rightPane = document.getElementById("editor-right-pane");
                dragging = exprNode;
                dropIndex = index;
                startX = event.clientX;
                startY = event.clientY;

                rightPane?.classList.add("editor-pane-dragging");
                exprNode.classList.add("editor-draggable-list-item");
                exprNode.setPointerCapture(event.pointerId);
                event.preventDefault();
            })

            exprNode.addEventListener("pointermove", (event) => {
                if (dragging !== exprNode) return;

                const dx = event.clientX - startX;
                const dy = event.clientY - startY;
                exprNode.style.transform = `translate(${dx}px, ${dy}px)`;

                const rawDropIndex = rawDropIndexAt(event.clientY);
                dropIndex = rawDropIndex > index ? rawDropIndex - 1 : rawDropIndex;
                showDropIndicator(rawDropIndex, dropIndex, index);
            })

            const stopDragging = (event: PointerEvent, shouldMove: boolean): void => {
                if (dragging !== exprNode) return;

                const finalDropIndex = dropIndex;
                dragging = undefined;
                dropIndex = -1;
                document.getElementById("editor-right-pane")?.classList.remove("editor-pane-dragging");
                exprNode.classList.remove("editor-draggable-list-item");
                exprNode.style.transform = "";
                hideDropIndicator();
                if (exprNode.hasPointerCapture(event.pointerId)) {
                    exprNode.releasePointerCapture(event.pointerId);
                }

                if (shouldMove && finalDropIndex !== index && finalDropIndex >= 0) {
                    // swap collapse state
                    const startIsCollapsed = exprNode.classList.contains("collapsed");
                    const finalDropNode = exprList.children.item(finalDropIndex)
                    if (!finalDropNode) {
                        console.error("no final drop node");
                        return;
                    }
                    const endEndIsCollapsed = finalDropNode.classList.contains("collapsed");

                    exprNode.classList.toggle("collapsed", endEndIsCollapsed);
                    finalDropNode.classList.toggle("collapsed", startIsCollapsed);

                    moveExpr(index, finalDropIndex);
                    renderExprNodes();
                    this.updateSelected();
                }
            }

            exprNode.addEventListener("pointerup", (event) => stopDragging(event, true))
            exprNode.addEventListener("pointercancel", (event) => stopDragging(event, false))
        }

        const addParam = (et: Compact.Expr | Compact.Type, index: number, collapseState: boolean): HTMLElement => {
            let exprNode;
            if (expressions.kind === "expr") {
                exprNode = this.addExprParameter(
                    exprList,
                    et as Compact.Expr,
                    `${path}.item${index}`,
                    `[${index}]`,
                    false,
                    collapseState,
                    rightClickOpts(),
                    rightClickListener(index),
                );
            } else {
                exprNode = this.addTypeParameter(
                    exprList,
                    et as Compact.Type,
                    `${path}.item${index}`,
                    `[${index}]`,
                    rightClickOpts(),
                    rightClickListener(index),
                );
            }
            return exprNode;
        }

        const renderExprNodes = (): void => {
            // this works but we need a better solution to preserve collapse state
            const collapseState: boolean[] = Array(exprList.children.length);
            for (let i = 0; i < exprList.children.length; i++) {
                const exprDiv = exprList.children.item(i);
                if (!exprDiv) continue;
                collapseState[i] = exprDiv.classList.contains("collapsed");
            }

            exprList.replaceChildren();

            exprNodes = [];
            for (let i = 0; i < expressions.list.length; i += 1) {
                const et = expressions.list[i];
                const exprNode = addParam(et, i, collapseState[i]);
                exprNodes.push(exprNode);
                makeDraggable(exprNode, i);
            }
            exprList.appendChild(dropIndicator);
        };

        renderExprNodes();

        const addElementBtn = document.createElement("button");
        addElementBtn.className = "editor-expression-list-parameter-add-btn";
        addElementBtn.textContent = "+";
        addElementBtn.addEventListener("click", () => {
            const et = addExpr();
            const exprNode = addParam(et.expr, et.index, false);
            exprNodes.push(exprNode);
            makeDraggable(exprNode, et.index);
            exprList.appendChild(dropIndicator);
            this.updateSelected();
        });

        node.appendChild(exprList);
        node.appendChild(addElementBtn);

    }

    addLabel(node: HTMLElement, label: string): void {
        const p = document.createElement("p");
        p.className = "editor-parameter-label";
        p.innerText = label;
        node.appendChild(p);
    }

    addClickableLabel(node: HTMLElement, label: string, listener: () => void): void {
        const btn = document.createElement("button");
        btn.className = "editor-parameter-clickable-label";
        btn.innerText = label;
        node.appendChild(btn);
        btn.addEventListener("click", listener);
    }

    attachSearch(input: HTMLInputElement, dropdown: HTMLElement, options: string[], listener: (opt: string) => void, selectedValue?: string): void {
        restrictInputToAscii(input);
        let selectedIndex = -1;
        let currentSorted: string[] = [];
        let currentValue = selectedValue ?? "";

        input.value = currentValue;

        function endSearch(value?: string) {
            dropdown.classList.add("hidden");
            if (selectedValue === undefined) {
                input.value = "";
                return;
            }
            if (value !== undefined) currentValue = value;
            input.value = currentValue;
        }

        function updateDropdown() {
            const query = input.value;
            currentSorted = query === ""
                ? [...options]
                : [...options].sort(
                    (a, b) => Util.stringDistance(query, a) - Util.stringDistance(query, b)
                );
            selectedIndex = -1;
            dropdown.innerHTML = "";
            if (currentSorted.length === 0) {
                dropdown.classList.add("hidden");
                return;
            }
            for (let i = 0; i < currentSorted.length; i++) {
                const item = document.createElement("button");
                item.className = "editor-picker-option";
                item.textContent = currentSorted[i];
                item.addEventListener("pointermove", () => {
                    if (selectedIndex === i) return;
                    selectedIndex = i;
                    highlightSelected();
                });
                item.addEventListener("click", (e) => {
                    e.preventDefault();
                    listener(currentSorted[i]);
                    endSearch(currentSorted[i]);
                });
                dropdown.appendChild(item);
            }
            dropdown.classList.remove("hidden");
        }

        function highlightSelected() {
            const items = dropdown.querySelectorAll(".editor-picker-option");
            items.forEach((el, i) => {
                el.classList.toggle("is-highlighted", i === selectedIndex);
                if (i === selectedIndex) {
                    el.scrollIntoView({ block: "nearest" });
                }
            });
        }

        input.addEventListener("input", updateDropdown);

        input.addEventListener("keydown", (e) => {
            if (e.key === "ArrowDown") {
                e.preventDefault();
                if (currentSorted.length === 0) return;
                selectedIndex = (selectedIndex + 1) % currentSorted.length;
                highlightSelected();
            } else if (e.key === "ArrowUp") {
                e.preventDefault();
                if (currentSorted.length === 0) return;
                selectedIndex =
                    selectedIndex <= 0
                        ? currentSorted.length - 1
                        : selectedIndex - 1;
                highlightSelected();
            } else if (e.key === "Enter") {
                e.preventDefault();
                if (currentSorted.length === 0) return;
                const idx = selectedIndex >= 0 ? selectedIndex : 0;
                listener(currentSorted[idx]);
                endSearch(currentSorted[idx]);
            }
        });

        input.addEventListener("focus", updateDropdown);

        input.addEventListener("blur", () => {
            setTimeout(() => {
                dropdown.classList.add("hidden");
                if (selectedValue !== undefined) input.value = currentValue;
            }, 150);
        });
    }

    addSearch(node: HTMLElement, options: string[], listener: (opt: string) => void, ariaLabel?: string, selectedValue?: string): void {
        const container = document.createElement("div");
        container.className = "editor-search-container";

        const input = document.createElement("input");
        input.className = "editor-parameter-text-input";
        input.type = "text";
        if (ariaLabel !== undefined) input.setAttribute("aria-label", ariaLabel);
        container.appendChild(input);

        const dropdown = document.createElement("div");
        dropdown.className = "editor-search-dropdown hidden";
        container.appendChild(dropdown);

        this.attachSearch(input, dropdown, options, listener, selectedValue);

        node.appendChild(container);
    }

    addParameter(node: HTMLElement, label: string, param: HTMLElement): void {
        const paramDiv = document.createElement("div");
        paramDiv.className = "editor-parameter";
        this.addLabel(paramDiv, label);
        paramDiv.appendChild(param);
        node.appendChild(paramDiv);
    }

    addTextParameter(node: HTMLElement, label: string, value: string, listener: (text: string) => void): void {
        const input = document.createElement("input");
        input.className = "editor-parameter-text-input";
        input.type = "text";
        input.value = value;
        restrictInputToAscii(input);
        input.addEventListener("input", (ev) => {
            listener((ev.target as HTMLInputElement).value);
            this.updateSelected();
        });
        this.addParameter(node, label, input);
    }

    addPositiveIntegerParameter(node: HTMLElement, label: string, value: number, listener: (value: number) => void): void {
        const input = document.createElement("input");
        input.className = "editor-parameter-text-input";
        input.type = "number";
        input.min = "1";
        input.step = "1";
        input.value = String(value);
        input.addEventListener("input", () => {
            const next = input.valueAsNumber;
            if (!Number.isInteger(next) || next < 1) return;
            listener(next);
            this.updateSelected();
        });
        this.addParameter(node, label, input);
    }

    addAliasTargetParameter(node: HTMLElement, expr: Compact.AliasRef, path: string): void {
        const onPick = (name: string) => {
            this.retargetReference(this.aliasRefsByName, expr, name);
            this.clearUnfoldOutput();
            node.replaceChildren();
            this.addExprParameters(node, expr, path);
            this.updateSelected();
        };

        const options = this.expressionList
            .filter(expr => expr.kind === "expr" && expr.name !== this.root?.name)
            .map(expr => expr.name);

        const parameter = document.createElement("div");
        parameter.className = "editor-parameter";
        this.addLabel(parameter, "name");
        this.addSearch(parameter, options, onPick, undefined, expr.name);
        node.appendChild(parameter);
    }


    addTypeAliasTargetParameter(node: HTMLElement, type: Compact.TyAliasRef): void {
        const onPick = (name: string) => {
            this.retargetReference(this.typeAliasRefsByName, type, name);
            this.clearUnfoldOutput();
            this.updateSelected();
        };

        const options = this.expressionList
            .filter(type => type.kind === "type" && type.name !== this.root?.name)
            .map(type => type.name);

        const parameter = document.createElement("div");
        parameter.className = "editor-parameter";
        this.addLabel(parameter, "name");
        this.addSearch(parameter, options, onPick, undefined, type.name);
        node.appendChild(parameter);
    }

    addConPresetParameter(node: HTMLElement, expr: Compact.Constant, path: string): void {
        const select = document.createElement("select");
        select.className = "editor-parameter-text-input";

        const placeholder = document.createElement("option");
        placeholder.value = "";
        placeholder.textContent = "COF constant…";
        select.appendChild(placeholder);

        for (const { group, constants } of Cof.COF_CONSTANT_GROUPS) {
            const optgroup = document.createElement("optgroup");
            optgroup.label = group;
            for (const constant of constants) {
                const option = document.createElement("option");
                option.value = constant.ident;
                option.textContent = constant.ident;
                optgroup.appendChild(option);
            }
            select.appendChild(optgroup);
        }

        const known = Cof.COF_CONSTANT_GROUPS
            .flatMap(({ constants }) => constants)
            .some((constant) => constant.ident === expr.ident);
        select.value = known ? expr.ident : "";
        select.addEventListener("change", () => {
            const constant = Cof.COF_CONSTANT_GROUPS
                .flatMap(({ constants }) => constants)
                .find((candidate) => candidate.ident === select.value);
            if (constant === undefined) return;
            const replacementType = Compact.cloneCompactType(constant.type);
            const previousType = expr.type;
            this.unindexSubtree(previousType);
            expr.ident = constant.ident;
            expr.type = replacementType;
            this.indexSubtree(expr.type);
            node.replaceChildren();
            this.addExprParameters(node, expr, path);
            this.updateSelected();
        });

        this.addParameter(node, "COF", select);
    }

    createParameterButton(label: string, listener: () => void, disabled: boolean = false): HTMLButtonElement {
        const button = document.createElement("button");
        button.className = "editor-parameter-button";
        button.type = "button";
        button.innerText = label;
        button.disabled = disabled;
        button.addEventListener("click", listener);
        return button;
    }

    addTypeParameter(
        node: HTMLElement,
        type: Compact.Type,
        path: string,
        label: string = "",
        rightClickOptions: string[] = [
            "Copy",
            "Paste",
        ],
        rightClickListener: ((opt: string) => void) | undefined = undefined,
    ): HTMLElement {
        const isChildType = label !== "";

        const typeDiv = document.createElement("div");
        typeDiv.className = isChildType
            ? "editor-parameter editor-expression-parameter editor-expression-child"
            : "editor-expression";
        if (isChildType && path !== "" && path !== "root") {
            typeDiv.dataset.editorExprPath = path;
        }

        let collapseButton: HTMLButtonElement | undefined;

        if (isChildType) {
            this.addClickableLabel(typeDiv, label, () => {
                this.setSelected({ kind: "type", type: type }, this.pathFromSelected(path));
            });
        }

        const row = document.createElement("div");
        row.className = isChildType
            ? "editor-expression-row editor-expression-child-row"
            : "editor-expression-row";

        const typeKind = document.createElement("p")
        typeKind.className = "editor-expression-kind";
        typeKind.innerText = type.kind;
        row.appendChild(typeKind);

        const parameterList = document.createElement("div");
        parameterList.className = "editor-parameter-list";

        this.addTypeParameters(parameterList, type, path);

        const refreshNode = () => {
            parameterList.replaceChildren();
            this.addTypeParameters(parameterList, type, path);
            typeKind.innerText = type.kind;
        };
        this.sidebarRefresh.set(type, refreshNode);

        typeDiv.addEventListener("contextmenu", (event) => {
            event.preventDefault();
            event.stopPropagation();
            console.log(`opened right click menu for ${Compact.typeToHaskell(type)}`);
            const listener = async (opt: string) => {
                if (rightClickListener !== undefined) {
                    rightClickListener(opt);
                }
                switch (opt) {
                    case "Copy":
                        this.clipboard.type = Compact.cloneCompactType(type);
                        break;
                    case "Paste":
                        if (!this.clipboard.type) return;
                        const replacement = Compact.cloneCompactType(this.clipboard.type);
                        this.mutateIndexedSubtree(type, () => {
                            replaceObjectContents(type, replacement);
                        });
                        refreshNode();
                        this.updateSelected();
                        break;
                }
            }
            this.openRightClickMenu(event.clientX, event.clientY, rightClickOptions, listener);
        });


        this.addSearch(row, Util.COMPACT_TYPE_KINDS_ALL, (tyKind) => {
            const nextType = Compact.createDefaultType(tyKind as TypeKind);

            let firstType: TypeRecord | undefined;
            for (const rec of this.expressionList) {
                if (rec.kind === "type") {
                    firstType = rec;
                    break;
                }
            }

            if (nextType.kind === "TyAliasRef" && firstType !== undefined) {
                nextType.name = firstType.name;
            }
            this.mutateIndexedSubtree(type, () => {
                replaceObjectContents(type, nextType);
            });
            refreshNode();
            this.updateSelected();
        })

        if (isChildType) {
            const typeBody = document.createElement("div");
            typeBody.className = "editor-expression-child-body";

            collapseButton = document.createElement("button");
            collapseButton.className = "editor-child-expression-collapse";
            collapseButton.type = "button";
            collapseButton.innerText = "Collapse";
            collapseButton.addEventListener("click", () => {
                const isCollapsed = typeDiv.classList.toggle("collapsed");
                typeBody.classList.toggle("hidden", isCollapsed);
                collapseButton!.innerText = isCollapsed ? "Expand" : "Collapse";
            });
            row.appendChild(collapseButton);

            typeBody.appendChild(parameterList);
            typeDiv.appendChild(row);
            typeDiv.appendChild(typeBody);
            node.appendChild(typeDiv);
            return typeDiv;
        }

        typeDiv.appendChild(row);
        typeDiv.appendChild(parameterList);
        node.appendChild(typeDiv);

        return typeDiv;
    }

    addTypeParameters(parameterList: HTMLElement, type: Compact.Type, path: string = "root"): void {
        const addTypeChild = (child: Compact.Type, name: string) => {
            this.addTypeParameter(parameterList, child, `${path}.${name}`, name);
        };
        switch (type.kind) {
            case "TyAliasRef":
                this.addTypeAliasTargetParameter(parameterList, type);
                break;
            case "BaseTy":
                const inputValue = type.ident === "\\_" ? "" : type.ident;
                this.addTextParameter(parameterList, "ident", inputValue, (str) => {
                    type.ident = str;
                });
                break;
            case "BoolTy": break;
            case "FunTy":
                addTypeChild(type.domain, "domain");
                addTypeChild(type.codomain, "codomain");
                break;
            case "ProdTy":
                addTypeChild(type.a, "a");
                addTypeChild(type.b, "b");
                break;
            case "SetTy":
                addTypeChild(type.element, "element");
                break;
            case "TupleTy":
                this.addListParameter(parameterList, { kind: "type", list: type.elements }, path,
                    () => {
                        const element = Compact.createDefaultType("BaseTy");
                        type.elements.push(element);
                        this.indexSubtree(element);
                        return { expr: element, index: type.elements.length - 1 };
                    },
                    (startIndex, endIndex) => {
                        const [moved] = type.elements.splice(startIndex, 1);
                        type.elements.splice(endIndex, 0, moved);
                    },
                    (index) => {
                        const deletedType = type.elements[index];
                        this.unindexSubtree(deletedType);
                        type.elements.splice(index, 1);
                    },
                    1,
                );
                break;
        }
    }

    addUnsupportedParameter(node: HTMLElement, message: string): void {
        const unsupported = document.createElement("p");
        unsupported.className = "editor-parameter-label";
        unsupported.innerText = message;
        node.appendChild(unsupported);
    }

    addExprParameters(parameterList: HTMLElement, expr: Compact.Expr, path: string = "root"): void {
        const addExprChild = (child: Compact.Expr, name: string) => {
            this.addExprParameter(parameterList, child, `${path}.${name}`, name, Compact.slotRequiresVariable(expr, name));
        };
        const addTypeChild = (child: Compact.Type, name: string) => {
            this.addTypeParameter(parameterList, child, `${path}.${name}`, name);
        };
        const addListParameter = (elements: Compact.Expr[], minimumLength: number = 0) => {
            this.addListParameter(parameterList, { kind: "expr", list: elements }, path,
                () => {
                    const e = Compact.createDefaultExpr("Var");
                    elements.push(e);
                    this.indexSubtree(e);
                    return { expr: e, index: elements.length - 1 };
                },
                (startIndex, endIndex) => {
                    const [moved] = elements.splice(startIndex, 1);
                    elements.splice(endIndex, 0, moved);
                },
                (index) => {
                    const deletedExpr = elements[index];
                    this.unindexSubtree(deletedExpr);
                    elements.splice(index, 1);
                },
                minimumLength,
            );
        };

        switch (expr.kind) {
            case "AliasRef":
                this.addAliasTargetParameter(parameterList, expr, path);
                break;
            case "Var":
            case "Con":
                if (expr.kind === "Con") {
                    this.addConPresetParameter(parameterList, expr, path);
                }
                const inputValue = expr.ident === "\\_" ? "" : expr.ident;
                this.addTextParameter(parameterList, "ident", inputValue, (text) => {
                    expr.ident = text;
                });
                addTypeChild(expr.type, "type");
                break;
            case "Eq":
                addExprChild(expr.left, "left");
                addExprChild(expr.right, "right");
                break;
            case "FunApp":
                addExprChild(expr.func, "func");
                addExprChild(expr.argument, "argument");
                break;
            case "FunAbs":
                addExprChild(expr.argument, "argument");
                addExprChild(expr.body, "body");
                break;
            case "DefDes":
                addExprChild(expr.variable, "variable");
                addExprChild(expr.body, "body");
                break;
            case "OrdPair":
                addExprChild(expr.a, "a");
                addExprChild(expr.b, "b");
                break;
            case "TruePC":
            case "FalsePC":
            case "AndPC":
            case "ImplPC":
            case "NegPC":
            case "OrPC":
                break;
            case "And":
                addExprChild(expr.a, "a");
                addExprChild(expr.b, "b");
                break;
            case "Impl":
                addExprChild(expr.a, "a");
                addExprChild(expr.b, "b");
                break;
            case "Neg":
                addExprChild(expr.expr, "expr");
                break;
            case "Or":
                addExprChild(expr.a, "a");
                addExprChild(expr.b, "b");
                break;
            case "Bin":
                addExprChild(expr.left, "left");
                addExprChild(expr.operator, "operator");
                addExprChild(expr.right, "right");
                break;
            case "Iff":
            case "NEq":
            case "LE":
            case "GE":
            case "LT":
            case "GT":
            case "QEq":
            case "NQEq":
            case "SubsetLE":
            case "SubsetGE":
            case "SubsetLT":
            case "SubsetGT":
            case "SubfunLE":
            case "SubfunGE":
            case "SubfunLT":
            case "SubfunGT":
                addExprChild(expr.left, "left");
                addExprChild(expr.right, "right");
                break;
            case "If":
                addExprChild(expr.condition, "condition");
                addExprChild(expr.thenExpr, "thenExpr");
                addExprChild(expr.elseExpr, "elseExpr");
                break;
            case "Eq2":
                addExprChild(expr.a, "a");
                addExprChild(expr.b, "b");
                addExprChild(expr.c, "c");
                break;
            case "Bin2":
                addExprChild(expr.a, "a");
                addExprChild(expr.op1, "op1");
                addExprChild(expr.b, "b");
                addExprChild(expr.op2, "op2");
                addExprChild(expr.c, "c");
                break;
            case "Forall":
            case "Forsome":
            case "ForsomeU":
                addExprChild(expr.variable, "variable");
                addExprChild(expr.body, "body");
                break;
            case "BotPC":
                addTypeChild(expr.type, "type");
                break;
            case "EmpFunPC":
                addTypeChild(expr.domain, "domain");
                addTypeChild(expr.codomain, "codomain");
                break;
            case "IsDef":
            case "IsUndef":
            case "Compl":
            case "TOTAL":
            case "TOTAL2":
            case "SURJ":
            case "SURJ2":
            case "INJ":
            case "INJ2":
            case "BIJ":
                addExprChild(expr.expr, "expr");
                break;
            case "In":
            case "NIn":
                addExprChild(expr.element, "element");
                addExprChild(expr.set, "set");
                break;
            case "Set":
                addExprChild(expr.variable, "variable");
                addExprChild(expr.body, "body");
                break;
            case "EmpSetPC":
            case "EmpSetAltPC":
            case "UnivSetPC":
            case "SubseteqPC":
            case "UnionPC":
            case "IntersPC":
            case "ComplPC":
            case "SetDiffPC":
            case "IdFunPC":
                addTypeChild(expr.type, "type");
                break;
            case "FstPC":
            case "SndPC":
            case "DomPC":
            case "RanPC":
            case "SubfuneqPC":
            case "RestrictPC":
            case "FunAppPairPC":
                addTypeChild(expr.a, "a");
                addTypeChild(expr.b, "b");
                break;
            case "FinSetPC":
                this.addPositiveIntegerParameter(parameterList, "size", expr.size, (size) => {
                    expr.size = size;
                });
                addTypeChild(expr.type, "type");
                break;
            case "FinSet":
            case "Tuple":
                addListParameter(expr.elements);
                break;
            case "FunCompPC":
            case "SetOpPC":
            case "FunCompPairPC":
                addTypeChild(expr.a, "a");
                addTypeChild(expr.b, "b");
                addTypeChild(expr.c, "c");
                break;
            case "FunComp":
            case "FunCompPair":
                addExprChild(expr.f, "f");
                addExprChild(expr.g, "g");
                break;
            case "Restrict":
                addExprChild(expr.func, "func");
                addExprChild(expr.set, "set");
                break;
            case "DISTINCT":
                addListParameter(expr.exprs);
                break;
            case "FunAbsQTy":
            case "ForallQTy":
            case "ForsomeQTy":
            case "DefDesQTy":
                addExprChild(expr.variable, "variable");
                addExprChild(expr.quasitype, "quasitype");
                addExprChild(expr.body, "body");
                break;
            case "IsDefInQTy":
            case "IsUndefInQTy":
                addExprChild(expr.expr, "expr");
                addExprChild(expr.quasitype, "quasitype");
                break;
            case "FunQTyPC":
            case "ProdQTyPC":
            case "PiPC":
            case "SigmaPC":
                addTypeChild(expr.a, "a");
                addTypeChild(expr.b, "b");
                break;
            case "SetQTy":
                addExprChild(expr.quasitype, "quasitype");
                break;
            case "FunQTyQQ":
                addExprChild(expr.domain, "domain");
                addExprChild(expr.codomain, "codomain");
                break;
            case "FunQTyTQ":
                addTypeChild(expr.domain, "domain");
                addExprChild(expr.codomain, "codomain");
                break;
            case "FunQTyQT":
                addExprChild(expr.domain, "domain");
                addTypeChild(expr.codomain, "codomain");
                break;
            case "ProdQTyQQ":
                addExprChild(expr.a, "a");
                addExprChild(expr.b, "b");
                break;
            case "ProdQTyTQ":
                addTypeChild(expr.a, "a");
                addExprChild(expr.b, "b");
                break;
            case "ProdQTyQT":
                addExprChild(expr.a, "a");
                addTypeChild(expr.b, "b");
                break;
            case "TOTAL_ON":
            case "SURJ_ON":
            case "BIJ_ON":
                addExprChild(expr.func, "func");
                addExprChild(expr.domain, "domain");
                addExprChild(expr.codomain, "codomain");
                break;
            case "TOTAL_ON2":
            case "SURJ_ON2":
                addExprChild(expr.func, "func");
                addExprChild(expr.domain1, "domain1");
                addExprChild(expr.domain2, "domain2");
                addExprChild(expr.codomain, "codomain");
                break;
            case "INJ_ON":
                addExprChild(expr.func, "func");
                addExprChild(expr.domain, "domain");
                break;
            case "INJ_ON2":
                addExprChild(expr.func, "func");
                addExprChild(expr.domain1, "domain1");
                addExprChild(expr.domain2, "domain2");
                break;
            case "INF":
            case "FIN":
            case "COUNT":
                addExprChild(expr.quasitype, "quasitype");
                break;
            case "Pi":
            case "Sigma":
                addExprChild(expr.variable, "variable");
                addExprChild(expr.domain, "domain");
                addExprChild(expr.codomain, "codomain");
                break;
            case "SequencesPC":
            case "SeqQTy":
            case "StreamsPC":
            case "SeqInfQTy":
            case "ListsPC":
            case "SeqFinQTy":
            case "ConsPC":
            case "HeadPC":
            case "TailPC":
            case "NilPC":
            case "LenPC":
            case "AppendPC":
            case "NlistsPC":
                addTypeChild(expr.type, "type");
                break;
            case "Cons":
                addExprChild(expr.head, "head");
                addExprChild(expr.tail, "tail");
                break;
            case "List":
                addListParameter(expr.elements, 1);
                break;
            case "Len":
                addExprChild(expr.expr, "expr");
                break;
            case "SeqNFinQTy":
                addTypeChild(expr.elementType, "elementType");
                addExprChild(expr.length, "length");
                break;
            case "Minus":
            case "Recip":
            case "Abs":
            case "Sqrt":
            case "Norm":
                addExprChild(expr.expr, "expr");
                break;
            case "Frac":
                addExprChild(expr.numerator, "numerator");
                addExprChild(expr.denominator, "denominator");
                break;
            case "Sum":
            case "Prod":
                addExprChild(expr.variable, "variable");
                addExprChild(expr.lower, "lower");
                addExprChild(expr.upper, "upper");
                addExprChild(expr.body, "body");
                break;
            case "Lim":
            case "RightLim":
            case "LeftLim":
                addExprChild(expr.variable, "variable");
                addExprChild(expr.at, "at");
                addExprChild(expr.body, "body");
                break;
            case "LimSeq":
                addExprChild(expr.variable, "variable");
                addExprChild(expr.body, "body");
                break;
            case "Integral":
                addExprChild(expr.lower, "lower");
                addExprChild(expr.upper, "upper");
                addExprChild(expr.body, "body");
                addExprChild(expr.variable, "variable");
                break;
            case "MONOID":
            case "COM_MONOID":
                addExprChild(expr.carrier, "carrier");
                addExprChild(expr.operation, "operation");
                addExprChild(expr.identity, "identity");
                break;
            case "MON_ACTION":
                addExprChild(expr.monoidCarrier, "monoidCarrier");
                addExprChild(expr.actedCarrier, "actedCarrier");
                addExprChild(expr.monoidOperation, "monoidOperation");
                addExprChild(expr.identity, "identity");
                addExprChild(expr.action, "action");
                break;
            case "MON_HOMOM":
                addExprChild(expr.sourceCarrier, "sourceCarrier");
                addExprChild(expr.targetCarrier, "targetCarrier");
                addExprChild(expr.sourceOperation, "sourceOperation");
                addExprChild(expr.sourceIdentity, "sourceIdentity");
                addExprChild(expr.targetOperation, "targetOperation");
                addExprChild(expr.targetIdentity, "targetIdentity");
                addExprChild(expr.homomorphism, "homomorphism");
                break;
            case "CatApp":
            case "SetCatApp":
                addExprChild(expr.left, "left");
                addExprChild(expr.right, "right");
                break;
            case "IterCat":
                addExprChild(expr.variable, "variable");
                addExprChild(expr.lower, "lower");
                addExprChild(expr.upper, "upper");
                addExprChild(expr.body, "body");
                break;
        }
    }

    highlightErrorExpr(node: HTMLElement): void {
        this.clearErrorExpr();
        node.classList.add("expr-output-error");
    }

    highlightUnfoldNode(node: HTMLElement): void {
        node.classList.add("expr-output-unfold-underline");
    }

    removeNodeHighlight(node: HTMLElement | Document): void {
        node.querySelectorAll(".expr-output-unfold-underline")
            .forEach(el => el.classList.remove("expr-output-unfold-underline"));
    }

    clearErrorExpr(): void {
        const expressionOutput = document.getElementById("editor-expression-output-notation");
        expressionOutput?.querySelectorAll(".expr-output-error").forEach((element) => {
            element.classList.remove("expr-output-error");
        });
    }

    removeTypeHintBoxes(): void {
        this.typeHintVersion++;
        const boxes = document.querySelectorAll(".editor-type-hint-box");
        if (boxes) boxes.forEach(box => box.remove());
    }

    initSidebarParameterHover(): void {
        const selectedContent = document.getElementById("sidebar-selected-content")!;

        selectedContent.addEventListener("pointermove", (event) => {
            const target = event.target;
            if (!(target instanceof Element)) return;

            const parameter = target.closest("[data-editor-expr-path]") as HTMLElement | null;
            const outputHover = document.querySelector("#editor-expression-output-notation .expr-output-hovered");
            if (parameter === this.hoveredSidebarParameter && outputHover !== null) return;

            this.hoveredSidebarParameter = parameter ?? undefined;
            const path = parameter?.dataset.editorExprPath;
            if (path === undefined) {
                this.clearExpressionOutputHover();
                return;
            }
            this.setExpressionOutputHover(path);
        });

        selectedContent.addEventListener("pointerleave", () => {
            this.hoveredSidebarParameter = undefined;
            this.clearExpressionOutputHover();
        });
    }

    initExpressionOutputHover(): void {
        const expressionOutput = document.getElementById("editor-expression-output-notation")!;

        expressionOutput.addEventListener("pointermove", async (event) => {
            const target = event.target;
            if (!(target instanceof Element)) return;

            const selectable = target.closest("[data-expr-path]") as HTMLElement | null;
            if (selectable === this.hoveredExpressionOutput) return;

            this.removeTypeHintBoxes();

            this.clearExpressionOutputHover();
            if (selectable === null) return;

            selectable.classList.add("expr-output-hovered");
            this.hoveredExpressionOutput = selectable;

            if (this.selected?.kind === "expr") {
                const subject = this.traceExprOrTypeFrom(this.selected, selectable.dataset.exprPath ?? "root");
                if (!isExpr(subject)) return;
                const typeHintVersion = ++this.typeHintVersion;
                await Util.sleep(TYPE_HINT_DELAY_MS);
                if (typeHintVersion !== this.typeHintVersion) return;
                const environment = this.aliasApiEnvironmentFor(subject);
                const type = await Api.getCompactTypeLatex(subject.expr, environment.aliases, environment.typeAliases);
                if (type.error !== "") return;
                if (typeHintVersion !== this.typeHintVersion) return;
                if (this.hoveredExpressionOutput !== selectable) return;
                if (!selectable.isConnected) return;
                const y = expressionOutput.getBoundingClientRect().top;
                const box = this.createHoverBox(event.clientX, y, type.message, true);
                box.classList.add("editor-type-hint-box");
            }
        });

        expressionOutput.addEventListener("contextmenu", (event) => {
            const target = event.target;
            if (!(target instanceof Element)) return;
            const selectable = target.closest("[data-expr-path]") as HTMLElement | null;
            if (selectable === null) return;
            event.stopPropagation();
            event.preventDefault();

            this.removeTypeHintBoxes();

            this.openRightClickMenu(event.clientX, event.clientY, ["Copy", "Paste", "Unfold"], async (opt: string) => {
                const selected = this.selected;
                if (selected === undefined) return;

                const path = selectable.dataset.exprPath ?? "root";
                const subject = this.traceExprOrTypeFrom(selected, path);
                if (!subject) return;

                switch (opt) {
                    case "Copy":
                        if (isExpr(subject)) {
                            this.clipboard.expr = Compact.cloneCompactExpr(subject.expr);
                        } else {
                            this.clipboard.type = Compact.cloneCompactType(subject.type);
                        }
                        break;
                    case "Paste": {
                        if (isExpr(subject)) {
                            if (!this.clipboard.expr) return;
                            if (this.clipboard.expr.kind !== "Var" && this.targetIsVariableSlot(selected, path)) {
                                this.createMessageBox(event.clientX, event.clientY, "This slot only holds a variable");
                                return;
                            }
                            this.mutateIndexedSubtree(subject.expr, () => {
                                this.replaceExprInPlace(subject.expr, this.clipboard.expr!);
                            });
                        } else {
                            if (!this.clipboard.type) return;
                            this.mutateIndexedSubtree(subject.type, () => {
                                this.replaceTypeInPlace(subject.type, this.clipboard.type!);
                            });
                        }
                        const refresh = this.sidebarRefresh.get(isExpr(subject) ? subject.expr : subject.type);
                        if (refresh !== undefined) {
                            refresh();
                            this.updateSelected();
                        } else {
                            this.render();
                            this.scheduleAutosave();
                        }
                        break;
                    }
                    case "Unfold":
                        if (this.rootUnfoldNode) {
                            this.clearUnfoldOutput()
                        }

                        const res = await this.unfoldExprOrTypeStep(subject);
                        if (res.error !== "") {
                            this.setErrorMessage(res.error);
                            return;
                        }
                        if (!res.didUnfold) {
                            this.createMessageBox(event.clientX, event.clientY, "Cannot unfold further");
                            return;
                        }
                        if (!res.value) {
                            console.error("expected unfolded value to be non-null");
                            return;
                        }

                        const unfoldOutput = document.getElementById("editor-unfolding-output");
                        if (!unfoldOutput) return;
                        unfoldOutput.classList.remove("hidden");

                        this.removeNodeHighlight(expressionOutput);
                        this.highlightUnfoldNode(selectable);

                        const postUnfold = Compact.cloneExprOrType(selected);
                        const preUnfoldedChild = this.traceExprOrTypeFrom(postUnfold, path);
                        if (!preUnfoldedChild) return;

                        await this.addUnfoldOutput(postUnfold, preUnfoldedChild, res.value);

                        break;
                }
            })
        });

        expressionOutput.addEventListener("pointerleave", () => {
            this.clearExpressionOutputHover();
            this.removeTypeHintBoxes();
        });

        expressionOutput.addEventListener("click", () => {
            const exprNode = this.hoveredExpressionOutput;
            if (exprNode === undefined) return;

            const selected = this.selected;
            if (selected === undefined) return;

            const path = exprNode.dataset.exprPath ?? "root";
            const subject = this.traceExprOrTypeFrom(selected, path);
            if (subject === undefined) return;
            this.setSelected(subject, this.pathFromSelected(path));
        });
    }

    replaceExprInPlace(target: Compact.Expr, replacement: Compact.Expr): void {
        replaceObjectContents(target, Compact.cloneCompactExpr(replacement));
    }

    replaceTypeInPlace(target: Compact.Type, replacement: Compact.Type): void {
        replaceObjectContents(target, Compact.cloneCompactType(replacement));
    }

    replaceExprOrTypeInPlace(target: ExprOrType, replacement: ExprOrType): void {
        if (isExpr(target) && isExpr(replacement)) {
            this.replaceExprInPlace(target.expr, replacement.expr);
        } else if (isType(target) && isType(replacement)) {
            this.replaceTypeInPlace(target.type, replacement.type);
        } else {
            console.error("Cannot replace expression with type or type with expression.");
        }
    }

    async renderExprOrTypeSelectableLatex(subject: ExprOrType): Promise<Api.ApiMessage> {
        const environment = this.aliasApiEnvironmentFor(subject);
        return isExpr(subject)
            ? Api.convertToSelectableLatex(subject.expr, environment.aliases, environment.typeAliases)
            : Api.convertTypeToSelectableLatex(subject.type, environment.typeAliases);
    }

    async unfoldExprOrTypeStep(subject: ExprOrType): Promise<{ error: string; didUnfold: boolean; value: ExprOrType | null }> {
        const environment = this.aliasApiEnvironmentFor(subject);
        if (isExpr(subject)) {
            const res = await Unfolding.unfoldCompactStep(
                subject.expr, Util.isCompactExprDeep,
                environment.aliases,
                environment.typeAliases,
            );
            return { error: res.error, didUnfold: res.didUnfold, value: res.expr === null ? null : { kind: "expr", expr: res.expr } };
        } else {
            const res = await Unfolding.unfoldTypeStep(
                subject.type, Util.isCompactTypeDeep,
                environment.typeAliases,
            );
            return { error: res.error, didUnfold: res.didUnfold, value: res.expr === null ? null : { kind: "type", type: res.expr } };
        }
    }

    async addUnfoldOutput(
        postUnfold: ExprOrType,
        preUnfoldedChild: ExprOrType,
        unfoldedChild: ExprOrType,
    ): Promise<void> {
        this.replaceExprOrTypeInPlace(preUnfoldedChild, unfoldedChild);

        const postUnfoldLatex = await this.renderExprOrTypeSelectableLatex(postUnfold).catch((err: unknown): Api.ApiMessage => {
            const message = err instanceof Error ? err.message : String(err);
            return { message: "", error: message };
        });
        if (postUnfoldLatex.error !== "") {
            this.setErrorMessage(postUnfoldLatex.error);
        }
        if (postUnfoldLatex.message === "") {
            return;
        }

        let previousUnfoldNode: Unfolding.UnfoldTraceNode | undefined = undefined;
        const unfoldNode = new Unfolding.UnfoldTraceNode(postUnfold);
        if (!this.rootUnfoldNode) {
            this.rootUnfoldNode = unfoldNode;
        } else {
            previousUnfoldNode = this.rootUnfoldNode.last();
            previousUnfoldNode.child = unfoldNode;
        }

        const unfoldOutput = document.getElementById("editor-unfolding-output");
        if (!unfoldOutput) return;

        if (unfoldOutput.children.length === 0) {
            const unfoldHeader = document.createElement("div");
            unfoldHeader.className = "editor-unfolding-output-header";
            unfoldHeader.textContent = "UNFOLDING";
            unfoldOutput.appendChild(unfoldHeader);
        }

        const unfoldDiv = document.createElement("div");
        unfoldDiv.className = "editor-unfolding-output-child";

        const unfoldArrow = document.createElement("span");
        unfoldArrow.className = "editor-unfolding-output-arrow";
        unfoldArrow.textContent = ">";

        const unfoldExpression = document.createElement("div");
        unfoldExpression.className = "editor-unfolding-output-expression editor-math-output";
        unfoldExpression.textContent = `\\(${postUnfoldLatex.message}\\)`;

        const removeUnfoldButton = document.createElement("button");
        removeUnfoldButton.type = "button";
        removeUnfoldButton.className = "editor-unfolding-output-remove";
        removeUnfoldButton.textContent = "x";

        unfoldDiv.append(unfoldArrow, unfoldExpression, removeUnfoldButton);
        unfoldOutput.appendChild(unfoldDiv);
        const unfoldDivIndex = unfoldOutput.children.length - 1;

        let hoveredExpressionOutput: HTMLElement | undefined = undefined;

        const clearUnfoldHoverExpression = () => {
            document
                .querySelectorAll(".expr-output-hovered")
                .forEach(hover => hover.classList.remove("expr-output-hovered"));
            hoveredExpressionOutput = undefined;
        }

        removeUnfoldButton.addEventListener("click", (event) => {
            event.stopPropagation();
            event.preventDefault();

            if (previousUnfoldNode) {
                previousUnfoldNode.child = undefined;
                this.removeNodeHighlight(unfoldOutput);
            } else {
                this.rootUnfoldNode = undefined;
                this.removeNodeHighlight(document);
            }

            this.removeTypeHintBoxes();
            clearUnfoldHoverExpression();

            while (unfoldOutput.children.length > unfoldDivIndex) {
                unfoldOutput.lastElementChild?.remove();
            }
            if (unfoldOutput.children.length === 1) {
                unfoldOutput.replaceChildren();
                unfoldOutput.classList.add("hidden");
            }
        });

        unfoldExpression.addEventListener("pointermove", async (event) => {
            const target = event.target;
            if (!(target instanceof Element)) return;

            const selectable = target.closest("[data-expr-path]") as HTMLElement | null;
            if (selectable === hoveredExpressionOutput) return;

            this.removeTypeHintBoxes();

            clearUnfoldHoverExpression();
            if (selectable === null) return;

            selectable.classList.add("expr-output-hovered");
            hoveredExpressionOutput = selectable;

            if (hoveredExpressionOutput !== selectable) return;

            const path = selectable.dataset.exprPath;
            if (!path) return;

            const subject = this.traceExprOrTypeFrom(postUnfold, path);
            if (!isExpr(subject)) return;

            const typeHintVersion = ++this.typeHintVersion;
            await Util.sleep(TYPE_HINT_DELAY_MS);
            if (typeHintVersion !== this.typeHintVersion) return;
            const environment = this.aliasApiEnvironmentFor(subject);
            const type = await Api.getCompactTypeLatex(subject.expr, environment.aliases, environment.typeAliases);
            if (type.error !== "") return;
            if (typeHintVersion !== this.typeHintVersion) return;
            if (hoveredExpressionOutput !== selectable) return;
            if (!selectable.isConnected || !unfoldExpression.isConnected) return;

            const y = unfoldExpression.getBoundingClientRect().top;
            const box = this.createHoverBox(event.clientX, y, type.message, true);
            box.classList.add("editor-type-hint-box");
        });

        unfoldExpression.addEventListener("contextmenu", (event) => {
            const target = event.target;
            if (!(target instanceof Element)) return;
            const selectable = target.closest("[data-expr-path]") as HTMLElement | null;
            if (selectable === null) return;
            event.stopPropagation();
            event.preventDefault();

            this.removeTypeHintBoxes();

            this.openRightClickMenu(event.clientX, event.clientY, ["Copy", "Unfold", "Replace Original"], async (opt: string) => {
                const path = selectable.dataset.exprPath;
                if (!path) return;

                const subject = this.traceExprOrTypeFrom(postUnfold, path);
                if (!subject) return;

                switch (opt) {
                    case "Copy":
                        if (isExpr(subject)) {
                            this.clipboard.expr = Compact.cloneCompactExpr(subject.expr);
                        } else {
                            this.clipboard.type = Compact.cloneCompactType(subject.type);
                        }
                        break;
                    case "Unfold":
                        const res = await this.unfoldExprOrTypeStep(subject);
                        if (res.error !== "") {
                            this.setErrorMessage(res.error);
                            return;
                        }
                        if (!res.didUnfold) {
                            this.createMessageBox(event.clientX, event.clientY, "Cannot unfold further");
                            return;
                        }
                        if (!res.value) {
                            console.error("expected unfolded value to be non-null");
                            return;
                        }

                        // remove elements after this node if there are any
                        unfoldNode.child = undefined;
                        while (unfoldOutput.children.length > unfoldDivIndex + 1) {
                            unfoldOutput.lastElementChild?.remove();
                        }

                        this.removeNodeHighlight(unfoldExpression);
                        this.highlightUnfoldNode(selectable);

                        const nextPostUnfold = Compact.cloneExprOrType(postUnfold);
                        const preUnfoldedChild = this.traceExprOrTypeFrom(nextPostUnfold, path);
                        if (!preUnfoldedChild) return;

                        await this.addUnfoldOutput(nextPostUnfold, preUnfoldedChild, res.value);

                        break;
                    case "Replace Original":
                        const selected = this.selected;
                        if (!selected) return;
                        const selectedValue = isExpr(selected) ? selected.expr : selected.type;
                        this.mutateIndexedSubtree(selectedValue, () => {
                            this.replaceExprOrTypeInPlace(selected, postUnfold);
                        });
                        this.resetSidebar();
                        this.renderSidebar();
                        this.updateSelected();
                        break;
                }
            });
        });

        unfoldExpression.addEventListener("pointerleave", () => {
            clearUnfoldHoverExpression();
            this.removeTypeHintBoxes();
        });

        const mathJax = await Util.waitForMathJax();
        mathJax?.typesetClear([unfoldExpression]);
        await mathJax?.typesetPromise([unfoldExpression]);
    }

    traceType(typeNode: HTMLElement): Compact.Type | undefined {
        if (this.selected?.kind !== "type") return undefined;

        const typePath = typeNode.dataset.exprPath;
        if (typePath === undefined) return undefined;

        return this.traceTypeFrom(this.selected.type, typePath);
    }

    traceTypeFrom(root: Compact.Type, typePath: string): Compact.Type | undefined {
        const subject = this.traceExprOrTypeFrom({ kind: "type", type: root }, typePath);
        return isType(subject) ? subject.type : undefined;
    }

    traceExpr(exprNode: HTMLElement): Compact.Expr | undefined {
        if (this.selected?.kind !== "expr") return undefined;

        const exprPath = exprNode.dataset.exprPath;
        if (exprPath === undefined) return undefined;

        return this.traceExprFrom(this.selected.expr, exprPath);
    }

    traceExprFrom(root: Compact.Expr, exprPath: string): Compact.Expr | undefined {
        const subject = this.traceExprOrTypeFrom({ kind: "expr", expr: root }, exprPath);
        return isExpr(subject) ? subject.expr : undefined;
    }

    targetIsVariableSlot(root: ExprOrType, path: string): boolean {
        const segments = path.split(".");
        const field = segments[segments.length - 1];
        if (field !== "variable" && field !== "argument") return false;
        const parent = this.traceExprOrTypeFrom(root, segments.slice(0, -1).join("."));
        return parent !== undefined && isExpr(parent) && Compact.slotRequiresVariable(parent.expr, field);
    }

    traceExprOrTypeFrom(root: ExprOrType, exprPath: string): ExprOrType | undefined {
        const paths = exprPath.split(".");

        let subject = root;
        if (paths.length === 1) return subject;

        // The rendered Latex contains data that tells us what expression or type
        // each Latex block represents. We use that path to get the actual
        // in-memory value.
        for (const path of paths.slice(1)) {
            if (isExpr(subject)) {
                const expr = subject.expr;
                const listIndex = /^item(\d+)$/.exec(path);
                if (listIndex !== null) {
                    const index = Number(listIndex[1]);
                    const list = expr.kind === "FinSet" || expr.kind === "Tuple" || expr.kind === "List"
                        ? expr.elements
                        : expr.kind === "DISTINCT"
                            ? expr.exprs
                            : undefined;
                    if (list === undefined || !Util.isCompactExpr(list[index])) {
                        console.error(`Expr ${JSON.stringify(expr)} does not have the list item ${path}`);
                        return undefined;
                    }
                    subject = { kind: "expr", expr: list[index] };
                    continue;
                }

                if (!Util.hasOwnField(expr, path)) {
                    console.error(`Expr ${JSON.stringify(expr)} does not have the field ${path}`);
                    return undefined;
                }

                if (Util.isCompactExpr(expr[path])) {
                    subject = { kind: "expr", expr: expr[path] };
                    continue;
                }
                if (Util.isCompactType(expr[path])) {
                    subject = { kind: "type", type: expr[path] };
                    continue;
                }

                return undefined;
            }

            const type = subject.type;
            const listIndex = /^item(\d+)$/.exec(path);
            if (listIndex !== null) {
                const index = Number(listIndex[1]);
                if (type.kind !== "TupleTy" || !Util.isCompactType(type.elements[index])) {
                    console.error(`Type ${JSON.stringify(type)} does not have the list item ${path}`);
                    return undefined;
                }
                subject = { kind: "type", type: type.elements[index] };
                continue;
            }

            if (!Util.hasOwnField(type, path) || !Util.isCompactType(type[path])) {
                console.error(`Type ${JSON.stringify(type)} does not have the child type ${path}`);
                return undefined;
            }
            subject = { kind: "type", type: type[path] };
        }

        return subject;
    }

    createHoverBox(x: number, y: number, text: string, latex: boolean): HTMLElement {
        const hoverBox = document.createElement("div");
        const offset = 8;
        hoverBox.className = "editor-hover-box";
        hoverBox.style.left = `${x}px`;
        hoverBox.style.top = `${y - offset}px`;
        hoverBox.textContent = latex ? `\\(${text}\\)` : text;

        document.body.appendChild(hoverBox);

        const position = () => {
            if (!hoverBox.isConnected) return;
            const margin = 8;
            const boxW = hoverBox.offsetWidth;
            const boxH = hoverBox.offsetHeight;
            const left = Math.max(margin, Math.min(x, window.innerWidth - boxW - margin));
            const above = y - offset - boxH;
            const below = y + offset;
            let top: number;
            if (above >= margin) {
                top = above;
            } else if (below + boxH <= window.innerHeight - margin) {
                top = below;
            } else {
                top = Math.max(margin, Math.min(above, window.innerHeight - boxH - margin));
            }
            hoverBox.style.left = `${left}px`;
            hoverBox.style.top = `${top}px`;
            hoverBox.style.transform = "none";
        };

        if (latex) {
            Util.waitForMathJax()
                .then((mathJax) => mathJax?.typesetPromise([hoverBox]))
                .then(position)
                .catch((err: unknown) => console.error("failed to render hover box latex:", err));
        } else {
            position();
        }

        return hoverBox;
    }

    createMessageBox(x: number, y: number, text: string, timeout: number | undefined = 1000): HTMLElement {
        const box = this.createHoverBox(x, y, text, false);

        if (timeout) {
            window.setTimeout(() => {
                box.remove();
            }, timeout);
        }

        return box;
    }

    createErrorBox(x: number, y: number, text: string, timeout: number | undefined = 1000): HTMLElement {
        const box = this.createMessageBox(x, y, text, timeout);
        box.classList.add("editor-error-box");
        const margin = 8;
        const top = Math.max(margin, Math.min(y - box.offsetHeight / 2, window.innerHeight - box.offsetHeight - margin));
        box.style.top = `${top}px`;
        return box;
    }

    initRightClickMenu(): void {
        const menu = document.getElementById("editor-right-click-menu");
        if (menu === null) return;

        document.addEventListener("pointerdown", (event) => {
            const target = event.target;
            if (!(target instanceof Node)) return;

            const renameInput = document.querySelector(".editor-expression-list-rename-input")
            if (renameInput && !renameInput.contains(target)) {
                this.renameState.stopRename();
            }

            if (this.rightClickMenuOpen && !menu.contains(target)) {
                this.closeRightClickMenu();
            }
        });

        document.addEventListener("keydown", (event) => {
            if (event.key === "Escape") this.closeRightClickMenu();
        });
    }

    openRightClickMenu(x: number, y: number, options: string[], listener: (opt: string) => Promise<void> | void): void {
        this.closeRightClickMenu();

        this.rightClickMenuOpen = true;

        const menu = document.getElementById("editor-right-click-menu");
        if (!menu) return;

        for (const opt of options) {
            const menuOpt = document.createElement("button");
            menuOpt.className = "editor-right-click-menu-option";
            menuOpt.innerText = opt;
            menuOpt.addEventListener("click", () => {
                listener(opt);
                this.closeRightClickMenu();
            })

            menu.appendChild(menuOpt);
        }

        menu.classList.remove("hidden");

        // we mirror the right click menu if there's not enough space to fit the entire thing
        const offset = 10;
        const margin = 8;
        const right = x + offset;
        const left = x - offset - menu.offsetWidth;
        const below = y + offset;
        const above = y - offset - menu.offsetHeight;
        const preferredLeft = right + menu.offsetWidth <= window.innerWidth - margin ? right : left;
        const preferredTop = below + menu.offsetHeight <= window.innerHeight - margin ? below : above;
        const clampedLeft = Math.max(margin, Math.min(preferredLeft, window.innerWidth - menu.offsetWidth - margin));
        const clampedTop = Math.max(margin, Math.min(preferredTop, window.innerHeight - menu.offsetHeight - margin));

        menu.style.left = `${clampedLeft}px`;
        menu.style.top = `${clampedTop}px`;
    }

    closeRightClickMenu(): void {
        if (!this.rightClickMenuOpen) return;
        this.rightClickMenuOpen = false;

        const menu = document.getElementById("editor-right-click-menu");
        if (!menu) return;

        menu.classList.add("hidden");
        menu.replaceChildren();
    }

    // Turns a button into a toggle for an options menu anchored next to it.
    initMenuButton(btn: HTMLElement, options: string[], listener: (opt: string) => Promise<void> | void): void {
        // Keep the document pointerdown handler from closing the menu
        // before this button's click toggles it.
        btn.addEventListener("pointerdown", (event) => {
            event.stopPropagation();
        });
        btn.addEventListener("click", () => {
            if (this.rightClickMenuOpen) {
                this.closeRightClickMenu();
                return;
            }
            const rect = btn.getBoundingClientRect();
            this.openRightClickMenu(rect.right, rect.top + rect.height / 2, options, listener);
        });
    }
}

function initProjectControls(editor: Editor): void {
    const menuButton = document.getElementById("project-menu-btn");
    const importEmptyButton = document.getElementById("import-project-empty-btn");
    const importInput = document.getElementById("import-project-input") as HTMLInputElement | null;

    importEmptyButton?.addEventListener("click", () => importInput?.click());

    if (menuButton !== null) {
        editor.initMenuButton(menuButton, ["Import project", "Export project"], (opt) => {
            if (opt === "Import project") {
                importInput?.click();
            } else if (opt === "Export project") {
                editor.exportWorkspace();
            }
        });
    }
    importInput?.addEventListener("change", async () => {
        const file = importInput.files?.[0];
        // Reset so picking the same file again still fires "change".
        importInput.value = "";
        if (file === undefined) return;
        if (!file.name.toLowerCase().endsWith(".alonzo")) {
            editor.setErrorMessage("Import failed: choose a .alonzo project file.");
            return;
        }

        let text: string;
        try {
            text = await file.text();
        } catch {
            editor.setErrorMessage("Import failed: could not read the selected file.");
            return;
        }
        editor.importWorkspaceText(text);
    });
}

function initAddRootForm(editor: Editor): void {
    const addRootForm = document.getElementById("add-root-expr-form") as HTMLFormElement | null;
    const input = document.getElementById("root-expr-name-input") as HTMLInputElement | null;
    const kindSelect = document.getElementById("root-record-kind-select") as HTMLSelectElement | null;
    const error = document.getElementById("add-root-expr-error");
    if (addRootForm === null || input === null || kindSelect === null || error === null) return;
    restrictInputToAscii(input);

    addRootForm.addEventListener("submit", (event) => {
        event.preventDefault();

        const name = input.value.trim();
        if (name === "") {
            error.textContent = "Enter a name for the root.";
            error.classList.remove("hidden");
            return;
        }
        if (!editor.isUniqueName(name)) {
            error.textContent = "Names must be unique.";
            error.classList.remove("hidden");
            return;
        }

        error.textContent = "";
        error.classList.add("hidden");

        editor.enableEditorElements();
        let record;
        if (kindSelect.value === "type") {
            record = editor.addType(name, Compact.createDefaultType("BaseTy"));
        } else {
            record = editor.addExpr(name, Compact.createDefaultExpr("Var"));
        }
        editor.setRoot(record);
        input.value = "";
    });
}

function init() {
    const editor = new Editor();
    initProjectControls(editor);
    initAddRootForm(editor);

    // Restores the autosaved workspace when one exists; otherwise the
    // add-root form (the sidebar empty state) stays visible.
    editor.loadAutosavedWorkspace();
}

window.onload = init;
