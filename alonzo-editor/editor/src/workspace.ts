import type * as Compact from "./compact.js";
import * as Util from "./util.js";

export const WORKSPACE_FILE_TYPE = "alonzo-editor-workspace";
// Version 2 uses the post-AST constructor set. Version-1 workspaces are
// intentionally unsupported; no migration is provided.
export const WORKSPACE_VERSION = 2;
export const WORKSPACE_STORAGE_KEY = "alonzo-editor.workspace.v2";

export type WorkspaceRecord =
    | { kind: "expr"; name: string; expr: Compact.Expr }
    | { kind: "type"; name: string; type: Compact.Type };

export type WorkspaceRootRef = { kind: "expr" | "type"; name: string };

export type WorkspaceSelectedRef = {
    rootKind: "expr" | "type";
    rootName: string;
    subjectKind: "expr" | "type";
    path: string;
};

export type WorkspaceFile = {
    fileType: typeof WORKSPACE_FILE_TYPE;
    version: typeof WORKSPACE_VERSION;
    savedAt: string;
    records: WorkspaceRecord[];
    root?: WorkspaceRootRef;
    selected?: WorkspaceSelectedRef;
};

type TreeNode = Compact.Expr | Compact.Type;

export function findPathTo(root: TreeNode, target: TreeNode): string | undefined {
    const walk = (node: TreeNode, prefix: string): string | undefined => {
        if (node === target) return prefix;
        for (const [key, value] of Object.entries(node as unknown as Record<string, unknown>)) {
            if (Array.isArray(value)) {
                for (let i = 0; i < value.length; i++) {
                    const item: unknown = value[i];
                    if (!Util.isCompactExpr(item) && !Util.isCompactType(item)) continue;
                    const found = walk(item, `${prefix}.item${i}`);
                    if (found !== undefined) return found;
                }
                continue;
            }
            if (!Util.isCompactExpr(value) && !Util.isCompactType(value)) continue;
            const found = walk(value, `${prefix}.${key}`);
            if (found !== undefined) return found;
        }
        return undefined;
    };
    return walk(root, "root");
}

export function resolveWorkspacePath(root: TreeNode, path: string): TreeNode | undefined {
    const segments = path.split(".");
    if (segments[0] !== "root") return undefined;

    let node: TreeNode = root;
    for (const segment of segments.slice(1)) {
        const listIndex = /^item(\d+)$/.exec(segment);
        let next: unknown;
        if (listIndex !== null) {
            const list = Util.isCompactExpr(node)
                ? node.kind === "FinSet" || node.kind === "Tuple" || node.kind === "List"
                    ? node.elements
                    : node.kind === "DISTINCT"
                        ? node.exprs
                        : undefined
                : node.kind === "TupleTy"
                    ? node.elements
                    : undefined;
            next = list?.[Number(listIndex[1])];
        } else if (Util.hasOwnField(node, segment)) {
            next = node[segment];
        }
        if (!Util.isCompactExpr(next) && !Util.isCompactType(next)) return undefined;
        node = next;
    }
    return node;
}

export type WorkspaceValidation =
    | { ok: true; workspace: WorkspaceFile }
    | { ok: false; error: string };

export function validateWorkspaceFile(
    value: unknown,
    reservedNames: ReadonlySet<string>,
): WorkspaceValidation {
    const fail = (error: string): WorkspaceValidation => ({ ok: false, error });

    if (typeof value !== "object" || value === null) {
        return fail("The file is not a JSON object.");
    }
    if (!Util.hasOwnField(value, "fileType") || value.fileType !== WORKSPACE_FILE_TYPE) {
        return fail(`The file is not an Alonzo editor workspace (expected fileType "${WORKSPACE_FILE_TYPE}").`);
    }
    if (!Util.hasOwnField(value, "version") || value.version !== WORKSPACE_VERSION) {
        return fail(`Unsupported workspace version; this editor only reads version ${WORKSPACE_VERSION}.`);
    }
    if (!Util.hasOwnField(value, "records") || !Array.isArray(value.records)) {
        return fail("The workspace has no records array.");
    }
    if (value.records.length === 0) {
        return fail("The workspace contains no records.");
    }

    const names = new Set<string>();
    const records: WorkspaceRecord[] = [];
    for (let i = 0; i < value.records.length; i++) {
        const record: unknown = value.records[i];
        const where = `Record ${i + 1}`;
        if (typeof record !== "object" || record === null) {
            return fail(`${where} is not an object.`);
        }
        if (!Util.hasOwnField(record, "kind") || (record.kind !== "expr" && record.kind !== "type")) {
            return fail(`${where} has an invalid kind (expected "expr" or "type").`);
        }
        if (!Util.hasOwnField(record, "name") || typeof record.name !== "string" || record.name.trim() === "") {
            return fail(`${where} has no name.`);
        }
        if (!Util.isAscii(record.name)) {
            return fail(`${where} has a non-ASCII name.`);
        }
        if (names.has(record.name)) {
            return fail(`Duplicate record name "${record.name}".`);
        }
        if (reservedNames.has(record.name)) {
            return fail(`Record name "${record.name}" collides with a predefined constant.`);
        }
        names.add(record.name);

        if (record.kind === "expr") {
            if (!Util.hasOwnField(record, "expr") || !Util.isCompactExprDeep(record.expr)) {
                return fail(`"${record.name}" is not a valid compact expression.`);
            }
            records.push({ kind: "expr", name: record.name, expr: record.expr });
        } else {
            if (!Util.hasOwnField(record, "type") || !Util.isCompactTypeDeep(record.type)) {
                return fail(`"${record.name}" is not a valid compact type.`);
            }
            records.push({ kind: "type", name: record.name, type: record.type });
        }
    }

    const workspace: WorkspaceFile = {
        fileType: WORKSPACE_FILE_TYPE,
        version: WORKSPACE_VERSION,
        savedAt: Util.hasOwnField(value, "savedAt") && typeof value.savedAt === "string" ? value.savedAt : "",
        records,
    };

    if (Util.hasOwnField(value, "root") && value.root !== undefined) {
        const root: unknown = value.root;
        if (typeof root !== "object" || root === null
            || !Util.hasOwnField(root, "kind") || (root.kind !== "expr" && root.kind !== "type")
            || !Util.hasOwnField(root, "name") || typeof root.name !== "string") {
            return fail("The root reference is malformed.");
        }
        if (!records.some((r) => r.kind === root.kind && r.name === root.name)) {
            return fail(`The root reference "${root.name}" does not match any record.`);
        }
        workspace.root = { kind: root.kind, name: root.name };
    }

    if (Util.hasOwnField(value, "selected") && value.selected !== undefined) {
        const selected: unknown = value.selected;
        if (typeof selected !== "object" || selected === null
            || !Util.hasOwnField(selected, "rootKind") || (selected.rootKind !== "expr" && selected.rootKind !== "type")
            || !Util.hasOwnField(selected, "rootName") || typeof selected.rootName !== "string"
            || !Util.hasOwnField(selected, "subjectKind") || (selected.subjectKind !== "expr" && selected.subjectKind !== "type")
            || !Util.hasOwnField(selected, "path") || typeof selected.path !== "string") {
            return fail("The selected reference is malformed.");
        }
        if (workspace.root === undefined
            || workspace.root.kind !== selected.rootKind
            || workspace.root.name !== selected.rootName) {
            return fail("The selected reference does not belong to the workspace root.");
        }
        const rootRecord = records.find((r) => r.kind === selected.rootKind && r.name === selected.rootName);
        if (rootRecord === undefined) {
            return fail(`The selected reference "${selected.rootName}" does not match any record.`);
        }
        const tree = rootRecord.kind === "expr" ? rootRecord.expr : rootRecord.type;
        const subject = resolveWorkspacePath(tree, selected.path);
        if (subject === undefined) {
            return fail(`The selected path "${selected.path}" does not resolve inside "${rootRecord.name}".`);
        }
        if ((selected.subjectKind === "type") !== Util.isCompactType(subject)) {
            return fail("The selected path resolves to a different kind than recorded.");
        }
        workspace.selected = {
            rootKind: selected.rootKind,
            rootName: selected.rootName,
            subjectKind: selected.subjectKind,
            path: selected.path,
        };
    }

    return { ok: true, workspace };
}
