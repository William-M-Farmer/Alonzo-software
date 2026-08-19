import * as Compact from "./compact.js";
import * as Api from "./api.js";
import * as Util from "./util.js";

export type CompactUnfoldApiMessage<T extends Compact.Expr | Compact.Type> = {
    error: string;
    didUnfold: boolean;
    expr: T | null;
};

export class UnfoldTraceNode {
    expr: Compact.ExprOrType;
    child: UnfoldTraceNode | undefined = undefined;

    constructor(expr: Compact.ExprOrType) {
        this.expr = Compact.cloneExprOrType(expr);
    }

    push(unfoldNode: UnfoldTraceNode): void {
        this.last().child = unfoldNode;
    }

    last(): UnfoldTraceNode {
        let node: UnfoldTraceNode = this;
        while (node.child !== undefined) node = node.child;
        return node;
    }
};

type IsCompactExprDeep = (value: unknown) => value is Compact.Expr;
type IsCompactTypeDeep = (value: unknown) => value is Compact.Type;

export async function unfoldCompactStep(
    expr: Compact.Expr,
    isCompactExprDeep: IsCompactExprDeep,
    aliases: Api.AliasApiEntry[] = [],
    typeAliases: Api.TypeAliasApiEntry[] = [],
): Promise<CompactUnfoldApiMessage<Compact.Expr>> {
    const haskellString = Compact.exprToHaskell(expr);
    const response = await fetch("/compactUnfoldStepWithAliases", {
        method: "POST",
        headers: {
            "Content-Type": "application/json;charset=UTF-8",
        },
        body: JSON.stringify({ expr: haskellString, aliases, typeAliases }),
    });
    if (!response.ok) {
        throw new Error(`Compact unfold request failed (${response.status})`);
    }
    const message = await response.json() as unknown;
    if (!isCompactUnfoldResponse(message, isCompactExprDeep)) {
        throw new Error("Compact unfold response did not match the expected JSON shape.");
    }
    return message;
}

export async function unfoldTypeStep(
    type: Compact.Type,
    isCompactTypeDeep: IsCompactTypeDeep,
    typeAliases: Api.TypeAliasApiEntry[] = [],
): Promise<CompactUnfoldApiMessage<Compact.Type>> {
    const haskellString = Compact.typeToHaskell(type);
    const response = await fetch("/typeUnfoldStepWithAliases", {
        method: "POST",
        headers: {
            "Content-Type": "application/json;charset=UTF-8",
        },
        body: JSON.stringify({ type: haskellString, typeAliases }),
    });
    if (!response.ok) {
        throw new Error(`Type unfold request failed (${response.status})`);
    }
    const message = await response.json() as unknown;
    if (!isCompactUnfoldResponse(message, isCompactTypeDeep)) {
        throw new Error("Type unfold response did not match the expected JSON shape.");
    }
    return message;
}


export function isCompactUnfoldResponse<T extends Compact.Expr | Compact.Type>(
    value: unknown,
    isValidValue: (value: unknown) => value is T,
): value is CompactUnfoldApiMessage<T> {
    return typeof value === "object"
        && value !== null
        && Util.hasStringField(value, "error")
        && Util.hasBooleanField(value, "didUnfold")
        && Util.hasExprOrNullField(value, "expr", isValidValue);
}
