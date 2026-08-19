import * as Compact from "./compact.js";
import * as Util from "./util.js";
export class UnfoldTraceNode {
    expr;
    child = undefined;
    constructor(expr) {
        this.expr = Compact.cloneExprOrType(expr);
    }
    push(unfoldNode) {
        this.last().child = unfoldNode;
    }
    last() {
        let node = this;
        while (node.child !== undefined)
            node = node.child;
        return node;
    }
}
;
export async function unfoldCompactStep(expr, isCompactExprDeep, aliases = [], typeAliases = []) {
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
    const message = await response.json();
    if (!isCompactUnfoldResponse(message, isCompactExprDeep)) {
        throw new Error("Compact unfold response did not match the expected JSON shape.");
    }
    return message;
}
export async function unfoldTypeStep(type, isCompactTypeDeep, typeAliases = []) {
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
    const message = await response.json();
    if (!isCompactUnfoldResponse(message, isCompactTypeDeep)) {
        throw new Error("Type unfold response did not match the expected JSON shape.");
    }
    return message;
}
export function isCompactUnfoldResponse(value, isValidValue) {
    return typeof value === "object"
        && value !== null
        && Util.hasStringField(value, "error")
        && Util.hasBooleanField(value, "didUnfold")
        && Util.hasExprOrNullField(value, "expr", isValidValue);
}
