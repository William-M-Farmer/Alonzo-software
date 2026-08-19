import type * as Compact from "./compact.js";

declare global {
    interface Window {
        MathJax?: MathJaxGlobal;
    }
}

export type ReadyMathJax = MathJaxGlobal & {
    startup: { promise: Promise<void> };
    typesetClear: (elements?: HTMLElement[]) => void;
    typesetPromise: (elements?: HTMLElement[]) => Promise<void>;
};

export const MATHJAX_READY_TIMEOUT_MS = 8000;
export const MATHJAX_READY_POLL_MS = 50;

export function isReadyMathJax(mathJax: MathJaxGlobal | undefined): mathJax is ReadyMathJax {
    return typeof mathJax?.startup?.promise?.then === "function"
        && typeof mathJax.typesetClear === "function"
        && typeof mathJax.typesetPromise === "function";
}

export function sleep(ms: number): Promise<void> {
    return new Promise((resolve) => window.setTimeout(resolve, ms));
}

export async function whileBusy<T>(element: HTMLElement, work: Promise<T>): Promise<T> {
    element.setAttribute("aria-busy", "true");
    try {
        return await work;
    } finally {
        element.removeAttribute("aria-busy");
    }
}

export async function waitForMathJax(): Promise<ReadyMathJax | undefined> {
    const deadline = Date.now() + MATHJAX_READY_TIMEOUT_MS;

    while (Date.now() < deadline) {
        const mathJax = window.MathJax;

        if (mathJax?.startup?.promise !== undefined) {
            await mathJax.startup.promise.catch((err: unknown) => {
                console.error("MathJax startup failed:", err);
            });
        }

        if (isReadyMathJax(mathJax)) return mathJax;
        await sleep(MATHJAX_READY_POLL_MS);
    }

    console.error("MathJax did not become ready before rendering timed out.");
    return undefined;
}

export async function copyTextToClipboard(text: string): Promise<void> {
    if (navigator.clipboard?.writeText) {
        await navigator.clipboard.writeText(text);
        return;
    }

    const textarea = document.createElement("textarea");
    textarea.value = text;
    textarea.style.position = "fixed";
    textarea.style.left = "-9999px";
    document.body.appendChild(textarea);
    textarea.focus();
    textarea.select();

    try {
        if (!document.execCommand("copy")) {
            throw new Error("Copy command failed.");
        }
    } finally {
        textarea.remove();
    }
}

export function stringDistance(str1: string, str2: string): number {
    const a = str1.toLowerCase();
    const b = str2.toLowerCase();

    if (a === b) return 0;

    if (b.startsWith(a)) {
        return 0.5 * (b.length - a.length) / Math.max(b.length, 1);
    }

    const idx = b.indexOf(a);
    if (idx !== -1) {
        return 1 + idx / Math.max(b.length, 1);
    }

    const words = str2.split(/(?=[A-Z])/);
    for (const word of words) {
        if (word.toLowerCase().startsWith(a)) return 1.5;
    }

    const m = a.length;
    const n = b.length;
    let prevRow = new Array(n + 1).fill(0);
    let currRow = new Array(n + 1).fill(0);
    for (let j = 0; j <= n; j++) prevRow[j] = j;
    for (let i = 1; i <= m; i++) {
        currRow[0] = i;
        for (let j = 1; j <= n; j++) {
            if (a[i - 1] === b[j - 1]) {
                currRow[j] = prevRow[j - 1];
            } else {
                currRow[j] = 1 + Math.min(currRow[j - 1], prevRow[j], prevRow[j - 1]);
            }
        }
        prevRow = [...currRow];
    }
    return 2 + currRow[n] / Math.max(m, n, 1);
}

export const COMPACT_KINDS_ALL: Compact.Expr["kind"][] = [
    "AliasRef", "Var", "Con", "Eq", "FunApp", "FunAbs", "DefDes", "OrdPair",
    "TruePC", "FalsePC", "AndPC", "And", "ImplPC", "Impl", "NegPC", "Neg",
    "OrPC", "Or", "Bin", "Iff", "NEq", "LE", "GE", "LT", "GT",
    "Eq2", "Bin2", "Forall", "Forsome", "ForsomeU",
    "BotPC", "EmpFunPC", "IsDef", "IsUndef", "QEq", "NQEq", "If",
    "In", "NIn", "Set", "EmpSetPC", "EmpSetAltPC", "UnivSetPC",
    "FinSetPC", "FinSet", "SubseteqPC", "SubsetLE", "SubsetGE", "SubsetLT", "SubsetGT",
    "UnionPC", "IntersPC", "ComplPC", "Compl", "SetDiffPC", "Tuple",
    "FstPC", "SndPC", "IdFunPC", "DomPC", "RanPC", "SubfuneqPC",
    "SubfunLE", "SubfunGE", "SubfunLT", "SubfunGT", "FunCompPC", "FunComp",
    "RestrictPC", "Restrict", "TOTAL", "TOTAL2", "SURJ", "SURJ2",
    "INJ", "INJ2", "BIJ", "DISTINCT",
    "FunAbsQTy", "ForallQTy", "ForsomeQTy", "DefDesQTy", "IsDefInQTy", "IsUndefInQTy",
    "FunQTyPC", "ProdQTyPC", "SetQTy", "FunQTyQQ", "FunQTyTQ", "FunQTyQT", "ProdQTyQQ",
    "ProdQTyTQ", "ProdQTyQT", "TOTAL_ON", "TOTAL_ON2", "SURJ_ON", "SURJ_ON2",
    "INJ_ON", "INJ_ON2", "BIJ_ON", "INF", "FIN", "COUNT",
    "PiPC", "Pi", "SigmaPC", "Sigma",
    "SequencesPC", "SeqQTy", "StreamsPC", "SeqInfQTy", "ListsPC", "SeqFinQTy",
    "ConsPC", "Cons", "HeadPC", "TailPC", "NilPC", "List", "LenPC",
    "Len", "AppendPC", "NlistsPC", "SeqNFinQTy",
    "Minus", "Recip", "Frac", "Abs", "Sqrt", "Norm", "Sum", "Prod",
    "Lim", "RightLim", "LeftLim", "LimSeq", "Integral",
    "SetOpPC", "FunCompPairPC", "FunCompPair", "FunAppPairPC",
    "MONOID", "COM_MONOID", "MON_ACTION", "MON_HOMOM",
    "CatApp", "SetCatApp", "IterCat",
];

export const COMPACT_TYPE_KINDS_ALL: Compact.Type["kind"][] = [
    "TyAliasRef", "BaseTy", "BoolTy", "FunTy", "ProdTy", "SetTy", "TupleTy"
];

export function hasOwnField<K extends PropertyKey>(
    obj: object,
    key: K,
): obj is Record<K, unknown> {
    return Object.prototype.hasOwnProperty.call(obj, key);
}

export function hasStringField(obj: object, key: string): boolean {
    return hasOwnField(obj, key) && typeof obj[key] === "string";
}

export function asciiOnly(value: string): string {
    return value.replace(/[^\x00-\x7f]/g, "");
}

export function isAscii(value: string): boolean {
    return asciiOnly(value) === value;
}

function hasAsciiStringField(obj: object, key: string): boolean {
    return hasOwnField(obj, key) && typeof obj[key] === "string" && isAscii(obj[key]);
}

export function hasBooleanField(obj: object, key: string): boolean {
    return hasOwnField(obj, key) && typeof obj[key] === "boolean";
}

export function hasStringOrNullField(obj: object, key: string): boolean {
    return hasOwnField(obj, key) && (typeof obj[key] === "string" || obj[key] === null);
}

export function hasExprOrNullField(obj: object, key: string, isValidValue: (value: unknown) => boolean): boolean {
    return hasOwnField(obj, key) && (obj[key] === null || isValidValue(obj[key]));
}

function hasPositiveIntegerField(obj: object, key: string): boolean {
    if (!hasOwnField(obj, key)) return false;
    const value = obj[key];
    return typeof value === "number" && Number.isInteger(value) && value >= 1;
}

export function hasExprField(obj: object, key: string): boolean {
    return hasOwnField(obj, key) && isCompactExprDeep(obj[key]);
}

export function hasTypeField(obj: object, key: string): boolean {
    return hasOwnField(obj, key) && isCompactTypeDeep(obj[key]);
}

export function hasVariableField(obj: object, key: string): boolean {
    return hasOwnField(obj, key) && isCompactVariableDeep(obj[key]);
}

export function hasExprListField(obj: object, key: string): boolean {
    return hasOwnField(obj, key)
        && Array.isArray(obj[key])
        && obj[key].every(isCompactExprDeep);
}

export function hasNonEmptyExprListField(obj: object, key: string): boolean {
    return hasOwnField(obj, key)
        && Array.isArray(obj[key])
        && obj[key].length > 0
        && obj[key].every(isCompactExprDeep);
}

export function hasNonEmptyTypeListField(obj: object, key: string): boolean {
    return hasOwnField(obj, key)
        && Array.isArray(obj[key])
        && obj[key].length > 0
        && obj[key].every(isCompactTypeDeep);
}

export function isCompactTypeDeep(value: unknown): value is Compact.Type {
    if (typeof value !== "object" || value === null) return false;
    if (!hasOwnField(value, "kind") || typeof value.kind !== "string") return false;

    switch (value.kind) {
        case "BoolTy":
            return true;
        case "BaseTy":
            return hasAsciiStringField(value, "ident");
        case "FunTy":
            return hasTypeField(value, "domain") && hasTypeField(value, "codomain");
        case "ProdTy":
            return hasTypeField(value, "a") && hasTypeField(value, "b");
        case "SetTy":
            return hasTypeField(value, "element");
        case "TupleTy":
            return hasNonEmptyTypeListField(value, "elements");
        case "TyAliasRef":
            return hasAsciiStringField(value, "name");
        default:
            return false;
    }
}

export function isCompactVariableDeep(value: unknown): value is Compact.Variable {
    if (typeof value !== "object" || value === null) return false;
    if (!hasOwnField(value, "kind") || value.kind !== "Var") return false;
    return hasAsciiStringField(value, "ident") && hasTypeField(value, "type");
}

export function isCompactExprDeep(value: unknown): value is Compact.Expr {
    if (typeof value !== "object" || value === null) return false;
    if (!hasOwnField(value, "kind") || typeof value.kind !== "string") return false;

    switch (value.kind) {
        case "AliasRef":
            return hasAsciiStringField(value, "name");
        case "Var":
            return isCompactVariableDeep(value);
        case "Con":
            return hasAsciiStringField(value, "ident") && hasTypeField(value, "type");
        case "Eq":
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
        case "CatApp":
        case "SetCatApp":
            return hasExprField(value, "left") && hasExprField(value, "right");
        case "FunApp":
            return hasExprField(value, "func") && hasExprField(value, "argument");
        case "FunAbs":
            return hasVariableField(value, "argument") && hasExprField(value, "body");
        case "DefDes":
            return hasVariableField(value, "variable") && hasExprField(value, "body");
        case "OrdPair":
        case "And":
        case "Impl":
        case "Or":
        case "ProdQTyQQ":
            return hasExprField(value, "a") && hasExprField(value, "b");
        case "TruePC":
        case "FalsePC":
        case "AndPC":
        case "ImplPC":
        case "NegPC":
        case "OrPC":
            return true;
        case "Neg":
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
        case "Minus":
        case "Recip":
        case "Abs":
        case "Sqrt":
        case "Norm":
            return hasExprField(value, "expr");
        case "If":
            return hasExprField(value, "condition")
                && hasExprField(value, "thenExpr")
                && hasExprField(value, "elseExpr");
        case "BotPC":
        case "EmpSetPC":
        case "EmpSetAltPC":
        case "UnivSetPC":
        case "SubseteqPC":
        case "UnionPC":
        case "IntersPC":
        case "ComplPC":
        case "SetDiffPC":
        case "IdFunPC":
            return hasTypeField(value, "type");
        case "Bin":
            return hasExprField(value, "left")
                && hasExprField(value, "operator")
                && hasExprField(value, "right");
        case "Eq2":
            return hasExprField(value, "a") && hasExprField(value, "b") && hasExprField(value, "c");
        case "Bin2":
            return hasExprField(value, "a")
                && hasExprField(value, "op1")
                && hasExprField(value, "b")
                && hasExprField(value, "op2")
                && hasExprField(value, "c");
        case "Forall":
        case "Forsome":
        case "ForsomeU":
        case "Set":
            return hasVariableField(value, "variable") && hasExprField(value, "body");
        case "EmpFunPC":
            return hasTypeField(value, "domain") && hasTypeField(value, "codomain");
        case "FstPC":
        case "SndPC":
        case "DomPC":
        case "RanPC":
        case "SubfuneqPC":
        case "RestrictPC":
        case "FunAppPairPC":
            return hasTypeField(value, "a") && hasTypeField(value, "b");
        case "In":
        case "NIn":
            return hasExprField(value, "element") && hasExprField(value, "set");
        case "FinSetPC":
            return hasPositiveIntegerField(value, "size") && hasTypeField(value, "type");
        case "FinSet":
        case "Tuple":
            return hasExprListField(value, "elements");
        case "FunCompPC":
        case "SetOpPC":
        case "FunCompPairPC":
            return hasTypeField(value, "a") && hasTypeField(value, "b") && hasTypeField(value, "c");
        case "FunComp":
        case "FunCompPair":
            return hasExprField(value, "f") && hasExprField(value, "g");
        case "MONOID":
        case "COM_MONOID":
            return hasExprField(value, "carrier")
                && hasExprField(value, "operation")
                && hasExprField(value, "identity");
        case "MON_ACTION":
            return hasExprField(value, "monoidCarrier")
                && hasExprField(value, "actedCarrier")
                && hasExprField(value, "monoidOperation")
                && hasExprField(value, "identity")
                && hasExprField(value, "action");
        case "MON_HOMOM":
            return hasExprField(value, "sourceCarrier")
                && hasExprField(value, "targetCarrier")
                && hasExprField(value, "sourceOperation")
                && hasExprField(value, "sourceIdentity")
                && hasExprField(value, "targetOperation")
                && hasExprField(value, "targetIdentity")
                && hasExprField(value, "homomorphism");
        case "Restrict":
            return hasExprField(value, "func") && hasExprField(value, "set");
        case "DISTINCT":
            return hasExprListField(value, "exprs");
        case "FunAbsQTy":
        case "ForallQTy":
        case "ForsomeQTy":
        case "DefDesQTy":
            return hasVariableField(value, "variable")
                && hasExprField(value, "quasitype")
                && hasExprField(value, "body");
        case "IsDefInQTy":
        case "IsUndefInQTy":
            return hasExprField(value, "expr") && hasExprField(value, "quasitype");
        case "FunQTyPC":
        case "ProdQTyPC":
        case "PiPC":
        case "SigmaPC":
            return hasTypeField(value, "a") && hasTypeField(value, "b");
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
            return hasTypeField(value, "type");
        case "SetQTy":
        case "INF":
        case "FIN":
        case "COUNT":
            return hasExprField(value, "quasitype");
        case "FunQTyQQ":
            return hasExprField(value, "domain") && hasExprField(value, "codomain");
        case "FunQTyTQ":
            return hasTypeField(value, "domain") && hasExprField(value, "codomain");
        case "FunQTyQT":
            return hasExprField(value, "domain") && hasTypeField(value, "codomain");
        case "ProdQTyTQ":
            return hasTypeField(value, "a") && hasExprField(value, "b");
        case "ProdQTyQT":
            return hasExprField(value, "a") && hasTypeField(value, "b");
        case "TOTAL_ON":
        case "SURJ_ON":
        case "BIJ_ON":
            return hasExprField(value, "func")
                && hasExprField(value, "domain")
                && hasExprField(value, "codomain");
        case "TOTAL_ON2":
        case "SURJ_ON2":
            return hasExprField(value, "func")
                && hasExprField(value, "domain1")
                && hasExprField(value, "domain2")
                && hasExprField(value, "codomain");
        case "INJ_ON":
            return hasExprField(value, "func") && hasExprField(value, "domain");
        case "INJ_ON2":
            return hasExprField(value, "func")
                && hasExprField(value, "domain1")
                && hasExprField(value, "domain2");
        case "Pi":
        case "Sigma":
            return hasVariableField(value, "variable")
                && hasExprField(value, "domain")
                && hasExprField(value, "codomain");
        case "Cons":
            return hasExprField(value, "head") && hasExprField(value, "tail");
        case "List":
            return hasNonEmptyExprListField(value, "elements");
        case "Len":
            return hasExprField(value, "expr");
        case "SeqNFinQTy":
            return hasTypeField(value, "elementType") && hasExprField(value, "length");
        case "Frac":
            return hasExprField(value, "numerator") && hasExprField(value, "denominator");
        case "Sum":
        case "Prod":
            return hasVariableField(value, "variable")
                && hasExprField(value, "lower")
                && hasExprField(value, "upper")
                && hasExprField(value, "body");
        case "Lim":
        case "RightLim":
        case "LeftLim":
            return hasVariableField(value, "variable")
                && hasExprField(value, "at")
                && hasExprField(value, "body");
        case "LimSeq":
            return hasVariableField(value, "variable") && hasExprField(value, "body");
        case "Integral":
            return hasExprField(value, "lower")
                && hasExprField(value, "upper")
                && hasExprField(value, "body")
                && hasVariableField(value, "variable");
        case "IterCat":
            return hasVariableField(value, "variable")
                && hasExprField(value, "lower")
                && hasExprField(value, "upper")
                && hasExprField(value, "body");
        default:
            return false;
    }
}

// we check if some unkown value is an object and if it contains a
// valid `kind` field that is expected to be in a Compact.Expr
export function isCompactExpr(value: unknown): value is Compact.Expr {
    if (typeof value !== "object" || value === null) return false;
    if (!hasOwnField(value, "kind")) return false;
    return typeof value.kind === "string"
        && COMPACT_KINDS_ALL.includes(value.kind as Compact.Expr["kind"]);
}

export function isCompactType(value: unknown): value is Compact.Type {
    if (typeof value !== "object" || value === null) return false;
    if (!hasOwnField(value, "kind")) return false;
    return typeof value.kind === "string"
        && COMPACT_TYPE_KINDS_ALL.includes(value.kind as Compact.Type["kind"]);
}
