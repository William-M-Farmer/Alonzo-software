export interface BaseTy {
    kind: "BaseTy";
    ident: string;
}

export interface BoolTy {
    kind: "BoolTy";
}

export interface FunTy {
    kind: "FunTy";
    domain: Type;
    codomain: Type;
}

export interface ProdTy {
    kind: "ProdTy";
    a: Type;
    b: Type;
}

export interface SetTy {
    kind: "SetTy";
    element: Type;
}

export interface TupleTy {
    kind: "TupleTy";
    elements: Type[];
}

export interface TyAliasRef {
    kind: "TyAliasRef";
    name: string;
}

export type Type = BaseTy | BoolTy | FunTy | ProdTy | SetTy | TupleTy | TyAliasRef;

export type ExprOrType = { kind: "expr", expr: Expr } | { kind: "type", type: Type };

export function cloneCompactExpr(expr: Expr): Expr {
    return JSON.parse(JSON.stringify(expr)) as Expr;
}

export function cloneCompactType(type: Type): Type {
    return JSON.parse(JSON.stringify(type)) as Type;
}

export function cloneExprOrType(subject: ExprOrType): ExprOrType {
    return subject.kind === "expr"
        ? { kind: "expr", expr: cloneCompactExpr(subject.expr) }
        : { kind: "type", type: cloneCompactType(subject.type) };
}

export interface AliasRef {
    kind: "AliasRef";
    name: string;
}

export type AliasReference = AliasRef | TyAliasRef;

export interface Variable {
    kind: "Var";
    ident: string;
    type: Type;
}

export interface Constant {
    kind: "Con";
    ident: string;
    type: Type;
}

export interface Eq {
    kind: "Eq";
    left: Expr;
    right: Expr;
}

export interface FunApp {
    kind: "FunApp";
    func: Expr;
    argument: Expr;
}

export interface FunAbs {
    kind: "FunAbs";
    argument: Variable;
    body: Expr;
}

export interface DefDes {
    kind: "DefDes";
    variable: Variable;
    body: Expr;
}

export interface OrdPair {
    kind: "OrdPair";
    a: Expr;
    b: Expr;
}

export interface TruePC {
    kind: "TruePC";
}

export interface FalsePC {
    kind: "FalsePC";
}

export interface AndPC {
    kind: "AndPC";
}

export interface And {
    kind: "And";
    a: Expr;
    b: Expr;
}

export interface ImplPC {
    kind: "ImplPC";
}

export interface Impl {
    kind: "Impl";
    a: Expr;
    b: Expr;
}

export interface NegPC {
    kind: "NegPC";
}

export interface Neg {
    kind: "Neg";
    expr: Expr;
}

export interface OrPC {
    kind: "OrPC";
}

export interface Or {
    kind: "Or";
    a: Expr;
    b: Expr;
}

export interface Bin {
    kind: "Bin";
    left: Expr;
    operator: Expr;
    right: Expr;
}

export interface Iff {
    kind: "Iff";
    left: Expr;
    right: Expr;
}

export interface NEq {
    kind: "NEq";
    left: Expr;
    right: Expr;
}

export interface LE {
    kind: "LE";
    left: Expr;
    right: Expr;
}

export interface GE {
    kind: "GE";
    left: Expr;
    right: Expr;
}

export interface LT {
    kind: "LT";
    left: Expr;
    right: Expr;
}

export interface GT {
    kind: "GT";
    left: Expr;
    right: Expr;
}

export interface Eq2 {
    kind: "Eq2";
    a: Expr;
    b: Expr;
    c: Expr;
}

export interface Bin2 {
    kind: "Bin2";
    a: Expr;
    op1: Expr;
    b: Expr;
    op2: Expr;
    c: Expr;
}

export interface Forall {
    kind: "Forall";
    variable: Variable;
    body: Expr;
}

export interface Forsome {
    kind: "Forsome";
    variable: Variable;
    body: Expr;
}

export interface ForsomeU {
    kind: "ForsomeU";
    variable: Variable;
    body: Expr;
}

export interface BotPC {
    kind: "BotPC";
    type: Type;
}

export interface EmpFunPC {
    kind: "EmpFunPC";
    domain: Type;
    codomain: Type;
}

export interface IsDef {
    kind: "IsDef";
    expr: Expr;
}

export interface IsUndef {
    kind: "IsUndef";
    expr: Expr;
}

export interface QEq {
    kind: "QEq";
    left: Expr;
    right: Expr;
}

export interface NQEq {
    kind: "NQEq";
    left: Expr;
    right: Expr;
}

export interface If {
    kind: "If";
    condition: Expr;
    thenExpr: Expr;
    elseExpr: Expr;
}

export interface In {
    kind: "In";
    element: Expr;
    set: Expr;
}

export interface NIn {
    kind: "NIn";
    element: Expr;
    set: Expr;
}

export interface Set {
    kind: "Set";
    variable: Variable;
    body: Expr;
}

export interface EmpSetPC {
    kind: "EmpSetPC";
    type: Type;
}

export interface EmpSetAltPC {
    kind: "EmpSetAltPC";
    type: Type;
}

export interface UnivSetPC {
    kind: "UnivSetPC";
    type: Type;
}

export interface FinSetPC {
    kind: "FinSetPC";
    size: number;
    type: Type;
}

export interface FinSet {
    kind: "FinSet";
    elements: Expr[];
}

export interface SubseteqPC {
    kind: "SubseteqPC";
    type: Type;
}

export interface SubsetLE {
    kind: "SubsetLE";
    left: Expr;
    right: Expr;
}

export interface SubsetGE {
    kind: "SubsetGE";
    left: Expr;
    right: Expr;
}

export interface SubsetLT {
    kind: "SubsetLT";
    left: Expr;
    right: Expr;
}

export interface SubsetGT {
    kind: "SubsetGT";
    left: Expr;
    right: Expr;
}

export interface UnionPC {
    kind: "UnionPC";
    type: Type;
}

export interface IntersPC {
    kind: "IntersPC";
    type: Type;
}

export interface ComplPC {
    kind: "ComplPC";
    type: Type;
}

export interface Compl {
    kind: "Compl";
    expr: Expr;
}

export interface SetDiffPC {
    kind: "SetDiffPC";
    type: Type;
}

export interface Tuple {
    kind: "Tuple";
    elements: Expr[];
}

export interface FstPC {
    kind: "FstPC";
    a: Type;
    b: Type;
}

export interface SndPC {
    kind: "SndPC";
    a: Type;
    b: Type;
}

export interface IdFunPC {
    kind: "IdFunPC";
    type: Type;
}

export interface DomPC {
    kind: "DomPC";
    a: Type;
    b: Type;
}

export interface RanPC {
    kind: "RanPC";
    a: Type;
    b: Type;
}

export interface SubfuneqPC {
    kind: "SubfuneqPC";
    a: Type;
    b: Type;
}

export interface SubfunLE {
    kind: "SubfunLE";
    left: Expr;
    right: Expr;
}

export interface SubfunGE {
    kind: "SubfunGE";
    left: Expr;
    right: Expr;
}

export interface SubfunLT {
    kind: "SubfunLT";
    left: Expr;
    right: Expr;
}

export interface SubfunGT {
    kind: "SubfunGT";
    left: Expr;
    right: Expr;
}

export interface FunCompPC {
    kind: "FunCompPC";
    a: Type;
    b: Type;
    c: Type;
}

export interface FunComp {
    kind: "FunComp";
    f: Expr;
    g: Expr;
}

export interface RestrictPC {
    kind: "RestrictPC";
    a: Type;
    b: Type;
}

export interface Restrict {
    kind: "Restrict";
    func: Expr;
    set: Expr;
}

export interface TOTAL {
    kind: "TOTAL";
    expr: Expr;
}

export interface TOTAL2 {
    kind: "TOTAL2";
    expr: Expr;
}

export interface SURJ {
    kind: "SURJ";
    expr: Expr;
}

export interface SURJ2 {
    kind: "SURJ2";
    expr: Expr;
}

export interface INJ {
    kind: "INJ";
    expr: Expr;
}

export interface INJ2 {
    kind: "INJ2";
    expr: Expr;
}

export interface BIJ {
    kind: "BIJ";
    expr: Expr;
}

export interface DISTINCT {
    kind: "DISTINCT";
    exprs: Expr[];
}

export interface FunAbsQTy {
    kind: "FunAbsQTy";
    variable: Variable;
    quasitype: Expr;
    body: Expr;
}

export interface ForallQTy {
    kind: "ForallQTy";
    variable: Variable;
    quasitype: Expr;
    body: Expr;
}

export interface ForsomeQTy {
    kind: "ForsomeQTy";
    variable: Variable;
    quasitype: Expr;
    body: Expr;
}

export interface DefDesQTy {
    kind: "DefDesQTy";
    variable: Variable;
    quasitype: Expr;
    body: Expr;
}

export interface IsDefInQTy {
    kind: "IsDefInQTy";
    expr: Expr;
    quasitype: Expr;
}

export interface IsUndefInQTy {
    kind: "IsUndefInQTy";
    expr: Expr;
    quasitype: Expr;
}

export interface FunQTyPC {
    kind: "FunQTyPC";
    a: Type;
    b: Type;
}

export interface ProdQTyPC {
    kind: "ProdQTyPC";
    a: Type;
    b: Type;
}

export interface SetQTy {
    kind: "SetQTy";
    quasitype: Expr;
}

export interface FunQTyQQ {
    kind: "FunQTyQQ";
    domain: Expr;
    codomain: Expr;
}

export interface FunQTyTQ {
    kind: "FunQTyTQ";
    domain: Type;
    codomain: Expr;
}

export interface FunQTyQT {
    kind: "FunQTyQT";
    domain: Expr;
    codomain: Type;
}

export interface ProdQTyQQ {
    kind: "ProdQTyQQ";
    a: Expr;
    b: Expr;
}

export interface ProdQTyTQ {
    kind: "ProdQTyTQ";
    a: Type;
    b: Expr;
}

export interface ProdQTyQT {
    kind: "ProdQTyQT";
    a: Expr;
    b: Type;
}

export interface TOTAL_ON {
    kind: "TOTAL_ON";
    func: Expr;
    domain: Expr;
    codomain: Expr;
}

export interface TOTAL_ON2 {
    kind: "TOTAL_ON2";
    func: Expr;
    domain1: Expr;
    domain2: Expr;
    codomain: Expr;
}

export interface SURJ_ON {
    kind: "SURJ_ON";
    func: Expr;
    domain: Expr;
    codomain: Expr;
}

export interface SURJ_ON2 {
    kind: "SURJ_ON2";
    func: Expr;
    domain1: Expr;
    domain2: Expr;
    codomain: Expr;
}

export interface INJ_ON {
    kind: "INJ_ON";
    func: Expr;
    domain: Expr;
}

export interface INJ_ON2 {
    kind: "INJ_ON2";
    func: Expr;
    domain1: Expr;
    domain2: Expr;
}

export interface BIJ_ON {
    kind: "BIJ_ON";
    func: Expr;
    domain: Expr;
    codomain: Expr;
}

export interface INF {
    kind: "INF";
    quasitype: Expr;
}

export interface FIN {
    kind: "FIN";
    quasitype: Expr;
}

export interface COUNT {
    kind: "COUNT";
    quasitype: Expr;
}

export interface PiPC {
    kind: "PiPC";
    a: Type;
    b: Type;
}

export interface SigmaPC {
    kind: "SigmaPC";
    a: Type;
    b: Type;
}

export interface Pi {
    kind: "Pi";
    variable: Variable;
    domain: Expr;
    codomain: Expr;
}

export interface Sigma {
    kind: "Sigma";
    variable: Variable;
    domain: Expr;
    codomain: Expr;
}

interface SequenceType<K extends string> {
    kind: K;
    type: Type;
}

export type SequencesPC = SequenceType<"SequencesPC">;
export type SeqQTy = SequenceType<"SeqQTy">;
export type StreamsPC = SequenceType<"StreamsPC">;
export type SeqInfQTy = SequenceType<"SeqInfQTy">;
export type ListsPC = SequenceType<"ListsPC">;
export type SeqFinQTy = SequenceType<"SeqFinQTy">;
export type ConsPC = SequenceType<"ConsPC">;
export type HeadPC = SequenceType<"HeadPC">;
export type TailPC = SequenceType<"TailPC">;
export type NilPC = SequenceType<"NilPC">;
export type LenPC = SequenceType<"LenPC">;
export type AppendPC = SequenceType<"AppendPC">;
export type NlistsPC = SequenceType<"NlistsPC">;

type SequenceTypeKind =
    | SequencesPC["kind"]
    | SeqQTy["kind"]
    | StreamsPC["kind"]
    | SeqInfQTy["kind"]
    | ListsPC["kind"]
    | SeqFinQTy["kind"]
    | ConsPC["kind"]
    | HeadPC["kind"]
    | TailPC["kind"]
    | NilPC["kind"]
    | LenPC["kind"]
    | AppendPC["kind"]
    | NlistsPC["kind"];

export interface Cons {
    kind: "Cons";
    head: Expr;
    tail: Expr;
}

export interface List {
    kind: "List";
    elements: Expr[];
}

export interface Len {
    kind: "Len";
    expr: Expr;
}

export interface SeqNFinQTy {
    kind: "SeqNFinQTy";
    elementType: Type;
    length: Expr;
}

interface RealUnary<K extends string> {
    kind: K;
    expr: Expr;
}

export type Minus = RealUnary<"Minus">;
export type Recip = RealUnary<"Recip">;
export type Abs = RealUnary<"Abs">;
export type Sqrt = RealUnary<"Sqrt">;
export type Norm = RealUnary<"Norm">;

export interface Frac {
    kind: "Frac";
    numerator: Expr;
    denominator: Expr;
}

interface RealRangeBinder<K extends string> {
    kind: K;
    variable: Variable;
    lower: Expr;
    upper: Expr;
    body: Expr;
}

export type Sum = RealRangeBinder<"Sum">;
export type Prod = RealRangeBinder<"Prod">;

interface RealPointBinder<K extends string> {
    kind: K;
    variable: Variable;
    at: Expr;
    body: Expr;
}

export type Lim = RealPointBinder<"Lim">;
export type RightLim = RealPointBinder<"RightLim">;
export type LeftLim = RealPointBinder<"LeftLim">;

export interface LimSeq {
    kind: "LimSeq";
    variable: Variable;
    body: Expr;
}

export interface Integral {
    kind: "Integral";
    lower: Expr;
    upper: Expr;
    body: Expr;
    variable: Variable;
}

export interface SetOpPC {
    kind: "SetOpPC";
    a: Type;
    b: Type;
    c: Type;
}

export interface FunCompPairPC {
    kind: "FunCompPairPC";
    a: Type;
    b: Type;
    c: Type;
}

export interface FunCompPair {
    kind: "FunCompPair";
    f: Expr;
    g: Expr;
}

export interface FunAppPairPC {
    kind: "FunAppPairPC";
    a: Type;
    b: Type;
}

interface MonoidTriple<K extends string> {
    kind: K;
    carrier: Expr;
    operation: Expr;
    identity: Expr;
}

export type MONOID = MonoidTriple<"MONOID">;
export type COM_MONOID = MonoidTriple<"COM_MONOID">;

export interface MON_ACTION {
    kind: "MON_ACTION";
    monoidCarrier: Expr;
    actedCarrier: Expr;
    monoidOperation: Expr;
    identity: Expr;
    action: Expr;
}

export interface MON_HOMOM {
    kind: "MON_HOMOM";
    sourceCarrier: Expr;
    targetCarrier: Expr;
    sourceOperation: Expr;
    sourceIdentity: Expr;
    targetOperation: Expr;
    targetIdentity: Expr;
    homomorphism: Expr;
}

interface CatBinary<K extends string> {
    kind: K;
    left: Expr;
    right: Expr;
}

export type CatApp = CatBinary<"CatApp">;
export type SetCatApp = CatBinary<"SetCatApp">;

export interface IterCat {
    kind: "IterCat";
    variable: Variable;
    lower: Expr;
    upper: Expr;
    body: Expr;
}

export type Expr =
    | AliasRef
    | Variable
    | Constant
    | Eq
    | FunApp
    | FunAbs
    | DefDes
    | OrdPair
    | TruePC
    | FalsePC
    | AndPC
    | And
    | ImplPC
    | Impl
    | NegPC
    | Neg
    | OrPC
    | Or
    | Bin
    | Iff
    | NEq
    | LE
    | GE
    | LT
    | GT
    | Eq2
    | Bin2
    | Forall
    | Forsome
    | ForsomeU
    | BotPC
    | EmpFunPC
    | IsDef
    | IsUndef
    | QEq
    | NQEq
    | If
    | In
    | NIn
    | Set
    | EmpSetPC
    | EmpSetAltPC
    | UnivSetPC
    | FinSetPC
    | FinSet
    | SubseteqPC
    | SubsetLE
    | SubsetGE
    | SubsetLT
    | SubsetGT
    | UnionPC
    | IntersPC
    | ComplPC
    | Compl
    | SetDiffPC
    | Tuple
    | FstPC
    | SndPC
    | IdFunPC
    | DomPC
    | RanPC
    | SubfuneqPC
    | SubfunLE
    | SubfunGE
    | SubfunLT
    | SubfunGT
    | FunCompPC
    | FunComp
    | RestrictPC
    | Restrict
    | TOTAL
    | TOTAL2
    | SURJ
    | SURJ2
    | INJ
    | INJ2
    | BIJ
    | DISTINCT
    | FunAbsQTy
    | ForallQTy
    | ForsomeQTy
    | DefDesQTy
    | IsDefInQTy
    | IsUndefInQTy
    | FunQTyPC
    | ProdQTyPC
    | SetQTy
    | FunQTyQQ
    | FunQTyTQ
    | FunQTyQT
    | ProdQTyQQ
    | ProdQTyTQ
    | ProdQTyQT
    | TOTAL_ON
    | TOTAL_ON2
    | SURJ_ON
    | SURJ_ON2
    | INJ_ON
    | INJ_ON2
    | BIJ_ON
    | INF
    | FIN
    | COUNT
    | PiPC
    | Pi
    | SigmaPC
    | Sigma
    | SequencesPC
    | SeqQTy
    | StreamsPC
    | SeqInfQTy
    | ListsPC
    | SeqFinQTy
    | ConsPC
    | Cons
    | HeadPC
    | TailPC
    | NilPC
    | List
    | LenPC
    | Len
    | AppendPC
    | NlistsPC
    | SeqNFinQTy
    | Minus
    | Recip
    | Frac
    | Abs
    | Sqrt
    | Norm
    | Sum
    | Prod
    | Lim
    | RightLim
    | LeftLim
    | LimSeq
    | Integral
    | SetOpPC
    | FunCompPairPC
    | FunCompPair
    | FunAppPairPC
    | MONOID
    | COM_MONOID
    | MON_ACTION
    | MON_HOMOM
    | CatApp
    | SetCatApp
    | IterCat;

export function forEachAliasReference(
    value: Expr | Type,
    visit: (reference: AliasReference) => void,
): void {
    const visitValue = (current: unknown): void => {
        if (Array.isArray(current)) {
            for (const element of current) visitValue(element);
            return;
        }
        if (typeof current !== "object" || current === null) return;

        const record = current as Record<string, unknown>;
        if (record.kind === "AliasRef") {
            visit(current as AliasRef);
            return;
        }
        if (record.kind === "TyAliasRef") {
            visit(current as TyAliasRef);
            return;
        }

        for (const child of Object.values(record)) visitValue(child);
    };

    visitValue(value);
}

export function slotRequiresVariable(parent: Expr, field: string): boolean {
    return field === "variable" || (parent.kind === "FunAbs" && field === "argument");
}

export function haskellStringLiteral(value: string): string {
    let literal = "\"";
    for (const character of value) {
        switch (character) {
            case "\u0007": literal += "\\a"; break;
            case "\b": literal += "\\b"; break;
            case "\f": literal += "\\f"; break;
            case "\n": literal += "\\n"; break;
            case "\r": literal += "\\r"; break;
            case "\t": literal += "\\t"; break;
            case "\v": literal += "\\v"; break;
            case "\"": literal += "\\\""; break;
            case "\\": literal += "\\\\"; break;
            default: {
                const charCode = character.codePointAt(0)!;
                if (charCode >= 0x20 && charCode <= 0x7e) {
                    literal += character;
                } else {
                    literal += `\\x${charCode.toString(16)}\\&`;
                }
            }
        }
    }
    return `${literal}\"`;
}

export function typeToHaskell(t: Type): string {
    switch (t.kind) {
        case "BoolTy": return "BoolTy";
        case "BaseTy": return `BaseTy ${haskellStringLiteral(t.ident)}`;
        case "FunTy": return `FunTy (${typeToHaskell(t.domain)}) (${typeToHaskell(t.codomain)})`;
        case "ProdTy": return `ProdTy (${typeToHaskell(t.a)}) (${typeToHaskell(t.b)})`;
        case "SetTy": return `SetTy (${typeToHaskell(t.element)})`;
        case "TupleTy": return `TupleTy [${t.elements.map(typeToHaskell).join(", ")}]`;
        case "TyAliasRef": return `TyAliasRef ${haskellStringLiteral(t.name)}`;
    }
}

function variableToHaskell(v: Variable): string {
    return `Var ${haskellStringLiteral(v.ident)} (${typeToHaskell(v.type)})`;
}

export function exprToHaskell(expr: Expr): string {
    switch (expr.kind) {
        case "AliasRef": return `AliasRef ${haskellStringLiteral(expr.name)}`;
        case "Var": return variableToHaskell(expr);
        case "Con": return `Con ${haskellStringLiteral(expr.ident)} (${typeToHaskell(expr.type)})`;
        case "Eq": return `Eq (${exprToHaskell(expr.left)}) (${exprToHaskell(expr.right)})`;
        case "FunApp": return `FunApp (${exprToHaskell(expr.func)}) (${exprToHaskell(expr.argument)})`;
        case "FunAbs": return `FunAbs (${variableToHaskell(expr.argument)}) (${exprToHaskell(expr.body)})`;
        case "DefDes": return `DefDes (${variableToHaskell(expr.variable)}) (${exprToHaskell(expr.body)})`;
        case "OrdPair": return `OrdPair (${exprToHaskell(expr.a)}) (${exprToHaskell(expr.b)})`;
        case "TruePC": return "TruePC";
        case "FalsePC": return "FalsePC";
        case "AndPC": return "AndPC";
        case "And": return `And (${exprToHaskell(expr.a)}) (${exprToHaskell(expr.b)})`;
        case "ImplPC": return "ImplPC";
        case "Impl": return `Impl (${exprToHaskell(expr.a)}) (${exprToHaskell(expr.b)})`;
        case "NegPC": return "NegPC";
        case "Neg": return `Neg (${exprToHaskell(expr.expr)})`;
        case "OrPC": return "OrPC";
        case "Or": return `Or (${exprToHaskell(expr.a)}) (${exprToHaskell(expr.b)})`;
        case "Bin": return `Bin (${exprToHaskell(expr.left)}) (${exprToHaskell(expr.operator)}) (${exprToHaskell(expr.right)})`;
        case "Iff": return `Iff (${exprToHaskell(expr.left)}) (${exprToHaskell(expr.right)})`;
        case "NEq": return `NEq (${exprToHaskell(expr.left)}) (${exprToHaskell(expr.right)})`;
        case "LE": return `LE (${exprToHaskell(expr.left)}) (${exprToHaskell(expr.right)})`;
        case "GE": return `GE (${exprToHaskell(expr.left)}) (${exprToHaskell(expr.right)})`;
        case "LT": return `LT (${exprToHaskell(expr.left)}) (${exprToHaskell(expr.right)})`;
        case "GT": return `GT (${exprToHaskell(expr.left)}) (${exprToHaskell(expr.right)})`;
        case "Eq2": return `Eq2 (${exprToHaskell(expr.a)}) (${exprToHaskell(expr.b)}) (${exprToHaskell(expr.c)})`;
        case "Bin2": return `Bin2 (${exprToHaskell(expr.a)}) (${exprToHaskell(expr.op1)}) (${exprToHaskell(expr.b)}) (${exprToHaskell(expr.op2)}) (${exprToHaskell(expr.c)})`;
        case "Forall": return `Forall (${variableToHaskell(expr.variable)}) (${exprToHaskell(expr.body)})`;
        case "Forsome": return `Forsome (${variableToHaskell(expr.variable)}) (${exprToHaskell(expr.body)})`;
        case "ForsomeU": return `ForsomeU (${variableToHaskell(expr.variable)}) (${exprToHaskell(expr.body)})`;
        case "BotPC": return `BotPC (${typeToHaskell(expr.type)})`;
        case "EmpFunPC": return `EmpFunPC (${typeToHaskell(expr.domain)}) (${typeToHaskell(expr.codomain)})`;
        case "IsDef": return `IsDef (${exprToHaskell(expr.expr)})`;
        case "IsUndef": return `IsUndef (${exprToHaskell(expr.expr)})`;
        case "QEq": return `QEq (${exprToHaskell(expr.left)}) (${exprToHaskell(expr.right)})`;
        case "NQEq": return `NQEq (${exprToHaskell(expr.left)}) (${exprToHaskell(expr.right)})`;
        case "If": return `If (${exprToHaskell(expr.condition)}) (${exprToHaskell(expr.thenExpr)}) (${exprToHaskell(expr.elseExpr)})`;
        case "In": return `In (${exprToHaskell(expr.element)}) (${exprToHaskell(expr.set)})`;
        case "NIn": return `NIn (${exprToHaskell(expr.element)}) (${exprToHaskell(expr.set)})`;
        case "Set": return `Set (${variableToHaskell(expr.variable)}) (${exprToHaskell(expr.body)})`;
        case "EmpSetPC": return `EmpSetPC (${typeToHaskell(expr.type)})`;
        case "EmpSetAltPC": return `EmpSetAltPC (${typeToHaskell(expr.type)})`;
        case "UnivSetPC": return `UnivSetPC (${typeToHaskell(expr.type)})`;
        case "FinSetPC": {
            if (!Number.isInteger(expr.size) || expr.size < 1) {
                throw new Error("FinSetPC size must be a positive integer");
            }
            return `FinSetPC ${expr.size} (${typeToHaskell(expr.type)})`;
        }
        case "FinSet": return `FinSet [${expr.elements.map(e => exprToHaskell(e)).join(", ")}]`;
        case "SubseteqPC": return `SubseteqPC (${typeToHaskell(expr.type)})`;
        case "SubsetLE": return `SubsetLE (${exprToHaskell(expr.left)}) (${exprToHaskell(expr.right)})`;
        case "SubsetGE": return `SubsetGE (${exprToHaskell(expr.left)}) (${exprToHaskell(expr.right)})`;
        case "SubsetLT": return `SubsetLT (${exprToHaskell(expr.left)}) (${exprToHaskell(expr.right)})`;
        case "SubsetGT": return `SubsetGT (${exprToHaskell(expr.left)}) (${exprToHaskell(expr.right)})`;
        case "UnionPC": return `UnionPC (${typeToHaskell(expr.type)})`;
        case "IntersPC": return `IntersPC (${typeToHaskell(expr.type)})`;
        case "ComplPC": return `ComplPC (${typeToHaskell(expr.type)})`;
        case "Compl": return `Compl (${exprToHaskell(expr.expr)})`;
        case "SetDiffPC": return `SetDiffPC (${typeToHaskell(expr.type)})`;
        case "Tuple": return `Tuple [${expr.elements.map(e => exprToHaskell(e)).join(", ")}]`;
        case "FstPC": return `FstPC (${typeToHaskell(expr.a)}) (${typeToHaskell(expr.b)})`;
        case "SndPC": return `SndPC (${typeToHaskell(expr.a)}) (${typeToHaskell(expr.b)})`;
        case "IdFunPC": return `IdFunPC (${typeToHaskell(expr.type)})`;
        case "DomPC": return `DomPC (${typeToHaskell(expr.a)}) (${typeToHaskell(expr.b)})`;
        case "RanPC": return `RanPC (${typeToHaskell(expr.a)}) (${typeToHaskell(expr.b)})`;
        case "SubfuneqPC": return `SubfuneqPC (${typeToHaskell(expr.a)}) (${typeToHaskell(expr.b)})`;
        case "SubfunLE": return `SubfunLE (${exprToHaskell(expr.left)}) (${exprToHaskell(expr.right)})`;
        case "SubfunGE": return `SubfunGE (${exprToHaskell(expr.left)}) (${exprToHaskell(expr.right)})`;
        case "SubfunLT": return `SubfunLT (${exprToHaskell(expr.left)}) (${exprToHaskell(expr.right)})`;
        case "SubfunGT": return `SubfunGT (${exprToHaskell(expr.left)}) (${exprToHaskell(expr.right)})`;
        case "FunCompPC": return `FunCompPC (${typeToHaskell(expr.a)}) (${typeToHaskell(expr.b)}) (${typeToHaskell(expr.c)})`;
        case "FunComp": return `FunComp (${exprToHaskell(expr.f)}) (${exprToHaskell(expr.g)})`;
        case "RestrictPC": return `RestrictPC (${typeToHaskell(expr.a)}) (${typeToHaskell(expr.b)})`;
        case "Restrict": return `Restrict (${exprToHaskell(expr.func)}) (${exprToHaskell(expr.set)})`;
        case "TOTAL": return `TOTAL (${exprToHaskell(expr.expr)})`;
        case "TOTAL2": return `TOTAL2 (${exprToHaskell(expr.expr)})`;
        case "SURJ": return `SURJ (${exprToHaskell(expr.expr)})`;
        case "SURJ2": return `SURJ2 (${exprToHaskell(expr.expr)})`;
        case "INJ": return `INJ (${exprToHaskell(expr.expr)})`;
        case "INJ2": return `INJ2 (${exprToHaskell(expr.expr)})`;
        case "BIJ": return `BIJ (${exprToHaskell(expr.expr)})`;
        case "DISTINCT": return `DISTINCT [${expr.exprs.map(e => exprToHaskell(e)).join(", ")}]`;
        case "FunAbsQTy": return `FunAbsQTy (${variableToHaskell(expr.variable)}) (${exprToHaskell(expr.quasitype)}) (${exprToHaskell(expr.body)})`;
        case "ForallQTy": return `ForallQTy (${variableToHaskell(expr.variable)}) (${exprToHaskell(expr.quasitype)}) (${exprToHaskell(expr.body)})`;
        case "ForsomeQTy": return `ForsomeQTy (${variableToHaskell(expr.variable)}) (${exprToHaskell(expr.quasitype)}) (${exprToHaskell(expr.body)})`;
        case "DefDesQTy": return `DefDesQTy (${variableToHaskell(expr.variable)}) (${exprToHaskell(expr.quasitype)}) (${exprToHaskell(expr.body)})`;
        case "IsDefInQTy": return `IsDefInQTy (${exprToHaskell(expr.expr)}) (${exprToHaskell(expr.quasitype)})`;
        case "IsUndefInQTy": return `IsUndefInQTy (${exprToHaskell(expr.expr)}) (${exprToHaskell(expr.quasitype)})`;
        case "FunQTyPC": return `FunQTyPC (${typeToHaskell(expr.a)}) (${typeToHaskell(expr.b)})`;
        case "ProdQTyPC": return `ProdQTyPC (${typeToHaskell(expr.a)}) (${typeToHaskell(expr.b)})`;
        case "SetQTy": return `SetQTy (${exprToHaskell(expr.quasitype)})`;
        case "FunQTyQQ": return `FunQTyQQ (${exprToHaskell(expr.domain)}) (${exprToHaskell(expr.codomain)})`;
        case "FunQTyTQ": return `FunQTyTQ (${typeToHaskell(expr.domain)}) (${exprToHaskell(expr.codomain)})`;
        case "FunQTyQT": return `FunQTyQT (${exprToHaskell(expr.domain)}) (${typeToHaskell(expr.codomain)})`;
        case "ProdQTyQQ": return `ProdQTyQQ (${exprToHaskell(expr.a)}) (${exprToHaskell(expr.b)})`;
        case "ProdQTyTQ": return `ProdQTyTQ (${typeToHaskell(expr.a)}) (${exprToHaskell(expr.b)})`;
        case "ProdQTyQT": return `ProdQTyQT (${exprToHaskell(expr.a)}) (${typeToHaskell(expr.b)})`;
        case "TOTAL_ON": return `TOTAL_ON (${exprToHaskell(expr.func)}) (${exprToHaskell(expr.domain)}) (${exprToHaskell(expr.codomain)})`;
        case "TOTAL_ON2": return `TOTAL_ON2 (${exprToHaskell(expr.func)}) (${exprToHaskell(expr.domain1)}) (${exprToHaskell(expr.domain2)}) (${exprToHaskell(expr.codomain)})`;
        case "SURJ_ON": return `SURJ_ON (${exprToHaskell(expr.func)}) (${exprToHaskell(expr.domain)}) (${exprToHaskell(expr.codomain)})`;
        case "SURJ_ON2": return `SURJ_ON2 (${exprToHaskell(expr.func)}) (${exprToHaskell(expr.domain1)}) (${exprToHaskell(expr.domain2)}) (${exprToHaskell(expr.codomain)})`;
        case "INJ_ON": return `INJ_ON (${exprToHaskell(expr.func)}) (${exprToHaskell(expr.domain)})`;
        case "INJ_ON2": return `INJ_ON2 (${exprToHaskell(expr.func)}) (${exprToHaskell(expr.domain1)}) (${exprToHaskell(expr.domain2)})`;
        case "BIJ_ON": return `BIJ_ON (${exprToHaskell(expr.func)}) (${exprToHaskell(expr.domain)}) (${exprToHaskell(expr.codomain)})`;
        case "INF": return `INF (${exprToHaskell(expr.quasitype)})`;
        case "FIN": return `FIN (${exprToHaskell(expr.quasitype)})`;
        case "COUNT": return `COUNT (${exprToHaskell(expr.quasitype)})`;
        case "PiPC": return `PiPC (${typeToHaskell(expr.a)}) (${typeToHaskell(expr.b)})`;
        case "Pi": return `Pi (${variableToHaskell(expr.variable)}) (${exprToHaskell(expr.domain)}) (${exprToHaskell(expr.codomain)})`;
        case "SigmaPC": return `SigmaPC (${typeToHaskell(expr.a)}) (${typeToHaskell(expr.b)})`;
        case "Sigma": return `Sigma (${variableToHaskell(expr.variable)}) (${exprToHaskell(expr.domain)}) (${exprToHaskell(expr.codomain)})`;
        case "SequencesPC": return `SequencesPC (${typeToHaskell(expr.type)})`;
        case "SeqQTy": return `SeqQTy (${typeToHaskell(expr.type)})`;
        case "StreamsPC": return `StreamsPC (${typeToHaskell(expr.type)})`;
        case "SeqInfQTy": return `SeqInfQTy (${typeToHaskell(expr.type)})`;
        case "ListsPC": return `ListsPC (${typeToHaskell(expr.type)})`;
        case "SeqFinQTy": return `SeqFinQTy (${typeToHaskell(expr.type)})`;
        case "ConsPC": return `ConsPC (${typeToHaskell(expr.type)})`;
        case "Cons": return `Cons (${exprToHaskell(expr.head)}) (${exprToHaskell(expr.tail)})`;
        case "HeadPC": return `HeadPC (${typeToHaskell(expr.type)})`;
        case "TailPC": return `TailPC (${typeToHaskell(expr.type)})`;
        case "NilPC": return `NilPC (${typeToHaskell(expr.type)})`;
        case "List": return `List [${expr.elements.map(exprToHaskell).join(", ")}]`;
        case "LenPC": return `LenPC (${typeToHaskell(expr.type)})`;
        case "Len": return `Len (${exprToHaskell(expr.expr)})`;
        case "AppendPC": return `AppendPC (${typeToHaskell(expr.type)})`;
        case "NlistsPC": return `NlistsPC (${typeToHaskell(expr.type)})`;
        case "SeqNFinQTy": return `SeqNFinQTy (${typeToHaskell(expr.elementType)}) (${exprToHaskell(expr.length)})`;
        case "Minus": return `Minus (${exprToHaskell(expr.expr)})`;
        case "Recip": return `Recip (${exprToHaskell(expr.expr)})`;
        case "Frac": return `Frac (${exprToHaskell(expr.numerator)}) (${exprToHaskell(expr.denominator)})`;
        case "Abs": return `Abs (${exprToHaskell(expr.expr)})`;
        case "Sqrt": return `Sqrt (${exprToHaskell(expr.expr)})`;
        case "Norm": return `Norm (${exprToHaskell(expr.expr)})`;
        case "Sum": return `Sum (${variableToHaskell(expr.variable)}) (${exprToHaskell(expr.lower)}) (${exprToHaskell(expr.upper)}) (${exprToHaskell(expr.body)})`;
        case "Prod": return `Prod (${variableToHaskell(expr.variable)}) (${exprToHaskell(expr.lower)}) (${exprToHaskell(expr.upper)}) (${exprToHaskell(expr.body)})`;
        case "Lim": return `Lim (${variableToHaskell(expr.variable)}) (${exprToHaskell(expr.at)}) (${exprToHaskell(expr.body)})`;
        case "RightLim": return `RightLim (${variableToHaskell(expr.variable)}) (${exprToHaskell(expr.at)}) (${exprToHaskell(expr.body)})`;
        case "LeftLim": return `LeftLim (${variableToHaskell(expr.variable)}) (${exprToHaskell(expr.at)}) (${exprToHaskell(expr.body)})`;
        case "LimSeq": return `LimSeq (${variableToHaskell(expr.variable)}) (${exprToHaskell(expr.body)})`;
        case "Integral": return `Integral (${exprToHaskell(expr.lower)}) (${exprToHaskell(expr.upper)}) (${exprToHaskell(expr.body)}) (${variableToHaskell(expr.variable)})`;
        case "SetOpPC": return `SetOpPC (${typeToHaskell(expr.a)}) (${typeToHaskell(expr.b)}) (${typeToHaskell(expr.c)})`;
        case "FunCompPairPC": return `FunCompPairPC (${typeToHaskell(expr.a)}) (${typeToHaskell(expr.b)}) (${typeToHaskell(expr.c)})`;
        case "FunCompPair": return `FunCompPair (${exprToHaskell(expr.f)}) (${exprToHaskell(expr.g)})`;
        case "FunAppPairPC": return `FunAppPairPC (${typeToHaskell(expr.a)}) (${typeToHaskell(expr.b)})`;
        case "MONOID": return `MONOID (${exprToHaskell(expr.carrier)}) (${exprToHaskell(expr.operation)}) (${exprToHaskell(expr.identity)})`;
        case "COM_MONOID": return `COM_MONOID (${exprToHaskell(expr.carrier)}) (${exprToHaskell(expr.operation)}) (${exprToHaskell(expr.identity)})`;
        case "MON_ACTION": return `MON_ACTION (${exprToHaskell(expr.monoidCarrier)}) (${exprToHaskell(expr.actedCarrier)}) (${exprToHaskell(expr.monoidOperation)}) (${exprToHaskell(expr.identity)}) (${exprToHaskell(expr.action)})`;
        case "MON_HOMOM": return `MON_HOMOM (${exprToHaskell(expr.sourceCarrier)}) (${exprToHaskell(expr.targetCarrier)}) (${exprToHaskell(expr.sourceOperation)}) (${exprToHaskell(expr.sourceIdentity)}) (${exprToHaskell(expr.targetOperation)}) (${exprToHaskell(expr.targetIdentity)}) (${exprToHaskell(expr.homomorphism)})`;
        case "CatApp": return `CatApp (${exprToHaskell(expr.left)}) (${exprToHaskell(expr.right)})`;
        case "SetCatApp": return `SetCatApp (${exprToHaskell(expr.left)}) (${exprToHaskell(expr.right)})`;
        case "IterCat": return `IterCat (${variableToHaskell(expr.variable)}) (${exprToHaskell(expr.lower)}) (${exprToHaskell(expr.upper)}) (${exprToHaskell(expr.body)})`;
    }
}

export function createDefaultType(kind: Type["kind"]): Type {
    switch (kind) {
        case "BaseTy":
            return { kind: "BaseTy", ident: "\\_" };
        case "BoolTy":
            return { kind: "BoolTy" };
        case "FunTy":
            return { kind: "FunTy", domain: createDefaultType("BaseTy"), codomain: createDefaultType("BaseTy") };
        case "ProdTy":
            return { kind: "ProdTy", a: createDefaultType("BaseTy"), b: createDefaultType("BaseTy") };
        case "SetTy":
            return { kind: "SetTy", element: createDefaultType("BaseTy") };
        case "TupleTy":
            return { kind: "TupleTy", elements: [createDefaultType("BaseTy")] };
        case "TyAliasRef":
            return { kind: "TyAliasRef", name: "" };
    }
}

export function createDefaultExpr(kind: Expr["kind"]): Expr {
    switch (kind) {
        case "AliasRef": return { kind: "AliasRef", name: "" };
        case "Var": return { kind: "Var", ident: "\\_", type: { kind: "BaseTy", ident: "\\_" } };
        case "Con": return { kind: "Con", ident: "\\_", type: { kind: "BaseTy", ident: "\\_" } };
        case "Eq": return { kind: "Eq", left: createDefaultExpr("Var"), right: createDefaultExpr("Var") };
        case "FunAbs": return { kind: "FunAbs", argument: createDefaultExpr("Var") as Variable, body: createDefaultExpr("Var") };
        case "FunApp": return { kind: "FunApp", func: createDefaultExpr("Var"), argument: createDefaultExpr("Var") };
        case "DefDes": return { kind: "DefDes", variable: createDefaultExpr("Var") as Variable, body: createDefaultExpr("Var") };
        case "OrdPair": return { kind: "OrdPair", a: createDefaultExpr("Var"), b: createDefaultExpr("Var") };
        case "TruePC": return { kind: "TruePC" };
        case "FalsePC": return { kind: "FalsePC" };
        case "AndPC": return { kind: "AndPC" };
        case "And": return { kind: "And", a: createDefaultExpr("Var"), b: createDefaultExpr("Var") };
        case "ImplPC": return { kind: "ImplPC" };
        case "Impl": return { kind: "Impl", a: createDefaultExpr("Var"), b: createDefaultExpr("Var") };
        case "NegPC": return { kind: "NegPC" };
        case "Neg": return { kind: "Neg", expr: createDefaultExpr("Var") };
        case "OrPC": return { kind: "OrPC" };
        case "Or": return { kind: "Or", a: createDefaultExpr("Var"), b: createDefaultExpr("Var") };
        case "Bin": return { kind: "Bin", left: createDefaultExpr("Var"), operator: createDefaultExpr("Var"), right: createDefaultExpr("Var") };
        case "Iff": return { kind: "Iff", left: createDefaultExpr("Var"), right: createDefaultExpr("Var") };
        case "NEq": return { kind: "NEq", left: createDefaultExpr("Var"), right: createDefaultExpr("Var") };
        case "LE": return { kind: "LE", left: createDefaultExpr("Var"), right: createDefaultExpr("Var") };
        case "GE": return { kind: "GE", left: createDefaultExpr("Var"), right: createDefaultExpr("Var") };
        case "LT": return { kind: "LT", left: createDefaultExpr("Var"), right: createDefaultExpr("Var") };
        case "GT": return { kind: "GT", left: createDefaultExpr("Var"), right: createDefaultExpr("Var") };
        case "Eq2": return { kind: "Eq2", a: createDefaultExpr("Var"), b: createDefaultExpr("Var"), c: createDefaultExpr("Var") };
        case "Bin2": return { kind: "Bin2", a: createDefaultExpr("Var"), op1: createDefaultExpr("Var"), b: createDefaultExpr("Var"), op2: createDefaultExpr("Var"), c: createDefaultExpr("Var") };
        case "Forall": return { kind: "Forall", variable: createDefaultExpr("Var") as Variable, body: createDefaultExpr("Var") };
        case "Forsome": return { kind: "Forsome", variable: createDefaultExpr("Var") as Variable, body: createDefaultExpr("Var") };
        case "ForsomeU": return { kind: "ForsomeU", variable: createDefaultExpr("Var") as Variable, body: createDefaultExpr("Var") };
        case "BotPC": return { kind: "BotPC", type: { kind: "BoolTy" } };
        case "EmpFunPC": return { kind: "EmpFunPC", domain: { kind: "BoolTy" }, codomain: { kind: "BaseTy", ident: "\\_" } };
        case "IsDef": return { kind: "IsDef", expr: createDefaultExpr("Var") };
        case "IsUndef": return { kind: "IsUndef", expr: createDefaultExpr("Var") };
        case "QEq": return { kind: "QEq", left: createDefaultExpr("Var"), right: createDefaultExpr("Var") };
        case "NQEq": return { kind: "NQEq", left: createDefaultExpr("Var"), right: createDefaultExpr("Var") };
        case "If": return { kind: "If", condition: createDefaultExpr("Var"), thenExpr: createDefaultExpr("Var"), elseExpr: createDefaultExpr("Var") };
        case "In": return { kind: "In", element: createDefaultExpr("Var"), set: createDefaultExpr("Var") };
        case "NIn": return { kind: "NIn", element: createDefaultExpr("Var"), set: createDefaultExpr("Var") };
        case "Set": return { kind: "Set", variable: createDefaultExpr("Var") as Variable, body: createDefaultExpr("Var") };
        case "EmpSetPC": return { kind: "EmpSetPC", type: { kind: "BaseTy", ident: "\\_" } };
        case "EmpSetAltPC": return { kind: "EmpSetAltPC", type: { kind: "BaseTy", ident: "\\_" } };
        case "UnivSetPC": return { kind: "UnivSetPC", type: { kind: "BaseTy", ident: "\\_" } };
        case "FinSetPC": return { kind: "FinSetPC", size: 1, type: { kind: "BaseTy", ident: "\\_" } };
        case "FinSet": return { kind: "FinSet", elements: [createDefaultExpr("Var")] };
        case "SubseteqPC": return { kind: "SubseteqPC", type: { kind: "BaseTy", ident: "\\_" } };
        case "SubsetLE": return { kind: "SubsetLE", left: createDefaultExpr("Var"), right: createDefaultExpr("Var") };
        case "SubsetGE": return { kind: "SubsetGE", left: createDefaultExpr("Var"), right: createDefaultExpr("Var") };
        case "SubsetLT": return { kind: "SubsetLT", left: createDefaultExpr("Var"), right: createDefaultExpr("Var") };
        case "SubsetGT": return { kind: "SubsetGT", left: createDefaultExpr("Var"), right: createDefaultExpr("Var") };
        case "UnionPC": return { kind: "UnionPC", type: { kind: "BaseTy", ident: "\\_" } };
        case "IntersPC": return { kind: "IntersPC", type: { kind: "BaseTy", ident: "\\_" } };
        case "ComplPC": return { kind: "ComplPC", type: { kind: "BaseTy", ident: "\\_" } };
        case "Compl": return { kind: "Compl", expr: createDefaultExpr("Var") };
        case "SetDiffPC": return { kind: "SetDiffPC", type: { kind: "BaseTy", ident: "\\_" } };
        case "Tuple": return { kind: "Tuple", elements: [createDefaultExpr("Var")] };
        case "FstPC": return { kind: "FstPC", a: { kind: "BaseTy", ident: "\\_" }, b: { kind: "BaseTy", ident: "\\_" } };
        case "SndPC": return { kind: "SndPC", a: { kind: "BaseTy", ident: "\\_" }, b: { kind: "BaseTy", ident: "\\_" } };
        case "IdFunPC": return { kind: "IdFunPC", type: { kind: "BaseTy", ident: "\\_" } };
        case "DomPC": return { kind: "DomPC", a: { kind: "BaseTy", ident: "\\_" }, b: { kind: "BaseTy", ident: "\\_" } };
        case "RanPC": return { kind: "RanPC", a: { kind: "BaseTy", ident: "\\_" }, b: { kind: "BaseTy", ident: "\\_" } };
        case "SubfuneqPC": return { kind: "SubfuneqPC", a: { kind: "BaseTy", ident: "\\_" }, b: { kind: "BaseTy", ident: "\\_" } };
        case "SubfunLE": return { kind: "SubfunLE", left: createDefaultExpr("Var"), right: createDefaultExpr("Var") };
        case "SubfunGE": return { kind: "SubfunGE", left: createDefaultExpr("Var"), right: createDefaultExpr("Var") };
        case "SubfunLT": return { kind: "SubfunLT", left: createDefaultExpr("Var"), right: createDefaultExpr("Var") };
        case "SubfunGT": return { kind: "SubfunGT", left: createDefaultExpr("Var"), right: createDefaultExpr("Var") };
        case "FunCompPC": return { kind: "FunCompPC", a: { kind: "BaseTy", ident: "\\_" }, b: { kind: "BoolTy" }, c: { kind: "BoolTy" } };
        case "FunComp": return { kind: "FunComp", f: createDefaultExpr("Var"), g: createDefaultExpr("Var") };
        case "RestrictPC": return { kind: "RestrictPC", a: { kind: "BaseTy", ident: "\\_" }, b: { kind: "BaseTy", ident: "\\_" } };
        case "Restrict": return { kind: "Restrict", func: createDefaultExpr("Var"), set: createDefaultExpr("Var") };
        case "TOTAL": return { kind: "TOTAL", expr: createDefaultExpr("Var") };
        case "TOTAL2": return { kind: "TOTAL2", expr: createDefaultExpr("Var") };
        case "SURJ": return { kind: "SURJ", expr: createDefaultExpr("Var") };
        case "SURJ2": return { kind: "SURJ2", expr: createDefaultExpr("Var") };
        case "INJ": return { kind: "INJ", expr: createDefaultExpr("Var") };
        case "INJ2": return { kind: "INJ2", expr: createDefaultExpr("Var") };
        case "BIJ": return { kind: "BIJ", expr: createDefaultExpr("Var") };
        case "DISTINCT": return { kind: "DISTINCT", exprs: [createDefaultExpr("Var"), createDefaultExpr("Var")] };
        case "FunAbsQTy": return { kind: "FunAbsQTy", variable: createDefaultExpr("Var") as Variable, quasitype: createDefaultExpr("Var"), body: createDefaultExpr("Var") };
        case "ForallQTy": return { kind: "ForallQTy", variable: createDefaultExpr("Var") as Variable, quasitype: createDefaultExpr("Var"), body: createDefaultExpr("Var") };
        case "ForsomeQTy": return { kind: "ForsomeQTy", variable: createDefaultExpr("Var") as Variable, quasitype: createDefaultExpr("Var"), body: createDefaultExpr("Var") };
        case "DefDesQTy": return { kind: "DefDesQTy", variable: createDefaultExpr("Var") as Variable, quasitype: createDefaultExpr("Var"), body: createDefaultExpr("Var") };
        case "IsDefInQTy": return { kind: "IsDefInQTy", expr: createDefaultExpr("Var"), quasitype: createDefaultExpr("Var") };
        case "IsUndefInQTy": return { kind: "IsUndefInQTy", expr: createDefaultExpr("Var"), quasitype: createDefaultExpr("Var") };
        case "FunQTyPC": return { kind: "FunQTyPC", a: { kind: "BaseTy", ident: "\\_" }, b: { kind: "BaseTy", ident: "\\_" } };
        case "ProdQTyPC": return { kind: "ProdQTyPC", a: { kind: "BaseTy", ident: "\\_" }, b: { kind: "BaseTy", ident: "\\_" } };
        case "SetQTy": return { kind: "SetQTy", quasitype: createDefaultExpr("Var") };
        case "FunQTyQQ": return { kind: "FunQTyQQ", domain: createDefaultExpr("Var"), codomain: createDefaultExpr("Var") };
        case "FunQTyTQ": return { kind: "FunQTyTQ", domain: { kind: "BaseTy", ident: "\\_" }, codomain: createDefaultExpr("Var") };
        case "FunQTyQT": return { kind: "FunQTyQT", domain: createDefaultExpr("Var"), codomain: { kind: "BaseTy", ident: "\\_" } };
        case "ProdQTyQQ": return { kind: "ProdQTyQQ", a: createDefaultExpr("Var"), b: createDefaultExpr("Var") };
        case "ProdQTyTQ": return { kind: "ProdQTyTQ", a: { kind: "BaseTy", ident: "\\_" }, b: createDefaultExpr("Var") };
        case "ProdQTyQT": return { kind: "ProdQTyQT", a: createDefaultExpr("Var"), b: { kind: "BaseTy", ident: "\\_" } };
        case "TOTAL_ON": return { kind: "TOTAL_ON", func: createDefaultExpr("Var"), domain: createDefaultExpr("Var"), codomain: createDefaultExpr("Var") };
        case "TOTAL_ON2": return { kind: "TOTAL_ON2", func: createDefaultExpr("Var"), domain1: createDefaultExpr("Var"), domain2: createDefaultExpr("Var"), codomain: createDefaultExpr("Var") };
        case "SURJ_ON": return { kind: "SURJ_ON", func: createDefaultExpr("Var"), domain: createDefaultExpr("Var"), codomain: createDefaultExpr("Var") };
        case "SURJ_ON2": return { kind: "SURJ_ON2", func: createDefaultExpr("Var"), domain1: createDefaultExpr("Var"), domain2: createDefaultExpr("Var"), codomain: createDefaultExpr("Var") };
        case "INJ_ON": return { kind: "INJ_ON", func: createDefaultExpr("Var"), domain: createDefaultExpr("Var") };
        case "INJ_ON2": return { kind: "INJ_ON2", func: createDefaultExpr("Var"), domain1: createDefaultExpr("Var"), domain2: createDefaultExpr("Var") };
        case "BIJ_ON": return { kind: "BIJ_ON", func: createDefaultExpr("Var"), domain: createDefaultExpr("Var"), codomain: createDefaultExpr("Var") };
        case "INF": return { kind: "INF", quasitype: createDefaultExpr("Var") };
        case "FIN": return { kind: "FIN", quasitype: createDefaultExpr("Var") };
        case "COUNT": return { kind: "COUNT", quasitype: createDefaultExpr("Var") };
        case "PiPC": return { kind: "PiPC", a: { kind: "BaseTy", ident: "\\_" }, b: { kind: "BaseTy", ident: "\\_" } };
        case "Pi": return { kind: "Pi", variable: createDefaultExpr("Var") as Variable, domain: createDefaultExpr("Var"), codomain: createDefaultExpr("Var") };
        case "SigmaPC": return { kind: "SigmaPC", a: { kind: "BaseTy", ident: "\\_" }, b: { kind: "BaseTy", ident: "\\_" } };
        case "Sigma": return { kind: "Sigma", variable: createDefaultExpr("Var") as Variable, domain: createDefaultExpr("Var"), codomain: createDefaultExpr("Var") };
        case "SequencesPC": return sequenceTypeDefault("SequencesPC");
        case "SeqQTy": return sequenceTypeDefault("SeqQTy");
        case "StreamsPC": return sequenceTypeDefault("StreamsPC");
        case "SeqInfQTy": return sequenceTypeDefault("SeqInfQTy");
        case "ListsPC": return sequenceTypeDefault("ListsPC");
        case "SeqFinQTy": return sequenceTypeDefault("SeqFinQTy");
        case "ConsPC": return sequenceTypeDefault("ConsPC");
        case "Cons": {
            const elementType: Type = { kind: "BaseTy", ident: "\\_" };
            return {
                kind: "Cons",
                head: { kind: "Var", ident: "\\_", type: elementType },
                tail: { kind: "Var", ident: "\\_", type: { kind: "FunTy", domain: rType(), codomain: { ...elementType } } },
            };
        }
        case "HeadPC": return sequenceTypeDefault("HeadPC");
        case "TailPC": return sequenceTypeDefault("TailPC");
        case "NilPC": return sequenceTypeDefault("NilPC");
        case "List": return { kind: "List", elements: [createDefaultExpr("Var")] };
        case "LenPC": return sequenceTypeDefault("LenPC");
        case "Len": return { kind: "Len", expr: sequenceVariable() };
        case "AppendPC": return sequenceTypeDefault("AppendPC");
        case "NlistsPC": return sequenceTypeDefault("NlistsPC");
        case "SeqNFinQTy": return {
            kind: "SeqNFinQTy",
            elementType: { kind: "BaseTy", ident: "\\_" },
            length: { kind: "Var", ident: "\\_", type: rType() },
        };
        case "Minus": return { kind: "Minus", expr: realVariable("x") };
        case "Recip": return { kind: "Recip", expr: realVariable("x") };
        case "Frac": return { kind: "Frac", numerator: realVariable("x"), denominator: realVariable("y") };
        case "Abs": return { kind: "Abs", expr: realVariable("x") };
        case "Sqrt": return { kind: "Sqrt", expr: realVariable("x") };
        case "Norm": return { kind: "Norm", expr: { kind: "Var", ident: "f", type: { kind: "FunTy", domain: rType(), codomain: rType() } } };
        case "Sum": return { kind: "Sum", variable: realVariable("i"), lower: realVariable("m"), upper: realVariable("n"), body: realVariable("a") };
        case "Prod": return { kind: "Prod", variable: realVariable("i"), lower: realVariable("m"), upper: realVariable("n"), body: realVariable("a") };
        case "Lim": return { kind: "Lim", variable: realVariable("x"), at: realVariable("a"), body: realVariable("b") };
        case "RightLim": return { kind: "RightLim", variable: realVariable("x"), at: realVariable("a"), body: realVariable("b") };
        case "LeftLim": return { kind: "LeftLim", variable: realVariable("x"), at: realVariable("a"), body: realVariable("b") };
        case "LimSeq": return { kind: "LimSeq", variable: realVariable("n"), body: realVariable("b") };
        case "Integral": return { kind: "Integral", lower: realVariable("a"), upper: realVariable("b"), body: realVariable("c"), variable: realVariable("x") };
        case "SetOpPC": return { kind: "SetOpPC", a: baseType("A"), b: baseType("B"), c: baseType("C") };
        case "FunCompPairPC": return { kind: "FunCompPairPC", a: baseType("A"), b: baseType("B"), c: baseType("C") };
        case "FunCompPair": return {
            kind: "FunCompPair",
            f: { kind: "Var", ident: "f", type: { kind: "FunTy", domain: baseType("A"), codomain: baseType("B") } },
            g: { kind: "Var", ident: "g", type: { kind: "FunTy", domain: baseType("B"), codomain: baseType("C") } },
        };
        case "FunAppPairPC": return { kind: "FunAppPairPC", a: baseType("A"), b: baseType("B") };
        case "MONOID": return {
            kind: "MONOID",
            carrier: monoidCarrierVariable("M", "A"),
            operation: monoidOperationVariable("F", "A"),
            identity: typedVariable("E", baseType("A")),
        };
        case "COM_MONOID": return {
            kind: "COM_MONOID",
            carrier: monoidCarrierVariable("M", "A"),
            operation: monoidOperationVariable("F", "A"),
            identity: typedVariable("E", baseType("A")),
        };
        case "MON_ACTION": return {
            kind: "MON_ACTION",
            monoidCarrier: monoidCarrierVariable("M", "A"),
            actedCarrier: monoidCarrierVariable("S", "B"),
            monoidOperation: monoidOperationVariable("F", "A"),
            identity: typedVariable("E", baseType("A")),
            action: typedVariable("G", {
                kind: "FunTy",
                domain: { kind: "ProdTy", a: baseType("A"), b: baseType("B") },
                codomain: baseType("B"),
            }),
        };
        case "MON_HOMOM": return {
            kind: "MON_HOMOM",
            sourceCarrier: monoidCarrierVariable("M_1", "A"),
            targetCarrier: monoidCarrierVariable("M_2", "B"),
            sourceOperation: monoidOperationVariable("F_1", "A"),
            sourceIdentity: typedVariable("E_1", baseType("A")),
            targetOperation: monoidOperationVariable("F_2", "B"),
            targetIdentity: typedVariable("E_2", baseType("B")),
            homomorphism: typedVariable("H", { kind: "FunTy", domain: baseType("A"), codomain: baseType("B") }),
        };
        case "CatApp": return {
            kind: "CatApp",
            left: monoidSequenceVariable("x", "A"),
            right: monoidSequenceVariable("y", "A"),
        };
        case "SetCatApp": return {
            kind: "SetCatApp",
            left: monoidSequenceSetVariable("S", "A"),
            right: monoidSequenceSetVariable("T", "A"),
        };
        case "IterCat": return {
            kind: "IterCat",
            variable: realVariable("i"),
            lower: realVariable("m"),
            upper: realVariable("n"),
            body: monoidSequenceVariable("a", "A"),
        };
    }
}

function baseType(ident: string): BaseTy {
    return { kind: "BaseTy", ident };
}

function rType(): BaseTy {
    return baseType("R");
}

function realVariable(ident: string): Variable {
    return { kind: "Var", ident, type: rType() };
}

function typedVariable(ident: string, type: Type): Variable {
    return { kind: "Var", ident, type };
}

function monoidCarrierVariable(ident: string, elementType: string): Variable {
    return typedVariable(ident, { kind: "SetTy", element: baseType(elementType) });
}

function monoidOperationVariable(ident: string, elementType: string): Variable {
    return typedVariable(ident, {
        kind: "FunTy",
        domain: { kind: "ProdTy", a: baseType(elementType), b: baseType(elementType) },
        codomain: baseType(elementType),
    });
}

function monoidSequenceVariable(ident: string, elementType: string): Variable {
    return typedVariable(ident, {
        kind: "FunTy",
        domain: rType(),
        codomain: baseType(elementType),
    });
}

function monoidSequenceSetVariable(ident: string, elementType: string): Variable {
    return typedVariable(ident, {
        kind: "SetTy",
        element: {
            kind: "FunTy",
            domain: rType(),
            codomain: baseType(elementType),
        },
    });
}

function sequenceTypeDefault<K extends SequenceTypeKind>(kind: K): SequenceType<K> {
    return { kind, type: { kind: "BaseTy", ident: "\\_" } };
}

function sequenceVariable(): Variable {
    return {
        kind: "Var",
        ident: "\\_",
        type: {
            kind: "FunTy",
            domain: rType(),
            codomain: { kind: "BaseTy", ident: "\\_" },
        },
    };
}
