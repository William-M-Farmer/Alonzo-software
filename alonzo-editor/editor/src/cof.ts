import * as Compact from "./compact.js";

type Expr = Compact.Expr;
type Type = Compact.Type;
type Variable = Compact.Variable;

// COF's base type and vocabulary. Internal ids are ASCII (e.g. "<=", "neg");
// the LaTeX renderer maps them to glyphs (\leq, \cdot, ...).
const R: Type = { kind: "BaseTy", ident: "R" };
const o: Type = { kind: "BoolTy" };
const setR: Type = { kind: "SetTy", element: R };
const fun = (domain: Type, codomain: Type): Type => ({ kind: "FunTy", domain, codomain });

const v = (ident: string, type: Type = R): Variable => ({ kind: "Var", ident, type });
const con = (ident: string, type: Type): Expr => ({ kind: "Con", ident, type });
const app = (func: Expr, argument: Expr): Expr => ({ kind: "FunApp", func, argument });
const app2 = (f: Expr, x: Expr, y: Expr): Expr => app(app(f, x), y);
const bin = (left: Expr, operator: Expr, right: Expr): Expr => ({ kind: "Bin", left, operator, right });

const zero = con("0", R);
const one = con("1", R);
const plusC = con("+", fun(R, fun(R, R)));
const timesC = con("*", fun(R, fun(R, R)));
const negC = con("neg", fun(R, R));
const recipC = con("recip", fun(R, R));
const posC = con("pos", fun(R, o));
const ubC = con("ub", fun(R, fun(setR, o)));
const lubC = con("lub", fun(R, fun(setR, o)));

const add = (x: Expr, y: Expr): Expr => bin(x, plusC, y);
const mul = (x: Expr, y: Expr): Expr => bin(x, timesC, y);
const neg = (x: Expr): Expr => app(negC, x);
const recip = (x: Expr): Expr => app(recipC, x);
const pos = (x: Expr): Expr => app(posC, x);
const le = (left: Expr, right: Expr): Expr => ({ kind: "LE", left, right });
const ub = (x: Expr, s: Expr): Expr => app2(ubC, x, s);
const lub = (x: Expr, s: Expr): Expr => app2(lubC, x, s);

const eq = (left: Expr, right: Expr): Expr => ({ kind: "Eq", left, right });
const neq = (left: Expr, right: Expr): Expr => ({ kind: "NEq", left, right });
const and = (a: Expr, b: Expr): Expr => ({ kind: "And", a, b });
const or = (a: Expr, b: Expr): Expr => ({ kind: "Or", a, b });
const implies = (a: Expr, b: Expr): Expr => ({ kind: "Impl", a, b });
const iff = (left: Expr, right: Expr): Expr => ({ kind: "Iff", left, right });
const not = (expr: Expr): Expr => ({ kind: "Neg", expr });
const undef = (expr: Expr): Expr => ({ kind: "IsUndef", expr });
const forall = (variable: Variable, body: Expr): Expr => ({ kind: "Forall", variable, body });
const exists = (variable: Variable, body: Expr): Expr => ({ kind: "Forsome", variable, body });
const qforall = (variable: Variable, quasitype: Expr, body: Expr): Expr => ({ kind: "ForallQTy", variable, quasitype, body });
const emptyR: Expr = { kind: "EmpSetPC", type: R };

export const COF_TYPE_R: Type = R;

export const COF_PRIMITIVES: ReadonlyArray<{ ident: string; type: Type }> = [
    { ident: "0", type: R },
    { ident: "1", type: R },
    { ident: "+", type: fun(R, fun(R, R)) },
    { ident: "*", type: fun(R, fun(R, R)) },
    { ident: "neg", type: fun(R, R) },
    { ident: "recip", type: fun(R, R) },
    { ident: "pos", type: fun(R, o) },
    { ident: "<=", type: fun(R, fun(R, o)) },
    { ident: "ub", type: fun(R, fun(setR, o)) },
    { ident: "lub", type: fun(R, fun(setR, o)) },
];

const unaryReal = fun(R, R);
const binaryReal = fun(R, fun(R, R));
const realFunction = unaryReal;
const realAtPredicate = fun(realFunction, fun(R, o));
const realAtValue = fun(realFunction, fun(R, R));
const sequenceLimit = fun(realFunction, R);
const realIntervalPredicate = fun(realFunction, fun(R, fun(R, o)));

export type ConstantPreset = {
    ident: string;
    type: Type;
};

export const COF_DEFINED_CONSTANTS: ReadonlyArray<ConstantPreset> = [
    { ident: "sub", type: binaryReal },
    { ident: "/", type: binaryReal },
    { ident: "abs", type: unaryReal },
    { ident: "sqrt", type: unaryReal },
    { ident: "N", type: setR },
    { ident: "Z", type: setR },
    { ident: "Q", type: setR },
    { ident: "sum", type: fun(R, fun(R, fun(realFunction, R))) },
    { ident: "prod", type: fun(R, fun(R, fun(realFunction, R))) },
    { ident: "lim", type: realAtValue },
    { ident: "right-lim", type: realAtValue },
    { ident: "left-lim", type: realAtValue },
    { ident: "lim-seq", type: sequenceLimit },
    { ident: "cont-at", type: realAtPredicate },
    { ident: "right-cont-at", type: realAtPredicate },
    { ident: "left-cont-at", type: realAtPredicate },
    { ident: "cont", type: fun(realFunction, o) },
    { ident: "cont-on-closed-int", type: realIntervalPredicate },
    { ident: "deriv-at", type: realAtValue },
    { ident: "right-deriv-at", type: realAtValue },
    { ident: "left-deriv-at", type: realAtValue },
    { ident: "deriv", type: fun(realFunction, realFunction) },
    { ident: "diff-at", type: realAtPredicate },
    { ident: "diff", type: fun(realFunction, o) },
    { ident: "diff-on-open-int", type: realIntervalPredicate },
    { ident: "integral", type: fun(realFunction, fun(R, fun(R, R))) },
    { ident: "norm", type: fun(realFunction, R) },
];

export const COF_CONSTANT_GROUPS: ReadonlyArray<{ group: string; constants: ReadonlyArray<ConstantPreset> }> = [
    { group: "COF primitives", constants: COF_PRIMITIVES },
    { group: "REAL definitions", constants: COF_DEFINED_CONSTANTS },
];

export const REGULAR_CONSTANT_NAMES: ReadonlySet<string> = new Set(COF_DEFINED_CONSTANTS.map(({ ident }) => ident));
export const COF_PREDEFINED_CONSTANT_NAMES: ReadonlySet<string> = new Set(
    [...COF_PRIMITIVES, ...COF_DEFINED_CONSTANTS].map(({ ident }) => ident),
);

export const COF_AXIOMS: ReadonlyArray<{ name: string; expr: Expr }> = [
    { name: "Axiom1", expr: forall(v("x"), forall(v("y"), forall(v("z"), eq(add(add(v("x"), v("y")), v("z")), add(v("x"), add(v("y"), v("z"))))))) },
    { name: "Axiom2", expr: forall(v("x"), forall(v("y"), eq(add(v("x"), v("y")), add(v("y"), v("x"))))) },
    { name: "Axiom3", expr: forall(v("x"), eq(add(v("x"), zero), v("x"))) },
    { name: "Axiom4", expr: forall(v("x"), eq(add(v("x"), neg(v("x"))), zero)) },
    { name: "Axiom5", expr: forall(v("x"), forall(v("y"), forall(v("z"), eq(mul(mul(v("x"), v("y")), v("z")), mul(v("x"), mul(v("y"), v("z"))))))) },
    { name: "Axiom6", expr: forall(v("x"), forall(v("y"), eq(mul(v("x"), v("y")), mul(v("y"), v("x"))))) },
    { name: "Axiom7", expr: forall(v("x"), eq(mul(v("x"), one), v("x"))) },
    { name: "Axiom8", expr: forall(v("x"), implies(neq(v("x"), zero), eq(mul(v("x"), recip(v("x"))), one))) },
    { name: "Axiom9", expr: undef(recip(zero)) },
    { name: "Axiom10", expr: neq(zero, one) },
    { name: "Axiom11", expr: forall(v("x"), forall(v("y"), forall(v("z"), eq(mul(v("x"), add(v("y"), v("z"))), add(mul(v("x"), v("y")), mul(v("x"), v("z"))))))) },
    {
        name: "Axiom12",
        expr: forall(
            v("x"),
            or(
                or(
                    and(eq(v("x"), zero), and(not(pos(v("x"))), not(pos(neg(v("x")))))),
                    and(neq(v("x"), zero), and(pos(v("x")), not(pos(neg(v("x")))))),
                ),
                and(neq(v("x"), zero), and(not(pos(v("x"))), pos(neg(v("x"))))),
            ),
        ),
    },
    { name: "Axiom13", expr: forall(v("x"), forall(v("y"), implies(and(pos(v("x")), pos(v("y"))), pos(add(v("x"), v("y")))))) },
    { name: "Axiom14", expr: forall(v("x"), forall(v("y"), implies(and(pos(v("x")), pos(v("y"))), pos(mul(v("x"), v("y")))))) },
    { name: "Axiom15", expr: forall(v("x"), forall(v("y"), iff(le(v("x"), v("y")), or(eq(v("x"), v("y")), pos(add(v("y"), neg(v("x")))))))) },
    { name: "Axiom16", expr: forall(v("x"), forall(v("s", setR), iff(ub(v("x"), v("s", setR)), qforall(v("y"), v("s", setR), le(v("y"), v("x")))))) },
    {
        name: "Axiom17",
        expr: forall(
            v("x"),
            forall(v("s", setR), iff(lub(v("x"), v("s", setR)), and(ub(v("x"), v("s", setR)), forall(v("y"), implies(ub(v("y"), v("s", setR)), le(v("x"), v("y"))))))),
        ),
    },
    {
        name: "Axiom18",
        expr: forall(
            v("s", setR),
            implies(and(neq(v("s", setR), emptyR), exists(v("x"), ub(v("x"), v("s", setR)))), exists(v("x"), lub(v("x"), v("s", setR)))),
        ),
    },
];
