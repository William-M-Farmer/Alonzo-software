// COF's base type and vocabulary. Internal ids are ASCII (e.g. "<=", "neg");
// the LaTeX renderer maps them to glyphs (\leq, \cdot, ...).
const R = { kind: "BaseTy", ident: "R" };
const o = { kind: "BoolTy" };
const setR = { kind: "SetTy", element: R };
const fun = (domain, codomain) => ({ kind: "FunTy", domain, codomain });
const v = (ident, type = R) => ({ kind: "Var", ident, type });
const con = (ident, type) => ({ kind: "Con", ident, type });
const app = (func, argument) => ({ kind: "FunApp", func, argument });
const app2 = (f, x, y) => app(app(f, x), y);
const bin = (left, operator, right) => ({ kind: "Bin", left, operator, right });
const zero = con("0", R);
const one = con("1", R);
const plusC = con("+", fun(R, fun(R, R)));
const timesC = con("*", fun(R, fun(R, R)));
const negC = con("neg", fun(R, R));
const recipC = con("recip", fun(R, R));
const posC = con("pos", fun(R, o));
const ubC = con("ub", fun(R, fun(setR, o)));
const lubC = con("lub", fun(R, fun(setR, o)));
const add = (x, y) => bin(x, plusC, y);
const mul = (x, y) => bin(x, timesC, y);
const neg = (x) => app(negC, x);
const recip = (x) => app(recipC, x);
const pos = (x) => app(posC, x);
const le = (left, right) => ({ kind: "LE", left, right });
const ub = (x, s) => app2(ubC, x, s);
const lub = (x, s) => app2(lubC, x, s);
const eq = (left, right) => ({ kind: "Eq", left, right });
const neq = (left, right) => ({ kind: "NEq", left, right });
const and = (a, b) => ({ kind: "And", a, b });
const or = (a, b) => ({ kind: "Or", a, b });
const implies = (a, b) => ({ kind: "Impl", a, b });
const iff = (left, right) => ({ kind: "Iff", left, right });
const not = (expr) => ({ kind: "Neg", expr });
const undef = (expr) => ({ kind: "IsUndef", expr });
const forall = (variable, body) => ({ kind: "Forall", variable, body });
const exists = (variable, body) => ({ kind: "Forsome", variable, body });
const qforall = (variable, quasitype, body) => ({ kind: "ForallQTy", variable, quasitype, body });
const emptyR = { kind: "EmpSetPC", type: R };
export const COF_TYPE_R = R;
export const COF_PRIMITIVES = [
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
export const COF_DEFINED_CONSTANTS = [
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
export const COF_CONSTANT_GROUPS = [
    { group: "COF primitives", constants: COF_PRIMITIVES },
    { group: "REAL definitions", constants: COF_DEFINED_CONSTANTS },
];
export const REGULAR_CONSTANT_NAMES = new Set(COF_DEFINED_CONSTANTS.map(({ ident }) => ident));
export const COF_PREDEFINED_CONSTANT_NAMES = new Set([...COF_PRIMITIVES, ...COF_DEFINED_CONSTANTS].map(({ ident }) => ident));
export const COF_AXIOMS = [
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
        expr: forall(v("x"), or(or(and(eq(v("x"), zero), and(not(pos(v("x"))), not(pos(neg(v("x")))))), and(neq(v("x"), zero), and(pos(v("x")), not(pos(neg(v("x"))))))), and(neq(v("x"), zero), and(not(pos(v("x"))), pos(neg(v("x"))))))),
    },
    { name: "Axiom13", expr: forall(v("x"), forall(v("y"), implies(and(pos(v("x")), pos(v("y"))), pos(add(v("x"), v("y")))))) },
    { name: "Axiom14", expr: forall(v("x"), forall(v("y"), implies(and(pos(v("x")), pos(v("y"))), pos(mul(v("x"), v("y")))))) },
    { name: "Axiom15", expr: forall(v("x"), forall(v("y"), iff(le(v("x"), v("y")), or(eq(v("x"), v("y")), pos(add(v("y"), neg(v("x")))))))) },
    { name: "Axiom16", expr: forall(v("x"), forall(v("s", setR), iff(ub(v("x"), v("s", setR)), qforall(v("y"), v("s", setR), le(v("y"), v("x")))))) },
    {
        name: "Axiom17",
        expr: forall(v("x"), forall(v("s", setR), iff(lub(v("x"), v("s", setR)), and(ub(v("x"), v("s", setR)), forall(v("y"), implies(ub(v("y"), v("s", setR)), le(v("x"), v("y")))))))),
    },
    {
        name: "Axiom18",
        expr: forall(v("s", setR), implies(and(neq(v("s", setR), emptyR), exists(v("x"), ub(v("x"), v("s", setR)))), exists(v("x"), lub(v("x"), v("s", setR))))),
    },
];
