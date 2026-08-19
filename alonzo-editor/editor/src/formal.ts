export interface BaseTy {
    kind: "BaseTy",
    ident: string,
};

export interface BoolTy {
    kind: "BoolTy",
};

export interface FunTy {
    domain: Type,
    codomain: Type,
    kind: "FunTy",
};

export interface ProdTy {
    a: Type,
    b: Type,
    kind: "ProdTy",
};

export type Type = BaseTy | BoolTy | FunTy | ProdTy;

export interface Variable {
    kind: "Var";
    ident: string,
    type: Type,
}

export interface Constant {
    kind: "Con";
    ident: string,
    type: Type,
}

export interface Eq {
    kind: "Eq";
    left: Expr,
    right: Expr,
}

export interface FunAbs {
    kind: "FunAbs";
    argument: Variable,
    body: Expr,
}

export interface FunApp {
    kind: "FunApp";
    func: Expr,
    argument: Expr,
}

export interface DefDes {
    kind: "DefDes";
    variable: Expr,
    body: Expr,
}

export interface OrdPair {
    kind: "OrdPair";
    a: Expr,
    b: Expr,
}

export type Expr = Eq | Constant | Variable | FunAbs | FunApp | DefDes | OrdPair;
