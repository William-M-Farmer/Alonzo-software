export function cloneCompactExpr(expr) {
    return JSON.parse(JSON.stringify(expr));
}
export function cloneCompactType(type) {
    return JSON.parse(JSON.stringify(type));
}
export function cloneExprOrType(subject) {
    return subject.kind === "expr"
        ? { kind: "expr", expr: cloneCompactExpr(subject.expr) }
        : { kind: "type", type: cloneCompactType(subject.type) };
}
export function forEachAliasReference(value, visit) {
    const visitValue = (current) => {
        if (Array.isArray(current)) {
            for (const element of current)
                visitValue(element);
            return;
        }
        if (typeof current !== "object" || current === null)
            return;
        const record = current;
        if (record.kind === "AliasRef") {
            visit(current);
            return;
        }
        if (record.kind === "TyAliasRef") {
            visit(current);
            return;
        }
        for (const child of Object.values(record))
            visitValue(child);
    };
    visitValue(value);
}
export function slotRequiresVariable(parent, field) {
    return field === "variable" || (parent.kind === "FunAbs" && field === "argument");
}
export function haskellStringLiteral(value) {
    let literal = "\"";
    for (const character of value) {
        switch (character) {
            case "\u0007":
                literal += "\\a";
                break;
            case "\b":
                literal += "\\b";
                break;
            case "\f":
                literal += "\\f";
                break;
            case "\n":
                literal += "\\n";
                break;
            case "\r":
                literal += "\\r";
                break;
            case "\t":
                literal += "\\t";
                break;
            case "\v":
                literal += "\\v";
                break;
            case "\"":
                literal += "\\\"";
                break;
            case "\\":
                literal += "\\\\";
                break;
            default: {
                const charCode = character.codePointAt(0);
                if (charCode >= 0x20 && charCode <= 0x7e) {
                    literal += character;
                }
                else {
                    literal += `\\x${charCode.toString(16)}\\&`;
                }
            }
        }
    }
    return `${literal}\"`;
}
export function typeToHaskell(t) {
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
function variableToHaskell(v) {
    return `Var ${haskellStringLiteral(v.ident)} (${typeToHaskell(v.type)})`;
}
export function exprToHaskell(expr) {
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
export function createDefaultType(kind) {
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
export function createDefaultExpr(kind) {
    switch (kind) {
        case "AliasRef": return { kind: "AliasRef", name: "" };
        case "Var": return { kind: "Var", ident: "\\_", type: { kind: "BaseTy", ident: "\\_" } };
        case "Con": return { kind: "Con", ident: "\\_", type: { kind: "BaseTy", ident: "\\_" } };
        case "Eq": return { kind: "Eq", left: createDefaultExpr("Var"), right: createDefaultExpr("Var") };
        case "FunAbs": return { kind: "FunAbs", argument: createDefaultExpr("Var"), body: createDefaultExpr("Var") };
        case "FunApp": return { kind: "FunApp", func: createDefaultExpr("Var"), argument: createDefaultExpr("Var") };
        case "DefDes": return { kind: "DefDes", variable: createDefaultExpr("Var"), body: createDefaultExpr("Var") };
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
        case "Forall": return { kind: "Forall", variable: createDefaultExpr("Var"), body: createDefaultExpr("Var") };
        case "Forsome": return { kind: "Forsome", variable: createDefaultExpr("Var"), body: createDefaultExpr("Var") };
        case "ForsomeU": return { kind: "ForsomeU", variable: createDefaultExpr("Var"), body: createDefaultExpr("Var") };
        case "BotPC": return { kind: "BotPC", type: { kind: "BoolTy" } };
        case "EmpFunPC": return { kind: "EmpFunPC", domain: { kind: "BoolTy" }, codomain: { kind: "BaseTy", ident: "\\_" } };
        case "IsDef": return { kind: "IsDef", expr: createDefaultExpr("Var") };
        case "IsUndef": return { kind: "IsUndef", expr: createDefaultExpr("Var") };
        case "QEq": return { kind: "QEq", left: createDefaultExpr("Var"), right: createDefaultExpr("Var") };
        case "NQEq": return { kind: "NQEq", left: createDefaultExpr("Var"), right: createDefaultExpr("Var") };
        case "If": return { kind: "If", condition: createDefaultExpr("Var"), thenExpr: createDefaultExpr("Var"), elseExpr: createDefaultExpr("Var") };
        case "In": return { kind: "In", element: createDefaultExpr("Var"), set: createDefaultExpr("Var") };
        case "NIn": return { kind: "NIn", element: createDefaultExpr("Var"), set: createDefaultExpr("Var") };
        case "Set": return { kind: "Set", variable: createDefaultExpr("Var"), body: createDefaultExpr("Var") };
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
        case "FunAbsQTy": return { kind: "FunAbsQTy", variable: createDefaultExpr("Var"), quasitype: createDefaultExpr("Var"), body: createDefaultExpr("Var") };
        case "ForallQTy": return { kind: "ForallQTy", variable: createDefaultExpr("Var"), quasitype: createDefaultExpr("Var"), body: createDefaultExpr("Var") };
        case "ForsomeQTy": return { kind: "ForsomeQTy", variable: createDefaultExpr("Var"), quasitype: createDefaultExpr("Var"), body: createDefaultExpr("Var") };
        case "DefDesQTy": return { kind: "DefDesQTy", variable: createDefaultExpr("Var"), quasitype: createDefaultExpr("Var"), body: createDefaultExpr("Var") };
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
        case "Pi": return { kind: "Pi", variable: createDefaultExpr("Var"), domain: createDefaultExpr("Var"), codomain: createDefaultExpr("Var") };
        case "SigmaPC": return { kind: "SigmaPC", a: { kind: "BaseTy", ident: "\\_" }, b: { kind: "BaseTy", ident: "\\_" } };
        case "Sigma": return { kind: "Sigma", variable: createDefaultExpr("Var"), domain: createDefaultExpr("Var"), codomain: createDefaultExpr("Var") };
        case "SequencesPC": return sequenceTypeDefault("SequencesPC");
        case "SeqQTy": return sequenceTypeDefault("SeqQTy");
        case "StreamsPC": return sequenceTypeDefault("StreamsPC");
        case "SeqInfQTy": return sequenceTypeDefault("SeqInfQTy");
        case "ListsPC": return sequenceTypeDefault("ListsPC");
        case "SeqFinQTy": return sequenceTypeDefault("SeqFinQTy");
        case "ConsPC": return sequenceTypeDefault("ConsPC");
        case "Cons": {
            const elementType = { kind: "BaseTy", ident: "\\_" };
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
function baseType(ident) {
    return { kind: "BaseTy", ident };
}
function rType() {
    return baseType("R");
}
function realVariable(ident) {
    return { kind: "Var", ident, type: rType() };
}
function typedVariable(ident, type) {
    return { kind: "Var", ident, type };
}
function monoidCarrierVariable(ident, elementType) {
    return typedVariable(ident, { kind: "SetTy", element: baseType(elementType) });
}
function monoidOperationVariable(ident, elementType) {
    return typedVariable(ident, {
        kind: "FunTy",
        domain: { kind: "ProdTy", a: baseType(elementType), b: baseType(elementType) },
        codomain: baseType(elementType),
    });
}
function monoidSequenceVariable(ident, elementType) {
    return typedVariable(ident, {
        kind: "FunTy",
        domain: rType(),
        codomain: baseType(elementType),
    });
}
function monoidSequenceSetVariable(ident, elementType) {
    return typedVariable(ident, {
        kind: "SetTy",
        element: {
            kind: "FunTy",
            domain: rType(),
            codomain: baseType(elementType),
        },
    });
}
function sequenceTypeDefault(kind) {
    return { kind, type: { kind: "BaseTy", ident: "\\_" } };
}
function sequenceVariable() {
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
