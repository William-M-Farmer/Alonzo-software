import * as Compact from "./compact.js";

export type AliasApiEntry = {
    name: string;
    expr: string;
};

export type TypeAliasApiEntry = {
    name: string;
    type: string;
};

export type ApiMessage = {
    message: string;
    error: string;
};

export type TypeCheckResponse = {
    message: string;
    path: string;
    error: string;
    expectedType?: string | null;
    actualType?: string | null;
    expectedTypeExpanded?: string | null;
    actualTypeExpanded?: string | null;
    aliasTrace?: Array<{ name: string; path: string }>;
};

export type IdenticalApiMessage = {
    error: string;
    identical: boolean;
};

export type ComparableApiValue =
    | { kind: "expr"; value: Compact.Expr }
    | { kind: "type"; value: Compact.Type };

function comparableOperand(value: ComparableApiValue): { kind: string; value: string } {
    if (value.kind === "expr") {
        return { kind: "expr", value: Compact.exprToHaskell(value.value) };
    }
    return { kind: "type", value: Compact.typeToHaskell(value.value) };
}

const RESPONSE_CACHE_LIMIT = 200;
const responseCache = new Map<string, unknown>();

async function postJson<T>(endpoint: string, body: string, signal?: AbortSignal): Promise<T> {
    const key = `${endpoint}\n${body}`;
    if (responseCache.has(key)) {
        const cached = responseCache.get(key) as T;
        responseCache.delete(key);
        responseCache.set(key, cached);
        return cached;
    }

    const response = await fetch(endpoint, {
        method: "POST",
        headers: {
            "Content-Type": "application/json;charset=UTF-8",
        },
        body,
        signal,
    });
    if (!response.ok) {
        throw new Error(`Request to ${endpoint} failed (${response.status})`);
    }
    const result = await response.json() as T;

    if (!responseCache.has(key) && responseCache.size >= RESPONSE_CACHE_LIMIT) {
        const oldestKey = responseCache.keys().next().value as string | undefined;
        if (oldestKey !== undefined) responseCache.delete(oldestKey);
    }
    responseCache.set(key, result);
    return result;
}

export function compactAliasRequestBody(expr: Compact.Expr, aliases: AliasApiEntry[], typeAliases: TypeAliasApiEntry[]): string {
    return JSON.stringify({
        expr: Compact.exprToHaskell(expr),
        aliases,
        typeAliases,
    });
}

export function typeAliasRequestBody(type: Compact.Type, typeAliases: TypeAliasApiEntry[]): string {
    return JSON.stringify({
        type: Compact.typeToHaskell(type),
        typeAliases,
    });
}

export async function postCompactAliasRequest(endpoint: string, expr: Compact.Expr, aliases: AliasApiEntry[], typeAliases: TypeAliasApiEntry[], signal?: AbortSignal): Promise<ApiMessage> {
    return postJson<ApiMessage>(endpoint, compactAliasRequestBody(expr, aliases, typeAliases), signal);
}

export async function postTypeAliasRequest(endpoint: string, type: Compact.Type, typeAliases: TypeAliasApiEntry[], signal?: AbortSignal): Promise<ApiMessage> {
    return postJson<ApiMessage>(endpoint, typeAliasRequestBody(type, typeAliases), signal);
}

export async function convertToSelectableLatex(expr: Compact.Expr, aliases: AliasApiEntry[], typeAliases: TypeAliasApiEntry[]): Promise<ApiMessage> {
    return postCompactAliasRequest("/compactToSelectableLatexWithAliases", expr, aliases, typeAliases);
}

export async function convertToCompactLatex(expr: Compact.Expr, aliases: AliasApiEntry[], typeAliases: TypeAliasApiEntry[]): Promise<ApiMessage> {
    return postCompactAliasRequest("/compactToLatexWithAliases", expr, aliases, typeAliases);
}

export async function convertToFormal(expr: Compact.Expr, aliases: AliasApiEntry[], typeAliases: TypeAliasApiEntry[]): Promise<ApiMessage> {
    return postCompactAliasRequest("/compactToFormalWithAliases", expr, aliases, typeAliases);
}

export async function convertToFormalLatex(expr: Compact.Expr, aliases: AliasApiEntry[], typeAliases: TypeAliasApiEntry[]): Promise<ApiMessage> {
    return postCompactAliasRequest("/compactToFormalLatexWithAliases", expr, aliases, typeAliases);
}

export async function getCompactTypeHaskell(expr: Compact.Expr, aliases: AliasApiEntry[], typeAliases: TypeAliasApiEntry[]): Promise<ApiMessage> {
    return postCompactAliasRequest("/compactTypeWithAliases", expr, aliases, typeAliases);
}

export async function getCompactTypeLatex(expr: Compact.Expr, aliases: AliasApiEntry[], typeAliases: TypeAliasApiEntry[]): Promise<ApiMessage> {
    return postCompactAliasRequest("/compactTypeLatexWithAliases", expr, aliases, typeAliases);
}

export async function convertTypeToLatexWithAliases(type: Compact.Type, typeAliases: TypeAliasApiEntry[]): Promise<ApiMessage> {
    return postTypeAliasRequest("/typeToLatexWithAliases", type, typeAliases);
}

export async function convertTypeToSelectableLatex(type: Compact.Type, typeAliases: TypeAliasApiEntry[]): Promise<ApiMessage> {
    return postTypeAliasRequest("/typeToSelectableLatexWithAliases", type, typeAliases);
}

export async function valuesIdentical(
    left: ComparableApiValue,
    right: ComparableApiValue,
    aliases: AliasApiEntry[],
    typeAliases: TypeAliasApiEntry[],
): Promise<IdenticalApiMessage> {
    return postJson<IdenticalApiMessage>("/valuesIdenticalWithAliases", JSON.stringify({
        left: comparableOperand(left),
        right: comparableOperand(right),
        aliases,
        typeAliases,
    }));
}

export async function isCorrectlyTyped(expr: Compact.Expr, aliases: AliasApiEntry[], typeAliases: TypeAliasApiEntry[]): Promise<TypeCheckResponse> {
    return postJson<TypeCheckResponse>("/isCorrectlyTypedWithAliases", compactAliasRequestBody(expr, aliases, typeAliases));
}

export async function analyzeCompactWithAliases(
    expr: Compact.Expr,
    aliases: AliasApiEntry[],
    typeAliases: TypeAliasApiEntry[],
    signal?: AbortSignal,
): Promise<TypeCheckResponse> {
    return postJson<TypeCheckResponse>(
        "/analyzeCompactWithAliases",
        compactAliasRequestBody(expr, aliases, typeAliases),
        signal,
    );
}
