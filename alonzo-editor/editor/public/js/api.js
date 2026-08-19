import * as Compact from "./compact.js";
function comparableOperand(value) {
    if (value.kind === "expr") {
        return { kind: "expr", value: Compact.exprToHaskell(value.value) };
    }
    return { kind: "type", value: Compact.typeToHaskell(value.value) };
}
const RESPONSE_CACHE_LIMIT = 200;
const responseCache = new Map();
async function postJson(endpoint, body, signal) {
    const key = `${endpoint}\n${body}`;
    if (responseCache.has(key)) {
        const cached = responseCache.get(key);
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
    const result = await response.json();
    if (!responseCache.has(key) && responseCache.size >= RESPONSE_CACHE_LIMIT) {
        const oldestKey = responseCache.keys().next().value;
        if (oldestKey !== undefined)
            responseCache.delete(oldestKey);
    }
    responseCache.set(key, result);
    return result;
}
export function compactAliasRequestBody(expr, aliases, typeAliases) {
    return JSON.stringify({
        expr: Compact.exprToHaskell(expr),
        aliases,
        typeAliases,
    });
}
export function typeAliasRequestBody(type, typeAliases) {
    return JSON.stringify({
        type: Compact.typeToHaskell(type),
        typeAliases,
    });
}
export async function postCompactAliasRequest(endpoint, expr, aliases, typeAliases, signal) {
    return postJson(endpoint, compactAliasRequestBody(expr, aliases, typeAliases), signal);
}
export async function postTypeAliasRequest(endpoint, type, typeAliases, signal) {
    return postJson(endpoint, typeAliasRequestBody(type, typeAliases), signal);
}
export async function convertToSelectableLatex(expr, aliases, typeAliases) {
    return postCompactAliasRequest("/compactToSelectableLatexWithAliases", expr, aliases, typeAliases);
}
export async function convertToCompactLatex(expr, aliases, typeAliases) {
    return postCompactAliasRequest("/compactToLatexWithAliases", expr, aliases, typeAliases);
}
export async function convertToFormal(expr, aliases, typeAliases) {
    return postCompactAliasRequest("/compactToFormalWithAliases", expr, aliases, typeAliases);
}
export async function convertToFormalLatex(expr, aliases, typeAliases) {
    return postCompactAliasRequest("/compactToFormalLatexWithAliases", expr, aliases, typeAliases);
}
export async function getCompactTypeHaskell(expr, aliases, typeAliases) {
    return postCompactAliasRequest("/compactTypeWithAliases", expr, aliases, typeAliases);
}
export async function getCompactTypeLatex(expr, aliases, typeAliases) {
    return postCompactAliasRequest("/compactTypeLatexWithAliases", expr, aliases, typeAliases);
}
export async function convertTypeToLatexWithAliases(type, typeAliases) {
    return postTypeAliasRequest("/typeToLatexWithAliases", type, typeAliases);
}
export async function convertTypeToSelectableLatex(type, typeAliases) {
    return postTypeAliasRequest("/typeToSelectableLatexWithAliases", type, typeAliases);
}
export async function valuesIdentical(left, right, aliases, typeAliases) {
    return postJson("/valuesIdenticalWithAliases", JSON.stringify({
        left: comparableOperand(left),
        right: comparableOperand(right),
        aliases,
        typeAliases,
    }));
}
export async function isCorrectlyTyped(expr, aliases, typeAliases) {
    return postJson("/isCorrectlyTypedWithAliases", compactAliasRequestBody(expr, aliases, typeAliases));
}
export async function analyzeCompactWithAliases(expr, aliases, typeAliases, signal) {
    return postJson("/analyzeCompactWithAliases", compactAliasRequestBody(expr, aliases, typeAliases), signal);
}
