{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}
{-# HLINT ignore "Use record patterns" #-}

module CompactToLatex.Common where

import Data.List (intercalate)

selectable :: String -> String -> String
selectable path latex =
  "\\data{expr-path=" ++ path ++ "}{" ++ latex ++ "}"

glyphLatex :: String -> Maybe String
glyphLatex s =
  lookup s glyphs
  where
    glyphs =
      [
        ("<", "<"),
        (">", ">"),
        ("<=", "\\leq"),
        (">=", "\\geq"),
        ("=", "="),
        ("==", "="),
        ("/=", "\\not="),
        ("!=", "\\not="),
        ("+", "+"),
        ("-", "-"),
        ("*", "\\cdot"),
        ("/", "/"),
        ("in", "\\in"),
        ("subseteq", "\\subseteq"),
        ("union", "\\cup"),
        ("cup", "\\cup"),
        ("intersection", "\\cap"),
        ("cap", "\\cap"),
        ("neg", "-"),
        ("recip", "\\cdot^{-1}"),
        ("sub", "-"),
        ("div", "/"),
        ("abs", "\\lvert\\cdot\\rvert"),
        ("sqrt", "\\sqrt{\\cdot}"),
        ("N", "\\mathbb{N}"),
        ("Z", "\\mathbb{Z}"),
        ("Q", "\\mathbb{Q}"),
        ("sum", "\\mathsf{sum}"),
        ("prod", "\\mathsf{prod}"),
        ("lim", "\\mathsf{lim}"),
        ("right-lim", "\\mathsf{right\\text{-}lim}"),
        ("left-lim", "\\mathsf{left\\text{-}lim}"),
        ("lim-seq", "\\mathsf{lim\\text{-}seq}"),
        ("cont-at", "\\mathsf{cont\\text{-}at}"),
        ("right-cont-at", "\\mathsf{right\\text{-}cont\\text{-}at}"),
        ("left-cont-at", "\\mathsf{left\\text{-}cont\\text{-}at}"),
        ("cont", "\\mathsf{cont}"),
        ("cont-on-closed-int", "\\mathsf{cont\\text{-}on\\text{-}closed\\text{-}int}"),
        ("deriv-at", "\\mathsf{deriv\\text{-}at}"),
        ("right-deriv-at", "\\mathsf{right\\text{-}deriv\\text{-}at}"),
        ("left-deriv-at", "\\mathsf{left\\text{-}deriv\\text{-}at}"),
        ("deriv", "\\mathsf{deriv}"),
        ("diff-at", "\\mathsf{diff\\text{-}at}"),
        ("diff", "\\mathsf{diff}"),
        ("diff-on-open-int", "\\mathsf{diff\\text{-}on\\text{-}open\\text{-}int}"),
        ("integral", "\\mathsf{integral}"),
        ("norm", "\\mathsf{norm}"),
        ("append", "\\mathsf{+\\!+}"),
        ("cat", "\\mathsf{cat}"),
        ("set-cat", "\\mathsf{set-cat}"),
        ("iter-cat", "\\mathsf{iter-cat}")
      ]

conNameLatex :: String -> String
conNameLatex name =
  case glyphLatex name of
    Just g -> g
    Nothing -> bold name

bold :: String -> String
bold name =
  case break (== '_') name of
    ("\\", "_") ->
      "\\mathbf{\\_}"
    ("", "_") ->
      "\\mathbf{\\_}"
    (base, "_") ->
      "\\mathbf{" ++ base ++ "}"
    (base, "") ->
      "\\mathbf{" ++ base ++ "}"
    (base, _ : suffix) ->
      "\\mathbf{" ++ base ++ "}_{" ++ subscriptToLatex suffix ++ "}"

aliasLatex :: String -> String
aliasLatex name =
  case glyphLatex name of
    Just g -> "\\class{compact-alias}{" ++ g ++ "}"
    Nothing -> "\\class{compact-alias}{\\mathsf{" ++ nameToText base ++ "}" ++ suffixLatex ++ "}"
  where
    (base, suffixLatex) =
      case break (== '_') name of
        ("", "") -> ("?", "")
        (baseName, "") -> (baseName, "")
        (baseName, _ : suffix) -> (baseName, "_{" ++ subscriptToLatex suffix ++ "}")

nameToText :: String -> String
nameToText =
  concatMap escape
  where
    escape '-' = "\\text{-}"
    escape c = [c]

subscriptToLatex :: String -> String
subscriptToLatex =
  concatMap escapeSubscriptChar

escapeSubscriptChar :: Char -> String
escapeSubscriptChar '_' = "\\_"
escapeSubscriptChar c = [c]

commaList :: [String] -> String
commaList =
  intercalate ", "
