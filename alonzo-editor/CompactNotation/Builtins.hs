module CompactNotation.Builtins
  ( regularConstantNames,
    predefinedConstantNames,
  )
where

regularConstantNames :: [String]
regularConstantNames =
  [ "sub",
    "N",
    "Z",
    "Q",
    "sum",
    "prod",
    "lim",
    "right-lim",
    "left-lim",
    "lim-seq",
    "cont-at",
    "right-cont-at",
    "left-cont-at",
    "cont",
    "cont-on-closed-int",
    "deriv-at",
    "right-deriv-at",
    "left-deriv-at",
    "deriv",
    "diff-at",
    "diff",
    "diff-on-open-int",
    "/",
    "abs",
    "sqrt",
    "integral",
    "norm"
  ]

predefinedConstantNames :: [String]
predefinedConstantNames =
  [ "0",
    "1",
    "+",
    "*",
    "neg",
    "recip",
    "pos",
    "<=",
    "ub",
    "lub"
  ]
    ++ regularConstantNames
