{-# LANGUAGE OverloadedLists      #-}
{-# LANGUAGE OverloadedStrings    #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE Unsafe               #-}
{-# OPTIONS_GHC -Wno-unsafe #-}

module Data.Code.Python (Python(..)) where

import Control.Category
-- import Control.Category.Apply
import Control.Category.Bracket
import Control.Category.Cartesian
import Control.Category.Choice
import Control.Category.Cocartesian
import Control.Category.Execute.JSON.Imports
import Control.Category.Execute.JSON.Longhand
import Control.Category.Execute.JSON.Shorthand
import Control.Category.Execute.Stdio.Imports
import Control.Category.Execute.Stdio.Longhand
import Control.Category.Execute.Stdio.Shorthand
import Control.Category.Numeric
import Control.Category.Primitive.Bool
import Control.Category.Primitive.Console
import Control.Category.Primitive.Extra
import Control.Category.Primitive.File
import Control.Category.Primitive.Text
import Control.Category.Strong
import Control.Category.Symmetric
import Control.Exception                          hiding (bracket)
import Control.Lens hiding (Choice)
import Control.Monad.IO.Class
import Data.Aeson
import Data.ByteString.Lazy.Char8         qualified as BSL
import Data.Code.Generic
import Data.Foldable
-- import Data.Map                                         (Map)
import Data.Map                           qualified as M
import Data.MapSet
-- import Data.Maybe
import Data.Render.Program.Imports
import Data.Render.Program.Longhand
import Data.Render.Program.Shorthand
import Data.Render.Statement.Longhand
import Data.Render.Statement.Shorthand
-- import Data.Set                                         (Set)
-- import Data.Set                                   qualified as S
-- import Data.String
import Data.Text                          qualified as T
import Data.Text.Encoding                 qualified as TE
-- import Data.Typeable
import GHC.IsList
import Prelude                            hiding (id, (.))
import System.Process
import Text.Read
import Control.Arrow
import System.Exit

newtype Python a b = Python {
    _code :: Code a b
} deriving stock (Eq, Show)

instance HasCode (Python a b) k1 a k2 b where
    code = coerced

-- moduleNameToFilename ∷ BSL.ByteString → FilePath
-- moduleNameToFilename = BSL.unpack . (<> ".py") . BSL.map (\c -> if c == '\\' then '/' else c)

toExternalCLIImports ∷ Python a b → [String]
toExternalCLIImports python = GHC.IsList.toList (view externalImports python) >>=
    \(_moduleName, functions) -> GHC.IsList.toList functions >>=
        \_name' -> [{-BSL.unpack $ "use function " <> moduleName <> "\\" <> name' -}]

toInternalCLIImports ∷ Python a b → [String]
toInternalCLIImports python = GHC.IsList.toList (view externalImports python) >>=
    \(_moduleName, functions) -> GHC.IsList.toList functions >>=
        \_name' -> [{-BSL.unpack $ "use function " <> moduleName <> "\\" <> name' -}]

toShorthandCLIDefinitions ∷ Python a b → [String]
toShorthandCLIDefinitions python = GHC.IsList.toList (view internalImports python) >>=
    \(_, functions) -> GHC.IsList.toList functions >>=
    \function' -> [
        BSL.unpack $
            -- Why not both?
            view name function' <> " = " <> view fnLonghand function' <> ";"
            -- "function " <> view name function' <> "($param) { return (" <> view fnLonghand function' <> ")($param); } " -- spacey
        ]

toInternalFileImports ∷ Python a b → [BSL.ByteString]
toInternalFileImports python = GHC.IsList.toList (view internalImports python) >>=
    \(_moduleName, functions) -> GHC.IsList.toList functions >>=
        \_function' -> [{-}"use function " <> moduleName <> "\\" <> view name function' -}]

toShorthandFileDefinitions ∷ Python a b → [BSL.ByteString]
toShorthandFileDefinitions python = foldMap' (\(_, functions) ->
    foldMap' (\fn ->
        [
            -- again, why not both?
            view name fn <> " = " <> view fnLonghand fn <> "\n" -- <>
            -- "function " <> view name fn <> "($param) { return (" <> view fnLonghand fn <> ")($param); }\n" -- spacey
        ]
    )
    functions
    ) $ M.toList (getMapSet (view internalImports python))

toExternalFileImports ∷ Python a b → [BSL.ByteString]
toExternalFileImports python = GHC.IsList.toList (view externalImports python) >>=
    \(_moduleName, functions) -> GHC.IsList.toList functions >>=
        \_name' -> [{-}"use function " <> moduleName <> "\\" <> name'-}]

instance RenderStatementLonghand (Python a b) where
    renderStatementLonghand = view longhand

instance RenderStatementShorthand (Python a b) where
    renderStatementShorthand = view shorthand

-- TODO runKleisli
instance {- (Typeable a, Typeable b) ⇒ -} RenderProgramShorthand (Python a b) where
    renderProgramShorthand cat =
        -- "\nmodule " <> module' cat <> " (" <> view name cat <> ")  where\n\n" <>
        BSL.unlines (toExternalFileImports cat) <>
        BSL.unlines (toShorthandFileDefinitions cat) <>
        -- "\n" <> view name cat <> " :: " <> view typeFrom  cat <> " -> " <> view typeTo  cat <> --  <> BSL.pack (showsTypeRep (mkFunTy (typeRep (Proxy :: Proxy a)) (typeRep (Proxy :: Proxy b))) "") <>
        "\n" <> renderStatementShorthand cat <> "(None)"

-- TODO runKleisli
instance {- (Typeable a, Typeable b) ⇒ -} RenderProgramLonghand (Python a b) where
    renderProgramLonghand cat =
        BSL.unlines (toExternalFileImports cat) <>
        -- "\n" <> view name cat <> " :: " <> view typeFrom  cat <> " -> " <> view typeTo  cat <> -- BSL.pack (showsTypeRep (mkFunTy (typeRep (Proxy :: Proxy a)) (typeRep (Proxy :: Proxy b))) "") <>
        "\n" <> renderStatementLonghand cat <> "(None)"

-- TODO runKleisli
instance {- (Typeable a, Typeable b) ⇒ -}  RenderProgramImports (Python a b) where
    renderProgramImports cat =
        BSL.unlines (toExternalFileImports cat) <>
        BSL.unlines (toInternalFileImports cat) <>
        "\n" <> renderStatementShorthand cat <> "(None)"

instance Bracket Python where
    bracket f = Python $ Code {
        _externalImports = view externalImports f,
        _internalImports = view internalImports f,
        _shorthand = "(" <> renderStatementShorthand f <> ")",
        _longhand = "(" <> renderStatementLonghand f <> ")"
    }

instance Category Python where
    id = Python $ Code {
        _externalImports = [],
        _internalImports = [
            (
                "Control\\Category", [
                    Function {
                        _name = "id",
                        _typeFrom = "",
                        _typeTo = "",
                        _fnShorthand = "lambda a: a",
                        _fnLonghand = "lambda a: a"
                    }
                ]
            )
        ],
        _shorthand = "id",
        _longhand = "lambda a: a"
    }
    a . b = Python $ Code {
        _externalImports = view externalImports a <> view externalImports b,
        _internalImports = view internalImports a <> view internalImports b <> [
            ("Control\\Category", [
                Function {
                    _name = "compose",
                    _typeFrom = "",
                    _typeTo = "",
                    _fnShorthand = "lambda f: lambda g: lambda x: f(g(x))",
                    _fnLonghand = "lambda f: lambda g: lambda x: f(g(x))"
                }
            ])
        ],
        _shorthand = "compose(" <> view shorthand a <> ")(" <> view shorthand b <> ")",
        _longhand = "(lambda f: lambda g: lambda x: f(g(x)))(" <> view longhand a <> ")(" <> view longhand b <> ")"
    }

instance Cartesian Python where
    copy = Python $ Code {
        _externalImports = [],
        _internalImports = [
            ("Control\\Category\\Cartesian", [
                Function {
                    _name = "copy",
                    _typeFrom = "",
                    _typeTo = "",
                    _fnShorthand = "lambda x: [x, x]",
                    _fnLonghand = "lambda x: [x, x]"
                }
                ]
            )
        ],
        _shorthand = "copy",
        _longhand = "lambda x: ([x, x])"
    }
    consume = Python $ Code {
        _externalImports = [],
        _internalImports = [
            ("Control\\Category\\Cartesian", [
                Function {
                    _name = "consume",
                    _typeFrom = "",
                    _typeTo = "",
                    _fnShorthand = "lambda x: None",
                    _fnLonghand = "lambda x: None"
                }
                ]
            )
        ],
        _shorthand = "consume",
        _longhand = "lambda x: None"
    }
    fst' = Python $ Code {
        _externalImports = [],
        _internalImports = [
            ("Control\\Category\\Cartesian", [
                Function {
                    _name = "fst",
                    _typeFrom = "",
                    _typeTo = "",
                    _fnShorthand = "lambda x: x[0]",
                    _fnLonghand = "lambda x: x[0]"
                }
                ]
            )
        ],
        _shorthand = "fst",
        _longhand = "lambda x: x[0]"
    }
    snd' = Python $ Code {
        _externalImports = [],
        _internalImports = [
            ("Control/Category/Cartesian.py", [
                Function {
                    _name = "snd",
                    _typeFrom = "",
                    _typeTo = "",
                    _fnShorthand = "lambda x: x[1]",
                    _fnLonghand = "lambda x: x[1]"
                }
                ]
            )
        ],
        _shorthand = "snd",
        _longhand = "lambda x: x[1]"
    }

instance Cocartesian Python where
    injectL = Python $ Code {
        _externalImports = [],
        _internalImports = [
            ("Control\\Category\\Cocartesian", [
                Function {
                    _name = "injectL",
                    _typeFrom = "",
                    _typeTo = "",
                    _fnShorthand = "lambda x: {\"Left\": x}",
                    _fnLonghand = "lambda x: {\"Left\": x}"
                }
                ]
            )
        ],
        _shorthand = "injectL",
        _longhand = "lambda x: {\"Left\": x}"
    }
    injectR = Python $ Code {
        _externalImports = [],
        _internalImports = [
            ("Control\\Category\\Cocartesian", [
                Function {
                    _name = "injectR",
                    _typeFrom = "",
                    _typeTo = "",
                    _fnShorthand = "lambda x: {\"Right\": x}",
                    _fnLonghand = "lambda x: {\"Right\": x}"
                }
                ]
            )
        ],
        _shorthand = "injectR",
        _longhand = "lambda x: {\"Right\": x}"
    }
    unify = Python $ Code {
        _externalImports = [],
        _internalImports = [
            ("Control\\Category\\Cocartesian", [
                Function {
                    _name = "unify",
                    _typeFrom = "",
                    _typeTo = "",
                    _fnShorthand = "lambda x: x[\"Right\"] if \"Right\" in x else x[\"Left\"]",
                    _fnLonghand = "lambda x: x[\"Right\"] if \"Right\" in x else x[\"Left\"]"
                }
                ]
            )
        ],
        _shorthand = "unify",
        _longhand = "lambda x: x[\"Right\"] if \"Right\" in x else x[\"Left\"]"
    }
    tag = Python $ Code {
        _externalImports = [],
        _internalImports = [
            ("Control\\Category\\Cocartesian", [
                Function {
                    _name = "tag",
                    _typeFrom = "",
                    _typeTo = "",
                    _fnShorthand = "lambda x: {\"Right\": x[1]} if x[0] else {\"Left\": x[1]}",
                    _fnLonghand = "lambda x: {\"Right\": x[1]} if x[0] else {\"Left\": x[1]}"
                }
                ]
            )
        ],
        _shorthand = "tag",
        _longhand = "lambda x: {\"Right\": x[1]} if x[0] else {\"Left\": x[1]}"
    }

-- >>> import Control.Category
-- >>> ((Control.Category..) fst' copy) :: Python String String
-- Python {_code = Code {_externalImports = MapSet {getMapSet = fromList []}, _internalImports = MapSet {getMapSet = fromList [("Control\\Category",fromList [Function {_name = "compose", _typeFrom = "", _typeTo = "", _shorthand = "fn($f) => fn($g) => lambda x: $f($g(x))", _longhand = "fn($f) => fn($g) => lambda x: $f($g(x))"}]),("Control\\Category\\Cartesian",fromList [Function {_name = "copy", _typeFrom = "", _typeTo = "", _shorthand = "lambda x: ([x, x])", _longhand = "lambda x: ([x, x])"},Function {_name = "fst", _typeFrom = "", _typeTo = "", _shorthand = "lambda x: x[0]", _longhand = "lambda x: x[0]"}])]}, _shorthand = "compose($fst)($copy)", _longhand = "(fn ($f) => fn ($g) => lambda x: $f($g(x)))(lambda x: x[0])(lambda x: ([x, x]))"}}

-- >>> renderStatementLonghand (((Control.Category..) fst' copy) :: Python String String)
-- "(fn ($f) => fn ($g) => lambda x: $f($g(x)))(lambda x: x[0])(lambda x: ([x, x]))"

instance Strong Python where
    first' f = Python $ Code {
        _externalImports = view externalImports f,
        _internalImports = view internalImports f,
        _shorthand = "lambda x: [(" <> view shorthand f <> ")(x[0]), x[1]]",
        _longhand = "lambda x: [(" <> view longhand f <> ")(x[0]), x[1]]"
    }
    second' f = Python $ Code {
        _externalImports = view externalImports f,
        _internalImports = view internalImports f,
        _shorthand = "lambda x: [x[0], (" <> view shorthand f <> ")(x[1])]",
        _longhand = "lambda x: [x[0], (" <> view longhand f <> ")(x[1])]"
    }

instance Arrow Python where
    arr = error "Arbitrary functions cannot be injected into Python. Use Archery functions instead."
    first f = Python $ Code {
        _externalImports = view externalImports f,
        _internalImports = view internalImports f,
        _shorthand = "lambda x: [(" <> view shorthand f <> ")(x[0]), x[1]]",
        _longhand = "lambda x: [(" <> view longhand f <> ")(x[0]), x[1]]"
    }
    second f = Python $ Code {
        _externalImports = view externalImports f,
        _internalImports = view internalImports f,
        _shorthand = "lambda x: [x[0], (" <> view shorthand f <> ")(x[1])]",
        _longhand = "lambda x: [x[0], (" <> view longhand f <> ")(x[1])]"
    }

instance Choice Python where
    left' f = Python $ Code {
        _externalImports = view externalImports f,
        _internalImports = view internalImports f,
        _shorthand = "lambda x: { \"Left\": (" <> view shorthand f <> ")(x[\"Left\"]) } if \"Left\" in x else x",
        _longhand = "lambda x: { \"Left\": (" <> view longhand f <> ")(x[\"Left\"]) } if \"Left\" in x else x"
    }
    right' f = Python $ Code {
        _externalImports = view externalImports f,
        _internalImports = view internalImports f,
        _shorthand = "lambda x: { \"Right\" : (" <> view shorthand f <> ")(x[\"Right\"]) } if \"Right\" in x else x",
        _longhand = "lambda x: { \"Right\" : (" <> view longhand f <> ")(x[\"Right\"]) } if \"Right\" in x else x"
    }

instance ArrowChoice Python where
    left f = Python $ Code {
        _externalImports = view externalImports f,
        _internalImports = view internalImports f,
        _shorthand = "lambda x: { \"Left\" : (" <> view shorthand f <> ")(x[\"Left\"]) } if \"Left\" in x else x",
        _longhand = "lambda x: { \"Left\" : (" <> view longhand f <> ")(x[\"Left\"]) } if \"Left\" in x else x"
    }
    right f = Python $ Code {
        _externalImports = view externalImports f,
        _internalImports = view internalImports f,
        _shorthand = "lambda x: { \"Right\" : (" <> view shorthand f <> ")(x[\"Right\"]) } if \"Right\" in x else x",
        _longhand = "lambda x: { \"Right\" : (" <> view longhand f <> ")(x[\"Right\"]) } if \"Right\" in x else x"
    }

instance Symmetric Python where
    swap = Python $ Code {
        _externalImports = [],
        _internalImports = [
            ("Control\\Category\\Symmetric", [
                Function {
                    _name = "swap",
                    _typeFrom = "",
                    _typeTo = "",
                    _fnShorthand = "lambda x: [x[1], x[0]]",
                    _fnLonghand = "lambda x: [x[1], x[0]]"
                }
                ]
            )
            ],
        _shorthand = "swap",
        _longhand = "lambda x: [x[1], x[0]]"
    }
    swapEither = Python $ Code {
        _externalImports = [],
        _internalImports = [
            ("Control\\Category\\Symmetric", [
                Function {
                    _name = "swapEither",
                    _typeFrom = "",
                    _typeTo = "",
                    _fnShorthand = "lambda x: { \"Right\" : x[\"Left\"]} if \"Left\" in x else {\"Left\" : x[\"Right\"]}",
                    _fnLonghand = "lambda x: { \"Right\" : x[\"Left\"]} if \"Left\" in x else {\"Left\" : x[\"Right\"]}"
                }
                ]
            )
        ],
        _shorthand = "swapEither",
        _longhand = "lambda x: { \"Right\" : x[\"Left\"]} if \"Left\" in x else {\"Left\" : x[\"Right\"]}"
    }
    reassoc = Python $ Code {
        _externalImports = [],
        _internalImports = [
            (
                "Control\\Category\\Symmetric",
                [
                    Function {
                        _name = "reassoc",
                        _typeFrom = "",
                        _typeTo = "",
                        _fnShorthand = "lambda x: [[x[0], x[1][0]], x[1][1]]",
                        _fnLonghand = "lambda x: [[x[0], x[1][0]], x[1][1]]"
                    }
                    ]
            )
            ],
        _shorthand = "reassoc",
        _longhand = "lambda x: [[x[0], x[1][0]], x[1][1]]"
    }
    reassocEither = Python $ Code {
        _externalImports = [],
        _internalImports = [
            ("Control\\Category\\Symmetric", [
                Function {
                    _name = "reassocEither",
                    _typeFrom = "",
                    _typeTo = "",
                    -- \\case { Left a -> Left (Left a); Right (Left b) -> Left (Right b); Right (Right c) -> Right c }
                    _fnShorthand = "lambda x: (_ for _ in ()).throw(NotImplementedError(\"TODO: reassocEither\"))",
                    _fnLonghand = "lambda x: (_ for _ in ()).throw(NotImplementedError(\"TODO: reassocEither\"))"
                }
                ]
            )
            ],
        _shorthand = "reassocEither",
        _longhand = "lambda x: (_ for _ in ()).throw(NotImplementedError(\"TODO: reassocEither\"))"
    }

-- instance Cochoice Python where

-- instance Costrong Python where

-- instance Apply Python where

instance PrimitiveBool Python where
    eq = Python $ Code {
        _externalImports = [],
        _internalImports = [
            ("Control\\Category\\Primitive\\Bool", [
                Function {
                    _name = "eq",
                    _typeFrom = "",
                    _typeTo = "",
                    _fnShorthand = "lambda x: x[0] == x[1]",
                    _fnLonghand = "lambda x: x[0] == x[1]"
                }
            ])
        ],
        _shorthand = "eq",
        _longhand = "lambda x: x[0] == x[1]"
    }


instance PrimitiveConsole Python where
    outputText = Python $ Code {
        _externalImports = [],
        _internalImports = [
            ("Control\\Category\\Primitive\\Console", [
                Function {
                    _name = "outputText",
                    _typeFrom = "string",
                    _typeTo = "void",
                    _fnShorthand = "print",
                    _fnLonghand = "lambda x: print(x)"
                }
            ])
        ],
        _shorthand = "outputText",
        _longhand = "lambda x: print(x)"
    }
    inputText = Python $ Code {
        _externalImports = [],
        _internalImports = [
            ("Control\\Category\\Primitive\\Console", [
                Function {
                    _name = "inputText",
                    _typeFrom = "void",
                    _typeTo = "string",
                    _fnShorthand = "lambda x: (_ for _ in ()).throw(UserWarning(\"TODO how do you get it?\"))",
                    _fnLonghand = "lambda x: (_ for _ in ()).throw(UserWarning(\"TODO how do you get it?\"))"
                }
            ])
        ],
        _shorthand = "inputText",
        _longhand = "lambda x: (_ for _ in ()).throw(UserWarning(\"TODO how do you get it?\"))"
    }


instance PrimitiveExtra Python where
    intToString = Python $ Code {
        _externalImports = [],
        _internalImports = [
            ("Control\\Category\\Primitive\\Extra", [
                Function {
                    _name = "intToString",
                    _typeFrom = "int",
                    _typeTo = "string",
                    _fnShorthand = "str(x)",
                    _fnLonghand = "lambda x: str(x)"
                }
                ]
            )
            ],
        _shorthand = "intToString",
        _longhand = "lambda x: str(x)"
    }
    concatText = Python $ Code {
        _externalImports = [],
        _internalImports = [
            ("Control\\Category\\Primitive\\Extra", [
                Function {
                    _name = "concatText",
                    _typeFrom = "[string, string]",
                    _typeTo = "string",
                    _fnShorthand = "lambda x: x[0] + x[1]",
                    _fnLonghand = "lambda x: x[0] + x[1]"
                }
                ]
            )
            ],
        _shorthand = "concatText",
        _longhand = "lambda x: x[0] + x[1]"
    }
    constText t = Python $ Code {
        _externalImports = [],
        _internalImports = [],
        _shorthand = "lambda x: \"" <> BSL.fromStrict (TE.encodeUtf8 t) <> "\"",
        _longhand = "lambda x: \"" <> BSL.fromStrict (TE.encodeUtf8 t) <> "\""
    }

instance PrimitiveFile Python where
    readFile' = Python $ Code {
        _externalImports = [
            -- Something here
            -- from pathlib import Path
        ],
        _internalImports = [
            ("Control\\Category\\Primitive\\File", [
                Function {
                    _name = "readFile'",
                    _typeFrom = "string",
                    _typeTo = "string",
                    _fnShorthand = "lambda x: Path(x).read_text()",
                    _fnLonghand = "lambda x: Path(x).read_text()"
                }
                ]
            )
            ],
        _shorthand = "readFile'",
        _longhand = "lambda x: Path(x).read_text()"
    }
    writeFile' = Python $ Code {
        _externalImports = [],
        _internalImports = [
            ("Control\\Category\\Primitive\\File", [
                Function {
                    _name = "writeFile'",
                    _typeFrom = "[string, string]",
                    _typeTo = "void",
                    _fnShorthand = "lambda x: Path(x[0]).write_text(x[1])",
                    _fnLonghand = "lambda x: Path(x[0]).write_text(x[1])"
                }
                ]
            )
            ],
        _shorthand = "writeFile'",
        _longhand = "lambda x: Path(x[0]).write_text(x[1])"
    }
    textToFilename = Python $ Code {
        _externalImports = [],
        _internalImports = [
            ("Control\\Category\\Primitive\\File", [
                Function {
                    _name = "textToFilename",
                    _typeFrom = "string",
                    _typeTo = "string",
                    _fnShorthand = "lambda x: x",
                    _fnLonghand = "lambda x: x"
                }
                ]
            )
            ],
        _shorthand = "textToFilename",
        _longhand = "lambda x: x"
    }
    fileToText = Python $ Code {
        _externalImports = [],
        _internalImports = [
            ("Control\\Category\\Primitive\\File", [
                Function {
                    _name = "fileToText",
                    _typeFrom = "string",
                    _typeTo = "string",
                    _fnShorthand = "lambda x: x",
                    _fnLonghand = "lambda x: x"
                }
                ]
            )
            ],
        _shorthand = "fileToText",
        _longhand = "lambda x: x"
    }
    textToFile = Python $ Code {
        _externalImports = [],
        _internalImports = [
            ("Control\\Category\\Primitive\\File", [
                Function {
                    _name = "textToFile",
                    _typeFrom = "string",
                    _typeTo = "string",
                    _fnShorthand = "lambda x: x",
                    _fnLonghand = "lambda x: x"
                }
                ]
            )
            ],
        _shorthand = "textToFile",
        _longhand = "lambda x: x"
    }

instance PrimitiveText Python where
    reverseText = Python $ Code {
        _externalImports = [],
        _internalImports = [
            ("Control\\Category\\Primitive\\String", [
                Function {
                    _name = "reverseText",
                    _typeFrom = "string",
                    _typeTo = "string",
                    _fnShorthand = "lambda x: x[::-1]",
                    _fnLonghand = "lambda x: x[::-1]"
                }
                ]
            )
            ],
        _shorthand = "reverseText",
        _longhand = "lambda x: x[::-1]"
    }

instance Numeric Python where
    num n = Python $ Code {
        _externalImports = [],
        _internalImports = [],
        _shorthand = "lambda x: " <> BSL.fromStrict (TE.encodeUtf8 (T.show n)),
        _longhand = "lambda x: " <> BSL.fromStrict (TE.encodeUtf8 (T.show n))
    }
    negate' = Python $ Code {
        _externalImports = [],
        _internalImports = [(
            "Control\\Category\\Numeric", [
                Function {
                    _name = "negate",
                    _typeFrom = "int|float|double",
                    _typeTo = "int|float|double",
                    _fnShorthand = "lambda x: -x",
                    _fnLonghand = "lambda x: -x"
                }
            ]
        )],
        _shorthand = "negate",
        _longhand = "lambda x: -x"
    }
    add = Python $ Code {
        _externalImports = [],
        _internalImports = [
            ("Control\\Category\\Numeric",  [
                Function {
                    _name = "add",
                    _typeFrom = "[int|float|double, int|float|double]",
                    _typeTo = "int|float|double",
                    _fnShorthand = "lambda x: x[0] + x[1]",
                    _fnLonghand = "lambda x: x[0] + x[1]"
                }
                ]
            )
            ],
        _shorthand = "add",
        _longhand = "lambda x: x[0] + x[1]"
    }
    mult = Python $ Code {
        _externalImports = [],
        _internalImports = [
            ("Control\\Category\\Numeric",  [
                Function {
                    _name = "mult",
                    _typeFrom = "[number, number]",
                    _typeTo = "number",
                    _fnShorthand = "lambda x: x[0] * x[1]",
                    _fnLonghand = "lambda x: x[0] * x[1]"
                }
                ]
            )
            ],
        _shorthand = "mult",
        _longhand = "lambda x: x[0] * x[1]"
    }
    div' = Python $ Code {
        _externalImports = [],
        _internalImports = [
            ("Control\\Category\\Numeric",  [
                Function {
                    _name = "div",
                    _typeFrom = "[int|float|double, int|float|double]",
                    _typeTo = "int|float|double",
                    _fnShorthand = "lambda x: x[0] / x[1]",
                    _fnLonghand = "lambda x: x[0] / x[1]"
                }
                ]
            )
            ],
        _shorthand = "div",
        _longhand = "lambda x: x[0] / x[1]"
    }
    mod' = Python $ Code {
        _externalImports = [],
        _internalImports = [
            ("Control\\Category\\Numeric",  [
                Function {
                    _name = "mod",
                    _typeFrom = "[number, number]",
                    _typeTo = "number",
                    _fnShorthand = "lambda x: x[0] % x[1]",
                    _fnLonghand = "lambda x: x[0] % x[1]"
                }
                ]
            )
            ],
        _shorthand = "mod",
        _longhand = "lambda x: x[0] % x[1]"
    }


-- @TODO this passes too many arguments apparently...
-- This is because of the id and (.) using the (->) instance whereas I am running Kleisli below.
-- This means we need to deal with both within Python sessions. Let's try to use Pure/Monadic... or maybe PythonPure / PythonMonadic accepting only appropriate typeclasses / primitives?
instance ExecuteStdioLonghand Python where
    executeStdioLonghand cat stdin = do
        let params ∷ [String]
            params = [
                "-c",
                "from json import dumps, loads;" <>
                unwords (toExternalCLIImports cat) <>
                    "(" <> BSL.unpack (renderStatementLonghand cat) <> ")(None)"
                ]
        (exitCode, stdout, stderr) <- liftIO (readProcessWithExitCode "python" params (show stdin))
        case exitCode of
            ExitFailure code' -> liftIO . throwIO . userError $ "Exit code " <> show code' <> " when attempting to run python with params: " <> unwords params <> " Output: " <> stderr
            ExitSuccess -> either (liftIO . throwIO . userError . (\ex -> "Can't parse response: " <> ex <> ", params = " <> unwords params <> ", stdout = " <> stdout <> ", stderr = " <> stderr)) pure (readEither stdout)

instance ExecuteStdioImports Python where
    executeStdioImports cat stdin = do
        let params ∷ [String]
            params = [
                "-c",
                "from json import dumps, loads;" <>
                -- toCLIImports cat <>
                -- [
                    "(" <> BSL.unpack (renderStatementShorthand cat) <> ")(None)"
                ]
        (exitCode, stdout, stderr) <- liftIO (readProcessWithExitCode "python" params (show stdin))
        case exitCode of
            ExitFailure code' -> liftIO . throwIO . userError $ "Exit code " <> show code' <> " when attempting to run python with params: " <> unwords params <> " Output: " <> stderr
            ExitSuccess -> either (liftIO . throwIO . userError . (\ex -> "Can't parse response: " <> ex <> ", params = " <> unwords params <> ", stdout = " <> stdout <> ", stderr = " <> stderr)) pure (readEither stdout)

instance ExecuteStdioShorthand Python where
    executeStdioShorthand cat stdin = do
        let params ∷ [String]
            params = [
                "-c",
                "from json import dumps, loads;" <>
                unwords (toExternalCLIImports cat) <>
                    "(" <> BSL.unpack (renderStatementShorthand cat) <> ")(None)"
                ]
        (exitCode, stdout, stderr) <- liftIO (readProcessWithExitCode "python" params (show stdin))
        case exitCode of
            ExitFailure code' -> liftIO . throwIO . userError $ "Exit code " <> show code' <> " when attempting to run python with params: " <> unwords params <> " Output: " <> stderr
            ExitSuccess -> either (liftIO . throwIO . userError . (\ex -> "Can't parse response: " <> ex <> ", params = " <> unwords params <> ", stdout = " <> stdout <> ", stderr = " <> stderr)) pure (readEither stdout)

instance ExecuteJSONLonghand Python where
    executeJSONLonghand cat param = do
        let params ∷ [String]
            params = [
                "-c",
                "from json import dumps, loads;" <>
                unwords (toExternalCLIImports cat) <>
                    "print(dumps((" <> BSL.unpack (renderStatementLonghand cat) <> ")(loads(" <> show (BSL.unpack (encode param)) <> "))))"
                ]
        (exitCode, stdout, stderr) <- liftIO (readProcessWithExitCode "python" params "")
        case exitCode of
            ExitFailure code' -> liftIO . throwIO . userError $ "Exit code " <> show code' <> " when attempting to run python with params: " <> unwords params <> " Output: " <> stderr
            ExitSuccess -> either (liftIO . throwIO . userError . (\ex -> "Can't parse response: " <> ex <> ", params = " <> unwords params <> ", stdout = " <> stdout <> ", stderr = " <> stderr)) pure (eitherDecode (BSL.pack stdout))

instance ExecuteJSONShorthand Python where
    executeJSONShorthand :: (ToJSON input, FromJSON output, MonadIO m) => Python input output -> input -> m output
    executeJSONShorthand cat param = do
        let params ∷ [String]
            params = [
                "-c",
                "from json import dumps, loads;" <>
                unwords (toExternalCLIImports cat) <>
                    unwords (toShorthandCLIDefinitions cat) <>
                    "print(dumps((" <> BSL.unpack (renderStatementShorthand cat) <> ")(loads(" <> show (BSL.unpack (encode param)) <> "))))"
                ]
        (exitCode, stdout, stderr) <- liftIO (readProcessWithExitCode "python" params "")
        case exitCode of
            ExitFailure code' -> liftIO . throwIO . userError $ "Exit code " <> show code' <> " when attempting to run python with params: " <> unwords params <> " Output: " <> stderr
            ExitSuccess -> either (liftIO . throwIO . userError . (\ex -> "Can't parse response: " <> ex <> ", params = " <> unwords params <> ", stdout = " <> stdout <> ", stderr = " <> stderr)) pure (eitherDecode (BSL.pack stdout))

instance ExecuteJSONImports Python where
    executeJSONImports cat param = do
        let params ∷ [String]
            params = [
                    "-c",
                    "from json import dumps, loads;" <>
                    unwords (toExternalCLIImports cat) <>
                        unwords (toInternalCLIImports cat) <>
                        "print(dumps((" <> BSL.unpack (renderStatementShorthand cat) <> ")(loads(" <> show (BSL.unpack (encode param)) <> "))))"
                ]
        (exitCode, stdout, stderr) <- liftIO (readProcessWithExitCode "python" params "")
        case exitCode of
            ExitFailure code' -> liftIO . throwIO . userError $ "Exit code " <> show code' <> " when attempting to run python with params: " <> unwords params <> " Output: " <> stderr
            ExitSuccess -> either (liftIO . throwIO . userError . (\ex -> "Can't parse response: " <> ex <> ", params = " <> unwords params <> ", stdout = " <> stdout <> ", stderr = " <> stderr)) pure (eitherDecode (BSL.pack stdout))

