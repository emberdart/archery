{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE Safe              #-}

module Data.Function.AskName (askName) where

import Control.Category
import Control.Category.Cartesian
import Control.Category.Primitive.Console
import Control.Category.Primitive.Extra
import Control.Category.Strong
import Prelude                            hiding (id, (.))

askName ∷ (Category cat, Cartesian cat, PrimitiveConsole cat, PrimitiveExtra cat, Strong cat) ⇒ cat () ()
askName = outputText . concatText . first' (constText "Hello, ") . copy . inputText . outputText . constText "What is your name?\\n"
