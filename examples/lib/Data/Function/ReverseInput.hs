{-# LANGUAGE Safe #-}

module Data.Function.ReverseInput (revInputProgram) where

import Control.Category
import Control.Category.Primitive.Console
import Control.Category.Primitive.Text
import Prelude                            hiding (id, (.))

revInputProgram ∷ (Category cat, PrimitiveConsole cat, PrimitiveText cat) ⇒ cat () ()
revInputProgram = outputText . reverseText . inputText
