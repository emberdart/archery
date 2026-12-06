{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE Unsafe              #-}

module Data.Function.ReadPasswd (readPasswd) where

import Control.Category
import Control.Category.Cartesian
import Control.Category.Primitive.Console
import Control.Category.Primitive.Extra
import Control.Category.Primitive.File
import Control.Category.Primitive.Text
import Control.Category.Strong
import Prelude                            hiding (id, (.))

readPasswd ∷ (Category cat, Cartesian cat, PrimitiveConsole cat, PrimitiveExtra cat, Strong cat) ⇒ cat () ()
readPasswd = outputText . reverseText . fileToText . readFile' . textToFilename . constText "/etc/passwd"
