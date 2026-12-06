{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QualifiedDo #-}

module Data.Function.Monadic (monadicIOThing, monadicThing) where

import Control.Category.Primitive.Console
import Control.Category.Primitive.Extra
import Control.Arrow
import Data.Text (Text)
import Control.Monad
import Control.Category.Primitive.Bool

monadicIOThing :: (PrimitiveConsole cat, ArrowApply cat, Monad (ArrowMonad cat)) => cat () ()
monadicIOThing = do
    askName <- constText "Please enter your name."
    outputText askName
    name <- inputText
    outputText (constText "And your password:")
    pwd <- inputText
    when (eq (str, "pwd123")) $ outputText (concatText (concatText (constText "Wonderful! You're in, ", name), constText "!"))
    unless (eq (str, "pwd123")) $ outputText (concatText (concatText (constText "Oh no! You're wrong, ", name), constText "!"))

monadicThing :: (Monad (ArrowMonad cat)) => cat () Text
monadicThing = do
    pwd <- constText "pwd123"
    end <- constText "!"
    when (eq (pwd, "pwd123")) $ do
        start <- constText "Wonderful! You're in, "
        let middle = concatText (start, pwd)
        let ret = concatText (middle, end)
        pure ret
    unless (eq (str, "pwd123")) $ do
        pure $ concatText (concatText (constText "Oh no! You're wrong, ", name), constText "!")
