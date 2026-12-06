{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QualifiedDo #-}

module Data.Function.Qualified (qualifiedIOThing, qualifiedThing) where

import Control.Category.Primitive.Console
import Control.Category.Primitive.Extra
import Control.Arrow
import Data.Text (Text)
import Control.Monad
import Control.Category.Primitive.Bool



(>>=) :: cat a b -> cat b (cat a c) -> cat a c
(>>=) = _

(>>) :: cat a b -> cat a c -> cat a c
(>>) = _

qualifiedIOThing :: (PrimitiveConsole cat, ArrowApply cat, Monad (ArrowMonad cat)) => cat () ()
qualifiedIOThing = Data.Function.Qualified.do
    askName <- constText "Please enter your name."
    outputText askName
    name <- inputText
    outputText (constText "And your password:")
    pwd <- inputText
    when (eq (str, "pwd123")) $ outputText (concatText (concatText (constText "Wonderful! You're in, ", name), constText "!"))
    unless (eq (str, "pwd123")) $ outputText (concatText (concatText (constText "Oh no! You're wrong, ", name), constText "!"))

qualifiedThing :: (Monad (ArrowMonad cat)) => cat () Text
qualifiedThing = Data.Function.Qualified.do
    pwd <- constText "pwd123"
    end <- constText "!"
    when (eq (pwd, "pwd123")) $ do
        start <- constText "Wonderful! You're in, "
        let middle = concatText (start, pwd)
        let ret = concatText (middle, end)
        pure ret
    unless (eq (str, "pwd123")) $ do
        pure $ concatText (concatText (constText "Oh no! You're wrong, ", name), constText "!")
