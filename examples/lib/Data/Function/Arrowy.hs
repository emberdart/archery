{-# LANGUAGE Arrows            #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE Safe              #-}

module Data.Function.Arrowy where

import Control.Arrow
import Control.Category.Primitive.Bool
import Control.Category.Primitive.Console
import Control.Category.Primitive.Extra
import Data.Text                          (Text)

arrowyIO ∷ (PrimitiveExtra cat, PrimitiveConsole cat, ArrowChoice cat) ⇒ cat () ()
arrowyIO = proc () -> do
    askName <- constText "Please enter your name." -< ()
    outputText -< askName
    name <- inputText -< ()
    askPw <- constText "And your password:" -< ()
    outputText -< askPw
    pwd <- inputText -< ()
    end <- constText "!" -< ()
    if (eq (pwd, "pwd123"))
    then do
        begin <- constText "Yeah: " -< ()
        middle <- concatText -< (begin, name)
        ret <- concatText -< (middle, end)
        outputText -< ret
    else do
        begin <- constText "Nah: " -< ()
        middle <- concatText -< (begin, name)
        ret <- concatText -< (middle, end)
        outputText -< ret


arrowy ∷ (ArrowChoice cat, PrimitiveExtra cat) ⇒ cat Text Text
arrowy = proc _pwd -> do
    end <- constText "!" -< ()
    -- if (eq (pwd, "pwd123"))
    -- then do
    --     begin <- constText "Yeah: " -< ()
    --     ret <- concatText -< (begin, end)
    --     returnA -< ret
    -- else do
    begin <- constText "Nah: " -< ()
    ret <- concatText -< (begin, end)
    returnA -< ret
-- applyDemo :: cat () Text
-- applyDemo = proc () -> dokoolsound
--     concatText (concatText (constText "Wonderful! You're in, ", constText "Bob"), constText "!") -< ()