{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE Safe              #-}

module Data.Function.HelloWorld (helloWorld) where

import Control.Category
import Control.Category.Primitive.Console
import Control.Category.Primitive.Extra
import Prelude                            hiding (id, (.))

helloWorld ∷ (Category cat, PrimitiveConsole cat, PrimitiveExtra cat) ⇒ cat () ()
helloWorld = outputText . constText "Hello, World!\\n"
