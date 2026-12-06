{-# LANGUAGE Safe #-}

module Control.Category.Primitive.Extra (PrimitiveExtra(..)) where

import Control.Arrow (Kleisli (..))
import Data.Text qualified as T
import Data.Text (Text)

class PrimitiveExtra cat where
    intToString :: cat Int Text
    concatText :: cat (Text, Text) Text
    constText :: Text → cat a Text

instance PrimitiveExtra (->) where
    intToString = T.show
    concatText = uncurry (<>)
    constText = const

instance Monad m ⇒ PrimitiveExtra (Kleisli m) where
    intToString = Kleisli $ pure . T.show
    concatText = Kleisli $ pure . uncurry (<>)
    constText = Kleisli . const . pure

