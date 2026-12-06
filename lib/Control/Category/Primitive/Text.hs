{-# LANGUAGE Safe #-}

module Control.Category.Primitive.Text (PrimitiveText(..)) where

import Control.Arrow (Kleisli (..))
import Data.Text (Text)
import Data.Text qualified as T

class PrimitiveText cat where
    reverseText :: cat Text Text

instance PrimitiveText (->) where
    reverseText = T.reverse

instance Applicative m ⇒ PrimitiveText (Kleisli m) where
    reverseText = Kleisli (pure . T.reverse)
