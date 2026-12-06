module Control.Category.Primitive.TextSpec (spec) where

import Control.Arrow                     (Kleisli (..))
import Control.Category.Primitive.Text
import Data.Text.Arbitrary                         (Text)
import Data.Text                         qualified as T
import Test.Hspec
import Test.Hspec.QuickCheck
import Test.QuickCheck
import Test.QuickCheck.Monadic

spec ∷ Spec
spec = parallel . describe "Abstract" $ do
    describe "function arrow" $ do
        describe "reverseText" .
            prop "reverses" $ \(x :: Text) -> reverseText x === T.reverse x

    describe "Kleisli" $ do
        describe "reverseText" .
            prop "reverses" $ \(x :: Text) -> monadicIO $ do
                a <- runKleisli reverseText x
                let b = T.reverse x
                pure $ a === b
