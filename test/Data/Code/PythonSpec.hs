{-# LANGUAGE OverloadedStrings #-}

module Data.Code.PythonSpec (spec) where

import Control.Category
import Control.Category.Bracket
import Control.Category.Cartesian
import Control.Category.Choice
import Control.Category.Cocartesian
import Control.Category.Execute.JSON.Imports
import Control.Category.Execute.JSON.Longhand
import Control.Category.Execute.JSON.Shorthand
import Control.Category.Numeric
import Control.Category.Primitive.Bool
import Control.Category.Primitive.Console
import Control.Category.Primitive.Curried
import Control.Category.Primitive.Extra
import Control.Category.Primitive.File
import Control.Category.Primitive.String
import Control.Category.Strong
import Control.Category.Symmetric
import Data.Code.Python
import Data.Text                               (Text)
import Prelude                                 hiding (id, (.))
import Test.Hspec

{-}
import Test.Hspec.QuickCheck
import Test.QuickCheck
import Test.QuickCheck.Monadic
-}

spec ∷ Spec
spec = parallel . describe "Python" $ do
    describe "executeJSONLonghand" $ do
        it "returns a string" $
            executeJSONLonghand (id :: Python Text Text) "1" `shouldReturn` "1"
        it "returns an int" $
            executeJSONLonghand (id :: Python Int Int) 1 `shouldReturn` 1
        it "returns a bool" $
            executeJSONLonghand (id :: Python Bool Bool) True `shouldReturn` True
        it "returns a tuple" $
            executeJSONLonghand (id :: Python (Text, Int) (Text, Int)) ("1", 1) `shouldReturn` ("1", 1)
        describe "Either" $ do
            it "returns a Left" $
                executeJSONLonghand (id :: Python (Either Text Int) (Either Text Int)) (Left "1") `shouldReturn` Left "1"
            it "returns a Right" $
                executeJSONLonghand (id :: Python (Either Text Int) (Either Text Int)) (Right 1) `shouldReturn` Right 1
        describe "Maybe" $ do
            it "returns a Nothing" $
                executeJSONLonghand (id :: Python (Maybe Int) (Maybe Int)) Nothing `shouldReturn` Nothing
            it "returns a Just" $
                executeJSONLonghand (id :: Python (Maybe Int) (Maybe Int)) (Just 1) `shouldReturn` Just 1
        describe "bracket" .
            it "is idempotent" $
                executeJSONLonghand (bracket id :: Python Text Text) "1" `shouldReturn` "1"
        describe "category" $ do
            it "composes" $
                executeJSONLonghand (id :: Python Text Text) "1" `shouldReturn` "1"
        describe "cartesian" $ do
            it "copies" $
                executeJSONLonghand (copy :: Python Text (Text, Text)) "1" `shouldReturn` ("1", "1")
            it "consumes" $
                executeJSONLonghand (consume :: Python Text ()) "1" `shouldReturn` ()
            it "returns fst" $
                executeJSONLonghand (fst' :: Python (Text, Int) Text) ("1", 1) `shouldReturn` "1"
            it "returns snd" $
                executeJSONLonghand (snd' :: Python (Int, Text) Text) (1, "1") `shouldReturn` "1"
        describe "cocartesian" $ do
            it "injects Left" $ do
                executeJSONLonghand (injectL :: Python Text (Either Text ())) "1" `shouldReturn` Left "1"
            it "injects Right" $ do
                executeJSONLonghand (injectR :: Python Text (Either () Text)) "1" `shouldReturn` Right "1"
            describe "unify" $ do
                it "unifies Left" $
                    executeJSONLonghand (unify :: Python (Either Text Text) Text) (Left "1") `shouldReturn` "1"
                it "unifies Right" $
                    executeJSONLonghand (unify :: Python (Either Text Text) Text) (Right "1") `shouldReturn` "1"
            describe "tag" $ do
                it "tags Left" $
                    executeJSONLonghand (tag :: Python (Bool, Text) (Either Text Text)) (False, "1") `shouldReturn` Left "1"
                it "tags Right" $
                    executeJSONLonghand (tag :: Python (Bool, Text) (Either Text Text)) (True, "1") `shouldReturn` Right "1"
        describe "strong" $ do
            it "runs on first" $
                executeJSONLonghand (first' copy :: Python (Text, Text) ((Text, Text), Text)) ("1", "2") `shouldReturn` (("1", "1"), "2")
            it "runs on second" $
                executeJSONLonghand (second' copy :: Python (Text, Text) (Text, (Text, Text))) ("1", "2") `shouldReturn` ("1", ("2", "2"))
        describe "choice" $ do
            describe "left'" $ do
                it "runs on left" $
                    executeJSONLonghand (left' copy :: Python (Either Text Int) (Either (Text, Text) Int)) (Left "1") `shouldReturn` Left ("1", "1")
                it "doesn't run on right" $
                    executeJSONLonghand (left' copy :: Python (Either Text Int) (Either (Text, Text) Int)) (Right 1) `shouldReturn` Right 1
            describe "right'" $ do
                it "doesn't run on left" $
                    executeJSONLonghand (right' copy :: Python (Either Text Int) (Either Text (Int, Int))) (Left "1") `shouldReturn` Left "1"
                it "runs on right" $
                    executeJSONLonghand (right' copy :: Python (Either Text Int) (Either Text (Int, Int))) (Right 1) `shouldReturn` Right (1, 1)
        describe "symmetric" $ do
            it "swaps" $
                executeJSONLonghand (swap :: Python (Text, Int) (Int, Text)) ("1", 1) `shouldReturn` (1, "1")
            describe "swapEither" $ do
                it "swaps left" $
                    executeJSONLonghand (swapEither :: Python (Either Text Text) (Either Text Text)) (Left "1") `shouldReturn` Right "1"
                it "swaps right" $
                    executeJSONLonghand (swapEither :: Python (Either Text Text) (Either Text Text)) (Right "1") `shouldReturn` Left "1"
            it "reassocs" $
                executeJSONLonghand (reassoc :: Python (Text, (Int, Bool)) ((Text, Int), Bool)) ("1", (1, True)) `shouldReturn` (("1", 1), True)
            xdescribe "reassocEither" $ do
                it "reassocs Left" $
                    executeJSONLonghand (reassocEither :: Python (Either Text (Either Int Bool)) (Either (Either Text Int) Bool)) (Left "1") `shouldReturn` Left (Left "1")
                it "reassocs Right (Left)" $
                    executeJSONLonghand (reassocEither :: Python (Either Text (Either Int Bool)) (Either (Either Text Int) Bool)) (Right (Left 1)) `shouldReturn` Left (Right 1)
                it "reassoc Right (Right)" $
                    executeJSONLonghand (reassocEither :: Python (Either Text (Either Int Bool)) (Either (Either Text Int) Bool)) (Right (Right True)) `shouldReturn` Right True
        describe "primitive" $ do
            describe "eq" $ do
                it "equal" $
                    executeJSONLonghand (eq :: Python (Text, Text) Bool) ("a", "a") `shouldReturn` True
                it "not equal" $
                    executeJSONLonghand (eq :: Python (Text, Text) Bool) ("a", "b") `shouldReturn` False
            it "reverses string" $
                executeJSONLonghand (reverseString :: Python Text Text) "abc" `shouldReturn` "cba"
        describe "primitiveconsole" $ pure ()
        describe "primitive extra" $ do
            it "converts int to string" $
                executeJSONLonghand (intToString :: Python Int Text) 1 `shouldReturn` "1"
            it "concats string" $
                executeJSONLonghand (concatString :: Python (Text, Text) Text) ("a", "b") `shouldReturn` "ab"
            it "returns const string" $ do
                executeJSONLonghand (constString "a" :: Python () Text) () `shouldReturn` "a"
        describe "numeric" $ do
            it "returns const int" $ do
                executeJSONLonghand (num 1 :: Python () Int) () `shouldReturn` 1
            it "negates" $ do
                executeJSONLonghand (negate' :: Python Int Int) 1 `shouldReturn` (-1)
            it "adds" $ do
                executeJSONLonghand (add :: Python (Int, Int) Int) (1, 2) `shouldReturn` 3
            it "mults" $ do
                executeJSONLonghand (mult :: Python (Int, Int) Int) (2, 3) `shouldReturn` 6
            it "divs" $ do
                executeJSONLonghand (div' :: Python (Int, Int) Int) (4, 2) `shouldReturn` 2
            it "mods" $ do
                executeJSONLonghand (mod' :: Python (Int, Int) Int) (5, 2) `shouldReturn` 1
    xdescribe "executeJSONImports" $ do
        it "returns a string" $
            executeJSONImports (id :: Python Text Text) "1" `shouldReturn` "1"
        it "returns an int" $
            executeJSONImports (id :: Python Int Int) 1 `shouldReturn` 1
        it "returns a bool" $
            executeJSONImports (id :: Python Bool Bool) True `shouldReturn` True
        it "returns a tuple" $
            executeJSONImports (id :: Python (Text, Int) (Text, Int)) ("1", 1) `shouldReturn` ("1", 1)
        describe "Either" $ do
            it "returns a Left" $
                executeJSONImports (id :: Python (Either Text Int) (Either Text Int)) (Left "1") `shouldReturn` Left "1"
            it "returns a Right" $
                executeJSONImports (id :: Python (Either Text Int) (Either Text Int)) (Right 1) `shouldReturn` Right 1
        describe "Maybe" $ do
            it "returns a Nothing" $
                executeJSONImports (id :: Python (Maybe Int) (Maybe Int)) Nothing `shouldReturn` Nothing
            it "returns a Just" $
                executeJSONImports (id :: Python (Maybe Int) (Maybe Int)) (Just 1) `shouldReturn` Just 1
        describe "bracket" .
            it "is idempotent" $
                executeJSONImports (bracket id :: Python Text Text) "1" `shouldReturn` "1"
        describe "category" $ do
            it "composes" $
                executeJSONImports (id :: Python Text Text) "1" `shouldReturn` "1"
        describe "cartesian" $ do
            it "copies" $
                executeJSONImports (copy :: Python Text (Text, Text)) "1" `shouldReturn` ("1", "1")
            it "consumes" $
                executeJSONImports (consume :: Python Text ()) "1" `shouldReturn` ()
            it "returns fst" $
                executeJSONImports (fst' :: Python (Text, Int) Text) ("1", 1) `shouldReturn` "1"
            it "returns snd" $
                executeJSONImports (snd' :: Python (Int, Text) Text) (1, "1") `shouldReturn` "1"
        describe "cocartesian" $ do
            it "injects Left" $ do
                executeJSONImports (injectL :: Python Text (Either Text ())) "1" `shouldReturn` Left "1"
            it "injects Right" $ do
                executeJSONImports (injectR :: Python Text (Either () Text)) "1" `shouldReturn` Right "1"
            describe "unify" $ do
                it "unifies Left" $
                    executeJSONImports (unify :: Python (Either Text Text) Text) (Left "1") `shouldReturn` "1"
                it "unifies Right" $
                    executeJSONImports (unify :: Python (Either Text Text) Text) (Right "1") `shouldReturn` "1"
            describe "tag" $ do
                it "tags Left" $
                    executeJSONImports (tag :: Python (Bool, Text) (Either Text Text)) (False, "1") `shouldReturn` Left "1"
                it "tags Right" $
                    executeJSONImports (tag :: Python (Bool, Text) (Either Text Text)) (True, "1") `shouldReturn` Right "1"
        describe "strong" $ do
            it "runs on first" $
                executeJSONImports (first' copy :: Python (Text, Text) ((Text, Text), Text)) ("1", "2") `shouldReturn` (("1", "1"), "2")
            it "runs on second" $
                executeJSONImports (second' copy :: Python (Text, Text) (Text, (Text, Text))) ("1", "2") `shouldReturn` ("1", ("2", "2"))
        describe "choice" $ do
            describe "left'" $ do
                it "runs on left" $
                    executeJSONImports (left' copy :: Python (Either Text Int) (Either (Text, Text) Int)) (Left "1") `shouldReturn` Left ("1", "1")
                it "doesn't run on right" $
                    executeJSONImports (left' copy :: Python (Either Text Int) (Either (Text, Text) Int)) (Right 1) `shouldReturn` Right 1
            describe "right'" $ do
                it "doesn't run on left" $
                    executeJSONImports (right' copy :: Python (Either Text Int) (Either Text (Int, Int))) (Left "1") `shouldReturn` Left "1"
                it "runs on right" $
                    executeJSONImports (right' copy :: Python (Either Text Int) (Either Text (Int, Int))) (Right 1) `shouldReturn` Right (1, 1)
        describe "symmetric" $ do
            it "swaps" $
                executeJSONImports (swap :: Python (Text, Int) (Int, Text)) ("1", 1) `shouldReturn` (1, "1")
            describe "swapEither" $ do
                it "swaps left" $
                    executeJSONImports (swapEither :: Python (Either Text Text) (Either Text Text)) (Left "1") `shouldReturn` Right "1"
                it "swaps right" $
                    executeJSONImports (swapEither :: Python (Either Text Text) (Either Text Text)) (Right "1") `shouldReturn` Left "1"
            it "reassocs" $
                executeJSONImports (reassoc :: Python (Text, (Int, Bool)) ((Text, Int), Bool)) ("1", (1, True)) `shouldReturn` (("1", 1), True)
            xdescribe "reassocEither" $ do
                it "reassocs Left" $
                    executeJSONImports (reassocEither :: Python (Either Text (Either Int Bool)) (Either (Either Text Int) Bool)) (Left "1") `shouldReturn` Left (Left "1")
                it "reassocs Right (Left)" $
                    executeJSONImports (reassocEither :: Python (Either Text (Either Int Bool)) (Either (Either Text Int) Bool)) (Right (Left 1)) `shouldReturn` Left (Right 1)
                it "reassoc Right (Right)" $
                    executeJSONImports (reassocEither :: Python (Either Text (Either Int Bool)) (Either (Either Text Int) Bool)) (Right (Right True)) `shouldReturn` Right True
        describe "primitive" $ do
            describe "eq" $ do
                it "equal" $
                    executeJSONImports (eq :: Python (Text, Text) Bool) ("a", "a") `shouldReturn` True
                it "not equal" $
                    executeJSONImports (eq :: Python (Text, Text) Bool) ("a", "b") `shouldReturn` False
            it "reverses string" $
                executeJSONImports (reverseString :: Python Text Text) "abc" `shouldReturn` "cba"
        describe "primitiveconsole" $ pure ()
        describe "primitive extra" $ do
            it "converts int to string" $
                executeJSONImports (intToString :: Python Int Text) 1 `shouldReturn` "1"
            it "concats string" $
                executeJSONImports (concatString :: Python (Text, Text) Text) ("a", "b") `shouldReturn` "ab"
            it "returns const string" $ do
                executeJSONImports (constString "a" :: Python () Text) () `shouldReturn` "a"
        describe "numeric" $ do
            it "returns const int" $ do
                executeJSONImports (num 1 :: Python () Int) () `shouldReturn` 1
            it "negates" $ do
                executeJSONImports (negate' :: Python Int Int) 1 `shouldReturn` (-1)
            it "adds" $ do
                executeJSONImports (add :: Python (Int, Int) Int) (1, 2) `shouldReturn` 3
            it "mults" $ do
                executeJSONImports (mult :: Python (Int, Int) Int) (2, 3) `shouldReturn` 6
            it "divs" $ do
                executeJSONImports (div' :: Python (Int, Int) Int) (4, 2) `shouldReturn` 2
            it "mods" $ do
                executeJSONImports (mod' :: Python (Int, Int) Int) (5, 2) `shouldReturn` 1
    describe "executeJSONShorthand" $ do
        it "returns a string" $
            executeJSONShorthand (id :: Python Text Text) "1" `shouldReturn` "1"
        it "returns an int" $
            executeJSONShorthand (id :: Python Int Int) 1 `shouldReturn` 1
        it "returns a bool" $
            executeJSONShorthand (id :: Python Bool Bool) True `shouldReturn` True
        it "returns a tuple" $
            executeJSONShorthand (id :: Python (Text, Int) (Text, Int)) ("1", 1) `shouldReturn` ("1", 1)
        describe "Either" $ do
            it "returns a Left" $
                executeJSONShorthand (id :: Python (Either Text Int) (Either Text Int)) (Left "1") `shouldReturn` Left "1"
            it "returns a Right" $
                executeJSONShorthand (id :: Python (Either Text Int) (Either Text Int)) (Right 1) `shouldReturn` Right 1
        describe "Maybe" $ do
            it "returns a Nothing" $
                executeJSONShorthand (id :: Python (Maybe Int) (Maybe Int)) Nothing `shouldReturn` Nothing
            it "returns a Just" $
                executeJSONShorthand (id :: Python (Maybe Int) (Maybe Int)) (Just 1) `shouldReturn` Just 1
        describe "bracket" .
            it "is idempotent" $
                executeJSONShorthand (bracket id :: Python Text Text) "1" `shouldReturn` "1"
        describe "category" $ do
            it "composes" $
                executeJSONShorthand (id :: Python Text Text) "1" `shouldReturn` "1"
        describe "cartesian" $ do
            it "copies" $
                executeJSONShorthand (copy :: Python Text (Text, Text)) "1" `shouldReturn` ("1", "1")
            it "consumes" $
                executeJSONShorthand (consume :: Python Text ()) "1" `shouldReturn` ()
            it "returns fst" $
                executeJSONShorthand (fst' :: Python (Text, Int) Text) ("1", 1) `shouldReturn` "1"
            it "returns snd" $
                executeJSONShorthand (snd' :: Python (Int, Text) Text) (1, "1") `shouldReturn` "1"
        describe "cocartesian" $ do
            it "injects Left" $ do
                executeJSONShorthand (injectL :: Python Text (Either Text ())) "1" `shouldReturn` Left "1"
            it "injects Right" $ do
                executeJSONShorthand (injectR :: Python Text (Either () Text)) "1" `shouldReturn` Right "1"
            describe "unify" $ do
                it "unifies Left" $
                    executeJSONShorthand (unify :: Python (Either Text Text) Text) (Left "1") `shouldReturn` "1"
                it "unifies Right" $
                    executeJSONShorthand (unify :: Python (Either Text Text) Text) (Right "1") `shouldReturn` "1"
            describe "tag" $ do
                it "tags Left" $
                    executeJSONShorthand (tag :: Python (Bool, Text) (Either Text Text)) (False, "1") `shouldReturn` Left "1"
                it "tags Right" $
                    executeJSONShorthand (tag :: Python (Bool, Text) (Either Text Text)) (True, "1") `shouldReturn` Right "1"
        describe "strong" $ do
            it "runs on first" $
                executeJSONShorthand (first' copy :: Python (Text, Text) ((Text, Text), Text)) ("1", "2") `shouldReturn` (("1", "1"), "2")
            it "runs on second" $
                executeJSONShorthand (second' copy :: Python (Text, Text) (Text, (Text, Text))) ("1", "2") `shouldReturn` ("1", ("2", "2"))
        describe "choice" $ do
            describe "left'" $ do
                it "runs on left" $
                    executeJSONShorthand (left' copy :: Python (Either Text Int) (Either (Text, Text) Int)) (Left "1") `shouldReturn` Left ("1", "1")
                it "doesn't run on right" $
                    executeJSONShorthand (left' copy :: Python (Either Text Int) (Either (Text, Text) Int)) (Right 1) `shouldReturn` Right 1
            describe "right'" $ do
                it "doesn't run on left" $
                    executeJSONShorthand (right' copy :: Python (Either Text Int) (Either Text (Int, Int))) (Left "1") `shouldReturn` Left "1"
                it "runs on right" $
                    executeJSONShorthand (right' copy :: Python (Either Text Int) (Either Text (Int, Int))) (Right 1) `shouldReturn` Right (1, 1)
        describe "symmetric" $ do
            it "swaps" $
                executeJSONShorthand (swap :: Python (Text, Int) (Int, Text)) ("1", 1) `shouldReturn` (1, "1")
            describe "swapEither" $ do
                it "swaps left" $
                    executeJSONShorthand (swapEither :: Python (Either Text Text) (Either Text Text)) (Left "1") `shouldReturn` Right "1"
                it "swaps right" $
                    executeJSONShorthand (swapEither :: Python (Either Text Text) (Either Text Text)) (Right "1") `shouldReturn` Left "1"
            it "reassocs" $
                executeJSONShorthand (reassoc :: Python (Text, (Int, Bool)) ((Text, Int), Bool)) ("1", (1, True)) `shouldReturn` (("1", 1), True)
            xdescribe "reassocEither" $ do
                it "reassocs Left" $
                    executeJSONShorthand (reassocEither :: Python (Either Text (Either Int Bool)) (Either (Either Text Int) Bool)) (Left "1") `shouldReturn` Left (Left "1")
                it "reassocs Right (Left)" $
                    executeJSONShorthand (reassocEither :: Python (Either Text (Either Int Bool)) (Either (Either Text Int) Bool)) (Right (Left 1)) `shouldReturn` Left (Right 1)
                it "reassoc Right (Right)" $
                    executeJSONShorthand (reassocEither :: Python (Either Text (Either Int Bool)) (Either (Either Text Int) Bool)) (Right (Right True)) `shouldReturn` Right True
        describe "primitive" $ do
            describe "eq" $ do
                it "equal" $
                    executeJSONShorthand (eq :: Python (Text, Text) Bool) ("a", "a") `shouldReturn` True
                it "not equal" $
                    executeJSONShorthand (eq :: Python (Text, Text) Bool) ("a", "b") `shouldReturn` False
            it "reverses string" $
                executeJSONShorthand (reverseString :: Python Text Text) "abc" `shouldReturn` "cba"
        describe "primitiveconsole" $ pure ()
        describe "primitive extra" $ do
            it "converts int to string" $
                executeJSONShorthand (intToString :: Python Int Text) 1 `shouldReturn` "1"
            it "concats string" $
                executeJSONShorthand (concatString :: Python (Text, Text) Text) ("a", "b") `shouldReturn` "ab"
            it "returns const string" $ do
                executeJSONShorthand (constString "a" :: Python () Text) () `shouldReturn` "a"
        describe "numeric" $ do
            it "returns const int" $ do
                executeJSONShorthand (num 1 :: Python () Int) () `shouldReturn` 1
            it "negates" $ do
                executeJSONShorthand (negate' :: Python Int Int) 1 `shouldReturn` (-1)
            it "adds" $ do
                executeJSONShorthand (add :: Python (Int, Int) Int) (1, 2) `shouldReturn` 3
            it "mults" $ do
                executeJSONShorthand (mult :: Python (Int, Int) Int) (2, 3) `shouldReturn` 6
            it "divs" $ do
                executeJSONShorthand (div' :: Python (Int, Int) Int) (4, 2) `shouldReturn` 2
            it "mods" $ do
                executeJSONShorthand (mod' :: Python (Int, Int) Int) (5, 2) `shouldReturn` 1
