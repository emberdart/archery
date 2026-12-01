{-# LANGUAGE OverloadedStrings #-}

module Data.Function.GreetSpec (spec) where

import Control.Category.Execute.Haskell.Imports
import Control.Category.Execute.Haskell.Longhand
import Control.Category.Execute.Haskell.Shorthand
import Control.Category.Execute.JSON.Imports
import Control.Category.Execute.JSON.Longhand
import Control.Category.Execute.JSON.Shorthand
import Data.Aeson
import Data.Code.Haskell
import Data.Code.JS
import Data.Code.PHP
import Data.Code.Python
import Data.Code.TS
import Data.Function.CollatzStep
import Data.Function.Free.Abstract
import Data.Function.Greet
import Data.Function.IsPalindrome
import Data.Function.ReverseInput
import Data.Person
import Data.Prims
import Data.Text                                  (Text)
import Test.Hspec                                 hiding (runIO)
import Test.Hspec.QuickCheck
import Test.QuickCheck
import Test.QuickCheck.Monadic

myPerson ∷ Person
myPerson = Person "Ember" 32

myTuple ∷ (Text, Int)
myTuple = ("Ember", 32)

spec ∷ Spec
spec = do
    -- describe "greetData" $ do
    --     describe "HS" $ do
    --         it "is correct" $
    --             executeGHCi (greetData :: HS Person String) myPerson `shouldReturn` greetData myPerson
    --         it "is correct" $
    --             executeGHCi (greetData :: HS Person String) myPerson `shouldReturn` greetData myPerson
    --     describe "JS" $ do
    --         it "is correct" $ do
    --             executeJSON (greetData :: JS Person String) myPerson `shouldReturn` greetData myPerson
    --     describe "PHP" $ do
    --         it "is correct" $ do
    --             executeJSON (greetData :: PHP Person String) myPerson `shouldReturn` greetData myPerson
    --     describe "Python" $ do
    --         it "is correct" $ do
    --             executeJSON (greetData :: Python Person String) myPerson `shouldReturn` greetData myPerson
    describe "greetTuple" $ do
        describe "HS" $ do
            describe "GHCi" $ do
                describe "with Longhand" $ do
                    it "is correct" $ do
                        executeGHCiLonghand (greetTuple :: HS (Text, Int) Text) myTuple `shouldReturn` greetTuple myTuple
                xdescribe "with imports" $ do
                    it "is correct" $ do
                        executeGHCiImports (greetTuple :: HS (Text, Int) Text) myTuple `shouldReturn` greetTuple myTuple
                describe "with shorthand" $ do
                    it "is correct" $ do
                        executeGHCiShorthand (greetTuple :: HS (Text, Int) Text) myTuple `shouldReturn` greetTuple myTuple
            -- TODO bad control characters
            -- xdescribe "JSON" $ do
            --     describe "with Longhand" $ do
            --         it "is correct" $ do
            --             executeJSONLonghand (greetTuple :: HS (Text, Int) Text) myTuple `shouldReturn` greetTuple myTuple
            --     xdescribe "with imports" $ do
            --         it "is correct" $ do
            --             executeJSONImports (greetTuple :: HS (Text, Int) Text) myTuple `shouldReturn` greetTuple myTuple
            --     describe "with shorthand" $ do
            --         it "is correct" $ do
            --             executeJSONShorthand (greetTuple :: HS (Text, Int) Text) myTuple `shouldReturn` greetTuple myTuple
        describe "JS" $ do
            describe "JSON" $ do
                describe "with Longhand" $ do
                    it "is correct" $ do
                        executeJSONLonghand (greetTuple :: JS (Text, Int) Text) myTuple `shouldReturn` greetTuple myTuple
                xdescribe "with imports" $ do
                    it "is correct" $ do
                        executeJSONImports (greetTuple :: JS (Text, Int) Text) myTuple `shouldReturn` greetTuple myTuple
                describe "with shorthand" $ do
                    it "is correct" $ do
                        executeJSONShorthand (greetTuple :: JS (Text, Int) Text) myTuple `shouldReturn` greetTuple myTuple
        describe "PHP" $ do
            describe "JSON" $ do
                describe "with Longhand" $ do
                    it "is correct" $ do
                        executeJSONLonghand (greetTuple :: PHP (Text, Int) Text) myTuple `shouldReturn` greetTuple myTuple
                xdescribe "with imports" $ do
                    it "is correct" $ do
                        executeJSONImports (greetTuple :: PHP (Text, Int) Text) myTuple `shouldReturn` greetTuple myTuple
                describe "with shorthand" $ do
                    it "is correct" $ do
                        executeJSONShorthand (greetTuple :: PHP (Text, Int) Text) myTuple `shouldReturn` greetTuple myTuple
        describe "Python" $ do
            describe "JSON" $ do
                describe "with Longhand" $ do
                    it "is correct" $ do
                        executeJSONLonghand (greetTuple :: Python (Text, Int) Text) myTuple `shouldReturn` greetTuple myTuple
                xdescribe "with imports" $ do
                    it "is correct" $ do
                        executeJSONImports (greetTuple :: Python (Text, Int) Text) myTuple `shouldReturn` greetTuple myTuple
                describe "with shorthand" $ do
                    it "is correct" $ do
                        executeJSONShorthand (greetTuple :: Python (Text, Int) Text) myTuple `shouldReturn` greetTuple myTuple
        describe "TS" $ do
            describe "JSON" $ do
                describe "with Longhand" $ do
                    it "is correct" $ do
                        executeJSONLonghand (greetTuple :: TS (Text, Int) Text) myTuple `shouldReturn` greetTuple myTuple
                xdescribe "with imports" $ do
                    it "is correct" $ do
                        executeJSONImports (greetTuple :: TS (Text, Int) Text) myTuple `shouldReturn` greetTuple myTuple
                describe "with shorthand" $ do
                    it "is correct" $ do
                        executeJSONShorthand (greetTuple :: TS (Text, Int) Text) myTuple `shouldReturn` greetTuple myTuple