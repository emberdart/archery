{-# LANGUAGE OverloadedLists   #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE Unsafe            #-}
{-# OPTIONS_GHC -Wno-unsafe #-}

module Data.Prims (Prims(..)) where

import Control.Category.Interpret
import Control.Category.Primitive.Bool
import Control.Category.Primitive.Extra
import Control.Category.Primitive.Text
import Data.Aeson
import Data.Function.Free.Abstract
import Data.Text                          (Text)

data Prims a b where
    ReverseString :: Prims Text Text
    Equal :: Eq a => Prims (a, a) Bool
    IntToString :: Prims Int Text
    ConcatString :: Prims (Text, Text) Text
    ConstString :: Text -> Prims a Text

deriving instance Eq (Prims a b)
deriving instance Show (Prims a b)

instance ToJSON (Prims a b) where
    toJSON IntToString     = String "IntToString"
    toJSON ConcatString    = String "ConcatString"
    toJSON (ConstString s) = Array [ String "ConstString", String s ]
    toJSON Equal           = String "Equal"
    toJSON ReverseString   = String "ReverseString"

instance FromJSON (Prims Text Text) where
    parseJSON (String "ReverseString") = pure ReverseString
    parseJSON _ = fail "TypeError: expecting String -> String"

instance Eq a ⇒ FromJSON (Prims (a, a) Bool) where
    parseJSON (String "Equal") = pure Equal
    parseJSON _                = fail "TypeError: expecting (a, a) -> Bool"

instance FromJSON (Prims Int Text) where
    parseJSON (String "IntToString") = pure IntToString
    parseJSON _                      = fail "TypeError: expecting Int -> String"

instance FromJSON (Prims (Text, Text) Text) where
    parseJSON (String "ConcatString") = pure ConcatString
    parseJSON _ = fail "TypeError: expecting (String, String) -> String"

instance FromJSON (Prims () Text) where
    parseJSON (Array [ String "ConstString", String s ] ) = pure $ ConstString s
    parseJSON _ = fail "TypeError: expecting ConstString"

instance PrimitiveBool (FreeFunc Prims) where
    eq = Lift Equal

instance PrimitiveText (FreeFunc Prims) where
    reverseText = Lift ReverseString

instance PrimitiveExtra (FreeFunc Prims) where
    intToString = Lift IntToString
    concatText = Lift ConcatString
    constText s = Lift (ConstString s)

instance (PrimitiveBool cat, PrimitiveText cat, PrimitiveExtra cat) ⇒ Interpret Prims cat where
    interpret Equal           = eq
    interpret ReverseString   = reverseText
    interpret IntToString     = intToString
    interpret ConcatString    = concatText
    interpret (ConstString s) = constText s
