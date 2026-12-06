{-# LANGUAGE Safe #-}

module Control.Category.Primitive.Console (PrimitiveConsole(..)) where

import Control.Arrow          (Kleisli (..))
import Control.Monad.IO.Class
import Data.Text              (Text)
import Data.Text.IO           qualified as TIO

class PrimitiveConsole cat where
    outputText :: cat Text ()
    inputText :: cat () Text

instance MonadIO m ⇒ PrimitiveConsole (Kleisli m) where
    outputText = Kleisli (liftIO . TIO.putStrLn)
    inputText = Kleisli (const . liftIO $ TIO.getLine)
