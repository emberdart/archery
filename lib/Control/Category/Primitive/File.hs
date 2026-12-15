{-# LANGUAGE Unsafe #-}
{-# OPTIONS_GHC -Wno-unsafe -Wno-safe #-}

module Control.Category.Primitive.File (PrimitiveFile(..)) where

import Control.Arrow          (Kleisli (..))
import Control.Monad.IO.Class
import Data.ByteString.Char8 (ByteString)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import System.OsPath qualified as OS
import System.OsPath.Types
import System.File.OsPath qualified as OSP

class PrimitiveFile cat where
    readFile' :: cat OsPath ByteString
    writeFile' :: cat (OsPath, ByteString) ()
    textToFilename :: cat Text OsPath
    fileToText :: cat ByteString Text
    textToFile :: cat Text ByteString

instance (MonadIO m) ⇒ PrimitiveFile (Kleisli m) where
    readFile' = Kleisli $ liftIO . OSP.readFile'
    writeFile' = Kleisli $ liftIO . uncurry OSP.writeFile'
    textToFilename = Kleisli $ liftIO . pure . OS.unsafeEncodeUtf . T.unpack
    fileToText = Kleisli $ liftIO . pure . TE.decodeUtf8
    textToFile = Kleisli $ liftIO . pure . TE.encodeUtf8