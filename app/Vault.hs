{-# LANGUAGE OverloadedStrings #-}

module Vault
  ( loadVault,
    saveVault,
    defaultVaultPath,
  )
where

import Data.Word (Word8)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C8
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.Environment (getEnv)
import System.FilePath (takeDirectory)

recordSep :: Word8
recordSep = 0x1E

serializeVars :: [(String, String)] -> B.ByteString
serializeVars vars =
  B.intercalate (B.singleton recordSep) $
    [ C8.pack k <> "=" <> C8.pack v
      | (k, v) <- vars
    ]

deserializeVars :: B.ByteString -> [(String, String)]
deserializeVars bs =
  let chunks = B.split recordSep bs
      nonEmpty = filter (not . B.null) chunks
  in map parsePair nonEmpty
  where
    parsePair chunk =
      case C8.break (== '=') chunk of
        (k, rest)
          | B.null rest -> (C8.unpack k, "")
          | otherwise -> (C8.unpack k, C8.unpack $ B.tail rest)

defaultVaultPath :: IO FilePath
defaultVaultPath = do
  home <- getEnv "HOME"
  return $ home ++ "/.config/envault/vault"

loadVault :: FilePath -> IO (Either String [(String, String)])
loadVault path = do
  exists <- doesFileExist path
  if not exists
    then return (Right [])
    else do
      payload <- B.readFile path
      return (Right (deserializeVars payload))

saveVault :: FilePath -> [(String, String)] -> IO (Either String ())
saveVault path vars = do
  createDirectoryIfMissing True (takeDirectory path)
  Right () <$ B.writeFile path (serializeVars vars)

