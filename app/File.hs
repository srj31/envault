{-# LANGUAGE OverloadedStrings #-}

module File
  ( parseEnvExample,
    generateEnv,
    generateEnvString,
  )
where

import Data.Maybe (fromMaybe)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C8
import qualified Data.Map.Strict as M
import System.Directory (doesFileExist)

data EnvLine
  = EnvComment String
  | EnvBlank
  | EnvVar String (Maybe String)
  deriving (Show, Eq)

parseLine :: B.ByteString -> EnvLine
parseLine line
  | B.null trimmed = EnvBlank
  | C8.pack "#" `B.isPrefixOf` trimmed = EnvComment (C8.unpack trimmed)
  | otherwise =
      case C8.break (== '=') trimmed of
        (k, rest)
          | B.null rest -> EnvVar (C8.unpack $ C8.strip k) Nothing
          | otherwise ->
              let v = C8.strip $ B.drop 1 rest
               in EnvVar (C8.unpack $ C8.strip k) (Just (C8.unpack v))
  where
    trimmed = C8.strip line

parseEnvExample :: B.ByteString -> [EnvLine]
parseEnvExample = map parseLine . C8.lines

renderLine :: EnvLine -> M.Map String String -> [(String, String)] -> Maybe B.ByteString
renderLine (EnvComment c) _ _ = Just (C8.pack c)
renderLine EnvBlank _ _ = Just ""
renderLine (EnvVar name _) mapping vaultVars =
  case M.lookup name mapping of
    Nothing -> Just (C8.pack name <> "=")
    Just vaultName ->
      case lookup vaultName vaultVars of
        Nothing -> Just (C8.pack name <> "=")
        Just value -> Just (C8.pack name <> "=" <> C8.pack value)

generateEnvContent :: [EnvLine] -> M.Map String String -> [(String, String)] -> B.ByteString
generateEnvContent envLines mapping vaultVars =
  B.intercalate (C8.pack "\n") $
    [ fromMaybe (C8.pack "") (renderLine line mapping vaultVars)
      | line <- envLines
    ]

generateEnvString ::
  FilePath ->
  M.Map String String ->
  [(String, String)] ->
  IO (Either String String)
generateEnvString examplePath mapping vaultVars = do
  exists <- doesFileExist examplePath
  if not exists
    then return (Left "No .env.example found")
    else do
      exampleContent <- B.readFile examplePath
      let envLines = parseEnvExample exampleContent
      let content = generateEnvContent envLines mapping vaultVars
      return (Right (C8.unpack content))

generateEnv ::
  FilePath ->
  FilePath ->
  M.Map String String ->
  [(String, String)] ->
  IO ()
generateEnv examplePath outPath mapping vaultVars = do
  exampleContent <- B.readFile examplePath
  let envLines = parseEnvExample exampleContent
  let content = generateEnvContent envLines mapping vaultVars
  B.writeFile outPath content