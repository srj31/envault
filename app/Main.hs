module Main where

import System.Exit (exitFailure)
import Tui (runTui)
import Vault (defaultVaultPath, loadVault)

main :: IO ()
main = do
  path <- defaultVaultPath
  result <- loadVault path
  case result of
    Left err -> do
      putStrLn ("Failed to load vault: " ++ err)
      exitFailure
    Right vars -> runTui path vars
