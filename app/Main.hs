{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import System.Environment (getArgs)
import System.Exit (ExitCode (ExitFailure), exitWith)
import System.IO (stderr)

import Mivnixl.Driver (buildFile, checkFile)

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["check", f] -> report Nothing =<< checkFile f
    ["build", f] -> buildTo f "generated/plugins.lua"
    ["build", f, "--out", o] -> buildTo f o
    _ -> usage

buildTo :: FilePath -> FilePath -> IO ()
buildTo src out = report (Just out) =<< buildFile src out

report :: Maybe FilePath -> Either T.Text () -> IO ()
report output r = case r of
  Left e -> do
    TIO.hPutStrLn stderr ("error: " <> e)
    exitWith (ExitFailure 1)
  Right () -> maybe (pure ()) (\o -> TIO.putStrLn ("wrote " <> T.pack o)) output

usage :: IO ()
usage = do
  TIO.putStrLn "usage:"
  TIO.putStrLn "  mivnixl check <file.mnx>            type-check only"
  TIO.putStrLn "  mivnixl build <file.mnx> [--out P]  generate Lua"
  exitWith (ExitFailure 2)
