module Main (main) where

import Utils
import Day

import Y2024.Day17

{-
Apparently, stack ghci doesn't care about ghc-options and will just add -Wall after
my flags, so to disable warnings in interactive sessions you have to pass the flags
to stack ghci explicitly with --ghci-options. Run "make ghci" to disable the following:

-Wunused-imports
-Wunused-top-binds
-Wmissing-export-lists
-Wmissing-signatures
-Wmissing-methods
-Wcompat-unqualified-imports
-Wunused-matches
-Wunused-local-binds
-Wincomplete-patterns
-Wincomplete-uni-patterns
-Wtype-defaults
-Wx-partial
-}

year :: Int
year = 2024


inputFile :: Int -> String
inputFile day = "inputs/" ++ (show year) ++ "/" ++ (show day) ++ ".txt"

solveX :: Day a b -> IO (a,b)
solveX (Day day sol) = fmap (sol . lines) $ readFile (inputFile day)

solve :: (Show a, Show b) => Day a b -> Int -> IO ()
solve day n = solveX day >>= putStrLn . select n
    where select 1 = show . fst
          select 2 = show . snd --TODO: allow types Show a => IO a


simulate2 :: (Show b) => Day a (IO b) -> IO ()
simulate2 (Day day sol) = do
    input <- readFile $ inputFile day
    ans <- snd $ sol $ lines input
    print ans


main :: IO ()
main = putStrLn "I don't have a main yet... I should probably work on that"
