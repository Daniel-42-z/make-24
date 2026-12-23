module Main where

import CalcSequence (CalcSequence, PrettyRational (PrettyRational), allExprs, calc)
import Data.Set (Set)
import Data.Set qualified as Set
import Text.Read (readMaybe)

make24 :: [Int] -> Set (CalcSequence PrettyRational)
make24 = Set.fromList . filter ((== Just 24) . calc) . allExprs . map (PrettyRational . fromIntegral)

main :: IO ()
main = do
  putStrLn "Enter numbers:"
  input <- getLine
  let maybeNums = mapM readMaybe $ words input :: Maybe [Int]
  case maybeNums of
    Nothing -> do
      putStrLn "Parse Failed"
      main
    Just nums -> mapM_ print $ make24 nums
