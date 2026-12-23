module Main (main) where

import CalcSequence (PrettyRational (PrettyRational), allExprs, calc)

main :: IO ()
main = do
  putStrLn "Enter 4 integers"
  input <- getLine
  let nums = map read $ words input :: [Int]
      numsRational = map (PrettyRational . fromIntegral) nums
      result = allExprs numsRational
  mapM_ print $ filter ((== Just 24) . calc) result
