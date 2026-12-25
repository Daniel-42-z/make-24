module Main where

import CalcSequence (CalcSequence, DisplayOrder (..), Op, PrettyRational (..), allExprs, calc, display)
import Data.Char (toLower)
import Data.Set (Set)
import Data.Set qualified as Set
import Operations
import Text.Read (readMaybe)

make24 :: [Op PrettyRational] -> [Int] -> Set (CalcSequence PrettyRational)
make24 ops = Set.fromList . filter ((== Just 24) . calc) . allExprs ops . map (PrettyRational . fromIntegral)

parseOrder :: String -> DisplayOrder
parseOrder s = case map toLower s of
  "prefix" -> Prefix
  "suffix" -> Suffix
  _ -> Infix

askUntilSuccess :: (String -> Maybe a) -> String -> String -> IO a
askUntilSuccess parse askMsg parseFailMsg = go
 where
  go = do
    putStrLn askMsg
    input <- getLine
    case parse input of
      Just x -> return x
      Nothing -> do
        putStrLn parseFailMsg
        go

main :: IO ()
main = do
  nums <- askUntilSuccess (mapM readMaybe . words) "Enter numbers separated by spaces: " "Parse failed, try again" :: IO [Int]
  putStrLn "Enter display order (prefix/suffix/infix, defaults to infix): "
  displayOrder <- parseOrder <$> getLine
  mapM_ (putStrLn . display displayOrder) $ make24 baseOps nums
