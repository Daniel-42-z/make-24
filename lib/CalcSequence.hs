module CalcSequence (CalcSequence (..), allExprs, calc, PrettyRational (..)) where

import Data.Containers.ListUtils (nubOrd)
import Data.Ratio (denominator, numerator)

data Op = Add | Sub | Mul | Div deriving (Bounded, Eq, Ord, Enum)

instance Show Op where
  show f = case f of
    Add -> "+"
    Sub -> "-"
    Mul -> "×"
    Div -> "/"

data CalcSequence a
  = Val a
  | Binary (CalcSequence a) Op (CalcSequence a)
  deriving (Eq, Ord)

instance (Show a) => Show (CalcSequence a) where
  show s = case s of
    Val x -> show x
    Binary x f y -> '(' : show x ++ ' ' : show f ++ ' ' : show y ++ ")"

liftPure :: (a -> a -> a) -> (a -> a -> Maybe a)
liftPure f x y = Just $ f x y

eval :: (Fractional a, Eq a) => Op -> (a -> a -> Maybe a)
eval f = case f of
  Add -> liftPure (+)
  Sub -> liftPure (-)
  Mul -> liftPure (*)
  Div -> \x y -> if y == 0 then Nothing else Just $ x / y

comm :: Op -> Bool
comm f = case f of
  Add -> True
  Mul -> True
  _ -> False

calc :: (Fractional a, Eq a) => CalcSequence a -> Maybe a
calc s = case s of
  Val x -> Just x
  Binary x f y -> do
    xVal <- calc x
    yVal <- calc y
    eval f xVal yVal

allExprsFrom2 :: (Fractional a) => CalcSequence a -> CalcSequence a -> [CalcSequence a]
allExprsFrom2 a b = do
  op <- [minBound .. maxBound]
  if comm op then [Binary a op b] else [Binary a op b, Binary b op a]

allExprs :: (Fractional a, Eq a, Ord a) => [a] -> [CalcSequence a]
allExprs xs = case xs of
  [] -> []
  [x] -> [Val x]
  _ -> do
    x <- nubOrd xs
    let remaining = remove x xs
    y <- allExprs remaining
    allExprsFrom2 (Val x) y
   where
    remove x l = case l of
      [] -> []
      y : ys -> if x == y then ys else y : remove x ys

newtype PrettyRational = PrettyRational {getRational :: Rational} deriving (Eq, Ord, Num, Fractional, Read)

instance Show PrettyRational where
  show (PrettyRational r)
    | denominator r == 1 = show (numerator r)
    | otherwise = show r
