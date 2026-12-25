module CalcSequence (CalcSequence (..), allExprs, display, calc, PrettyRational (..), Op (..), DisplayOrder (..)) where

import Data.Containers.ListUtils (nubOrd)
import Data.Function (on)
import Data.Ratio (denominator, numerator)

data Op a = Op
  { func :: a -> a -> Maybe a
  , commutative :: Bool
  , symbol :: String
  }

instance Show (Op a) where
  show = symbol

instance Eq (Op a) where
  (==) = (==) `on` symbol

instance Ord (Op a) where
  compare = compare `on` symbol

data CalcSequence a
  = Val a
  | Binary (CalcSequence a) (Op a) (CalcSequence a)
  deriving (Eq, Ord)

data DisplayOrder = Prefix | Infix | Suffix deriving (Eq, Read)

display :: (Show a) => DisplayOrder -> CalcSequence a -> String
display displayStyle s = case s of
  Val x -> show x
  Binary x f y -> case displayStyle of
    Prefix -> unwords [show f, display Prefix x, display Prefix y]
    Suffix -> unwords [display Suffix x, display Suffix y, show f]
    Infix -> '(' : display Infix x ++ ' ' : show f ++ ' ' : display Infix y ++ ")"

calc :: (Fractional a, Eq a) => CalcSequence a -> Maybe a
calc s = case s of
  Val x -> Just x
  Binary x f y -> do
    xVal <- calc x
    yVal <- calc y
    func f xVal yVal

allExprsFrom2 :: (Fractional a) => [Op a] -> CalcSequence a -> CalcSequence a -> [CalcSequence a]
allExprsFrom2 ops a b = do
  op <- ops
  if commutative op then [Binary a op b] else [Binary a op b, Binary b op a]

allExprs :: (Fractional a, Eq a, Ord a) => [Op a] -> [a] -> [CalcSequence a]
allExprs ops xs = case xs of
  [] -> []
  [x] -> [Val x]
  _ -> do
    x <- nubOrd xs
    let remaining = remove x xs
    y <- allExprs ops remaining
    allExprsFrom2 ops (Val x) y
   where
    remove x l = case l of
      [] -> []
      y : ys -> if x == y then ys else y : remove x ys

newtype PrettyRational = PrettyRational {getRational :: Rational} deriving (Eq, Ord, Num, Fractional, Read)

instance Show PrettyRational where
  show (PrettyRational r)
    | denominator r == 1 = show (numerator r)
    | otherwise = show r
