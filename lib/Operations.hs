module Operations (baseOps) where

import CalcSequence (Op (..))

liftPure :: (a -> a -> a) -> (a -> a -> Maybe a)
liftPure f x y = Just $ f x y

baseOps :: (Eq a, Ord a, Num a, Fractional a) => [Op a]
baseOps =
  [ Op (liftPure (+)) True "+"
  , Op (liftPure (-)) False "-"
  , Op (liftPure (*)) True "×"
  , Op safeDivide False "/"
  ]
 where
  safeDivide x y = if y == 0 then Nothing else Just $ x / y
