{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeFamilies #-}

module Main where

import Data.Kind

type S :: (Type -> Type) -> Type
data S k = MkS (k Bool) (k Integer)

type Pair :: Type -> Type
type Pair a = (a, a)

data Number = One | Two | Three | Four
  deriving Show

data NumberRep ( n :: Number) where
  NOne   :: NumberRep 'One
  NTwo   :: NumberRep 'Two
  NThree :: NumberRep 'Three
  NFour  :: NumberRep 'Four

toNumber :: NumberRep n -> Number
toNumber NOne   = One
toNumber NTwo   = Two
toNumber NThree = Three
toNumber NFour  = Four  

type Add :: Number -> Number -> Number
type family Add a b where
  Add 'One 'One = 'Two
  Add 'One 'Two = 'Three
  Add 'Two 'One = 'Three
  Add 'Three 'One = 'Four
  Add 'One 'Three = 'Four
  Add 'Two 'Two   = 'Four

-- | ---------------------------------------------------------------------
-- A proof by reflectivity
--------------------------------------------------------------------------
data a :~: b where
  Refl :: a :~: a

twoPlusTwoIsFour :: Add 'Two 'Two :~: 'Four  
twoPlusTwoIsFour = Refl
-- | ---------------------------------------------------------------------

data Expr a where
  Id  :: Number -> Expr Number
  Add :: Expr Number -> Expr Number -> Expr Number

eval :: Expr a -> a
eval (Id n)      = n
eval (Add e1 e2) = eval e1 <+> eval e2
-- | ---------------------------------------------------------------------

(<+>) :: Number -> Number -> Number
One   <+> One   = Two
One   <+> Two   = Three
Two   <+> One   = Three
Three <+> One   = Four
One   <+> Three = Four  
Two   <+> Two   = Four
  
twoPlusTwo :: NumberRep (Add 'Two 'Two)
twoPlusTwo = NFour

main :: IO ()
main = do
  -- value level, still works
  print (Two <+> Two)                         -- Four
  -- type level: the proof IS the point (nothing run here)
  print (toNumber (twoPlusTwo :: NumberRep (Add 'Two 'Two)))  -- Four
  -- a bigger sanity check, still fully at compile time
  print (toNumber (NFour :: NumberRep (Add 'Two 'Two)))  -- Four
