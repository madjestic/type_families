{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeFamilies #-}

module Main where

data Number = One | Two | Three | Four
  deriving Show

data NumberRep ( n :: Number) where
  NOne   :: NumberRep 'One
  NTwo   :: NumberRep 'Two
  NThree :: NumberRep 'Three
  NFour  :: NumberRep 'Four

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
-- The error in a proof is a compile-time error.
-- The fact that it compiles is what checks if the proof is correct.
-- The proof logic by reflectivity is also sound.

main :: IO ()
main = do
  putStrLn $ "It compiles, therefore it's correct."
