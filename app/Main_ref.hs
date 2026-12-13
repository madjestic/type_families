{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeFamilies #-}

module Main where

import Data.Kind

type S :: (Type -> Type) -> Type
data S k = MkS (k Bool) (k Integer)

type Pair :: Type -> Type
type Pair a = (a, a)

-- The value-level numbers (also promoted to the kind level by DataKinds)
data Number = One | Two | Three | Four
  deriving (Eq, Show)

-- * 1. Value-level addition (the old-fashioned way) ---------------------------

(<+>) :: Number -> Number -> Number
One   <+> One   = Two
One   <+> Two   = Three
One   <+> Three = Four
Two   <+> One   = Three
Two   <+> Two   = Four
Three <+> One   = Four
-- (anything else is "overflow", omitted for brevity)

-- * 2. The SAME addition, but at the type level -------------------------------
--
-- `Plus` is declared with a standalone kind signature.  It takes two *types* of
-- kind `Number` (i.e. promoted constructors like 'Two) and returns a type of
-- kind `Number`.  Each equation is a compile-time rewrite rule.
type Plus :: Number -> Number -> Number
type family Plus a b where
  Plus 'One   'One   = 'Two
  Plus 'One   'Two   = 'Three
  Plus 'One   'Three = 'Four
  Plus 'Two   'One   = 'Three
  Plus 'Two   'Two   = 'Four
  Plus 'Three 'One   = 'Four

-- * 3. Proving 2 + 2 = 4 at compile time --------------------------------------
--
-- A type equality proof.  `Refl` says: "the two types on the two sides of ~
-- are the SAME type".  Write `Refl` and GHC will only accept it if the left
-- and right sides really are equal.  Here `Plus 'Two 'Two` reduces to `'Four`,
-- so `Plus 'Two 'Two ~ 'Four` holds, and `refl` type-checks.
--
-- If you change 'Four to 'Three, the line FAILS to compile: GHC tells you
-- `'Four ~ 'Three` is impossible.  That is the proof.
data a :~: b where
  Refl :: a :~: a

twoPlusTwoIsFour :: Plus 'Two 'Two :~: 'Four
twoPlusTwoIsFour = Refl

-- * 4. A runtime witness, built from the type-level result --------------------
--
-- `NumberRep` is a singleton: one value per promoted constructor.  Because
-- `Plus 'Two 'Two` *reduces* to `'Four`, this witness is a `NumberRep 'Four`,
-- and we can read the 4 back out as a value.
data NumberRep (n :: Number) where
  NOne   :: NumberRep 'One
  NTwo   :: NumberRep 'Two
  NThree :: NumberRep 'Three
  NFour  :: NumberRep 'Four

toNumber :: NumberRep n -> Number
toNumber NOne   = One
toNumber NTwo   = Two
toNumber NThree = Three
toNumber NFour  = Four

-- `Plus 'Two 'Two` normalizes to `'Four`, so `NFour` inhabits this type.
twoPlusTwo :: NumberRep (Plus 'Two 'Two)
twoPlusTwo = NFour

main :: IO ()
main = do
  -- value level, still works
  print (Two <+> Two)                         -- Four
  -- type level: the proof IS the point (nothing run here)
  print (toNumber (twoPlusTwo :: NumberRep (Plus 'Two 'Two)))  -- Four
  -- a bigger sanity check, still fully at compile time
  print (toNumber (NFour :: NumberRep (Plus 'Two (Plus 'One 'One))))  -- Four
