{-# LANGUAGE CPP #-}
{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
{-# LANGUAGE Trustworthy #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE RoleAnnotations #-}

module Utils
    ( roundTo
    , i2d
    , decimalLayout
    , roundLayout
    , showLayoutDigits
    , maxExpt
    , magnitude
    , intMagnitude
    , negativeIntMagnitude
    , positiveMagnitude
    , toIntegerPositiveExponent
    , timesIntMaybe
    , IntSign(..)
    , IntWithSign
    , IntSignView(..)
    , intSign
    , fromIntWithSign
    , IntegerWithSign
    , IntegerClass(..)
    , classifyIntegerWithSign
    , fromIntegerWithSign
    , toIntegerWithSign
    ) where

#include "MachDeps.h"

import GHC.Base (Int(I#), Char(C#), chr#, ord#, (+#))
#if MIN_VERSION_base(4,16,0)
import GHC.Base (timesInt2#)
#else
import GHC.Base (mulIntMayOflo#, (*#))
#endif

import qualified Data.Primitive.Array as Primitive
import Data.Primitive.PrimArray (PrimArray, indexPrimArray, primArrayFromList)
import           Control.Monad.ST             (runST)
import           Data.Coerce                  (coerce)
import GHC.Integer.Compat (IntRange(..), classifyInteger)

import           Data.Bits                    (unsafeShiftR)
import           Data.Char                    (ord)

roundTo :: Int -> [Int] -> (Int, [Int])
roundTo d is =
  case f d True is of
    x@(0,_) -> x
    (1,xs)  -> (1, 1:xs)
    _       -> error "roundTo: bad Value"
 where
  base = 10

  b2 = base `quot` 2

  f n _ []     = (0, replicate n 0)
  f 0 e (x:xs) | x == b2 && e && all (== 0) xs = (0, [])   -- Round to even when at exactly half the base
               | otherwise = (if x >= b2 then 1 else 0, [])
  f n _ (i:xs)
     | i' == base = (1,0:ds)
     | otherwise  = (0,i':ds)
      where
       (c,ds) = f (n-1) (even i) xs
       i'     = c + i

-- | Unsafe conversion for decimal digits.
{-# INLINE i2d #-}
i2d :: Int -> Char
i2d (I# i#) = C# (chr# (ord# '0'# +# i# ))

----------------------------------------------------------------------
-- Laying out digits for printing
----------------------------------------------------------------------

-- | How to print a positive number @c * 10^e@ in exponent notation, given
-- its normalized coefficient and exponent: its digits @ds@, how many of them
-- go before the decimal point @p@, and the exponent @pe@ to print. The number
-- is the digits with the point after the first @p@ of them, times @10^pe@.
--
-- Usually @p@ is @1@, as in @1.5e3@, so @pe = e + length ds - 1@. That
-- doesn't fit in an 'Int' when @e@ is near 'maxBound', so then @pe@ is
-- 'maxBound' and more digits go before the point, as in
-- @15.0e9223372036854775807@. And parsers read the exponent's digits into an
-- 'Int' before negating them, so they can't read
-- @e-9223372036854775808@: for @1e(minBound)@ @p@ is @0@, and it prints as
-- @0.1e-9223372036854775807@. So @minBound < pe <= maxBound@.
--
-- Zero is @([0], 1, -1)@, so that its exponent in 'toDecimalDigits' terms,
-- @pe + 1@, is @0@.
decimalLayout :: Integer -> Int -> ([Int], Int, Int)
decimalLayout 0 _ = ([0], 1, -1)
decimalLayout c e
    -- n >= 1, so maxBound - (n - 1) doesn't overflow. Here
    -- 0 <= maxBound - e < n - 1, so 2 <= p <= n.
  | e > maxBound - (n - 1) = (ds, n - (maxBound - e), maxBound)
  | n == 1, e == minBound  = (ds, 0, minBound + 1)
  | otherwise              = (ds, 1, e + (n - 1))
  where
    -- show for Integer is faster than repeated quotRem _ 10
    ds = map (\d -> ord d - ord '0') (show c)
    n = length ds
{-# INLINE decimalLayout #-}

-- | Round a 'decimalLayout' to its first @n@ digits. When rounding carries
-- into a new leading digit, the exponent goes up by one and the last digit is
-- dropped, or, if the exponent is already 'maxBound', one more digit goes
-- before the point, so that the exponent still fits in an 'Int'.
roundLayout :: Int -> ([Int], Int, Int) -> ([Int], Int, Int)
roundLayout n (is, p, pe) = case roundTo n is of
    (0, is') -> (is', p, pe)
    (_, is')
      | pe < maxBound -> (init is', p, pe + 1)
      | otherwise     -> (is', p + 1, pe)

-- | The digits of a 'decimalLayout' with the decimal point after the first
-- @p@ of them, and a @0@ on a side of the point that has no digits.
showLayoutDigits :: [Int] -> Int -> String
showLayoutDigits is 1 = case map i2d is of
    -- The usual layout, built without splitting the digits.
    d : ds -> d : '.' : orZero ds
    []     -> "0.0"
showLayoutDigits is p = case splitAt p (map i2d is) of
    (before, after) -> orZero before ++ '.' : orZero after
{-# INLINE showLayoutDigits #-}

orZero :: String -> String
orZero "" = "0"
orZero ds = ds

----------------------------------------------------------------------
-- Exponentiation with a cache for the most common numbers.
----------------------------------------------------------------------

-- | The same limit as in GHC.Float.
maxExpt :: Int
maxExpt = 324

expts10 :: Primitive.Array Integer
expts10 = runST $ do
    ma <- Primitive.newArray maxExpt uninitialised
    Primitive.writeArray ma 0  1
    Primitive.writeArray ma 1 10
    let go !ix
          | ix == maxExpt = Primitive.unsafeFreezeArray ma
          | otherwise = do
              Primitive.writeArray ma  ix        xx
              Primitive.writeArray ma (ix+1) (10*xx)
              go (ix+2)
          where
            xx = x * x
            x  = Primitive.indexArray expts10 half
            !half = ix `unsafeShiftR` 1
    go 2

uninitialised :: error
uninitialised = error "Data.Scientific: uninitialised element"

-- | @magnitude e == 10 ^ e@
magnitude :: Num a => Int -> a
magnitude e | e < 0       = error "magnitude: with negative argument"
            | e < maxExpt = cachedPow10 e
            | otherwise   = cachedPow10 hi * 10 ^ (e - hi)
    where
      cachedPow10 = fromInteger . Primitive.indexArray expts10

      hi = maxExpt - 1

----------------------------------------------------------------------
-- Fast scaling of 'Int' coefficients.
----------------------------------------------------------------------

#if WORD_SIZE_IN_BITS != 32 && WORD_SIZE_IN_BITS != 64
#error "Utils: intMagnitude only supports platforms with a 32 or 64 bit word size (WORD_SIZE_IN_BITS)"
#endif

-- | The largest @k@ such that @10^k@ fits in an 'Int'.
maxIntExponent :: Int
#if WORD_SIZE_IN_BITS == 64
maxIntExponent = 18
#else
maxIntExponent = 9
#endif
{-# INLINE maxIntExponent #-}

-- | @Just (10^k)@, or 'Nothing' if that doesn't fit in an 'Int'.
--
-- This reads a top-level table of the powers of ten.
intMagnitude :: IntWithSign 'Positive -> Maybe Int
intMagnitude pk = case k > maxIntExponent of
    True  -> Nothing
    False -> Just (indexPrimArray intMagnitudes k)
  where
    k = fromIntWithSign pk
{-# INLINE intMagnitude #-}

-- | @Just (10^(-k))@ for a negative @k@, or 'Nothing' if that doesn't fit in
-- an 'Int'.
--
-- The range is checked before @k@ is negated, so @k == minBound@, where
-- @negate k@ would overflow, gives 'Nothing'.
negativeIntMagnitude :: IntWithSign 'Negative -> Maybe Int
negativeIntMagnitude nk = case k < negate maxIntExponent of
    True  -> Nothing
    False -> Just (indexPrimArray intMagnitudes (negate k))
  where
    k = fromIntWithSign nk
{-# INLINE negativeIntMagnitude #-}

-- | @positiveMagnitude k == 10^k@. 'magnitude' for an exponent known to be
-- positive.
positiveMagnitude :: Num a => IntWithSign 'Positive -> a
positiveMagnitude = magnitude . fromIntWithSign
{-# INLINE positiveMagnitude #-}

-- | @c * 10^k@. A power of ten that fits in an 'Int' comes from the 'Int'
-- table.
toIntegerPositiveExponent :: Integer -> IntWithSign 'Positive -> Integer
toIntegerPositiveExponent c pk = case intMagnitude pk of
    Just m  -> c * toInteger m
    Nothing -> c * positiveMagnitude pk
{-# INLINE toIntegerPositiveExponent #-}

-- | @10^k@ for @0 <= k <= 'maxIntExponent'@. Read it through 'intMagnitude'
-- or 'negativeIntMagnitude', which check the range.
--
-- This would be faster if we had a way of making this unboxed.
-- But GHC doesn't yet allow unboxed top level constants.
-- So every time this table is accessed the code has to check 
-- whether it's already evaluated.
-- Which for anything other than the first time, the answer will be YES.
-- But the check still takes some time.
-- This ends up benchmarking almost as fast as a hard coded jump table
-- still though, as incorrect branch predictions hit performance as 
-- hard as a quick check whether thunk is evaluated.
-- Also the jump table is only (slightly) faster when it's inlined.
-- Which bloats code size. Without inlining the jump table is much slower.
-- So this approach is almost as fast and greatly reduces code size.
intMagnitudes :: PrimArray Int
intMagnitudes = primArrayFromList
    [ 1
    , 10
    , 100
    , 1000
    , 10000
    , 100000
    , 1000000
    , 10000000
    , 100000000
    , 1000000000
#if WORD_SIZE_IN_BITS == 64
    , 10000000000
    , 100000000000
    , 1000000000000
    , 10000000000000
    , 100000000000000
    , 1000000000000000
    , 10000000000000000
    , 100000000000000000
    , 1000000000000000000
#endif
    ]

-- | @Just (a * b)@, or 'Nothing' if that overflows an 'Int'.
timesIntMaybe :: Int -> Int -> Maybe Int
#if MIN_VERSION_base(4,16,0)
-- timesInt2# (GHC 9.2 and later) gives the full double-word product, and
-- its first result says whether the high word is needed, i.e. whether the
-- product overflows an 'Int'.
timesIntMaybe (I# a) (I# b) = case timesInt2# a b of
    (# 0#, _, lo #) -> Just (I# lo)
    _               -> Nothing
#else
-- mulIntMayOflo# is only guaranteed to return 0 when the product definitely
-- doesn't overflow. Otherwise it may overflow, so check with 'Integer'
-- arithmetic.
timesIntMaybe x@(I# a) y@(I# b) = case mulIntMayOflo# a b of
    0# -> Just (I# (a *# b))
    _ | p >= toInteger (minBound :: Int)
      , p <= toInteger (maxBound :: Int) -> Just (fromInteger p)
      | otherwise                         -> Nothing
  where
    p = toInteger x * toInteger y
#endif
{-# INLINE timesIntMaybe #-}

----------------------------------------------------------------------
-- 'Int's with a known sign.
----------------------------------------------------------------------

-- | The sign of an 'Int', used as a kind.
data IntSign = Positive | Zero | Negative

-- | An 'Int' whose sign is @sign@.
--
-- The constructor isn't exported, so the only way to get one is 'intSign',
-- which checks the sign. The role is nominal so that 'coerce' can't change
-- the sign either.
newtype IntWithSign (sign :: IntSign) = IntWithSign Int
type role IntWithSign nominal

-- | The result of 'intSign'.
data IntSignView
    = PositiveInt !(IntWithSign 'Positive)
    | ZeroInt
    | NegativeInt !(IntWithSign 'Negative)

-- | Classify an 'Int' by its sign.
--
-- This is the same comparison as @compare n 0@. It is inlined, so after
-- case-of-known-constructor the 'IntSignView' is never allocated.
intSign :: Int -> IntSignView
intSign n = case compare n 0 of
    GT -> PositiveInt (IntWithSign n)
    EQ -> ZeroInt
    LT -> NegativeInt (IntWithSign n)
{-# INLINE intSign #-}

-- | The 'Int' itself.
fromIntWithSign :: IntWithSign sign -> Int
fromIntWithSign = coerce
{-# INLINE fromIntWithSign #-}

-- | An 'Integer' whose sign is @sign@. Like 'IntWithSign', the constructor
-- isn't exported and the role is nominal.
newtype IntegerWithSign (sign :: IntSign) = IntegerWithSign Integer
type role IntegerWithSign nominal

-- | The 'Integer' itself.
fromIntegerWithSign :: IntegerWithSign sign -> Integer
fromIntegerWithSign = coerce
{-# INLINE fromIntegerWithSign #-}

-- | 'toInteger' keeps the sign.
toIntegerWithSign :: IntWithSign sign -> IntegerWithSign sign
toIntegerWithSign = IntegerWithSign . toInteger . fromIntWithSign
{-# INLINE toIntegerWithSign #-}

-- | The result of 'classifyIntegerWithSign'.
data IntegerClass
    = SmallInteger !Int
      -- ^ The value fits in an 'Int'.
    | LargePositive !(IntegerWithSign 'Positive)
      -- ^ The value is above @maxBound :: Int@, so it is positive.
    | LargeNegative !(IntegerWithSign 'Negative)
      -- ^ The value is below @minBound :: Int@, so it is negative.

-- | 'classifyInteger', keeping the sign that a value outside the 'Int' range
-- is known to have.
--
-- It is inlined, so after case-of-known-constructor neither the
-- 'IntegerClass' nor the 'IntRange' is allocated.
classifyIntegerWithSign :: Integer -> IntegerClass
classifyIntegerWithSign c = case classifyInteger c of
    InIntRange i  -> SmallInteger i
    AboveIntRange -> LargePositive (IntegerWithSign c)
    BelowIntRange -> LargeNegative (IntegerWithSign c)
{-# INLINE classifyIntegerWithSign #-}
