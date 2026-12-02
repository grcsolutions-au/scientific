{-# LANGUAGE DeriveDataTypeable #-}
{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE UnboxedTuples #-}
{-# LANGUAGE PatternGuards #-}
{-# LANGUAGE Trustworthy #-}
{-# LANGUAGE DeriveLift #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE ViewPatterns #-}
{-# LANGUAGE DataKinds #-}

-- |
-- Module      :  Data.Scientific
-- Copyright   :  Bas van Dijk 2013
-- License     :  BSD3
-- Maintainer  :  Bas van Dijk <v.dijk.bas@gmail.com>
--
-- This module provides the number type 'Scientific'. Scientific numbers are
-- arbitrary precision and space efficient. They are represented using
-- <http://en.wikipedia.org/wiki/Scientific_notation scientific notation>. The
-- implementation uses an 'Integer' 'coefficient' @c@ and an 'Int'
-- 'base10Exponent' @e@. A scientific number corresponds to the 'Fractional'
-- number: @'fromInteger' c * 10 '^^' e@.
--
-- Note that since we're using an 'Int' to represent the exponent these numbers
-- aren't truly arbitrary precision. I intend to change the type of the exponent
-- to 'Integer' in a future release.
--
-- /WARNING:/ Although @Scientific@ has instances for all numeric classes the
-- methods should be used with caution when applied to scientific numbers coming
-- from untrusted sources. See the warnings of the instances belonging to
-- 'Scientific'.
--
-- The main application of 'Scientific' is to be used as the target of parsing
-- arbitrary precision numbers coming from an untrusted source. The advantages
-- over using 'Rational' for this are that:
--
-- * A 'Scientific' is more efficient to construct. Rational numbers need to be
-- constructed using '%' which has to compute the 'gcd' of the 'numerator' and
-- 'denominator'.
--
-- * 'Scientific' is safe against numbers with huge exponents. For example:
-- @1e1000000000 :: 'Rational'@ will fill up all space and crash your
-- program. Scientific works as expected:
--
--  > > read "1e1000000000" :: Scientific
--  > 1.0e1000000000
--
-- * Also, the space usage of converting scientific numbers with huge exponents
-- to @'Integral's@ (like: 'Int') or @'RealFloat's@ (like: 'Double' or 'Float')
-- will always be bounded by the target type.
--
-- This module is designed to be imported qualified:
--
-- @import qualified Data.Scientific as Scientific@
module Data.Scientific
    ( Scientific

      -- * Construction
    , scientific

      -- * Projections
    , coefficient
    , base10Exponent

      -- * Predicates
    , isFloating
    , isInteger

      -- * Conversions
      -- ** Rational
    , unsafeFromRational
    , fromRationalRepetend
    , fromRationalRepetendLimited
    , fromRationalRepetendUnlimited
    , toRationalRepetend

      -- ** Floating & integer
    , floatingOrInteger
    , toRealFloat
    , toBoundedRealFloat
    , toBoundedInteger
    , toBoundedIntegerOrErrorReason
    , ToBoundedIntegerError(..)
    , fromFloatDigits

      -- * Parsing
    , scientificP

      -- * Pretty printing
    , formatScientific
    , FPFormat(..)

    , toDecimalDigits

      -- * Normalization
    , normalize
    ) where

----------------------------------------------------------------------
-- Imports
----------------------------------------------------------------------

import           Control.Exception            (throw, ArithException(DivideByZero))
import           Control.Monad                (mplus)
import           Control.DeepSeq              (NFData, rnf)
import           Data.Binary                  (Binary, get, put)
import           Data.Char                    (intToDigit, ord)
import           Data.Data                    (Data)
import           Data.Hashable                (Hashable(..))
import           Data.Int                     (Int8, Int16, Int32, Int64)
import qualified Data.Map            as M     (Map, empty, insert, lookup)
import           Data.Maybe                   (isJust)
import           Data.Ratio                   ((%), numerator, denominator)
import           Data.Typeable                (Typeable)
import           Data.Word                    (Word8, Word16, Word32, Word64)
import           Math.NumberTheory.Logarithms (integerLog10')
import qualified Numeric                      (floatToDigits)
import qualified Text.Read                       as Read
import           Text.Read                        (readPrec)
import qualified Text.ParserCombinators.ReadPrec as ReadPrec
import qualified Text.ParserCombinators.ReadP    as ReadP
import           Text.ParserCombinators.ReadP     ( ReadP )
import           Data.Text.Lazy.Builder.RealFloat (FPFormat(..))

import GHC.Integer.Compat (quotRemInteger, quotInteger, divInteger,
                           IntRange(..), classifyInteger)
import Utils              (maxExpt, roundTo, magnitude,
                           decimalLayout, roundLayout, showLayoutDigits,
                           intMagnitude, negativeIntMagnitude,
                           toIntegerPositiveExponent,
                           timesIntMaybe,
                           IntSign(..), IntWithSign, IntSignView(..),
                           intSign, fromIntWithSign,
                           IntegerWithSign, IntegerClass(..),
                           classifyIntegerWithSign,
                           fromIntegerWithSign, toIntegerWithSign)
import GHC.Base           (quotRemInt)

import Language.Haskell.TH.Syntax (Lift (..))

----------------------------------------------------------------------
-- Type
----------------------------------------------------------------------

-- | An arbitrary-precision number represented using
-- <http://en.wikipedia.org/wiki/Scientific_notation scientific notation>.
--
-- This type describes the set of all @'Real's@ which have a finite
-- decimal expansion.
--
-- A scientific number with 'coefficient' @c@ and 'base10Exponent' @e@
-- corresponds to the 'Fractional' number: @'fromInteger' c * 10 '^^' e@
data Scientific = Scientific
    { coefficient :: !Integer
      -- ^ The coefficient of a scientific number.
      --
      -- Note that this number is not necessarily normalized, i.e.
      -- it could contain trailing zeros.
      --
      -- Scientific numbers are automatically normalized when pretty printed or
      -- in 'toDecimalDigits'.
      --
      -- Use 'normalize' to do manual normalization.
      --
      -- /WARNING:/ 'coefficient' and 'base10exponent' violate
      -- substantivity of 'Eq'.
      --
      -- >>> let x = scientific 1 2
      -- >>> let y = scientific 100 0
      -- >>> x == y
      -- True
      --
      -- but
      --
      -- >>> (coefficient x == coefficient y, base10Exponent x == base10Exponent y)
      -- (False,False)
      --

    , base10Exponent :: {-# UNPACK #-} !Int
      -- ^ The base-10 exponent of a scientific number.
    } deriving (Typeable, Data)

-- | @scientific c e@ constructs a scientific number which corresponds
-- to the 'Fractional' number: @'fromInteger' c * 10 '^^' e@.
scientific :: Integer -> Int -> Scientific
scientific = Scientific

----------------------------------------------------------------------
-- Instances
----------------------------------------------------------------------

-- | @since 0.3.7.0
deriving instance Lift Scientific

instance NFData Scientific where
    rnf (Scientific _ _) = ()

-- | A hash can be safely calculated from a @Scientific@. No magnitude @10^e@ is
-- calculated so there's no risk of a blowup in space or time when hashing
-- scientific numbers coming from untrusted sources.
--
-- >>> import Data.Hashable (hash)
-- >>> let x = scientific 1 2
-- >>> let y = scientific 100 0
-- >>> (x == y, hash x == hash y)
-- (True,True)
--
instance Hashable Scientific where
    hashWithSalt salt s = salt `hashWithSalt` c `hashWithSalt` e
      where
        Scientific c e = normalize s

-- | Note that in the future I intend to change the type of the 'base10Exponent'
-- from @Int@ to @Integer@. To be forward compatible the @Binary@ instance
-- already encodes the exponent as 'Integer'.
instance Binary Scientific where
    put (Scientific c e) = put c *> put (toInteger e)
    get = Scientific <$> get <*> (fromInteger <$> get)

-- | Scientific numbers can be safely compared for equality. No magnitude @10^e@
-- is calculated so there's no risk of a blowup in space or time when comparing
-- scientific numbers coming from untrusted sources.
instance Eq Scientific where
    Scientific c1 e1 == Scientific c2 e2
        -- if exponents are equal we can compare the coefficients
        | e1 == e2 = c1 == c2

        -- if numbers are normalised (i.e. no trailing zeroes in coefficient)
        -- we can also compare them directly
        | rem c1 10 /= 0
        , rem c2 10 /= 0
        = e1 == e2 && c1 == c2

    Scientific c1 e1 == Scientific c2 e2 = case compare c1 0 of
        EQ -> c2 == 0
        LT -> if c2 < 0 then eqScientific1 (-c1) e1 (-c2) e2 else False
        GT -> if c2 > 0 then eqScientific1   c1  e1   c2  e2 else False

-- | Equality comparison of positive scientific numbers.
-- The coefficients c1 and c2 are positive.
eqScientific1 :: Integer -> Int -> Integer -> Int -> Bool
eqScientific1 c1 e1 c2 e2
    | log1 /= log2 = False  -- if logarithms are non-equal, numbers cannot be equal
    | otherwise = case compare e1 e2 of
        EQ -> c1 == c2
        -- an alternative is to divide by the difference,
        -- and check that remainder is zero.
        --
        -- I think it doesn't matter in practice.
        GT -> c1 * magnitude (e1 - e2) == c2
        LT -> c1                       == c2 * magnitude (e2 - e1)
  where
    -- note: the difference e1 - e2 may overflow and be negative,
    -- however we shouldn't enter 'otherwise' branch in that case:
    -- The log1 /= log2 check should rule those extreme cases.
    --
    log1 = toInteger (integerLog10' c1) + toInteger e1
    log2 = toInteger (integerLog10' c2) + toInteger e2

-- | Scientific numbers can be safely compared for ordering. No magnitude @10^e@
-- is calculated so there's no risk of a blowup in space or time when comparing
-- scientific numbers coming from untrusted sources.
instance Ord Scientific where
    compare (Scientific c1 e1) (Scientific c2 e2)
        | e1 == e2 = compare c1 c2

    compare (Scientific c1 e1) (Scientific c2 e2) = case compare c1 0 of
        EQ -> compare 0 c2
        LT -> if c2 < 0 then cmpScientific (-c2) e2 (-c1) e1 else LT
        GT -> if c2 > 0 then cmpScientific   c1  e1   c2  e2 else GT

-- | Order comparison of positive scientific numbers.
-- The coeffients c1 and c2 are positive.
cmpScientific :: Integer -> Int -> Integer -> Int -> Ordering
cmpScientific c1 e1 c2 e2 = case compare log1 log2 of
    GT -> GT
    LT -> LT
    EQ -> case compare e1 e2 of
        EQ -> compare c1 c2
        GT -> compare (c1 * magnitude (e1 - e2)) c2
        LT -> compare c1 (c2 * magnitude (e2 - e1))
  where
    log1 = toInteger (integerLog10' c1) + toInteger e1
    log2 = toInteger (integerLog10' c2) + toInteger e2

-- | /WARNING:/ '+' and '-' compute the 'Integer' magnitude: @10^e@ where @e@ is
-- the difference between the @'base10Exponent's@ of the arguments. If these
-- methods are applied to arguments which have huge exponents this could fill up
-- all space and crash your program! So don't apply these methods to scientific
-- numbers coming from untrusted sources. The other methods can be used safely.
instance Num Scientific where
    Scientific c1 e1 + Scientific c2 e2
       | e1 < e2   = Scientific (c1   + c2*l) e1
       | otherwise = Scientific (c1*r + c2  ) e2
         where
           l = magnitude (e2 - e1)
           r = magnitude (e1 - e2)
    {-# INLINABLE (+) #-}

    Scientific c1 e1 - Scientific c2 e2
       | e1 < e2   = Scientific (c1   - c2*l) e1
       | otherwise = Scientific (c1*r - c2  ) e2
         where
           l = magnitude (e2 - e1)
           r = magnitude (e1 - e2)
    {-# INLINABLE (-) #-}

    Scientific c1 e1 * Scientific c2 e2 =
        Scientific (c1 * c2) (e1 + e2)
    {-# INLINABLE (*) #-}

    abs (Scientific c e) = Scientific (abs c) e
    {-# INLINABLE abs #-}

    negate (Scientific c e) = Scientific (negate c) e
    {-# INLINABLE negate #-}

    signum (Scientific c _) = Scientific (signum c) 0
    {-# INLINABLE signum #-}

    fromInteger i = Scientific i 0
    {-# INLINABLE fromInteger #-}

-- | /WARNING:/ 'toRational' needs to compute the 'Integer' magnitude:
-- @10^e@. If applied to a huge exponent this could fill up all space
-- and crash your program!
--
-- Avoid applying 'toRational' (or 'realToFrac') to scientific numbers
-- coming from an untrusted source and use 'toRealFloat' instead. The
-- latter guards against excessive space usage.
instance Real Scientific where
    toRational (Scientific c e)
      | e < 0     =  c % magnitude (-e)
      | otherwise = (c * magnitude   e) % 1
    {-# INLINABLE toRational #-}

{-# RULES
  "realToFrac_toRealFloat_Double"
   realToFrac = toRealFloat :: Scientific -> Double #-}

{-# RULES
  "realToFrac_toRealFloat_Float"
   realToFrac = toRealFloat :: Scientific -> Float #-}

-- | /WARNING:/ 'recip' and '/' will throw an error when their outputs are
-- <https://en.wikipedia.org/wiki/Repeating_decimal repeating decimals>.
--
-- These methods also compute 'Integer' magnitudes (@10^e@). If these methods
-- are applied to arguments which have huge exponents this could fill up all
-- space and crash your program! So don't apply these methods to scientific
-- numbers coming from untrusted sources.
--
-- 'fromRational' will throw an error when the input 'Rational' is a repeating
-- decimal.  Consider using 'fromRationalRepetend' for these rationals which
-- will detect the repetition and indicate where it starts.
instance Fractional Scientific where
    recip = fromRational . recip . toRational

    Scientific c1 e1 / Scientific c2 e2
        | d < 0     = fromRational (x / (fromInteger (magnitude (-d))))
        | otherwise = fromRational (x *  fromInteger (magnitude   d))
      where
        d = e1 - e2
        x = c1 % c2

    fromRational rational =
        case mbRepetendIx of
          Nothing -> s
          Just _ix -> error $
            "fromRational has been applied to a repeating decimal " ++
            "which can't be represented as a Scientific! " ++
            "It's better to avoid performing fractional operations on Scientifics " ++
            "and convert them to other fractional types like Double as early as possible."
      where
        (s, mbRepetendIx) = fromRationalRepetendUnlimited rational

-- | Although 'fromRational' is unsafe because it will throw errors on
-- <https://en.wikipedia.org/wiki/Repeating_decimal repeating decimals>,
-- @unsafeFromRational@ is even more unsafe because it will diverge instead (i.e
-- loop and consume all space). Though it will be more efficient because it
-- doesn't need to consume space linear in the number of digits in the resulting
-- scientific to detect the repetition.
--
-- Consider using 'fromRationalRepetend' for these rationals which will detect
-- the repetition and indicate where it starts.
unsafeFromRational :: Rational -> Scientific
unsafeFromRational rational
    | d == 0    = throw DivideByZero
    | otherwise = positivize (longDiv 0 0) (numerator rational)
  where
    -- Divide the numerator by the denominator using long division.
    longDiv :: Integer -> Int -> (Integer -> Scientific)
    longDiv !c !e  0 = Scientific c e
    longDiv !c !e !n
                      -- TODO: Use a logarithm here!
        | n < d     = longDiv (c * 10) (e - 1) (n * 10)
        | otherwise = case n `quotRemInteger` d of
                        (#q, r#) -> longDiv (c + q) e r

    d = denominator rational

-- | Like 'fromRational' and 'unsafeFromRational', this function converts a
-- `Rational` to a `Scientific` but instead of failing or diverging (i.e loop
-- and consume all space) on
-- <https://en.wikipedia.org/wiki/Repeating_decimal repeating decimals>
-- it detects the repeating part, the /repetend/, and returns where it starts.
--
-- To detect the repetition this function consumes space linear in the number of
-- digits in the resulting scientific. In order to bound the space usage an
-- optional limit can be specified. If the number of digits reaches this limit
-- @Left (s, r)@ will be returned. Here @s@ is the 'Scientific' constructed so
-- far and @r@ is the remaining 'Rational'. @toRational s + r@ yields the
-- original 'Rational'
--
-- If the limit is not reached or no limit was specified @Right (s,
-- mbRepetendIx)@ will be returned. Here @s@ is the 'Scientific' without any
-- repetition and @mbRepetendIx@ specifies if and where in the fractional part
-- the repetend begins.
--
-- For example:
--
-- @fromRationalRepetend Nothing (1 % 28) == Right (3.571428e-2, Just 2)@
--
-- This represents the repeating decimal: @0.03571428571428571428...@
-- which is sometimes also unambiguously denoted as @0.03(571428)@.
-- Here the repetend is enclosed in parentheses and starts at the 3rd digit (index 2)
-- in the fractional part. Specifying a limit results in the following:
--
-- @fromRationalRepetend (Just 4) (1 % 28) == Left (3.5e-2, 1 % 1400)@
--
-- You can expect the following property to hold.
--
-- @ forall (mbLimit :: Maybe Int) (r :: Rational).
-- r == (case 'fromRationalRepetend' mbLimit r of
--        Left (s, r') -> toRational s + r'
--        Right (s, mbRepetendIx) ->
--          case mbRepetendIx of
--            Nothing         -> toRational s
--            Just repetendIx -> 'toRationalRepetend' s repetendIx)
-- @
fromRationalRepetend
    :: Maybe Int -- ^ Optional limit
    -> Rational
    -> Either (Scientific, Rational)
              (Scientific, Maybe Int)
fromRationalRepetend mbLimit rational =
    case mbLimit of
      Nothing -> Right $ fromRationalRepetendUnlimited rational
      Just l  -> fromRationalRepetendLimited l rational

-- | Like 'fromRationalRepetend' but always accepts a limit.
fromRationalRepetendLimited
    :: Int -- ^ limit
    -> Rational
    -> Either (Scientific, Rational)
              (Scientific, Maybe Int)
fromRationalRepetendLimited l rational
        | d == 0    = throw DivideByZero
        | num < 0   = case longDiv (-num) of
                        Left  (s, r)  -> Left  (-s, -r)
                        Right (s, mb) -> Right (-s, mb)
        | otherwise = longDiv num
      where
        num = numerator rational

        longDiv :: Integer -> Either (Scientific, Rational) (Scientific, Maybe Int)
        longDiv = longDivWithLimit 0 0 M.empty

        longDivWithLimit
            :: Integer
            -> Int
            -> M.Map Integer Int
            -> (Integer -> Either (Scientific, Rational)
                                  (Scientific, Maybe Int))
        longDivWithLimit !c !e _ns 0 = Right (Scientific c e, Nothing)
        longDivWithLimit !c !e  ns !n
            | Just e' <- M.lookup n ns = Right (Scientific c e, Just (-e'))
            | e <= (-l) = Left (Scientific c e, n % (d * magnitude (-e)))
            | n < d = let !ns' = M.insert n e ns
                      in longDivWithLimit (c * 10) (e - 1) ns' (n * 10)
            | otherwise = case n `quotRemInteger` d of
                            (#q, r#) -> longDivWithLimit (c + q) e ns r

        d = denominator rational

-- | Like 'fromRationalRepetend' but doesn't accept a limit.
fromRationalRepetendUnlimited :: Rational -> (Scientific, Maybe Int)
fromRationalRepetendUnlimited rational
        | d == 0    = throw DivideByZero
        | num < 0   = case longDiv (-num) of
                        (s, mb) -> (-s, mb)
        | otherwise = longDiv num
      where
        num = numerator rational

        longDiv :: Integer -> (Scientific, Maybe Int)
        longDiv = longDivNoLimit 0 0 M.empty

        longDivNoLimit :: Integer
                       -> Int
                       -> M.Map Integer Int
                       -> (Integer -> (Scientific, Maybe Int))
        longDivNoLimit !c !e _ns 0 = (Scientific c e, Nothing)
        longDivNoLimit !c !e  ns !n
            | Just e' <- M.lookup n ns = (Scientific c e, Just (-e'))
            | n < d     = let !ns' = M.insert n e ns
                          in longDivNoLimit (c * 10) (e - 1) ns' (n * 10)
            | otherwise = case n `quotRemInteger` d of
                            (#q, r#) -> longDivNoLimit (c + q) e ns r

        d = denominator rational

-- |
-- Converts a `Scientific` with a /repetend/ (a repeating part in the fraction),
-- which starts at the given index, into its corresponding 'Rational'.
--
-- For example to convert the repeating decimal @0.03(571428)@ you would use:
-- @toRationalRepetend 0.03571428 2 == 1 % 28@
--
-- Preconditions for @toRationalRepetend s r@:
--
-- * @r >= 0@
--
-- * @r < -(base10Exponent s)@
--
-- /WARNING:/ @toRationalRepetend@ needs to compute the 'Integer' magnitude:
-- @10^^n@. Where @n@ is based on the 'base10Exponent` of the scientific. If
-- applied to a huge exponent this could fill up all space and crash your
-- program! So don't apply this function to untrusted input.
--
-- The formula to convert the @Scientific@ @s@
-- with a repetend starting at index @r@ is described in the paper:
-- <http://fiziko.bureau42.com/teaching_tidbits/turning_repeating_decimals_into_fractions.pdf turning_repeating_decimals_into_fractions.pdf>
-- and is defined as follows:
--
-- @
--   (fromInteger nonRepetend + repetend % nines) /
--   fromInteger (10^^r)
-- where
--   c  = coefficient s
--   e  = base10Exponent s
--
--   -- Size of the fractional part.
--   f = (-e)
--
--   -- Size of the repetend.
--   n = f - r
--
--   m = 10^^n
--
--   (nonRepetend, repetend) = c \`quotRem\` m
--
--   nines = m - 1
-- @
-- Also see: 'fromRationalRepetend'.
toRationalRepetend
    :: Scientific
    -> Int -- ^ Repetend index
    -> Rational
toRationalRepetend s r
    | r < 0  = error "toRationalRepetend: Negative repetend index!"
    | r >= f = error "toRationalRepetend: Repetend index >= than number of digits in the fractional part!"
    | otherwise = (fromInteger nonRepetend + repetend % nines) /
                  fromInteger (magnitude r)
  where
    c  = coefficient s
    e  = base10Exponent s

    -- Size of the fractional part.
    f = (-e)

    -- Size of the repetend.
    n = f - r

    m = magnitude n

    (#nonRepetend, repetend#) = c `quotRemInteger` m

    nines = m - 1

-- | /WARNING:/ the methods of the @RealFrac@ instance need to compute the
-- magnitude @10^e@. If applied to a huge exponent this could take a long
-- time. Even worse, when the destination type is unbounded (i.e. 'Integer') it
-- could fill up all space and crash your program!
instance RealFrac Scientific where
    -- | The function 'properFraction' takes a Scientific number @s@
    -- and returns a pair @(n,f)@ such that @s = n+f@, and:
    --
    -- * @n@ is an integral number with the same sign as @s@; and
    --
    -- * @f@ is a fraction with the same type and sign as @s@,
    --   and with absolute value less than @1@.
    properFraction s@(Scientific c e)
        | e < 0     = if dangerouslySmall c e
                      then (0, s)
                      else case c `quotRemInteger` magnitude (-e) of
                             (#q, r#) -> (fromInteger q, Scientific r e)
        | otherwise = (toIntegral s, 0)
    {-# INLINABLE properFraction #-}

    -- | @'truncate' s@ returns the integer nearest @s@
    -- between zero and @s@
    truncate = whenFloating $ \c e ->
                 if dangerouslySmall c e
                 then 0
                 else fromInteger $ c `quotInteger` magnitude (-e)
    {-# INLINABLE truncate #-}

    -- | @'round' s@ returns the nearest integer to @s@;
    --   the even integer if @s@ is equidistant between two integers
    round = whenFloating $ \c e ->
              if dangerouslySmall c e
              then 0
              else let (#q, r#) = c `quotRemInteger` magnitude (-e)
                       n = fromInteger q
                       m | r < 0     = n - 1
                         | otherwise = n + 1
                       f = Scientific r e
                   in case signum $ coefficient $ abs f - 0.5 of
                        -1 -> n
                        0  -> if even n then n else m
                        1  -> m
                        _  -> error "round default defn: Bad value"
    {-# INLINABLE round #-}

    -- | @'ceiling' s@ returns the least integer not less than @s@
    ceiling = whenFloating $ \c e ->
                if dangerouslySmall c e
                then if c <= 0
                     then 0
                     else 1
                else case c `quotRemInteger` magnitude (-e) of
                       (#q, r#) | r <= 0    -> fromInteger q
                                | otherwise -> fromInteger (q + 1)
    {-# INLINABLE ceiling #-}

    -- | @'floor' s@ returns the greatest integer not greater than @s@
    floor = whenFloating $ \c e ->
              if dangerouslySmall c e
              then if c < 0
                   then -1
                   else 0
              else fromInteger (c `divInteger` magnitude (-e))
    {-# INLINABLE floor #-}


----------------------------------------------------------------------
-- Internal utilities
----------------------------------------------------------------------

-- | This function is used in the 'RealFrac' methods to guard against
-- computing a huge magnitude (-e) which could take up all space.
--
-- Think about parsing a scientific number from an untrusted
-- string. An attacker could supply 1e-1000000000. Lets say we want to
-- 'floor' that number to an 'Int'. When we naively try to floor it
-- using:
--
-- @
-- floor = whenFloating $ \c e ->
--           fromInteger (c `div` magnitude (-e))
-- @
--
-- We will compute the huge Integer: @magnitude 1000000000@. This
-- computation will quickly fill up all space and crash the program.
--
-- Note that for large /positive/ exponents there is no risk of a
-- space-leak since 'whenFloating' will compute:
--
-- @fromInteger c * magnitude e :: a@
--
-- where @a@ is the target type (Int in this example). So here the
-- space usage is bounded by the target type.
--
-- For large negative exponents we check if the exponent is smaller
-- than some limit (currently -324). In that case we know that the
-- scientific number is really small (unless the coefficient has many
-- digits) so we can immediately return -1 for negative scientific
-- numbers or 0 for positive numbers.
--
-- More precisely if @dangerouslySmall c e@ returns 'True' the
-- scientific number @s@ is guaranteed to be between:
-- @-0.1 > s < 0.1@.
--
-- Note that we avoid computing the number of decimal digits in c
-- (log10 c) if the exponent is not below the limit.
dangerouslySmall :: Integer -> Int -> Bool
dangerouslySmall c e = e < (-limit) && e < (-integerLog10' (abs c)) - 1
{-# INLINE dangerouslySmall #-}

limit :: Int
limit = maxExpt

positivize :: (Ord a, Num a, Num b) => (a -> b) -> (a -> b)
positivize f x | x < 0     = -(f (-x))
               | otherwise =   f   x
{-# INLINE positivize #-}

whenFloating :: (Num a) => (Integer -> Int -> a) -> Scientific -> a
whenFloating f s@(Scientific c e)
    | e < 0     = f c e
    | otherwise = toIntegral s
{-# INLINE whenFloating #-}

-- | Precondition: the 'Scientific' @s@ needs to be an integer:
-- @base10Exponent (normalize s) >= 0@
toIntegral :: (Num a) => Scientific -> a
toIntegral (Scientific c e) = fromInteger c * magnitude e
{-# INLINE toIntegral #-}

----------------------------------------------------------------------
-- Conversions
----------------------------------------------------------------------

-- | Convert a 'RealFloat' (like a 'Double' or 'Float') into a 'Scientific'
-- number.
--
-- Note that this function uses 'Numeric.floatToDigits' to compute the digits
-- and exponent of the 'RealFloat' number. Be aware that the algorithm used in
-- 'Numeric.floatToDigits' doesn't work as expected for some numbers, e.g. as
-- the 'Double' @1e23@ is converted to @9.9999999999999991611392e22@, and that
-- value is shown as @9.999999999999999e22@ rather than the shorter @1e23@; the
-- algorithm doesn't take the rounding direction for values exactly half-way
-- between two adjacent representable values into account, so if you have a
-- value with a short decimal representation exactly half-way between two
-- adjacent representable values, like @5^23*2^e@ for @e@ close to 23, the
-- algorithm doesn't know in which direction the short decimal representation
-- would be rounded and computes more digits
fromFloatDigits :: (RealFloat a) => a -> Scientific
fromFloatDigits 0  = 0
fromFloatDigits rf = positivize fromPositiveRealFloat rf
    where
      fromPositiveRealFloat r = go digits 0 0
        where
          (digits, e) = Numeric.floatToDigits 10 r

          go :: [Int] -> Integer -> Int -> Scientific
          go []     !c !n = Scientific c (e - n)
          go (d:ds) !c !n = go ds (c * 10 + toInteger d) (n + 1)

{-# INLINABLE fromFloatDigits #-}

{-# SPECIALIZE fromFloatDigits :: Double -> Scientific #-}
{-# SPECIALIZE fromFloatDigits :: Float  -> Scientific #-}

-- | Safely convert a 'Scientific' number into a 'RealFloat' (like a 'Double' or a
-- 'Float').
--
-- Note that this function uses 'realToFrac' (@'fromRational' . 'toRational'@)
-- internally but it guards against computing huge Integer magnitudes (@10^e@)
-- that could fill up all space and crash your program. If the 'base10Exponent'
-- of the given 'Scientific' is too big or too small to be represented in the
-- target type, Infinity or 0 will be returned respectively. Use
-- 'toBoundedRealFloat' which explicitly handles this case by returning 'Left'.
--
-- Always prefer 'toRealFloat' over 'realToFrac' when converting from scientific
-- numbers coming from an untrusted source.
toRealFloat :: (RealFloat a) => Scientific -> a
toRealFloat = either id id . toBoundedRealFloat

{-# INLINABLE toRealFloat #-}
{-# INLINABLE toBoundedRealFloat #-}

{-# SPECIALIZE toRealFloat        :: Scientific -> Double #-}
{-# SPECIALIZE toRealFloat        :: Scientific -> Float  #-}
{-# SPECIALIZE toBoundedRealFloat :: Scientific -> Either Double Double #-}
{-# SPECIALIZE toBoundedRealFloat :: Scientific -> Either Float  Float  #-}

-- | Preciser version of `toRealFloat`. If the 'base10Exponent' of the given
-- 'Scientific' is too big or too small to be represented in the target type,
-- Infinity or 0 will be returned as 'Left'.
toBoundedRealFloat :: forall a. (RealFloat a) => Scientific -> Either a a
toBoundedRealFloat s@(Scientific c e)
    | c == 0     = Right 0
    | e >  limit = if e > hiLimit then Left $ sign (1/0) -- Infinity
                   else Right $ fromRational ((c * magnitude e) % 1)
    | e < -limit = if e < loLimit && e + d < loLimit then Left $ sign 0
                   else Right $ fromRational (c % magnitude (-e))
    | otherwise = Right $ fromRational (toRational s)
                       -- We can't use realToFrac here
                       -- because that will cause an infinite loop
                       -- when the function is specialized for Double and Float
                       -- caused by the realToFrac_toRealFloat_Double/Float rewrite RULEs.
  where
    hiLimit, loLimit :: Int
    hiLimit = ceiling (fromIntegral hi     * log10Radix)
    loLimit = floor   (fromIntegral lo     * log10Radix) -
              ceiling (fromIntegral digits * log10Radix)

    log10Radix :: Double
    log10Radix = logBase 10 $ fromInteger radix

    radix    = floatRadix  (undefined :: a)
    digits   = floatDigits (undefined :: a)
    (lo, hi) = floatRange  (undefined :: a)

    d = integerLog10' (abs c)

    sign x | c < 0     = -x
           | otherwise =  x

-- | The reasons why 'toBoundedIntegerOrErrorReason' can fail.
data ToBoundedIntegerError
    = NotAnInteger
      -- ^ The number has a fractional part.
    | AboveUpperBound
      -- ^ The number is greater than the upper bound of the target type.
    | BelowLowerBound
      -- ^ The number is smaller than the lower bound of the target type.
    deriving (Eq, Ord, Show, Enum, Bounded)

-- | Convert a `Scientific` to a bounded integer.
--
-- If the given `Scientific` doesn't fit in the target representation, it will
-- return `Nothing`. Use 'toBoundedIntegerOrErrorReason' to find out why.
--
-- This function also guards against computing huge Integer magnitudes (@10^e@)
-- that could fill up all space and crash your program.
toBoundedInteger :: (Integral i, Bounded i) => Scientific -> Maybe i
toBoundedInteger = toBoundedIntegerWith (const Nothing) Just
{-# INLINABLE toBoundedInteger #-}

{-# SPECIALIZE toBoundedInteger :: Scientific -> Maybe Int #-}
{-# SPECIALIZE toBoundedInteger :: Scientific -> Maybe Int8 #-}
{-# SPECIALIZE toBoundedInteger :: Scientific -> Maybe Int16 #-}
{-# SPECIALIZE toBoundedInteger :: Scientific -> Maybe Int32 #-}
{-# SPECIALIZE toBoundedInteger :: Scientific -> Maybe Int64 #-}
{-# SPECIALIZE toBoundedInteger :: Scientific -> Maybe Word #-}
{-# SPECIALIZE toBoundedInteger :: Scientific -> Maybe Word8 #-}
{-# SPECIALIZE toBoundedInteger :: Scientific -> Maybe Word16 #-}
{-# SPECIALIZE toBoundedInteger :: Scientific -> Maybe Word32 #-}
{-# SPECIALIZE toBoundedInteger :: Scientific -> Maybe Word64 #-}

-- | Like 'toBoundedInteger', but reports why the conversion failed.
--
-- >>> toBoundedIntegerOrErrorReason 127 :: Either ToBoundedIntegerError Int8
-- Right 127
-- >>> toBoundedIntegerOrErrorReason 1.28e2 :: Either ToBoundedIntegerError Int8
-- Left AboveUpperBound
-- >>> toBoundedIntegerOrErrorReason (-1.29e2) :: Either ToBoundedIntegerError Int8
-- Left BelowLowerBound
-- >>> toBoundedIntegerOrErrorReason 1.5 :: Either ToBoundedIntegerError Int8
-- Left NotAnInteger
--
-- @since 0.3.11.0
toBoundedIntegerOrErrorReason
    :: (Integral i, Bounded i) => Scientific -> Either ToBoundedIntegerError i
toBoundedIntegerOrErrorReason = toBoundedIntegerWith Left Right
{-# INLINABLE toBoundedIntegerOrErrorReason #-}

{-# SPECIALIZE toBoundedIntegerOrErrorReason :: Scientific -> Either ToBoundedIntegerError Int #-}
{-# SPECIALIZE toBoundedIntegerOrErrorReason :: Scientific -> Either ToBoundedIntegerError Int8 #-}
{-# SPECIALIZE toBoundedIntegerOrErrorReason :: Scientific -> Either ToBoundedIntegerError Int16 #-}
{-# SPECIALIZE toBoundedIntegerOrErrorReason :: Scientific -> Either ToBoundedIntegerError Int32 #-}
{-# SPECIALIZE toBoundedIntegerOrErrorReason :: Scientific -> Either ToBoundedIntegerError Int64 #-}
{-# SPECIALIZE toBoundedIntegerOrErrorReason :: Scientific -> Either ToBoundedIntegerError Word #-}
{-# SPECIALIZE toBoundedIntegerOrErrorReason :: Scientific -> Either ToBoundedIntegerError Word8 #-}
{-# SPECIALIZE toBoundedIntegerOrErrorReason :: Scientific -> Either ToBoundedIntegerError Word16 #-}
{-# SPECIALIZE toBoundedIntegerOrErrorReason :: Scientific -> Either ToBoundedIntegerError Word32 #-}
{-# SPECIALIZE toBoundedIntegerOrErrorReason :: Scientific -> Either ToBoundedIntegerError Word64 #-}

-- | The shared implementation of 'toBoundedInteger' and
-- 'toBoundedIntegerOrErrorReason', with continuations for failure and
-- success.
--
-- Each public function is a separate instantiation of this, so its result
-- type is built directly. Defining 'toBoundedInteger' on top of the 'Either'
-- version instead allocates a 'Right' and then converts it to a 'Just'.
--
-- The coefficient and both bounds of @i@ are classified as fitting in an
-- 'Int', or lying above or below the 'Int' range ('classifyInteger'). At a
-- known type the bounds are constants, so every branch on them folds away.
--
-- * If the coefficient fits in an 'Int', @c * 10^e@ is computed as an 'Int'
--   without 'Integer' arithmetic: a multiply by 'intMagnitude' with an
--   overflow check for a positive exponent, or an exact division
--   ('quotPow10Int') for a negative one. The 'Int' is compared against the
--   bounds.
--
-- * A value outside the 'Int' range with a non-negative exponent (an
--   overflowing @c * 10^e@, or a coefficient that doesn't fit in an 'Int')
--   is rejected at once, unless the bound of @i@ on that side is also outside
--   the 'Int' range. Only then is 'Integer' arithmetic used, e.g. for
--   'Word64' values above @maxBound :: Int@.
--
-- * A coefficient outside the 'Int' range with a negative exponent is rare.
--   It is normalised ('scaleDownInteger'), and the result is
--   compared against the bounds as an 'Integer'.
--
-- So after specialisation, types whose bounds fit in an 'Int' have no
-- 'Integer' arithmetic of their own, except on that rare path.
toBoundedIntegerWith
    :: forall i r. (Integral i, Bounded i)
    => (ToBoundedIntegerError -> r) -> (i -> r) -> Scientific -> r
toBoundedIntegerWith failure success (Scientific c e) =
    case intSign e of
      PositiveInt pe -> case classifyIntegerWithSign c of
        SmallInteger ci -> case intMagnitude pe of
          -- 10^e doesn't fit in an 'Int'.
          Nothing -> case intSign ci of
            PositiveInt pci -> fromScaledPositive (toIntegerWithSign pci) pe
            NegativeInt nci -> fromScaledNegative (toIntegerWithSign nci) pe
            ZeroInt         -> fromInIntRange 0
          Just m  -> case timesIntMaybe ci m of
            Just n  -> fromInIntRange n
            -- ci * m overflows an 'Int', on the side of ci's sign. Both
            -- factors are known, so this is a single 'Integer' multiply.
            Nothing -> case intSign ci of
              PositiveInt _ -> fromIntegerAboveIntRange (toInteger ci * toInteger m)
              NegativeInt _ -> fromIntegerBelowIntRange (toInteger ci * toInteger m)
              -- 0 * m can't overflow.
              ZeroInt       -> fromInIntRange 0
        -- A large coefficient: c * 10^e is outside the 'Int' range too, on
        -- the same side.
        LargePositive pc -> fromScaledPositive pc pe
        LargeNegative nc -> fromScaledNegative nc pe
      -- The value is c itself.
      ZeroInt -> case classifyInteger c of
        InIntRange ci -> fromInIntRange ci
        AboveIntRange -> fromIntegerAboveIntRange c
        BelowIntRange -> fromIntegerBelowIntRange c
      NegativeInt ne -> case classifyInteger c of
        InIntRange ci -> case quotPow10Int ci ne of
          Just n  -> fromInIntRange n
          Nothing -> failure NotAnInteger
        _ -> fromScaledDown ne
  where
    -- An 'Int' value, compared against the bounds of i.
    --
    -- The bound on n's side of zero is checked first. Without specialisation
    -- each bound is built through the dictionaries at run time, so a value
    -- past that bound fails after building only one of them. The bound on the
    -- other side of zero only needs checking if it has crossed zero, e.g. a
    -- negative upper bound. At a known type the bounds are constants, so the
    -- cases on 'upperBoundRange' and 'lowerBoundRange' fold away, and each
    -- path compares n against only one bound.
    fromInIntRange :: Int -> r
    fromInIntRange n = case n < 0 of
        True -> case isBelowLowerBound of
          True  -> failure BelowLowerBound
          False -> case isUpperBoundNegative of
            True  -> case isAboveUpperBound of
              True  -> failure AboveUpperBound
              False -> success (fromIntegral n)
            False -> success (fromIntegral n)
        False -> case isAboveUpperBound of
          True  -> failure AboveUpperBound
          False -> case isLowerBoundPositive of
            True  -> case isBelowLowerBound of
              True  -> failure BelowLowerBound
              False -> success (fromIntegral n)
            False -> success (fromIntegral n)
      where
        isAboveUpperBound = case upperBoundRange of
          InIntRange ub -> n > ub
          AboveIntRange -> False
          BelowIntRange -> True
        isBelowLowerBound = case lowerBoundRange of
          InIntRange lb -> n < lb
          BelowIntRange -> False
          AboveIntRange -> True
        isUpperBoundNegative = case upperBoundRange of
          InIntRange ub -> ub < 0
          AboveIntRange -> False
          BelowIntRange -> True
        isLowerBoundPositive = case lowerBoundRange of
          InIntRange lb -> lb > 0
          BelowIntRange -> False
          AboveIntRange -> True

    lowerBound, upperBound :: Integer
    lowerBound = toInteger (minBound :: i)
    upperBound = toInteger (maxBound :: i)

    -- So lower and upper bound are both Integers
    -- In most cases, at compile time their implementation
    -- will tell us exactly what Integer constructor they use.
    -- So we can immediately tell at compile time whether an integers
    -- bounds are larger than `Int` or smaller.
    lowerBoundRange, upperBoundRange :: IntRange
    lowerBoundRange = classifyInteger lowerBound
    upperBoundRange = classifyInteger upperBound

    -- The logarithm of the bounds of i. This is a constant at a known type.
    boundsLog10 :: Int
    boundsLog10 = integerLog10' (max (abs lowerBound) (abs upperBound))

    -- pc * 10^pe, which is above the 'Int' range: either pc is, or pe is
    -- too big for 10^pe to fit in an 'Int'. It can only fit if the upper
    -- bound of i is above the 'Int' range too.
    --
    -- Even then, pc is positive, so the value is at least @10^pe@. The bounds are below @10^(boundsLog10 + 1)@, so if
    -- @pe > boundsLog10@ the value is too large without computing anything.
    -- This check also keeps @pc * 10^pe@ small: @10^pe@ is then no larger
    -- than the bounds, so the product is only that much larger than @pc@, which is
    -- already in memory. Without it, e.g. @1e1000000000 :: Word64@ would
    -- build a huge 'Integer'.
    --
    -- The 'upperBoundRange' check comes first so that for types whose upper
    -- bound fits in an 'Int', this folds to a failure without reading
    -- 'boundsLog10'. 'fromIntegerAboveIntRange' checks it again, but GHC
    -- knows the constructor by then and removes that check.
    fromScaledPositive :: IntegerWithSign 'Positive -> IntWithSign 'Positive -> r
    fromScaledPositive pc pe = case upperBoundRange of
      AboveIntRange -> case fromIntWithSign pe > boundsLog10 of
        True  -> failure AboveUpperBound
        False -> fromIntegerAboveIntRange
                   (toIntegerPositiveExponent (fromIntegerWithSign pc) pe)
      _ -> failure AboveUpperBound

    -- nc * 10^pe, which is below the 'Int' range. See 'fromScaledPositive'.
    fromScaledNegative :: IntegerWithSign 'Negative -> IntWithSign 'Positive -> r
    fromScaledNegative nc pe = case lowerBoundRange of
      BelowIntRange -> case fromIntWithSign pe > boundsLog10 of
        True  -> failure BelowLowerBound
        False -> fromIntegerBelowIntRange
                   (toIntegerPositiveExponent (fromIntegerWithSign nc) pe)
      _ -> failure BelowLowerBound

    -- n is above the 'Int' range. It can only fit if the upper bound of i
    -- is above the 'Int' range too, and then it is compared against the
    -- bounds. n is above every 'Int', so the lower bound only needs
    -- comparing if it is above the 'Int' range as well.
    --
    -- n is lazy: where this folds to a failure, it is never computed.
    fromIntegerAboveIntRange :: Integer -> r
    fromIntegerAboveIntRange n = case upperBoundRange of
      AboveIntRange -> case n > upperBound of
        True  -> failure AboveUpperBound
        False -> case lowerBoundRange of
          AboveIntRange -> case n < lowerBound of
            True  -> failure BelowLowerBound
            False -> success (fromInteger n)
          _ -> success (fromInteger n)
      _ -> failure AboveUpperBound

    -- n is below the 'Int' range. See 'fromIntegerAboveIntRange'.
    fromIntegerBelowIntRange :: Integer -> r
    fromIntegerBelowIntRange n = case lowerBoundRange of
      BelowIntRange -> case n < lowerBound of
        True  -> failure BelowLowerBound
        False -> case upperBoundRange of
          BelowIntRange -> case n > upperBound of
            True  -> failure AboveUpperBound
            False -> success (fromInteger n)
          _ -> success (fromInteger n)
      _ -> failure BelowLowerBound

    -- c * 10^ne for a coefficient outside the 'Int' range. This is rare, so
    -- normalise it and compare the result as an 'Integer'.
    fromScaledDown :: IntWithSign 'Negative -> r
    fromScaledDown ne = case scaleDownInteger c ne of
      Just n  -> fromIntegerValue n
      Nothing -> failure NotAnInteger

    fromIntegerValue :: Integer -> r
    fromIntegerValue n = case n < lowerBound of
      True  -> failure BelowLowerBound
      False -> case n > upperBound of
        True  -> failure AboveUpperBound
        False -> success (fromInteger n)
{-# INLINE toBoundedIntegerWith #-}

-- | @floatingOrInteger@ determines if the scientific is floating point or
-- integer.
--
-- In case it's floating-point the scientific is converted to the desired
-- 'RealFloat' using 'toRealFloat' and wrapped in 'Left'.
--
-- In case it's integer to scientific is converted to the desired 'Integral' and
-- wrapped in 'Right'.
--
-- /WARNING:/ To convert the scientific to an integral the magnitude @10^e@
-- needs to be computed. If applied to a huge exponent this could take a long
-- time. Even worse, when the destination type is unbounded (i.e. 'Integer') it
-- could fill up all space and crash your program! So don't apply this function
-- to untrusted input but use 'toBoundedInteger' instead.
--
-- Also see: 'isFloating' or 'isInteger'.
floatingOrInteger :: (RealFloat r, Integral i) => Scientific -> Either r i
floatingOrInteger s
    | Just s' <- isInteger_ s
    = Right (toIntegral s')

    | otherwise
    = Left (toRealFloat s)

----------------------------------------------------------------------
-- Predicates
----------------------------------------------------------------------

-- | Return 'True' if the scientific is a floating point, 'False' otherwise.
--
-- Also see: 'floatingOrInteger'.
isFloating :: Scientific -> Bool
isFloating = not . isInteger

-- | Return 'True' if the scientific is an integer, 'False' otherwise.
--
-- Also see: 'floatingOrInteger'.
isInteger :: Scientific -> Bool
isInteger = isJust . isInteger_

-- | Like 'isInteger', but if number is integer, return
-- 'Scientific' such that 'base10exponent' is non-negative.
-- /Note:/ this resulting scientific number might still be not 'normalise'd.
--
-- @since 0.3.9
--
-- For a negative exponent, a coefficient that fits in an 'Int' is divided on
-- 'Int' with 'quotPow10Int'. The result then always has exponent 0, which
-- 'toIntegral' and the other callers rely on.
isInteger_ :: Scientific -> Maybe Scientific
isInteger_ s@(Scientific c e) = case intSign e of
    NegativeInt ne -> (\q -> Scientific q 0) <$> case classifyInteger c of
      InIntRange ci -> toInteger <$> quotPow10Int ci ne
      _             -> scaleDownInteger c ne
    _ -> Just s
{-# INLINE isInteger_ #-}

-- | @Just (c * 10^e)@, if that is an integer.
--
-- The quotient always fits in an 'Int'. When @10^(-e)@ is bigger than any
-- 'Int' ('negativeIntMagnitude' gives 'Nothing'), only a zero coefficient
-- gives an integer. 'quotRemInt' skips the checks 'quotRem' makes for a
-- divisor of 0 or -1, which a power of ten never is.
quotPow10Int :: Int -> IntWithSign 'Negative -> Maybe Int
quotPow10Int c ne = case negativeIntMagnitude ne of
    Nothing -> case c of
      0 -> Just 0
      _ -> Nothing
    Just m -> case c `quotRemInt` m of
      (q, 0) -> Just q
      _      -> Nothing
{-# INLINE quotPow10Int #-}

-- | @c * 10^e@ for a coefficient outside the 'Int' range, if it is an
-- integer.
scaleDownInteger :: Integer -> IntWithSign 'Negative -> Maybe Integer
scaleDownInteger c ne
    -- This is @integerLog10' (abs c) < negate e@, written as a sum so it
    -- can't overflow: the log is non-negative and e is negative here.
    -- @negate minBound == minBound@, so the negated form wrongly let
    -- e == minBound through to @magnitude (negate e)@, which errors on a
    -- negative argument.
    | integerLog10' (abs c) + e < 0 = Nothing

    -- here the magnitude (negate e) is smaller than c because of previous check.
    -- That also means e > minBound, so negate e doesn't overflow.
    -- thus dividing by it once is at least as fast as normalising of whole scientific number
    -- in the worst case.
    | c < 0
    , let (q, r) = quotRem (negate c) (magnitude (negate e))
    = if r == 0 then Just (negate q) else Nothing

    | otherwise
    , let (q, r) = quotRem c (magnitude (negate e))
    = if r == 0 then Just q else Nothing
  where
    e = fromIntWithSign ne

----------------------------------------------------------------------
-- Parsing
----------------------------------------------------------------------

-- | Supports the skipping of parentheses and whitespaces. Example:
--
-- > > read " ( ((  -1.0e+3 ) ))" :: Scientific
-- > -1000.0
--
-- (Note: This @Read@ instance makes internal use of
-- 'scientificP' to parse the floating-point number.)
instance Read Scientific where
    readPrec = Read.parens $ ReadPrec.lift (ReadP.skipSpaces >> scientificP)

-- A strict pair
data SP = SP !Integer {-# UNPACK #-}!Int

-- | A parser for parsing a floating-point
-- number into a 'Scientific' value. Example:
--
-- > > import Text.ParserCombinators.ReadP (readP_to_S)
-- > > readP_to_S scientificP "3"
-- > [(3.0,"")]
-- > > readP_to_S scientificP "3.0e2"
-- > [(3.0,"e2"),(300.0,"")]
-- > > readP_to_S scientificP "+3.0e+2"
-- > [(3.0,"e+2"),(300.0,"")]
-- > > readP_to_S scientificP "-3.0e-2"
-- > [(-3.0,"e-2"),(-3.0e-2,"")]
--
-- Note: This parser only parses the number itself; it does
-- not parse any surrounding parentheses or whitespaces.
scientificP :: ReadP Scientific
scientificP = do
  let positive = (('+' ==) <$> ReadP.satisfy isSign) `mplus` return True
  pos <- positive

  let step :: Num a => a -> Int -> a
      step a digit = a * 10 + fromIntegral digit
      {-# INLINE step #-}

  ds <- ReadP.munch1 isDecimal
  let n = read ds :: Integer

  let s = SP n 0
      fractional = foldDigits (\(SP a e) digit ->
                                 SP (step a digit) (e-1)) s

  SP coeff expnt <- (ReadP.satisfy (== '.') >> fractional)
                    ReadP.<++ return s

  let signedCoeff | pos       =   coeff
                  | otherwise = (-coeff)

      eP = do posE <- positive
              e <- foldDigits step 0
              if posE
                then return   e
                else return (-e)

  (ReadP.satisfy isE >>
           ((Scientific signedCoeff . (expnt +)) <$> eP)) `mplus`
     return (Scientific signedCoeff    expnt)


foldDigits :: (a -> Int -> a) -> a -> ReadP a
foldDigits f z = do
    c <- ReadP.satisfy isDecimal
    let digit = ord c - 48
        a = f z digit

    ReadP.look >>= go a
  where
    go !a [] = return a
    go !a (c:cs)
        | isDecimal c = do
            _ <- ReadP.get
            let digit = ord c - 48
            go (f a digit) cs
        | otherwise = return a

isDecimal :: Char -> Bool
isDecimal c = c >= '0' && c <= '9'
{-# INLINE isDecimal #-}

isSign :: Char -> Bool
isSign c = c == '-' || c == '+'
{-# INLINE isSign #-}

isE :: Char -> Bool
isE c = c == 'e' || c == 'E'
{-# INLINE isE #-}


----------------------------------------------------------------------
-- Pretty Printing
----------------------------------------------------------------------

-- | See 'formatScientific' if you need more control over the rendering.
instance Show Scientific where
    showsPrec d s
        | coefficient s < 0 = showParen (d > prefixMinusPrec) $
               showChar '-' . showPositive (-s)
        | otherwise         = showPositive   s
      where
        prefixMinusPrec :: Int
        prefixMinusPrec = 6

        showPositive :: Scientific -> ShowS
        showPositive = showString . fmtAsGeneric . positiveLayout

        fmtAsGeneric :: ([Int], Int, Int) -> String
        fmtAsGeneric x = case x of
            (is, 1, pe) | pe >= -1 && pe <= 6 -> fmtAsFixed (is, pe + 1)
            _                                 -> fmtAsExponent x

-- | The 'decimalLayout' of a positive number.
positiveLayout :: Scientific -> ([Int], Int, Int)
positiveLayout (Scientific 0 _) = decimalLayout 0 0
positiveLayout (Scientific c e) = case normalizePositive c e of
    Scientific c' e' -> decimalLayout c' e'

fmtAsExponent :: ([Int], Int, Int) -> String
fmtAsExponent (is, p, pe) =
    case is of
      [0] -> "0.0e0"
      _   -> showLayoutDigits is p ++ ('e' : show pe)

fmtAsFixed :: ([Int], Int) -> String
fmtAsFixed (is, e)
    | e <= 0    = '0':'.':(replicate (-e) '0' ++ ds)
    | otherwise =
        let
           f 0 s    rs  = mk0 (reverse s) ++ '.':mk0 rs
           f n s    ""  = f (n-1) ('0':s) ""
           f n s (r:rs) = f (n-1) (r:s) rs
        in
           f e "" ds
  where
    mk0 "" = "0"
    mk0 ls = ls

    ds = map intToDigit is

-- | Like 'show' but provides rendering options.
formatScientific :: FPFormat
                 -> Maybe Int  -- ^ Number of decimal places to render.
                 -> Scientific
                 -> String
formatScientific format mbDecs s
    | coefficient s < 0 = '-':formatPositiveScientific (-s)
    | otherwise         =     formatPositiveScientific   s
  where
    formatPositiveScientific :: Scientific -> String
    formatPositiveScientific s' = case format of
        Generic  -> fmtAsGeneric        $ positiveLayout s'
        Exponent -> fmtAsExponentMbDecs $ positiveLayout s'
        Fixed    -> fmtAsFixedMbDecs    $ toDecimalDigits s'

    fmtAsGeneric :: ([Int], Int, Int) -> String
    fmtAsGeneric x = case x of
        (is, 1, pe) | pe >= -1 && pe <= 6 -> fmtAsFixedMbDecs (is, pe + 1)
        _                                 -> fmtAsExponentMbDecs x

    fmtAsExponentMbDecs :: ([Int], Int, Int) -> String
    fmtAsExponentMbDecs x = case mbDecs of
                              Nothing  -> fmtAsExponent x
                              Just dec -> fmtAsExponentDecs dec x

    fmtAsFixedMbDecs :: ([Int], Int) -> String
    fmtAsFixedMbDecs x = case mbDecs of
                           Nothing  -> fmtAsFixed x
                           Just dec -> fmtAsFixedDecs dec x

    fmtAsExponentDecs :: Int -> ([Int], Int, Int) -> String
    fmtAsExponentDecs dec x@(is, p, _) =
        let dec' = max dec 1 in
            case is of
             [0] -> '0' :'.' : take dec' (repeat '0') ++ "e0"
             _ -> case roundLayout (p + dec') x of
                    (is', p', pe') -> showLayoutDigits is' p' ++ 'e' : show pe'

    fmtAsFixedDecs :: Int -> ([Int], Int) -> String
    fmtAsFixedDecs dec (is, e) =
        let dec' = max dec 0 in
        if e >= 0 then
         let
          (ei,is') = roundTo (dec' + e) is
          (ls,rs)  = splitAt (e+ei) (map intToDigit is')
         in
         mk0 ls ++ (if null rs then "" else '.':rs)
        else
         let (ei,is') = roundTo dec' (replicate (-e) 0 ++ is)
         in case map intToDigit (if ei > 0 then is' else 0:is') of
             [] -> ""
             d:ds' -> d : (if null ds' then "" else '.':ds')
      where
        mk0 ls = case ls of { "" -> "0" ; _ -> ls}

----------------------------------------------------------------------

-- | Similar to 'Numeric.floatToDigits', @toDecimalDigits@ takes a
-- positive 'Scientific' number, and returns a list of digits and
-- a base-10 exponent. In particular, if @x>=0@, and
--
-- > toDecimalDigits x = ([d1,d2,...,dn], e)
--
-- then
--
--     1. @n >= 1@
--     2. @x = 0.d1d2...dn * (10^^e)@
--     3. @0 <= di <= 9@
--     4. @null $ takeWhile (==0) $ reverse [d1,d2,...,dn]@
--
-- The last property means that the coefficient will be normalized, i.e. doesn't
-- contain trailing zeros.
--
-- /Note:/ the exponent @e@ is an 'Int', so it can't hold the result for a
-- number whose normalized exponent is within @n@ of 'maxBound', like
-- @'scientific' 1 'maxBound'@: 'toDecimalDigits' calls 'error' for such a
-- number, rather than return a wrong exponent. 'show', 'formatScientific' and
-- the builders print every number correctly.
--
toDecimalDigits :: Scientific -> ([Int], Int)
toDecimalDigits (Scientific 0  _)  = ([0], 0)
toDecimalDigits (Scientific c' e') =
    case normalizePositive c' e' of
      Scientific c e
          -- n >= 1, so maxBound - n doesn't overflow.
        | e > maxBound - n -> error $
            "Data.Scientific.toDecimalDigits: the exponent of " ++
            show c ++ "e" ++ show e ++ " doesn't fit in an Int"
        | otherwise -> (ds, n + e)
        where
          -- show for Integer is faster than repeated quotRem _ 10
          ds = map (\d -> ord d - ord '0') (show c)
          n = length ds

----------------------------------------------------------------------
-- Normalization
----------------------------------------------------------------------

-- | Normalize a scientific number by dividing out powers of 10 from the
-- 'coefficient' and incrementing the 'base10Exponent' each time.
--
-- You should rarely have a need for this function since scientific numbers are
-- automatically normalized when pretty-printed and in 'toDecimalDigits'.
--
-- /Note:/ the 'base10Exponent' of the result is at most 'maxBound'. When
-- dividing out every power of 10 would take it past 'maxBound', only as many
-- are divided out as fit, so the 'coefficient' keeps some trailing zeros. The
-- result is still the same for every representation of the same number.
--
-- >>> normalize (scientific 10 maxBound) == scientific 10 maxBound
-- True
-- >>> let n = normalize (scientific 1000 (maxBound - 1)) in (coefficient n, base10Exponent n)
-- (100,9223372036854775807)
--
normalize :: Scientific -> Scientific
normalize (Scientific c e) = case compare c 0 of
    GT ->   normalizePositive   c  e
    LT -> -(normalizePositive (-c) e)
    EQ -> Scientific 0 0

-- | Normalize a positive coefficient and its exponent, without letting the
-- exponent go past 'maxBound': see 'normalize'.
normalizePositive :: Integer -> Int -> Scientific
normalizePositive !c !e = case stripPowers c 10 of
    (c', k)
        -- k >= 0, so maxBound - k doesn't overflow.
      | e <= maxBound - k -> Scientific c' (e + k)
        -- Here e > maxBound - k >= 0, so maxBound - e doesn't overflow, and
        -- it is less than k: put back the zeros that don't fit.
      | otherwise -> Scientific (c' * magnitude (k - (maxBound - e))) maxBound

stripPowers :: Integer -> Integer -> (Integer, Int)
stripPowers !c !p
    | r /= 0
    = (c, 0)

    -- remove factors of p*p; this speedups the normalisation by quite a bit.
    | let (c', k) = stripPowers q (p*p)
    , let (q', r') = quotRem c' p
    = if r' == 0 then (q', 2 * k + 2) else (c', 2 * k + 1)
  where
    (q, r) = quotRem c p
