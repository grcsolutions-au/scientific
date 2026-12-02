{-# LANGUAGE OverloadedStrings, Safe #-}

module Data.Text.Lazy.Builder.Scientific
    ( scientificBuilder
    , formatScientificBuilder
    , FPFormat(..)
    ) where

import           Data.Scientific   (Scientific)
import qualified Data.Scientific as Scientific

import Data.Text.Lazy.Builder.RealFloat (FPFormat(..))

import Data.Text.Lazy.Builder       (Builder, fromString, singleton, fromText)
import Data.Text.Lazy.Builder.Int   (decimal)
import qualified Data.Text as T     (replicate)
import Utils (roundTo, i2d, decimalLayout, roundLayout, showLayoutDigits)

import Data.Monoid                  ((<>))

-- | A @Text@ @Builder@ which renders a scientific number to full
-- precision, using standard decimal notation for arguments whose
-- absolute value lies between @0.1@ and @9,999,999@, and scientific
-- notation otherwise.
scientificBuilder :: Scientific -> Builder
scientificBuilder = formatScientificBuilder Generic Nothing

-- | Like 'scientificBuilder' but provides rendering options.
formatScientificBuilder :: FPFormat
                        -> Maybe Int  -- ^ Number of decimal places to render.
                        -> Scientific
                        -> Builder
formatScientificBuilder fmt decs scntfc
   | scntfc < 0 = singleton '-' <> doFmt fmt (-scntfc)
   | otherwise  =                  doFmt fmt   scntfc
 where
  doFmt format s = case format of
     Generic -> case layout of
       (is, 1, pe) | pe >= -1 && pe <= 6 -> fmtFixed (is, pe + 1)
       _                                 -> fmtExponent layout
     Exponent -> fmtExponent layout
     Fixed -> fmtFixed (Scientific.toDecimalDigits s)
   where
    layout = case Scientific.normalize s of
      n -> decimalLayout (Scientific.coefficient n) (Scientific.base10Exponent n)

  fmtExponent (is, p, pe) =
      case decs of
       Nothing -> case is of
         [0] -> "0.0e0"
         _   -> fromString (showLayoutDigits is p) <> singleton 'e' <> decimal pe
       Just dec ->
        let dec' = max dec 1 in
        case is of
         [0] -> "0." <> fromText (T.replicate dec' "0") <> "e0"
         _ -> case roundLayout (p + dec') (is, p, pe) of
                (is', p', pe') -> fromString (showLayoutDigits is' p') <> singleton 'e' <> decimal pe'

  fmtFixed (is, e) =
      let
       ds = map i2d is
       mk0 ls = case ls of { "" -> "0" ; _ -> fromString ls}
      in
      case decs of
       Nothing
          | e <= 0    -> "0." <> fromText (T.replicate (-e) "0") <> fromString ds
          | otherwise ->
             let
                f 0 s    rs  = mk0 (reverse s) <> singleton '.' <> mk0 rs
                f n s    ""  = f (n-1) ('0':s) ""
                f n s (r:rs) = f (n-1) (r:s) rs
             in
                f e "" ds
       Just dec ->
        let dec' = max dec 0 in
        if e >= 0 then
         let
          (ei,is') = roundTo (dec' + e) is
          (ls,rs)  = splitAt (e+ei) (map i2d is')
         in
         mk0 ls <> (if null rs then "" else singleton '.' <> fromString rs)
        else
         let (ei,is') = roundTo dec' (replicate (-e) 0 ++ is)
         in case map i2d (if ei > 0 then is' else 0:is') of
              [] -> mempty
              d:ds' -> singleton d <> (if null ds' then "" else singleton '.' <> fromString ds')
