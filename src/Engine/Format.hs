{-# LANGUAGE OverloadedStrings #-}
-- | Format-dependent rules that the engine consults.
--
-- Mirrors what Showdown attaches per format (config/formats.ts). For slice 0
-- the only difference that matters is @battle.trunc@.
module Engine.Format
  ( TruncRule (..)
  , Format (..)
  , gen9ou
  , FormatLines (..)
  , formatLines
  , trunc
  , truncBits
  ) where

import Data.Bits ((.&.))
import qualified Data.Text as T

-- | Showdown's @battle.trunc@ variants.
data TruncRule
  = -- | @dex.trunc@ (sim/dex.ts): wrap to unsigned 32 bits; with a bit count, take the value modulo @2^bits@.
    TruncUnsigned32
  | -- | @Math.trunc@ (formats with @battle: { trunc: Math.trunc }@): no wrapping, bit count ignored.
    TruncPlain
  deriving (Eq, Show)

-- | The format knobs the engine reads.
newtype Format = Format
  { fmtTrunc :: TruncRule
  }
  deriving (Eq, Show)

-- | @[Gen 9] OU@.
gen9ou :: Format
gen9ou = Format {fmtTrunc = TruncUnsigned32}

-- | @tr(x)@ for an already-integral non-negative value (fractions are
-- truncated by the caller with 'quot').
trunc :: Format -> Int -> Int
trunc f x = case fmtTrunc f of
  TruncUnsigned32 -> x .&. 0xFFFFFFFF
  TruncPlain -> x
{-# INLINE trunc #-}

-- | @tr(x, bits)@.
truncBits :: Format -> Int -> Int -> Int
truncBits f bits x = case fmtTrunc f of
  TruncUnsigned32 -> (x .&. 0xFFFFFFFF) `rem` (2 ^ bits)
  TruncPlain -> x
{-# INLINE truncBits #-}

-- | The static strings a format writes into the battle log (view slice): its name for the @|tier|@ line and the @|rule|@ lines that the
-- rulesets' @onBegin@ add, in the order of the format's rule table (sim/battle.ts 1953-1966, data/rulesets.ts). Text, so kept out of 'Format'
-- and out of the battle state; the view's render reads it, keyed by the format.
data FormatLines = FormatLines
  { flTier :: !T.Text
  , flRules :: ![T.Text]
  }
  deriving (Eq, Show)

-- | The strings of a format (@[Gen 9] OU@ is the only one the engine has).
formatLines :: Format -> FormatLines
formatLines f
  | f == gen9ou = FormatLines
      { flTier = "[Gen 9] OU"
      , flRules =
          [ "HP Percentage Mod: HP is shown in percentages"
          , "Endless Battle Clause: Forcing endless battles is banned"
          , "Species Clause: Limit one of each Pokemon"
          , "OHKO Clause: OHKO moves are banned"
          , "Evasion Items Clause: Evasion items are banned"
          , "Evasion Moves Clause: Evasion moves are banned"
          , "Evasion Abilities Clause: Evasion abilities are banned"
          , "Sleep Moves Clause: Sleep-inducing moves are banned"
          ]
      }
  | otherwise = FormatLines {flTier = "", flRules = []}
