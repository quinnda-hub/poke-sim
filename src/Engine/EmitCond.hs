{-# LANGUAGE OverloadedStrings #-}
-- | The lines of volatile conditions (view slice, lane v-c): the @-start@ a condition's @onStart@ adds, the @-start@ of its @onRestart@, the @-end@ of its
-- @onEnd@. Each is pure, reads the battle state, and is built only inside @emit@, so under the plain interpreters none of it runs.
--
-- The texts are Showdown's, written as the source writes them (data/moves.ts, data/conditions.ts, data/abilities.ts: @this.add('-start', pokemon, 'Aqua Ring')@),
-- and turned into effect arguments by 'Engine.View.Names.parseEffect', so that a name that is a move, a condition and an ability reads the way the parser reads it.
-- A condition that adds no such line (or whose line is interleaved with other lines of its handler, and is emitted there: Stockpile, Substitute) gives none.
module Engine.EmitCond
  ( startMsgs
  , restartMsgs
  , endMsgs
  , effText
  , bareMove
  ) where

import Data.Maybe (fromMaybe)
import qualified Data.Text as T
import qualified Data.Vector as V
import qualified Data.Vector.Strict as SV

import Engine.Dex
import Engine.Emit (identOf)
import Engine.Event (CondId (..), EffectKey (..), EffectKind (..))
import Engine.Rule (BoostStat (..))
import Engine.State
import Engine.View.Msg
import Engine.View.Names (moveName, parseEffect)

-- | An effect argument from the text Showdown writes.
effText :: Dex -> T.Text -> EffectName
effText dx t = fromMaybe (Literal LEmpty) (parseEffect dx t)

-- | A move named bare, as a line writes a move's name (@-start|X|Disable|Tackle@): read back the way the parser reads that text, which is the condition of that name when there
-- is one (a move named Taunt, Torment or Encore is the condition), so that the message is the canonical one.
bareMove :: Dex -> Int -> EffectName
bareMove dx ix = fromMaybe (Bare (EMove ix)) (parseEffect dx (moveName dx ix))

-- | The state of a volatile of the Pokemon.
volState :: Mon -> CondId -> Maybe EffectState
volState m c = case [st | Volatile i st <- SV.toList (monVolatiles m), i == fromEnum c] of
  (st : _) -> Just st
  [] -> Nothing

-- | The tags of a line that names an ability as the cause: @[from] ability: X@ and @[of] source@ (an @effect.effectType === 'Ability'@ test).
abilityTags :: Battle -> Actor -> Maybe Actor -> Maybe EffectKey -> [Tag]
abilityTags b a msrc meff = case meff of
  Just (EffectKey EffAbility i) -> [TFrom (Full (EAbility i)), TOf (identOf b (fromMaybe a msrc))]
  _ -> []

-- | The @-start@ line of a volatile's @onStart@, read after the @Start@ event succeeded: the Pokemon, the volatile, the source Pokemon (the Pokemon itself when none),
-- the move and the effect that added it.
startMsgs :: Dex -> Battle -> Actor -> CondId -> Maybe Actor -> Maybe MoveData -> Maybe EffectKey -> [Msg]
startMsgs dx b a c msrc mmv meff = case c of
  -- conditions.ts 163-172: `[fatigue]` for the locked move's confusion, an ability's name and source, else plain
  CConfusion -> case meff of
    Just (EffectKey EffVolatile i) | i == fromEnum CLockedMove -> [line ["confusion"] [TFatigue]]
    _ -> [line ["confusion"] (abilityTags b a msrc meff)]
  -- data/moves.ts 725-734: Cute Charm and Destiny Knot name themselves and the source
  CAttract -> case meff of
    Just (EffectKey EffAbility i) | abilityId dx i == "cutecharm" -> [line ["Attract"] (abilityTags b a msrc meff)]
    Just (EffectKey EffItem i) | itemId dx i == "destinyknot" -> [line ["Attract"] [TFrom (Full (EItem i)), TOf srcI]]
    _ -> [line ["Attract"] []]
  CAquaRing -> [line ["Aqua Ring"] []]
  -- data/moves.ts 2279-2283: Electromorphosis and Wind Power add the move that triggered them and the ability
  CCharge -> case meff of
    Just (EffectKey EffAbility i) | abilityId dx i `elem` ["electromorphosis", "windpower"] ->
      [MStart' self [effText dx "Charge", maybe (Literal LEmpty) (bareMove dx . mvIx) activeMv] [TFrom (Full (EAbility i))]]
    _ -> [line ["Charge"] []]
  -- data/moves.ts 3690-3696: the last move, and Cursed Body's name and source
  CDisable -> [MStart' self [effText dx "Disable", maybe (Literal LEmpty) (bareMove dx) (volState m CDisable >>= \st -> if esA st >= 0 then Just (esA st) else Nothing)] (abilityTags b a msrc meff)]
  CEncore -> [line ["Encore"] []]
  -- data/moves.ts 5988-5995: `[silent]` when Costar, Imposter, Psych Up or Transform copied it
  CFocusEnergy -> [line ["move: Focus Energy"] [TSilent | copied]]
  CHealBlock -> [line ["move: Heal Block"] []]
  CImprison -> [line ["move: Imprison"] []]
  CIngrain -> [line ["move: Ingrain"] []]
  CLeechSeed -> [line ["move: Leech Seed"] []]
  CMagnetRise -> [line ["Magnet Rise"] []]
  CNoRetreat -> [line ["move: No Retreat"] []]
  CPowerTrick -> [line ["Power Trick"] []]
  CSaltCure -> [line ["Salt Cure"] []]
  CSmackDown -> [line ["Smack Down"] []]
  CSyrupBomb -> [line ["Syrup Bomb"] []]
  CTarShot -> [line ["Tar Shot"] []]
  CTaunt -> [line ["move: Taunt"] []]
  CTelekinesis -> [line ["Telekinesis"] []]
  CThroatChop -> [line ["Throat Chop"] [TSilent]]
  CTorment -> [line ["Torment"] []]
  CUproar -> [line ["Uproar"] []]
  CEmbargo -> [line ["Embargo"] []]
  -- data/moves.ts 21163: `[of]` the source
  CYawn -> [line ["move: Yawn"] [TOf srcI]]
  -- data/moves.ts 3300: `-start`, `Curse`, `[of]` the source
  CCurse -> [line ["Curse"] [TOf srcI]]
  CFlashFire -> [line ["ability: Flash Fire"] []]
  -- abilities.ts 3541, 3677: the stat the paradox ability boosts, as `protosynthesis<stat>`
  CProtosynthesis -> [MStart' self [Literal (LProtosynthesis (statAt (maybe 0 esA (volState m c))))] []]
  CQuarkDrive -> [MStart' self [Literal (LQuarkDrive (statAt (maybe 0 esA (volState m c))))] []]
  _ -> []
  where
    m = monOf b a
    self = identOf b a
    srcI = identOf b (fromMaybe a msrc)
    line ts tags = MStart' self (map (effText dx) ts) tags
    activeMv = case mmv of
      Just mv -> Just mv
      Nothing -> bActiveMove b >>= \mu -> dxMoves dx V.!? muMove mu
    copied = case meff of
      Just (EffectKey EffAbility i) -> abilityId dx i `elem` ["costar", "imposter"]
      Just (EffectKey EffMove _) -> maybe False (\mv -> mvId mv `elem` ["psychup", "transform"]) mmv
      _ -> False

-- | The stat of a paradox ability's index (atk, def, spa, spd, spe).
statAt :: Int -> BoostStat
statAt i = case i of
  0 -> BAtk
  1 -> BDef
  2 -> BSpa
  3 -> BSpd
  _ -> BSpe

-- | The @-start@ line of a volatile's @onRestart@, for the volatile that is already there: Charge's (data/moves.ts 2285-2290).
restartMsgs :: Dex -> Battle -> Actor -> CondId -> Maybe Actor -> Maybe MoveData -> Maybe EffectKey -> [Msg]
restartMsgs dx b a c msrc mmv meff = case c of
  CCharge -> startMsgs dx b a CCharge msrc mmv meff
  _ -> []

-- | The @-end@ line of a volatile's @onEnd@, read before the volatile goes (its state is still in place).
endMsgs :: Dex -> Battle -> Actor -> CondId -> [Msg]
endMsgs dx b a c = case c of
  CConfusion -> [line ["confusion"] []]
  CAttract -> [line ["Attract"] [TSilent]]
  CCharge -> [line ["Charge"] [TSilent]]
  CDisable -> [line ["Disable"] []]
  CEncore -> [line ["Encore"] []]
  CEmbargo -> [line ["Embargo"] []]
  CHealBlock -> [line ["move: Heal Block"] []]
  CMagnetRise -> [line ["Magnet Rise"] []]
  CPowerTrick -> [line ["Power Trick"] []]
  CSaltCure -> [line ["Salt Cure"] []]
  CSyrupBomb -> [line ["Syrup Bomb"] [TSilent]]
  CTaunt -> [line ["move: Taunt"] []]
  CTelekinesis -> [line ["Telekinesis"] []]
  CThroatChop -> [line ["Throat Chop"] [TSilent]]
  CTorment -> [line ["Torment"] []]
  CUproar -> [line ["Uproar"] []]
  CYawn -> [line ["move: Yawn"] [TSilent]]
  CFlashFire -> [line ["ability: Flash Fire"] [TSilent]]
  CSubstitute -> [line ["Substitute"] []]
  -- abilities.ts 3573, 3709: the volatile's End (the ability's own End writes a `[silent]` one, where it is)
  CProtosynthesis -> [line ["Protosynthesis"] []]
  CQuarkDrive -> [line ["Quark Drive"] []]
  -- conditions.ts 245-247: the move that trapped, then `[partiallytrapped]`
  CPartiallyTrapped -> [MEnd self [maybe (Bare (ECond CPartiallyTrapped)) (bareMove dx) (trapMove m)] [TPartiallyTrapped]]
  _ -> []
  where
    m = monOf b a
    self = identOf b a
    line ts tags = MEnd self (map (effText dx) ts) tags

-- | The move that a Pokemon's @partiallytrapped@ volatile was made by (@effectState.sourceEffect@): the state's 'esB' above its four-bit divisor field holds it plus one.
trapMove :: Mon -> Maybe Int
trapMove m = case [esB st | Volatile i st <- SV.toList (monVolatiles m), i == fromEnum CPartiallyTrapped] of
  (v : _) | v `div` 16 > 0 -> Just (v `div` 16 - 1)
  _ -> Nothing
