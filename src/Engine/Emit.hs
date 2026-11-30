{-# LANGUAGE OverloadedStrings #-}
-- | What the engine's emission sites share (view slice): the protocol's references to a Pokemon, its health and details, and the
-- text-free names of the effects a line cites. Each is pure and reads the battle state; the sites that emit call them inside
-- @emit@, so under the plain interpreters (@emit _ = pure ()@) none of this runs.
--
-- Showdown's sources: @Pokemon.toString@ (sim/pokemon.ts 552), @getHealth@ (2082-2110), @getUpdatedDetails@ / @getFullDetails@ (557-570).
module Engine.Emit
  ( identOf
  , healthOf
  , detailsOf
  , statusIdOf
  , effectNameOf
  , moveIxNamed
    -- move outcomes (lane v-b)
  , emitB
  , abilityFull
  , itemFull
  , moveFull
  , moveBare
  , moveBareIx
  , statusEffect
  , immuneMessage
    -- field and activations (lane v-d)
  , effNamed
  , fieldNamed
    -- items, abilities, formes and text (lane v-e)
  , abilityBare
  , updatedDetails
  , detailsChangeOf
  , causeFull
  , announceMsgs
  , foesOfEmit
  ) where

import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe)
import qualified Data.Text as T
import qualified Data.Vector.Strict as SV

import Engine.Damage (groundedNull, hasAbility, ignoringItem, monTypes, slotEffect, suppressingAbility, typeMod)
import Engine.Dex
import Engine.Event (CondId (..), EffectKey (..), EffectKind (..))
import Engine.Log (MonadEngine, MonadLog (..))
import Engine.Monad (Eng, get)
import Engine.Rule (MoveRule (..), Ohko (..), StatusId (..))
import Engine.State
import Engine.View.Msg
import Engine.View.Names (abilityName, detailsSpecies, fieldName, lookupBare, moveName, parseEffect)

-- | @pokemon.toString()@ (pokemon.ts 552-554): a Pokemon as a line names it. Under Illusion the line shows the disguise
-- (@this.illusion.fullname@): the team index is the disguise's, and whether the Pokemon is active is the wearer's own (@this.isActive@).
identOf :: Battle -> Actor -> Ident
identOf b a@(Actor p o) = Ident p (if ill >= 0 then ill else o) (monActive m)
  where
    m = monOf b a
    ill = monIllusion m

-- | @pokemon.getHealth()@ (pokemon.ts 2082-2110) in its exact form: a Pokemon with no HP is @0 fnt@ (no status), the rest @hp/maxhp@ and the
-- major status. The channel's own form is "Engine.View.Project"'s.
healthOf :: Mon -> Health
healthOf m
  | monHp m <= 0 = Health HpFainted Nothing
  | otherwise = Health (HpExact (monHp m) (monMaxHp m)) (statusIdOf (monStatus m))

-- | The major status @getHealth@ appends.
statusIdOf :: MonStatus -> Maybe StatusId
statusIdOf s = case s of
  StatusBrn -> Just Brn
  StatusPar -> Just Par
  StatusPsn -> Just Psn
  StatusTox -> Just Tox
  StatusFrz -> Just Frz
  StatusSlp -> Just Slp
  StatusNone -> Nothing
  StatusFainted -> Nothing

-- | @pokemon.getFullDetails()@ (pokemon.ts 565-570) without the health: @this.details@ (the species of @baseSpecies@, level, gender and
-- shininess: 'getUpdatedDetails' 557-563, rewritten by every permanent forme change), or under Illusion the disguise's species, gender and
-- shininess with the wearer's level (@illusionlevelmod@ is not a gen9ou rule), then @, tera:<type>@ once Terastallized.
detailsOf :: Dex -> Battle -> Actor -> Details
detailsOf dx b a@(Actor p _) = Details
  { dSpecies = detailsSpecies dx species
  , dLevel = monLevel m
  , dGender = gender
  , dShiny = shiny
  , dTera = if monTerastallized m then Just (monTeraType m) else Nothing
  }
  where
    m = monOf b a
    ill = monIllusion m
    (species, gender, shiny) = case sMons (sideOf p b) SV.!? ill of
      Just mask | ill >= 0 -> (monSpecies mask, monGender mask, monShiny mask)
      _ -> (monBaseSpecies m, monGender m, monShiny m)

-- | The effect a line cites for a condition, ability, item or field condition (@effect.fullname@): an ability or item with its kind prefix, a
-- status, volatile or field condition bare. A Pokemon's @tox@ is written @psn@ (battle.ts 2159). 'Nothing' for the kinds that are no line's
-- name: a move (the effect of damage a move deals), and the literals of recoil, drain and crash, which their callers write.
effectNameOf :: EffectKey -> Maybe EffectName
effectNameOf (EffectKey k i) = case k of
  EffStatus -> Just (Bare (ECond (statusCond i)))
  EffVolatile -> Just (Bare (ECond (toEnum i)))
  EffAbility -> Just (Full (EAbility i))
  EffItem -> Just (Full (EItem i))
  EffSideCond -> Just (Bare (EField i))
  EffWeather -> Just (Bare (EField i))
  EffTerrain -> Just (Bare (EField i))
  EffPseudoWeather -> Just (Bare (EField i))
  EffSlotCond -> Just (Bare (EField i))
  EffMove -> Nothing
  EffRecoil -> Nothing
  EffDrain -> Nothing
  EffCrash -> Nothing
  where
    statusCond n
      | n == fromEnum CTox = CPsn -- tox is written psn
      | otherwise = toEnum n

-- | The dex index of a move by id (-1 for none: the emission sites that name a move of their own, where the engine holds no field for it).
moveIxNamed :: Dex -> T.Text -> Int
moveIxNamed dx name = M.findWithDefault (-1) name (dxMoveIx dx)

-- ---------------------------------------------------------------------------
-- Emission helpers of the move outcomes (lane v-b)

-- | Emit a message built from the battle as it is now. The argument is not forced under the plain interpreters.
emitB :: MonadEngine m => (Battle -> Msg) -> Eng m ()
emitB f = get >>= \b -> emit (f b)
{-# INLINE emitB #-}

-- | An ability as a line names it with its kind (@ability: Damp@): the argument of @[from]@ and of the reasons of @cant@.
abilityFull :: Dex -> T.Text -> EffectName
abilityFull dx name = Full (EAbility (M.findWithDefault (-1) name (dxAbilityIx dx)))

-- | An item as a line names it with its kind (@item: Ability Shield@).
itemFull :: Dex -> T.Text -> EffectName
itemFull dx name = Full (EItem (M.findWithDefault (-1) name (dxItemIx dx)))

-- | A move as a line names it with its kind (@move: Gravity@, @move: Substitute@).
moveFull :: Dex -> T.Text -> EffectName
moveFull dx name = Full (EMove (moveIxNamed dx name))

-- | A move as a line names it bare (@Attract@, @Focus Punch@: the name of a move passed as an effect or a string), in the form 'Engine.View.Canon' gives it: a name
-- that is also a condition's (Fly, Attract, Uproar) is read as the condition.
moveBareIx :: Dex -> Int -> EffectName
moveBareIx dx ix = Bare (fromMaybe (EMove ix) (lookupBare dx (moveName dx ix)))

-- | 'moveBareIx' of a move by id.
moveBare :: Dex -> T.Text -> EffectName
moveBare dx name = moveBareIx dx (moveIxNamed dx name)

-- | The @-immune@ line of @pokemon.runImmunity(move, true)@ for a Pokemon that is immune to the type (pokemon.ts 2277-2288): the Levitate or Eelevate form for
-- a Ground move that @isGrounded@ gave @null@ for (the ability reached, with nothing above it grounding or un-grounding the Pokemon), else the bare line.
immuneMessage :: Dex -> Battle -> Actor -> Int -> Bool -> (Ident, [EffectName], [Tag])
immuneMessage dx b a atkType negateImmunity = (identOf b a, [], tags)
  where
    tags
      | atkType == dxTyGround dx && groundedNull negateImmunity dx b a =
          [TFrom (Full (EAbility (if hasAbility dx b a (dxAbLevitate dx) then dxAbLevitate dx else dxAbEelevate dx)))]
      | otherwise = []

-- | A major status as a line names it (@par@, @tox@: the id of the status condition).
statusEffect :: StatusId -> EffectName
statusEffect st = Bare (ECond (case st of Brn -> CBrn; Par -> CPar; Psn -> CPsn; Tox -> CTox; Frz -> CFrz; Slp -> CSlp))

-- ---------------------------------------------------------------------------
-- Emission helpers of the field and the activations (lane v-d)

-- | An effect argument written as Showdown's call site writes it (@move: Trick Room@, @Reflect@, @item: Safety Goggles@), in the canonical reading
-- 'Engine.View.Canon' gives that text: for the names that are written in more than one way and the texts that are no dex name at all, the text
-- decides. A text that reads as nothing (a call site the dex does not know) is the empty literal, which no line has and the parity test shows.
effNamed :: Dex -> T.Text -> EffectName
effNamed dx t = fromMaybe (Literal LEmpty) (parseEffect dx t)

-- | The display name of a field condition (a side condition, weather, terrain or pseudo-weather) by its index, written bare.
fieldNamed :: Dex -> Int -> EffectName
fieldNamed dx i = effNamed dx (fieldName dx i)

-- ---------------------------------------------------------------------------
-- Emission helpers of the items, abilities, formes and text (lane v-e)

-- | An ability named bare, as a line writes the name of the ability it announces (@-ability|X|Pressure@), in the canonical reading of that text.
abilityBare :: Dex -> Int -> EffectName
abilityBare dx ix = effNamed dx (abilityName dx ix)

-- | A cause with its kind prefix (@effect.fullname@: @move: Worry Seed@, @ability: Trace@, @item: Red Card@): the move in use for a move cause. 'Nothing' for a cause that has no such name.
causeFull :: Battle -> EffectKey -> Maybe EffectName
causeFull b (EffectKey k i) = case k of
  EffMove -> case bActiveMove b of
    Just mu | muMove mu >= 0 -> Just (Full (EMove (muMove mu)))
    _ -> Nothing
  EffAbility -> Just (Full (EAbility i))
  EffItem -> Just (Full (EItem i))
  _ -> Nothing

-- | @pokemon.getUpdatedDetails()@ (pokemon.ts 557-563): the details of the species the Pokemon is now (not its @details@, the base species'), with no Tera type: Illusion's
-- @replace@ line (abilities.ts 2082).
updatedDetails :: Dex -> Mon -> Details
updatedDetails dx m = Details
  { dSpecies = detailsSpecies dx (monSpecies m)
  , dLevel = monLevel m
  , dGender = monGender m
  , dShiny = monShiny m
  , dTera = Nothing
  }

-- | The details of a @detailschange@ line (pokemon.ts 1465-1468): `(this.illusion || this).details`, which is the details of the disguise's own species and level
-- under Illusion, then `, tera:<type>` once the Pokemon itself is Terastallized.
detailsChangeOf :: Dex -> Battle -> Actor -> Details
detailsChangeOf dx b a@(Actor p _) = Details
  { dSpecies = detailsSpecies dx (monBaseSpecies shown)
  , dLevel = monLevel shown
  , dGender = monGender shown
  , dShiny = monShiny shown
  , dTera = if monTerastallized m then Just (monTeraType m) else Nothing
  }
  where
    m = monOf b a
    shown = if monIllusion m >= 0 then monOf b (Actor p (monIllusion m)) else m

-- | @pokemon.foes()@ in singles: the foe's active Pokemon when it is in play with HP.
foesOfEmit :: Battle -> Actor -> [Actor]
foesOfEmit b (Actor p _) =
  [ f | let q = other p, sHasActive (sideOf q b), let f = activeActor q b, monHp (monOf b f) > 0 ]

-- | The lines of an ability's @onStart@ that only announce it (data/abilities.ts: @this.add('-ability', pokemon, 'Pressure')@), for the effect the running @Start@ is of:
-- Pressure, Mold Breaker, Teravolt, Turboblaze and Comatose always; the four Ruin abilities unless the holder's ability is being ignored by the move in use
-- (@if (this.suppressingAbility(pokemon)) return@, 386, 4823, 4876, 5289); Anticipation (175-193) when a foe's move of the damaging kind is super effective on the
-- holder or is an OHKO move (once, whatever the number of moves); Frisk (1546-1554) for the foe's item, with the foe's item named, the ability and the holder as the source.
announceMsgs :: Dex -> Battle -> Actor -> EffectKey -> [Msg]
announceMsgs dx b holder (EffectKey EffAbility ix) = case abilityId dx ix of
  nm
    | nm `elem` ["pressure", "moldbreaker", "teravolt", "turboblaze", "comatose"] -> [line]
    | nm `elem` ["swordofruin", "tabletsofruin", "beadsofruin", "vesselofruin"] -> [line | not (suppressingAbility dx b holder)]
    | nm == "anticipation" -> [line | anticipates]
    | nm == "frisk" ->
        [ MItem (identOf b f) it [TFrom (abilityFull dx "frisk"), TOf (identOf b holder)]
        | f <- foesOfEmit b holder, let it = monItem (monOf b f), it /= noItem ]
    | otherwise -> []
  where
    line = MAbility (identOf b holder) [abilityBare dx ix] []
    hm = monOf b holder
    anticipates = or
      [ not (mvStatus mv) && ((not (immune (mvType mv)) && typeMod dx (mvType mv) hm > 0) || mrOhko (mvRule mv) /= NoOhko)
      | f <- foesOfEmit b holder, ms <- SV.toList (monMoves (monOf b f)), let mv = moveData dx (msMove ms) ]
    immune t = let (t1, t2, t3) = monTypes dx hm in any (\x -> slotEffect dx x t == 3) [t1, t2, t3]
announceMsgs dx b holder (EffectKey EffItem ix)
  -- items.ts 192-194: Air Balloon's `onStart` names it unless the holder ignores its item or Gravity is up
  | ix == dxItAirballoon dx, not (ignoringItem dx b (monOf b holder)), not (SV.any (\(CondEntry i _) -> i == dxFcGravity dx) (fPseudo (bField b))) =
      [MItem (identOf b holder) ix []]
announceMsgs _ _ _ _ = []
