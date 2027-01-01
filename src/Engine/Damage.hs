{-# LANGUAGE OverloadedStrings #-}
-- | Type matchups, critical-hit odds and the damage formula
-- (Showdown battle-actions.ts @getDamage@ / @modifyDamage@, battle.ts @modify@ / @randomizer@).
module Engine.Damage
  ( critDenominator
  , isImmune
  , isImmuneNeg
  , typeImmuneTo
  , statusKey
  , monTypes
  , monTypesPreTera
  , monTypesStored
  , monTypesBase
  , unknownType
  , slotEffect
  , teraFloor
  , isStellar
  , stellarBoosts
  , hasTypeNamed
  , hasTypeId
  , hasItemNamed
  , typeIdNamed
  , isGrounded
  , isGroundedWith
  , groundedNull
  , ignoringItem
  , ignoringItemFling
  , ignoringAbility
  , ignoringAbilityMon
  , suppressingAbility
  , hasAbility
  , hasAbilityByName
  , hasItemByName
  , suppressingSecondaries -- slice 10 base
  , isSemiInvulnerable
  , typeIsNamed
  , typeMod
  , moveTypeMod
  , hitTypeMod
  , iceFaceGuards -- slice 10i
  , teraShellActive
  , teraShellMod
  , disguiseGuards
  , baseDamage
  , modifyDamage
  , stabModifier
  , leastDamage
  , truncDamage
  ) where

import Data.Bits (testBit)
import qualified Data.Map.Strict as M
import qualified Data.Text as T
import Data.Maybe (fromMaybe)
import qualified Data.Vector as V
import qualified Data.Vector.Strict as SV

import Engine.Dex
import Engine.Event (Body (..), CondId (..), EventId (..), HandlerSpec (..), NativeId (..), Prefix (..))
import Engine.Format (Format, trunc, truncBits)
import Engine.Modifier (modify)
import Engine.Rule (Hits (..), MoveRule (..), StatusId (..))
import Engine.State (monStellarBoosted, Actor (..), Battle (..), CondEntry (..), EffectState (..), Field (..), Mon (..), MonStatus (..), MoveInUse (..), Player (..), Side (..), Volatile (..), activeOrig, monOf, monTransformed, noItem, sideOf)

-- | Denominator of the crit chance for a crit stage, or 'Nothing' when the move cannot crit
-- (gen 7+ table @[0, 24, 8, 2, 1]@ indexed by the clamped @critRatio@).
critDenominator :: Int -> Maybe Int
critDenominator ratio = case max 0 (min 4 ratio) of
  0 -> Nothing
  1 -> Just 24
  2 -> Just 8
  3 -> Just 2
  _ -> Just 1

-- | @pokemon.getTypes()@ (pokemon.ts 2160-2168): @runEvent('Type', this, null, null, this.types)@, then Normal for a Pokemon
-- left with none (gen >= 5). The pair of types, 'noType' for a missing second one. Every read of a Pokemon's types goes
-- through here (STAB, the type chart, @getImmunity@, @runImmunity@, @hasType@, @isGrounded@); 'monType1' and 'monType2' are
-- Showdown's stored @this.types@.
--
-- The event's only listener is the Roost volatile (data/moves.ts @roost.condition.onType@: the types without Flying). An
-- effect is supported only when every handler the export lists for it has a body, and "Engine.Effects" has none for
-- @Type@ (a property checks that no table but Roost's volatile has one). So the @runEvent@ is a fold over the Pokemon's
-- volatiles that have the handler, as a pure function; at most one does, so it sorts nothing and draws nothing. The fast path,
-- a Pokemon with no volatile, returns the stored types: exact because no ability, item, status, side, field or foe handler of
-- the event exists.
-- A Terastallized Pokemon returns @[terastallized]@ before the event (2161-2163), unless its Tera type is Stellar, which
-- keeps its types and runs the event as usual. Roost's volatile does not apply to a Terastallized Pokemon, and cannot be added
-- (data/moves.ts 15449).
-- slice 10h: the triple is @getTypes()@, @addedType@ (Forest's Curse, Trick-or-Treat) appended after the event (2167) in the first free slot, 'noType' when there is
-- none. A Terastallized Pokemon returns its Tera type alone, with no added type.
monTypes :: Dex -> Mon -> (Int, Int, Int)
monTypes dx m
  | monTerastallized m && not (isStellar dx m) = (monTeraType m, noType, noType)
  | otherwise = monTypesPreTera dx m

-- | slice 10h. The @???@ type of a Pokemon's own type list (Double Shock turns an Electric type into it: data/moves.ts 3960). A type slot holds a type id, 'noType' for
-- a slot with no type (the second, of a single-typed Pokemon; the third, with no added type), or 'unknownType': the type @???@ is no entry of the type table, and the
-- type chart treats it as neutral (dex.ts @getEffectiveness@: `if (!typeData) return 0`). Every reader of a slot that indexes the table tests @>= 0@.
unknownType :: Int
unknownType = -2

-- | A type slot's effectiveness code against an attacking type: 0 for a slot that is no table entry ('noType', 'unknownType').
slotEffect :: Dex -> Int -> Int -> Int
slotEffect dx t atkType = if t < 0 || atkType < 0 then 0 else typeEffect dx t atkType -- slice 10z: an attacking type of `???` ('unknownType') is neutral: `dex.getEffectiveness` has no entry for it
{-# INLINE slotEffect #-}

-- | @pokemon.terastallized === 'Stellar'@.
isStellar :: Dex -> Mon -> Bool
isStellar dx m = monTerastallized m && typeIsId (monTeraType m) (dxTyStellar dx)

-- | Whether this hit's STAB step (battle-actions.ts 1835-1840) takes the Stellar branch for the attacker: it is Stellar, the move
-- has a type (@type !== '???'@, 1822) and the type is not yet in @stellarBoostedTypes@, or the move already carries
-- @stellarBoosted@ (an earlier hit of the same use). The branch then marks the move and pushes the type.
stellarBoosts :: Dex -> Mon -> MoveData -> Bool
stellarBoosts dx m mv =
  isStellar dx m && mvType mv /= noType && mvType mv /= unknownType {- slice 10z: `type !== '???'` -} && (not (testBit (monStellarBoosted m) (mvType mv)) || mvStellarBoosted mv)

-- | @pokemon.getTypes(false, true)@ (@preterastallized@): the stored types through the @Type@ event, as 'monTypes' computes
-- them for a Pokemon that has not Terastallized.
monTypesPreTera :: Dex -> Mon -> (Int, Int, Int)
monTypesPreTera dx m = withAdded (monTypesStored dx m)
  where
    withAdded (a, b)
      | monAddedType m == noType = (a, b, noType)
      | b == noType = (a, monAddedType m, noType)
      | otherwise = (a, b, monAddedType m)

-- | @getTypes(true, true)@ without the Tera step: the stored types through the @Type@ event, with no @addedType@.
monTypesStored :: Dex -> Mon -> (Int, Int)
monTypesStored dx m
  | SV.null vs = monTypesBase dx m
  | otherwise = SV.foldl' (monTypesApply dx) (monTypesBase dx m) vs
  where
    vs = monVolatiles m

-- | slice 10 codex. The types the @Type@ event hands to Roost's listener (priority -1): the stored types after the species condition's (@arceus@, priority 1), which
-- is `roost.volatiles.typeWas` (moves.ts 15455-15456: `this.effectState.typeWas = types`) when the Pokemon roosts, and `getTypes(true, true)` otherwise.
-- 'Engine.Dispatch.transformInto' copies this pair (pokemon.ts 1315-1316).
monTypesBase :: Dex -> Mon -> (Int, Int)
monTypesBase dx m = base
  where
    -- slice 10b. The species condition's Type listener (priority 1, so before Roost's -1): the @arceus@ condition of an Arceus forme as base species (conditions.ts 856-870,
    -- inherited by every forme: dex-species.ts 528-535): `if (pokemon.transformed || pokemon.ability !== 'multitype' && this.gen >= 8) return types`; else the type of the
    -- plate in `pokemon.getItem()` (the raw item: no 'ignoringItem'), or Normal without one. The raw ability is tested ('monAbility', not 'hasAbility': the ability being ignored
    -- changes nothing, and Multitype is cantsuppress). A transformed Pokemon returns the types unchanged (`pokemon.transformed`).
    -- The Silvally condition is not modelled: RKS System has no legal holder, so its listener always returns the types it was given.
    -- A Pokemon out of play has no handlers for a @runEvent@ on itself (battle.ts 1075-1084: `target.isActive || source?.isActive`, and the Type event has no source), so its
    -- types are the stored ones: a benched Arceus, and every Pokemon before the first switch-in, shows its forme's own type (the snapshots read them).
    base
      | monActive m, not (monTransformed m), monAbility m == dxMultitype dx, spBaseSpecies (speciesData dx (monBaseSpecies m)) == "Arceus" =
          let plate = if monItem m == noItem then noType else dxPlateType dx V.! monItem m
           in (if plate /= noType then plate else fromMaybe noType (knownId (dxTyNormal dx)), noType)
      | otherwise = (monType1 m, monType2 m)

-- (slice 10 codex: the volatiles' listeners, applied by 'monTypesStored')
monTypesApply :: Dex -> (Int, Int) -> Volatile -> (Int, Int)
monTypesApply dx ts (Volatile i _) = case condSpec (conditionOf dx (toEnum i :: CondId)) POwn EvType >>= hsBody of
  -- roost.onType(types): `types.filter(type => type !== 'Flying')`; an empty result is ['Normal'] (getTypes)
  Just (BNative NRoostType) -> withoutFlying ts
  _ -> ts
  where
    withoutFlying (t1, t2) =
      case [t | t <- [t1, t2], t /= noType, not (typeIsId t (dxTyFlying dx))] of
        [] -> (fromMaybe noType (knownId (dxTyNormal dx)), noType)
        [a] -> (a, noType)
        (a : b' : _) -> (a, b')

-- | Type immunity of the defender to a move type (@pokemon.runImmunity@, pokemon.ts 2258-2290; the move's own
-- @ignoreImmunity@ is the caller's) given the result of its @NegateImmunity@ event (@negateImmunity = !runEvent('NegateImmunity', this, type)@, 2271), which
-- 'Engine.Dispatch.runImmunity' runs. The typeless "???" (Struggle) is never blocked. A Ground move goes through
-- @isGrounded(negateImmunity)@ ('isGroundedWith': a Roosted Flying type is grounded, so Ground hits it), every other type is immune unless negated, through
-- @dex.getImmunity(type, this)@ on @getTypes()@ ('monTypes').
isImmuneNeg :: Bool -> Dex -> Battle -> Actor -> Int -> Bool
isImmuneNeg negateImmunity dx b a atkType
  | atkType == noType = False
  | typeIsId atkType (dxTyGround dx) = not (isGroundedWith negateImmunity dx b a)
  | negateImmunity = False
  | otherwise = slotEffect dx t1 atkType == 3 || slotEffect dx t2 atkType == 3 || slotEffect dx t3 atkType == 3
  where
    (t1, t2, t3) = monTypes dx (monOf b a)

-- | 'isImmuneNeg' with no @NegateImmunity@ listener in play: the readers that cannot run the event (a pure helper, as 'disguiseGuards').
-- Slice 10b: the one listener of @NegateImmunity@ in a legal Gen 9 battle is Ring Target's constant @false@ (items.ts 5257; Foresight's and Miracle Eye's @onNegateImmunity@
-- are Past moves), so the verdict is the holder's item, which the item gate of @runEvent@ reads through 'hasItemNamed'. The event itself is
-- 'Engine.Dispatch.isImmuneEv'.
isImmune :: Dex -> Battle -> Actor -> Int -> Bool
isImmune dx b a = isImmuneNeg (hasItemNamed dx b (dxItRingtarget dx) (monOf b a)) dx b a

-- | Whether a Pokemon has the type with this name (@pokemon.hasType@, which reads @getTypes()@: 'monTypes').
hasTypeNamed :: Dex -> T.Text -> Mon -> Bool
hasTypeNamed dx name m = typeIsNamed dx t1 name || typeIsNamed dx t2 name || typeIsNamed dx t3 name
  where
    (t1, t2, t3) = monTypes dx m

-- | Whether a Pokemon holds the item with this id (@pokemon.hasItem@, pokemon.ts 1917-1925): its item is that one and it is not 'ignoringItem'. Every test of a
-- Pokemon's item outside the dispatcher's handler collection goes through here; the name is tested first, so the gate costs nothing for any other item.
-- Speed pass 1c: the item is given as its index ('dxItLifeorb' and the like, resolved at load; -1 when the dex lacks it, which no Pokemon holds).
hasItemNamed :: Dex -> Battle -> Int -> Mon -> Bool
hasItemNamed dx b item m = item >= 0 && monItem m == item && not (ignoringItem dx b m)

-- | @pokemon.ignoringItem()@ (pokemon.ts 900-907), clause by clause in its order (slice 10 base):
--
-- 1. a primal orb is never ignored (LATENT, unreachable in singles: Red Orb and Blue Orb are isNonstandard Past);
-- 2. gen >= 5: a Pokemon not in play ignores its item;
-- 3. Embargo (@volatiles['embargo']@) or Magic Room (@pseudoWeather['magicroom']@): ignored;
-- 4. else Klutz: the item is not one with @ignoreKlutz@ and the Pokemon has the ability (@hasAbility('klutz')@, so not while the ability is ignored).
--
-- The @isFling@ argument (Fling's own check, 905) is 'ignoringItemFling'. The dispatcher's item gates (battle.ts 615 and 882) and 'hasItemNamed' read this one function.
ignoringItem :: Dex -> Battle -> Mon -> Bool
ignoringItem dx b m = ignoringItemWith False dx b m

-- | @pokemon.ignoringItem(true)@: the Fling check, "to avoid infinite recursion" it asks Klutz without the item's @ignoreKlutz@ exemption (pokemon.ts 905).
ignoringItemFling :: Dex -> Battle -> Mon -> Bool
ignoringItemFling = ignoringItemWith True

ignoringItemWith :: Bool -> Dex -> Battle -> Mon -> Bool
ignoringItemWith isFling dx b m
  | not (monActive m) = True
  | not (SV.null (monVolatiles m)) && SV.any (\(Volatile i _) -> i == fromEnum CEmbargo) (monVolatiles m) = True
  | dxMagicRoom dx >= 0 && not (SV.null (fPseudo (bField b))) && SV.any (\(CondEntry i _) -> i == dxMagicRoom dx) (fPseudo (bField b)) = True
  | otherwise = monAbility m == dxKlutz dx && (isFling || not exempt) && not (ignoringAbilityMon dx b m)
  where
    exempt = maybe False cnIgnoreKlutz (dxItems dx V.!? monItem m)

-- | The id of the type with this name.
typeIdNamed :: Dex -> T.Text -> Maybe Int
typeIdNamed dx name = V.findIndex (== name) (dxTypeNames dx)

-- | @pokemon.isGrounded(negateImmunity)@ (pokemon.ts 2170-2182) as a boolean (Showdown's @null@, Levitate, counts as not grounded), clause by clause in its order
-- (slice 10 base):
--
-- 1. Gravity (the field's pseudo-weather), Ingrain, Smack Down: grounded;
-- 2. Iron Ball (@item === 'ironball'@ with the item ignored while 'ignoringItem': 'hasItemNamed'): grounded;
-- 3. the Flying type as @getTypes()@ gives it ('monTypes'; a Roosted Flying type has lost it), unless @negateImmunity@: not grounded;
--    except for the Burn Up clause (@hasType('???') && 'roost' in volatiles@, a Fire/Flying type that used both: the @???@ type is 'unknownType', slice 10z);
-- 4. Levitate or Eelevate while the ability counts ('hasAbility' and 'suppressingAbility'): not grounded;
-- 5. Magnet Rise, Telekinesis: not grounded;
-- 6. else grounded unless the Pokemon holds an Air Balloon.
isGroundedWith :: Bool -> Dex -> Battle -> Actor -> Bool
isGroundedWith negateImmunity dx b a
  | gravity = True
  | holds CIngrain || holds CSmackDown = True
  | hasItemNamed dx b (dxItIronball dx) m = True
  | not negateImmunity && hasTypeId dx (dxTyFlying dx) m && not (hasUnknown && holds CRoost) = False
  | (hasAbility dx b a (dxAbLevitate dx) || hasAbility dx b a (dxAbEelevate dx)) && not (suppressingAbility dx b a) = False
  | holds CMagnetRise || holds CTelekinesis = False
  | otherwise = not (hasItemNamed dx b (dxItAirballoon dx) m)
  where
    m = monOf b a
    hasUnknown = let (t1, t2, t3) = monTypes dx m in unknownType `elem` [t1, t2, t3]
    gravity = dxGravity dx >= 0 && not (SV.null (fPseudo (bField b))) && SV.any (\(CondEntry i _) -> i == dxGravity dx) (fPseudo (bField b))
    holds c = not (SV.null (monVolatiles m)) && SV.any (\(Volatile i _) -> i == fromEnum c) (monVolatiles m)

-- | Whether @isGrounded(negateImmunity)@ returns @null@ (pokemon.ts 2178): none of the clauses above the ability one settles it, and Levitate or Eelevate counts. The
-- @-immune@ line of @runImmunity@ names the ability in that case only (2277-2284).
groundedNull :: Bool -> Dex -> Battle -> Actor -> Bool
groundedNull negateImmunity dx b a =
  not gravity && not (holds CIngrain || holds CSmackDown) && not (hasItemNamed dx b (dxItIronball dx) m)
    && not (not negateImmunity && hasTypeId dx (dxTyFlying dx) m && not (hasUnknown && holds CRoost))
    && (hasAbility dx b a (dxAbLevitate dx) || hasAbility dx b a (dxAbEelevate dx)) && not (suppressingAbility dx b a)
  where
    m = monOf b a
    hasUnknown = let (t1, t2, t3) = monTypes dx m in unknownType `elem` [t1, t2, t3]
    gravity = dxGravity dx >= 0 && not (SV.null (fPseudo (bField b))) && SV.any (\(CondEntry i _) -> i == dxGravity dx) (fPseudo (bField b))
    holds c = not (SV.null (monVolatiles m)) && SV.any (\(Volatile i _) -> i == fromEnum c) (monVolatiles m)

-- | @pokemon.isGrounded()@ with the default @negateImmunity = false@: 'isGroundedWith'.
isGrounded :: Dex -> Battle -> Actor -> Bool
isGrounded = isGroundedWith False

-- | @pokemon.ignoringAbility()@ (pokemon.ts 879-895), clause by clause in its order. It is the one function that 'hasAbility' and the
-- dispatcher's ability gates ('Engine.Dispatch.skipped', @singleEvent@) consult.
--
-- 1. a Pokemon not in play (gen >= 5): ignored;
-- 2. a transformed Pokemon whose ability has @notransform@ (slice 10x);
-- 3. a @cantsuppress@ ability is never ignored from here on (Comatose, Disguise, Zen Mode; none is supported yet, the flag is read from the data);
-- 4. Gastro Acid (@volatiles['gastroacid']@): ignored (slice 10h);
-- 5. an Ability Shield holder, or a Neutralizing Gas holder, is not ignored (a gas does not suppress itself, so 'hasAbility' of the
--    holder is true while the gas is up);
-- 6. else ignored when a Pokemon in play (not fainted: @getAllActive@) has the ability Neutralizing Gas and that ability is not ending
--    (@abilityState.ending@: 'esA' of its ability state is 1; set when the gas leaves, before its @onEnd@ restarts the others' abilities).
--    The gastroacid qualifier of the clause is slice 10h's (a gassed-out gas holder does not count); the @transformed@ one is slice 10x's (clause 2 above and the gas test of 'ignoringAbilityMon'). The @commanding@ one is LATENT, unreachable in singles: Commander acts only in doubles (abilities.ts 613).
ignoringAbility :: Dex -> Battle -> Actor -> Bool
ignoringAbility dx b a = ignoringAbilityMon dx b (monOf b a)

-- | 'ignoringAbility' of a Pokemon read from the state ('ignoringItem' asks it of the Pokemon it has in hand).
ignoringAbilityMon :: Dex -> Battle -> Mon -> Bool
ignoringAbilityMon dx b m
  | not (monActive m) = True
  -- slice 10x. pokemon.ts 883: `if (this.getAbility().flags['notransform'] && this.transformed) return true`
  | monTransformed m && maybe False (`cnHasFlag` "notransform") (dxAbilities dx V.!? monAbility m) = True
  | cantSuppress = False
  | gastro m = True -- pokemon.ts 886: `if (this.volatiles['gastroacid']) return true`
  | otherwise = any gas [Actor p (activeOrig s) | p <- [P1, P2], let s = sideOf p b, sHasActive s] && not (isGas m) && not (hasItemNamed dx b (dxItAbilityshield dx) m)
  where
    gastro x = not (SV.null (monVolatiles x)) && SV.any (\(Volatile i _) -> i == fromEnum CGastroAcid) (monVolatiles x)
    cantSuppress = maybe False cnCantSuppress (dxAbilities dx V.!? monAbility m)
    isGas x = (monAbility x) == dxAbNeutralizinggas dx
    -- (slice 10x: pokemon.ts 892, `!pokemon.transformed`: a transformed gas holder suppresses nothing)
    gas o = let x = monOf b o in isGas x && not (monFainted x) && not (gastro x) && esA (monAbilityState x) /= 1 && not (monTransformed x)

-- Outside @runEvent@ Showdown asks @suppressingAbility@ in @Pokemon#isGrounded@ (Levitate: 'isGrounded', above), in
-- @runEffectiveness@ (pokemon.ts 2241: Tera Shell), in Heal Bell's and Aromatherapy's @onHit@ (data/moves.ts 571, 8260) and in six
-- abilities' own handlers (the four Ruin abilities, Dark Aura and Fairy Aura: data/abilities.ts 386, 838, 1269, 4823, 4876, 5289).
-- Levitate is supported, and checked against Mold Breaker by slice 8g's set. Vessel of Ruin's @onStart@ (5289) asks only to decide whether to log
-- `-ability`, so it changes no state and the engine's @NLogOnly@ need not ask; the other three Ruin abilities and the two Auras ask for the same log line only. Tera Shell asks through
-- 'suppressingAbility' itself ('teraShellActive'). Heal Bell and Aromatherapy skip an ally whose ability the move ignores, which needs a Mold Breaker-family user that knows one of them
-- (LATENT, unreachable in singles: no Gen 9 learnset has both).
-- | @battle.suppressingAbility(target)@ (battle.ts 366-369): the move in use (Mold Breaker and its kin set @ignoreAbility@) while its
-- user is in play and is not the target, and the target has no Ability Shield. 'bActiveMove' holds @ignoreAbility@, which Mold Breaker's
-- @onModifyMove@ sets ('Engine.Event.MEIgnoreAbility', applied by 'Engine.Turn.useMove').
suppressingAbility :: Dex -> Battle -> Actor -> Bool
suppressingAbility dx b a = case bActiveMove b of
  Just (MoveInUse user ignore _ _ _ _) -> ignore && monActive (monOf b user) && user /= a && not (hasItemNamed dx b (dxItAbilityshield dx) (monOf b a))
  Nothing -> False

-- | @battle.suppressingSecondaries()@ (battle.ts 371-373): `this.activeMove?.hasSheerForce && this.activePokemon?.hasAbility('sheerforce')`, the move in use has had its
-- secondaries negated by Sheer Force (@hasSheerForce@, set by the ability's @onModifyMove@) and its user (@activePokemon@) still has the ability (it counts: not ignored).
-- Read at battle-actions.ts 604 (@AfterMoveSecondarySelf@) and 1068 (@AfterMoveSecondary@) and by Berserk and Anger Shell's @onDamage@. Slice 10 base: nothing sets @hasSheerForce@ yet.
suppressingSecondaries :: Dex -> Battle -> Bool
suppressingSecondaries dx b = case bActiveMove b of
  Just (MoveInUse user _ _ sf _ _) -> sf && hasAbility dx b user (dxAbSheerforce dx)
  Nothing -> False

-- | @pokemon.hasAbility(ability)@ (pokemon.ts): false while 'ignoringAbility', otherwise the ability's id is @ability@. Every test of a
-- Pokemon's ability outside the dispatcher's handler collection goes through here.
-- Showdown's version takes a list and compares @this.ability@ only; 'monAbility' is that.
-- Speed pass 1c: the ability is given as its index ('dxAbPrankster' and the like, resolved at load; -1 when the dex lacks it, which no Pokemon has). The id is tested before
-- 'ignoringAbility', which has no side effect, so the answer is the same and the other abilities cost one comparison.
hasAbility :: Dex -> Battle -> Actor -> Int -> Bool
hasAbility dx b a ability = ability >= 0 && monAbility (monOf b a) == ability && not (ignoringAbility dx b a)

-- | 'hasAbility' by the ability's id (@toID@ name), through the dex's name table: for the properties, which name abilities in their own terms. The engine resolves its names at load
-- ('dxAbPrankster' and the like) and does not call this.
hasAbilityByName :: Dex -> Battle -> Actor -> T.Text -> Bool
hasAbilityByName dx b a name = hasAbility dx b a (M.findWithDefault (-1) name (dxAbilityIx dx))

-- | 'hasItemNamed' by the item's id (@toID@ name), through the dex's name table (see 'hasAbilityByName').
hasItemByName :: Dex -> Battle -> T.Text -> Mon -> Bool
hasItemByName dx b name = hasItemNamed dx b (M.findWithDefault (-1) name (dxItemIx dx))

-- | @pokemon.isSemiInvulnerable()@ (pokemon.ts 2184-2187): the @fly@, @bounce@, @dive@, @dig@, @phantomforce@, @shadowforce@ and @skydrop@ volatiles (slice 10 base:
-- the whole list). @isSkyDropped()@'s second clause (a foe's @skydrop@ volatile whose @source@ is this Pokemon) is LATENT, unreachable in singles: Sky Drop is a Past move, so no battle
-- has the volatile on either side.
isSemiInvulnerable :: Mon -> Bool
isSemiInvulnerable m = not (SV.null (monVolatiles m)) && SV.any (\(Volatile i _) -> semi i) (monVolatiles m)
  where
    semi i = i == fromEnum CPhantomForce || i == fromEnum CFly || i == fromEnum CBounce || i == fromEnum CDive || i == fromEnum CDig
      || i == fromEnum CShadowForce || i == fromEnum CSkyDrop

-- | Whether a Pokemon has the type ('dxTyFlying' and the like; @pokemon.hasType@, which reads @getTypes()@: 'monTypes').
hasTypeId :: Dex -> Int -> Mon -> Bool
hasTypeId dx ty m = ty >= 0 && (t1 == ty || t2 == ty || t3 == ty)
  where
    (t1, t2, t3) = monTypes dx m

-- | Whether a type id ('noType' included) is the type with this name.
typeIsNamed :: Dex -> Int -> T.Text -> Bool
typeIsNamed dx t name = t >= 0 && t < V.length (dxTypeNames dx) && dxTypeNames dx V.! t == name

-- | The natural immunity of @dex.getImmunity(type, pokemon)@ (pokemon.ts @runStatusImmunity@): a type is immune when
-- its typechart @damageTaken@ entry for the key is 3 (loaded from @types.json@ @otherDamageTaken@). The key is the
-- status (@tox@ is checked as @psn@: pokemon.ts @setStatus@) or the weather (@sandstorm@).
-- The @Immunity@ event (Sunny Day, Sand Rush) runs after this in "Engine.Dispatch.runStatusImmunity".
-- Misty Terrain and Safeguard (@SetStatus@, @TryAddVolatile@), and the ability checks of @setStatus@ (Corrosion), are not part of this table: 'Engine.Dispatch.setStatusFxMv'
-- and the handlers of those effects run them.
typeImmuneTo :: Dex -> T.Text -> Mon -> Bool
typeImmuneTo dx key m = any immune [t1, t2, t3]
  where
    (t1, t2, t3) = monTypes dx m
    immune t = t >= 0 && key `elem` (dxTypeImmune dx V.! t)

-- | The key @setStatus@ passes to @runStatusImmunity@ for a status.
statusKey :: StatusId -> T.Text
statusKey st = case st of
  Brn -> "brn"
  Par -> "par"
  Psn -> "psn"
  Tox -> "psn"
  Frz -> "frz"
  Slp -> "slp" -- slice 9b

-- | Total type effectiveness exponent (@runEffectiveness@): +1 per super-effective type, -1 per resisted, clamped to [-6, 6].
typeMod :: Dex -> Int -> Mon -> Int
typeMod dx atkType m
  | atkType == noType = 0 -- dex.getEffectiveness: an unknown source type is neutral
  -- slice 10h. pokemon.ts 2232-2233: `if (this.terastallized && move.type === 'Stellar') totalTypeMod = 1` (Tera Blast and Tera Starstorm of a Stellar Pokemon: a flat
  -- super-effective hit on a Terastallized target, whatever its type)
  | monTerastallized m && typeIsId atkType (dxTyStellar dx) = 1
  | otherwise = max (-6) (min 6 (one t1 + one t2 + one t3))
  where
    (t1, t2, t3) = monTypes dx m
    one t = case slotEffect dx t atkType of
      1 -> 1
      2 -> -1
      _ -> 0

-- | @pokemon.runEffectiveness(move)@ (pokemon.ts 2230-2245) of the move in use: for each defending type,
-- @dex.getEffectiveness(move, type)@, then @singleEvent('Effectiveness', move, null, this, type, move, typeMod)@, which a
-- handler of the move may replace (Freeze-Dry, Flying Press), then @runEvent('Effectiveness', ...)@; the total is
-- clamped to [-6, 6] by the caller (@modifyDamage@, battle-actions.ts 1855).
--
-- The fast path is 'typeMod': a move with no @Effectiveness@ handler of its own. It is sound because no other supported
-- effect listens to @Effectiveness@: an ability, item or condition is supported only when each handler the export lists
-- has a body, and "Engine.Effects" has none for this event except the moves' own (a property checks it). So the
-- @runEvent@ has no handler to run, and with fewer than two it draws nothing.
-- Tera Shell and Terastallization (the other parts of @runEffectiveness@) are handled by 'teraShellActive' and 'typeMod'.
moveTypeMod :: Dex -> MoveData -> Mon -> Int
moveTypeMod dx mv m = case moveSpec mv POwn EvEffectiveness of
  Nothing
    | tarShot -> if mvType mv == noType then 0 else max (-6) (min 6 (one0 t1 + 1 + one0 t2 + one0 t3))
    | otherwise -> typeMod dx (mvType mv) m
  Just spec
    | mvType mv == noType -> 0
    -- slice 10h: the Stellar clause of 'typeMod' (pokemon.ts 2232-2233), before the per-type events
    | monTerastallized m && typeIsId (mvType mv) (dxTyStellar dx) -> 1
    | otherwise -> max (-6) (min 6 (one t1 + one t2 + one t3))
    where
      -- an empty slot is no type: no @Effectiveness@ event runs for it
      one t | t == noType = 0
            | otherwise =
        let base = case slotEffect dx t (mvType mv) of
              1 -> 1
              2 -> -1
              _ -> 0
         in (case hsBody spec of
              Just (BNative n) -> effectiveness n t base
              _ -> base) + (if tarShot && t == t1 then 1 else 0)
  where
    -- slice 10g. tarshot.condition.onEffectiveness(typeMod, target, type, move) (data/moves.ts 18964-18969), priority -2 (after the move's own): `move.type !== 'Fire'` returns, and so
    -- does a type that is not `target.getTypes()[0]`; else `typeMod + 1`. The target's volatile is the listener ('Engine.Damage.hitTypeMod' reads this one function).
    tarShot = not (SV.null (monVolatiles m)) && SV.any (\(Volatile i _) -> i == fromEnum CTarShot) (monVolatiles m) && typeIsId (mvType mv) (dxTyFire dx)
    (t1, t2, t3) = monTypes dx m
    one0 t = case slotEffect dx t (mvType mv) of
      1 -> 1
      2 -> -1
      _ -> 0 :: Int
    flying = knownId (dxTyFlying dx)
    -- freezedry.onEffectiveness(typeMod, target, type): `if (type === 'Water') return 1`
    effectiveness n t base = case n of
      NFreezeDryEffectiveness | typeIsId t (dxTyWater dx) -> 1
      -- flyingpress.onEffectiveness(typeMod, target, type, move): `typeMod + this.dex.getEffectiveness('Flying', type)`
      NFlyingPressEffectiveness -> base + maybe 0 (\f -> case slotEffect dx t f of 1 -> 1; 2 -> -1; _ -> 0) flying
      _ -> base

-- | slice 9a. The type effectiveness of a hit on the target as @getDamage@ stores it (@getMoveHitData(move).typeMod@, battle-actions.ts 1854-1857):
-- 'moveTypeMod', except that an intact Disguise makes it 0 (@disguise.onEffectiveness@, below). Disguise is the one ability with an
-- @Effectiveness@ handler ('moveTypeMod''s fast path is sound without running the event for it: a property exempts it), so the handler is read
-- here. Every reader of the hit's @typeMod@ (the damage, Expert Belt, Solid Rock, Tinted Lens) goes through this.
hitTypeMod :: Dex -> Battle -> Actor -> MoveData -> Int
hitTypeMod dx b target mv
  | not (mvStatus mv), disguiseGuards dx b target mv = 0
  | ironBallLevels = 0
  -- slice 10i: Ice Face's @onEffectiveness@ (data/abilities.ts 1993-2003), for a Physical move
  | iceFaceGuards dx b target mv = 0
  -- slice 10i: Tera Shell's @runEffectiveness@ (pokemon.ts 2241-2253): a hit after the first activation of a move reads -1 ('teraShellMod')
  | otherwise = teraShellMod dx b target (moveTypeMod dx mv (monOf b target))
  where
    m = monOf b target
    -- slice 10b. ironball.onEffectiveness(typeMod, target, type, move) (items.ts 3062-3075), run once per defending type by `runEvent('Effectiveness')` (pokemon.ts 2238), with
    -- the holder the event's target: `if (!target) return; if (target.volatiles['ingrain'] || target.volatiles['smackdown'] || gravity) return;` and a Ground move against a
    -- Flying holder returns 0 for each of its types, whatever the chart said (a Flying/Electric holder takes neutral damage from Ground, a Flying/Grass one too).
    -- (The Terastallized Stellar branch is not reached by a Ground move. Disguise's 0 above is the same result.)
    ironBallLevels =
      dxIronBall dx >= 0 && monItem m == dxIronBall dx && not (mvStatus mv)
        && hasItemNamed dx b (dxItIronball dx) m
        && not (hasV CIngrain || hasV CSmackDown || gravity)
        && mvType mv /= noType && typeIsId (mvType mv) (dxTyGround dx) && hasTypeId dx (dxTyFlying dx) m
    hasV c = not (SV.null (monVolatiles m)) && SV.any (\(Volatile i _) -> i == fromEnum c) (monVolatiles m)
    gravity = dxGravity dx >= 0 && not (SV.null (fPseudo (bField b))) && SV.any (\(CondEntry i _) -> i == dxGravity dx) (fPseudo (bField b))

-- | slice 10i. The guards of Ice Face's @onCriticalHit@ and @onEffectiveness@ (data/abilities.ts 1986-2003), Disguise's with the Physical test: the holder is an
-- Eiscue with its face (@species.id === 'eiscue'@), the move is Physical, the hit is not on its Substitute (`hitSub = target.volatiles['substitute'] &&
-- !move.flags['bypasssub'] && !(move.infiltrates && this.gen >= 6)`), and `target.runImmunity(move)` holds (the move's @ignoreImmunity@, else no type immunity). The
-- handler runs only while the ability counts (not ignored, not suppressed by Mold Breaker: Ice Face is @breakable@ and @cantsuppress@).
iceFaceGuards :: Dex -> Battle -> Actor -> MoveData -> Bool
iceFaceGuards dx b target mv =
  mvPhysical mv && not (mvStatus mv)
    && (monAbility m) == dxAbIceface dx
    && monSpecies m == dxSpEiscue dx
    && hasAbility dx b target (dxAbIceface dx) && not (suppressingAbility dx b target)
    && not hitSub && (mrIgnoreImmunity (mvRule mv) || mvType mv `elem` mvIgnoreImmunityTypes mv || not (isImmune dx b target (mvType mv)))
  where
    m = monOf b target
    hitSub = any (\(Volatile i _) -> i == fromEnum CSubstitute) (monVolatiles m) && not (mrBypassSub (mvRule mv)) && not (mvInfiltrates mv)

-- | slice 10i. Whether Tera Shell's branch of @runEffectiveness@ applies to the target (pokemon.ts 2241-2242): `this.species.name === 'Terapagos-Terastal' &&
-- this.hasAbility('Tera Shell') && !this.battle.suppressingAbility(this)`.
teraShellActive :: Dex -> Battle -> Actor -> Bool
teraShellActive dx b target =
  monSpecies (monOf b target) == dxSpTerapagosterastal dx
    && hasAbility dx b target (dxAbTerashell dx) && not (suppressingAbility dx b target)

-- | slice 10i. The hit's type effectiveness after Tera Shell: `if (this.abilityState.resisted) return -1` (2245-2246). The ability state's @resisted@ is 'esA' 1,
-- written (and reset by `move.hit === 1`) by 'Engine.Turn.getDamage' where @runEffectiveness@ is called, before any reader of the hit's @typeMod@ runs.
teraShellMod :: Dex -> Battle -> Actor -> Int -> Int
teraShellMod dx b target t
  | teraShellActive dx b target, esA (monAbilityState (monOf b target)) == 1 = -1
  | otherwise = t

-- | The common guards of Disguise's @onCriticalHit@ and @onEffectiveness@ (data/abilities.ts 978-1000): the holder is an intact-species Mimikyu
-- (@['mimikyu', 'mimikyutotem'].includes(target.species.id)@), the hit is not on its Substitute (`hitSub = target.volatiles['substitute'] &&
-- !move.flags['bypasssub'] && !(move.infiltrates && this.gen >= 6)`), and `target.runImmunity(move)` holds (the move's @ignoreImmunity@, else
-- no type immunity). The handler itself runs only while the ability counts: not ignored (@cantsuppress@: only a Pokemon out of play) and
-- not suppressed by Mold Breaker (@breakable@), which 'hasAbility' and 'suppressingAbility' answer as the dispatcher does.
disguiseGuards :: Dex -> Battle -> Actor -> MoveData -> Bool
disguiseGuards dx b target mv =
  -- (the cheap tests first: this runs for every damaging hit)
  (monAbility m) == dxAbDisguise dx
    && spId (speciesData dx (monSpecies m)) `elem` ["mimikyu", "mimikyutotem"]
    && hasAbility dx b target (dxAbDisguise dx) && not (suppressingAbility dx b target)
    -- (slice 10e: `source.ignoreImmunity[type]` of Scrappy's and Mind's Eye's edit counts as the move's own, pokemon.ts 2262)
    && not hitSub && (mrIgnoreImmunity (mvRule mv) || mvType mv `elem` mvIgnoreImmunityTypes mv || not (isImmune dx b target (mvType mv)))
  where
    m = monOf b target
    hitSub = any (\(Volatile i _) -> i == fromEnum CSubstitute) (monVolatiles m) && not (mrBypassSub (mvRule mv)) && not (mvInfiltrates mv)

-- | @tr(tr(tr(tr(2L/5 + 2) * BP * A) / D) / 50)@.
baseDamage :: Format -> Int -> Int -> Int -> Int -> Int
baseDamage f level power atk def =
  let t1 = (2 * level) `quot` 5 + 2
      t2 = trunc f (trunc f (t1 * power * atk) `quotZ` def)
   in trunc f (t2 `quot` 50)
  where
    -- JS division by zero yields Infinity, which truncates to 0.
    quotZ a b = if b == 0 then 0 else a `quot` b

-- | @isSTAB@ of @modifyDamage@ (battle-actions.ts 1827): `move.forceSTAB || pokemon.hasType(type) || pokemon.getTypes(false, true).includes(type)`. Both type reads
-- go through @getTypes()@ ('monTypes', 'monTypesPreTera'). The caller handles the typeless move.
-- LATENT, unreachable in singles: @move.forceSTAB@ is not read (10a: nor in Adaptability's body); only the Pledge combinations set it (moves.ts 5419-5424, 7618-7623, 20562), which need an ally.
stabIsSTAB :: Dex -> Mon -> MoveData -> Bool
stabIsSTAB dx attacker mv = ty /= noType && ty /= unknownType {- slice 10z: `type !== '???'` (battle-actions.ts 1819): a Revelation Dance of a Burn Up user is typeless -} && (ty == at1 || ty == at2 || ty == at3 || ty == pt1 || ty == pt2 || ty == pt3)
  where
    (at1, at2, at3) = monTypes dx attacker
    (pt1, pt2, pt3) = monTypesPreTera dx attacker
    ty = mvType mv

-- | The @stab@ of @modifyDamage@ before the @ModifySTAB@ event (battle-actions.ts 1826-1846, the non-Stellar branch), scaled by 4096 ('Engine.Event.EvModifySTAB'):
-- 1 (4096), 1.5 (6144) for @isSTAB@, 2 (8192) when the Pokemon is terastallized to the move's type and that type is one it had before.
stabModifier :: Dex -> Mon -> MoveData -> Int
stabModifier dx attacker mv
  | not (stabIsSTAB dx attacker mv) = 4096
  | teraStab = 8192
  | otherwise = 6144
  where
    (pt1, pt2, pt3) = monTypesPreTera dx attacker
    ty = mvType mv
    teraStab = monTerastallized attacker && monTeraType attacker == ty && (ty == pt1 || ty == pt2 || ty == pt3)

-- | @modifyDamage@ (battle-actions.ts ~1790-1890) from after the @WeatherModifyDamage@ event, up to the @ModifyDamage@
-- event: crit, random factor, STAB, type effectiveness and the burn. 'leastDamage' and 'truncDamage' are the rest. The caller adds 2 to
-- the base damage (`baseDamage += 2`), runs @WeatherModifyDamage@ on it (1804) and passes the result as @base1@.
-- @roll16@ is the already drawn value of @random(16)@. @guts@ is @pokemon.hasAbility('guts')@ of the attacker (slice 8b), which the caller
-- reads through 'hasAbility': a burned Guts holder's damage is not halved.
modifyDamage :: Format -> Dex -> Mon -> Int -> MoveData -> Bool -> Bool -> Int -> Int -> Int -> Int
modifyDamage f dx attacker typeModOfHit mv crit guts stabMod roll16 base1 =
  let base2 = if crit then trunc f (base1 * 3 `quot` 2) else base1
      base3 = trunc f (trunc f (base2 * (100 - roll16)) `quot` 100)
      -- "???" never gets STAB (modifyDamage: `if (type !== '???')`); `baseDamage = this.battle.modify(baseDamage, stab)`
      -- with stab 1.5, a modify() of its own, not a chainModify. Stellar (1835-1841): 2 for STAB, else [4915, 4096] (battle.modify: numerator
      -- 4915 over 4096, a modifier of 4915); no ModifySTAB. Not Stellar: 'stabModifier' (1.5 for STAB, 2 for a Tera type that is an original type,
      -- else 1), then runEvent('ModifySTAB') (1847), which 'Engine.Turn.getDamage' runs after the random factor's draw and passes here as @stabMod@.
      stab = stabIsSTAB dx attacker mv
      base4
        | stellarBoosts dx attacker mv = modify f base3 (if stab then 8192 else 4915)
        | mvType mv /= noType = modify f base3 stabMod
        | otherwise = base3
      tm = typeModOfHit
      base5
        | tm > 0 = base4 * 2 ^ tm
        | tm < 0 = iterate (\x -> trunc f (x `quot` 2)) base4 !! negate tm
        | otherwise = base4
      -- battle-actions.ts modifyDamage ~1874: `if (pokemon.status === 'brn' && move.category === 'Physical' &&
      -- !pokemon.hasAbility('guts'))` and (gen >= 6) the move is not Facade:
      -- `modify(baseDamage, 0.5)` (a modify() of its own, not a chainModify), after the type
      -- step and before the final ModifyDamage event
      base6 = if monStatus attacker == StatusBrn && mvPhysical mv && not guts && not (isMove mv (dxMvFacade dx)) then modify f base5 2048 else base5
   in base6

-- | The base-power floor of a Terastallized user (battle-actions.ts 1717-1726): a move of the user's Tera type (`hasType` reads
-- 'monTypes': the Tera type alone) with base power under 60, whose dex priority is at most 0 and which has no multihit (the
-- dex's), and is not variable-power (@basePower@ 0 or 150 with a @basePowerCallback@), is raised to 60. Runs after the
-- @BasePower@ event and its clamp. A Stellar user's condition is instead that the move's type (Struggle's '???' included, which
-- is never pushed) is not in @stellarBoostedTypes@ (1718-1719).
teraFloor :: Dex -> Mon -> MoveData -> Int -> Int
teraFloor dx user mv power
  | monTerastallized user, ofType
  , power < 60, dexPriority <= 0, mrHits (mvRule mv) == OneHit
  , not ((mvPower mv == 0 || mvPower mv == 150) && hasCallback) = 60
  | otherwise = power
  where
    -- slice 9b: `dexMove.priority` (battle-actions.ts 1717), the dex's, not the move in use's: a move that another move calls (Sleep Talk) carries that
    -- move's priority (useMoveInner 474), and a Prankster-boosted Sleep Talk has 1 but the move it calls keeps its own floor
    dexPriority = maybe (mvPriority mv) (mvPriority . moveData dx) (knownId (mvIx mv))
    ofType
      | isStellar dx user = mvType mv == noType || mvType mv == unknownType || not (testBit (monStellarBoosted user) (mvType mv))
      | otherwise = mvType mv /= noType && (let (u1, u2, u3) = monTypes dx user in mvType mv `elem` [u1, u2, u3])
    hasCallback = case moveSpec mv POwn EvBasePowerCallback of
      Just _ -> True
      Nothing -> False

-- | The end of @modifyDamage@ after @runEvent('ModifyDamage')@ (battle-actions.ts 1895-1899), in two parts: `if (this.battle.gen !== 5 && !baseDamage) return 1`, ...
leastDamage :: Int -> Int
leastDamage d = if d == 0 then 1 else d
{-# INLINE leastDamage #-}

-- | ... then the 16-bit truncation, which can truncate to 0. A damage that fits is as it is.
truncDamage :: Format -> Int -> Int
truncDamage f d = if d > 0xFFFF then truncBits f 16 d else d
{-# INLINE truncDamage #-}
