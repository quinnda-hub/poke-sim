{-# LANGUAGE GeneralizedNewtypeDeriving, OverloadedStrings #-}
-- | Shared machinery for the property suite: random legal teams, random playouts under the sampling
-- interpreter, and invariant checks over a battle state. Nothing here knows an expected battle outcome.
module Playout
  ( genTeams
  , teamsHaveBench -- slice 10z
  , genPivotTeams
  , genStatTeams
  , genGuardTeams -- slice 8c
  -- slice 8d
  , genAbilityTeams
  , genTeams10d -- slice 10d
  -- slice 8f
  , genBounceTeams
  , genLockTeams -- slice 9d
  , bounceMoves
  -- slice 9b
  , genSleepTeams
  -- slice 9c
  , genVolatileTeams
  -- slice 9e
  , genSlotTeams
  -- slice 9f
  , genCallbackTeams
  -- slice 9g
  , genOneOffTeams
  , genOneOffTeamsWith
  -- slice 10h
  , genRewriteTeams
  , rewriteMoves
  , rewriteAbilities
  , oneOffMoves
  , tenKMoves -- slice 10k
  -- slice 9h
  , genBerryTeams
  , berryItems
  , resistBerryItems
  , berryItems10c -- slice 10c
  , updateTrigger
  , updateBerryItems
  , berryTriggersAfter
  , berryMayEat
  , genEatTeams
  -- slice 9i
  , genItemTeams
  -- slice 10a
  , genModifierTeams
  -- slice 10e
  , genEditTeams
  -- slice 10f
  , genTenFTeams
  -- slice 10x
  , genCallerTeams
  , playChecked
  , pickBoth
  , playScript
  , Seen (..)
  , advanceWhile
  , startBattle
  , checkBattle
  , Counter
  , runCounter
  , stepCap
  -- slice 9a
  , genFormeTeams
  , playFormes
  , FormeSeen (..)
  -- slice 10b
  , genItems10bTeams
  , play10b
  , Seen10b (..)
  , plateTypes10b
  , boundItems10b
  -- slice 10g
  , foeTrapsByAbility
  , genTrapTeams
  , playTraps
  , TrapSeen (..)
  , unnervedBy -- slice 10i
  , statEditsAllowed
  , abilityMoverIn
  , callerIn
  , genTenITeams
  , playTenI
  , TenISeen (..)
  ) where

import Data.Bits (complement, shiftR, (.&.))
import Control.Monad.Trans.State.Strict (State, modify', runState)
import Data.Aeson (Value (..), object, (.=))
import qualified Data.Aeson.Key as K
import qualified Data.Map.Strict as M
import qualified Data.Text as T
import Data.List (nub, sort, tails)
import Data.Maybe (fromMaybe, isJust)
import qualified Data.Vector as V
import qualified Data.Vector.Strict as SV
import qualified Data.Vector.Unboxed as U
import Hedgehog (Gen)
import qualified Hedgehog.Gen as Gen
import qualified Hedgehog.Range as Range

import Engine
import Engine.Dex (Condition (..), Dex (..), MoveData (..), SpeciesData (..), abilityId, cnHasFlag, itemId, moveSpec, noType, speciesData, supportedAbilities, supportedItems, supportedMoves, supportedSpecies)
import Engine.Rule (Effect (..), MoveFlag (..), MoveRule (..), Ohko (..), Secondary (..), SelfDestruct (..), moveHasFlag, StatusId (..))
import Engine.Damage (hasAbilityByName, hasItemByName, hasTypeNamed, ignoringAbility, ignoringItem, isGrounded, monTypes)
import Engine.Choice (hardLocked)
import Engine.Dispatch (mirrorBoostsOf, mirrorPack)
import Engine.Event (CondId (..), EventId (..), Prefix (..), condName)
import Engine.Heard (eventHeard, eventHeardScan, fieldHeardMask, monHeardMask, sideCondsHeardMask, slotCondsHeardMask)
import Engine.State
import Engine.Team (spreadStats)

-- | Decision steps after which a playout counts as not having ended.
stepCap :: Int
stepCap = 5000

-- | A pair of random legal teams (1 to 6 Pokemon each) built through 'parseTeam', the path the trace teams
-- and the benchmark use.
-- | slice 10z. Whether both teams have two members besides the lead (a bench that a few steps of play do not empty). 'Team' is opaque outside "Engine.Team", so the members are counted in its
-- 'Show' output, one @SetSpec@ each.
teamsHaveBench :: (Team, Team) -> Bool
teamsHaveBench (t1, t2) = size t1 >= 3 && size t2 >= 3
  where
    size t = length [() | 'S' : 'e' : 't' : 'S' : 'p' : 'e' : 'c' : _ <- tails (show t)]

genTeams :: Dex -> Gen (Team, Team)
genTeams dx = genTeamsWith dx False False

-- | 'genTeams' weighted toward Regenerator, Natural Cure, Eject Button and Red Card (slice 6c) and the status moves that give Natural Cure
-- something to cure, and toward the moves that switch their user out (U-turn, Flip Turn, Volt Switch, Teleport, Parting Shot, Chilly
-- Reception) and the moves that force the target out (Roar, Whirlwind, Dragon Tail, Circle Throw), the hazards they drag into, Rocky
-- Helmet and Shedinja (1 HP: a contact pivot into a Rocky Helmet faints its user after the flag is set), so that the playouts reach the
-- mid-turn switch requests and the drags that a uniform draw over every move seldom does.
genPivotTeams :: Dex -> Gen (Team, Team)
genPivotTeams dx = genTeamsWith dx True False

-- | slice 8a: 'genPivotTeams' with a third of the sets holding one of the stage and switch-in abilities (Intimidate, Dauntless Shield,
-- Defiant, Contrary, Clear Body, Guard Dog, Inner Focus, Big Pecks, Mirror Armor, Keen Eye, Weak Armor, Justified, Gooey, Speed Boost)
-- and the moves that change stages or that those abilities answer (self-drops, boosts, contact and Dark moves, Sticky Web), so that the
-- boost events meet their handlers. A separate generator, so that the pivot teams' own coverage shares are unchanged.
genStatTeams :: Dex -> Gen (Team, Team)
genStatTeams dx = genTeamsWith dx True True

-- | slice 8c: 'genPivotTeams' with the immunity and guard abilities (Good as Gold, Water Absorb, Levitate, Sturdy, Magic Guard, Poison Heal,
-- Sap Sipper, Soundproof, Bulletproof, Sweet Veil, Shell Armor) on a share of the sets, the items that hurt or heal their holder (the orbs,
-- Black Sludge, Life Orb, Rocky Helmet, Leftovers), and the moves those abilities meet (a Water, Grass, Ground, sound and bullet move, the status
-- moves that target a foe, hazards, a sandstorm and a move that crits often), so that the playouts reach the damage events and the blocked hits
-- that a uniform draw over every ability and item seldom does. The other generators draw as they did before.
genGuardTeams :: Dex -> Gen (Team, Team)
genGuardTeams dx = genTeamsK dx True False True False False

genTeamsWith :: Dex -> Bool -> Bool -> Gen (Team, Team)
genTeamsWith dx pivotHeavy statHeavy = genTeamsK dx pivotHeavy statHeavy False False False

-- | slice 8d: teams of one to three Pokemon, mostly level 100, weighted toward the on-hit and after-move abilities (Flame Body, Static, Rough
-- Skin, Toxic Chain, Synchronize, Magician, Pickpocket, Berserk, Moxie, Shield Dust, Bad Dreams) and the moves and items they meet (contact and
-- multi-hit moves, burns, paralyses and poisons, the item moves, Rocky Helmet, Life Orb, the Choice items, an empty hand): their events are
-- rare in uniform random play.
genAbilityTeams :: Dex -> Gen (Team, Team)
genAbilityTeams dx = genTeamsK dx False False False True False

-- | slice 9f: 'genPivotTeams' with the twelve moves of 9f (Counter, Mirror Coat, Endeavor, Triple Axel, Population Bomb, Payback, Temper Flare, Stomping
-- Tantrum, Avalanche, Eruption, Electro Ball, Beat Up) on a share of the move slots, so that their callbacks meet the hits, the switches and the failures
-- they read. A separate generator, so that the other generators' shares are unchanged.
genCallbackTeams :: Dex -> Gen (Team, Team)
genCallbackTeams dx = genTeamsK dx True False False False True

-- | 'genTeamsWith', with the slice 8c share of guard abilities, items and moves when 'guardHeavy' is set and the slice 8d share of on-hit
-- abilities when 'abilityHeavy' is.
genTeamsK :: Dex -> Bool -> Bool -> Bool -> Bool -> Bool -> Gen (Team, Team)
genTeamsK dx pivotHeavy statHeavy guardHeavy abilityHeavy callbackHeavy = (,) <$> genTeam <*> genTeam
  where
    -- slice 8c (used only when guardHeavy)
    guardAbilities = [a | a <- ["goodasgold", "waterabsorb", "levitate", "sturdy", "magicguard", "poisonheal", "sapsipper", "soundproof", "bulletproof", "sweetveil", "shellarmor"], a `elem` abilities]
    orbItems = [i | i <- ["toxicorb", "flameorb", "blacksludge", "lifeorb", "rockyhelmet", "leftovers"], i `elem` items]
    guardKit = [m | m <- [ "surf", "scald", "energyball", "gigadrain", "earthquake", "highhorsepower", "hypervoice", "boomburst", "shadowball", "sludgebomb", "seedbomb"
                         , "thunderwave", "toxic", "willowisp", "taunt", "encore", "trick", "partingshot", "stealthrock", "spikes", "sandstorm", "stoneedge", "crosschop"
                         , "closecombat", "bulletseed", "iciclespear", "rockblast", "terrainpulse", "grassyterrain", "electricterrain"], m `elem` moves]
    ability8c = if null guardAbilities then pickAbility else Gen.frequency [(8, Gen.element guardAbilities), (3, pickAbility)]
    item8c = if null orbItems then pickItem else Gen.frequency [(4, Gen.element orbItems), (3, pickItem)]
    move8c = if null guardKit then pickMove else Gen.frequency [(5, Gen.element guardKit), (3, pickMove)]
    species = supportedSpecies dx
    moves = supportedMoves dx
    pivots = [m | m <- ["uturn", "flipturn", "voltswitch", "teleport", "partingshot", "chillyreception"], m `elem` moves]
    -- (slice 6d: Sticky Web and the moves that drop a stat, for Eject Pack: self-drops, secondary drops, Defog and Strength Sap)
    dragKit = [m | m <- ["roar", "whirlwind", "dragontail", "circlethrow", "stealthrock", "spikes", "toxicspikes", "toxic", "willowisp", "thunderwave", "spore"
                        , "stickyweb", "closecombat", "dracometeor", "overheat", "leafstorm", "moonblast", "snarl", "icywind", "defog", "strengthsap"
                        -- slice 7e: the item moves that meet a Choice item
                        , "trick", "switcheroo", "thief", "knockoff"], m `elem` moves]
    pickSpecies
      | pivotHeavy && "shedinja" `elem` species = Gen.frequency [(3, pure "shedinja"), (7, Gen.element species)]
      | otherwise = Gen.element species
    -- slice 7a: the protect family, which the heavy teams carry on many sets (a repeated protect move climbs the stall counter and fails)
    protectKit = [m | m <- ["protect", "spikyshield", "banefulbunker", "endure"], m `elem` moves]
    -- slice 7d: Sucker Punch and Thunderclap, against a mix of status and attacking moves
    punches = [m | m <- ["suckerpunch", "thunderclap"], m `elem` moves]
    -- slice 7c: Encore and Taunt, with the status moves they stop and the pivots that switch an encored or taunted Pokemon out
    encoreKit = [m | m <- ["encore", "taunt"], m `elem` moves]
    -- the step-4 kits (slice 7): each one that is supported joins the pivot-heavy mix with weight 3
    -- slice 7b: Substitute with the moves that meet one (multi-hit, recoil, drain, secondaries and self drops, pivots and forcers are in the others)
    substituteKit = [m | m <- ["substitute", "substitute", "armthrust", "doubleedge", "drainpunch", "closecombat", "rapidspin"], m `elem` moves]
    step4Kits = [(3, Gen.element k) | k <- [protectKit, punches, encoreKit], not (null k)] ++ [(5, Gen.element substituteKit) | not (null substituteKit)] -- (slice 7b: its own weight)
      -- slice 7f: a draw over every kit's moves, so that the kits meet on one set (Encore with a Choice item and Taunt, Substitute with a protect move, ...)
      ++ [(6, Gen.element (concat [protectKit, punches, encoreKit, substituteKit])) | not (null (concat [protectKit, punches, encoreKit, substituteKit]))]
      -- slice 8a: the moves that change stages (self-drops, boosts, drops on the foe) and the contact and Dark moves that Weak Armor, Gooey and Justified answer
      ++ [(8, Gen.element statKit) | statHeavy, not (null statKit)]
      -- slice 8e: the moves that meet Pressure (a move on each kind of target), Prankster (status moves into Dark types), Liquid Voice (sound
      -- moves) and Infiltrator (Substitute and the screens)
      ++ [(4, Gen.element pipelineKit) | not (null pipelineKit)]
      -- slice 8f: the reflectable status moves, which Magic Bounce sends back
      ++ [(2, Gen.element reflectKit) | not (null reflectKit)]
      -- slice 9f: the power and damage callback moves, with weight 8 when 'callbackHeavy' (the plain pivot-heavy mixes have none of it)
      ++ [(8, Gen.element kit9f) | callbackHeavy, not (null kit9f)]
    -- slice 8a
    statKit = [m | m <- ["closecombat", "superpower", "dracometeor", "swordsdance", "dragondance", "bulkup", "calmmind", "nastyplot", "snarl", "icywind", "growl", "tailwhip"
                        , "stickyweb", "partingshot", "knockoff", "suckerpunch", "crunch", "bite", "darkpulse", "tackle", "doubleironbash", "bulletseed", "uturn", "roar", "dragontail"
                        , "substitute", "sandattack", "doubleteam", "minimize", "agility", "shellsmash", "curse"], m `elem` moves]
    -- slice 8e
    pipelineKit = [m | m <- ["thunderwave", "willowisp", "toxic", "taunt", "hypervoice", "boomburst", "defog", "reflect", "lightscreen", "auroraveil", "substitute"
                            , "tailwind", "haze", "stealthrock", "spikes", "toxicspikes", "swordsdance", "psychicterrain", "trickroom", "earthquake", "surf"], m `elem` moves]
    pipelineAbilities = [a | a <- ["pressure", "prankster", "libero", "protean", "liquidvoice", "infiltrator"], a `elem` abilities]
    -- slice 9f
    -- (Counter, Mirror Coat and Endeavor twice: a use that deals damage needs a hit of the right category first, or a foe with more HP)
    kit9f = [m | m <- ["counter", "counter", "mirrorcoat", "mirrorcoat", "endeavor", "endeavor", "counter", "mirrorcoat", "tripleaxel", "populationbomb", "payback", "temperflare", "stompingtantrum", "avalanche", "eruption", "electroball", "beatup"], m `elem` moves]
    -- slice 8f: Taunt, Encore, the hazards, Roar and Whirlwind, the statuses and the stat drops that Magic Bounce reflects
    reflectKit = [m | m <- ["taunt", "encore", "stealthrock", "spikes", "toxicspikes", "stickyweb", "toxic", "willowisp", "thunderwave", "roar", "whirlwind", "partingshot", "defog", "growl", "charm", "screech"], m `elem` moves]
    pickMove
      | abilityHeavy && not (null kit8d) = Gen.frequency [(5, Gen.element kit8d), (3, Gen.element moves)]
      | pivotHeavy && not (null step4Kits) && not (null pivots) && not (null dragKit) =
          Gen.frequency ([(3, Gen.element pivots), (3, Gen.element dragKit), (2, Gen.element moves)] ++ step4Kits)
      | pivotHeavy && not (null pivots) && not (null dragKit) = Gen.frequency [(3, Gen.element pivots), (3, Gen.element dragKit), (2, Gen.element moves)]
      | pivotHeavy && not (null pivots) = Gen.frequency [(3, Gen.element pivots), (2, Gen.element moves)]
      | otherwise = Gen.element moves
    -- slice 8d: the moves the abilities of the phase meet
    kit8d = [m | m <- [ "doublehit", "armthrust", "furyswipes", "bulletseed", "pinmissile", "scald", "nuzzle", "flamethrower", "thunderbolt", "sludgebomb"
                      , "toxic", "willowisp", "thunderwave", "toxicspikes", "knockoff", "thief", "trick", "uturn", "recover", "closecombat", "earthquake"
                      , "tackle", "bodyslam", "suckerpunch" ], m `elem` moves]
    -- Rocky Helmet, and the two items that switch their holder out or force the attacker out (slice 6c)
    pickItem
      | abilityHeavy = Gen.frequency [(3, Gen.element (filter (`elem` items) ["rockyhelmet", "lifeorb", "leftovers", "choiceband", "choicescarf", "flameorb", "toxicorb", ""])), (2, Gen.element items)]
      | pivotHeavy && not (null switchItems) && not (null choiceItems) =
          Gen.frequency [(8, Gen.element switchItems), (4, Gen.element ("rockyhelmet" : switchItems)), (4, Gen.element items), (4, Gen.element choiceItems), (2, Gen.element ("assaultvest" : choiceItems))]
      | pivotHeavy && not (null switchItems) = Gen.frequency [(4, Gen.element switchItems), (2, Gen.element ("rockyhelmet" : switchItems)), (2, Gen.element items)]
      | pivotHeavy && "rockyhelmet" `elem` items = Gen.frequency [(2, pure "rockyhelmet"), (3, Gen.element items)]
      | otherwise = Gen.element items
    -- (slice 7e: the Choice items join them, for a lock that Trick, Knock Off, Thief and a pivot meet)
    switchItems = [i | i <- ["ejectbutton", "redcard", "ejectpack"], i `elem` items]
    choiceItems = [i | i <- ["choiceband", "choicespecs", "choicescarf"], i `elem` items]
    -- Regenerator and Natural Cure act at every switch-out
    pickAbility
      -- slice 8a: the stage and switch-in abilities, on most sets of the 'genStatTeams' teams
      | statHeavy && not (null statAbilities) = Gen.frequency [(1, Gen.element abilities), (3, Gen.element statAbilities)]
      | abilityHeavy && not (null abilities8d) = Gen.frequency [(5, Gen.element abilities8d), (1, Gen.element abilities)]
      -- slice 8b: the damage abilities join the pivot-heavy mix, where Supreme Overlord meets switch-ins after faints and Flash Fire meets
      -- the switch-outs that end its volatile
      -- slice 8e: the move-pipeline abilities (Pressure, Prankster, Libero, Protean, Liquid Voice, Infiltrator) join the same mix, with weight 4
      -- slice 8f: Mold Breaker, Neutralizing Gas and Magic Bounce join the same mix, with weight 2
      -- STACK NOTE: 8b, 8e and 8f each put a guard for this mix with its own kit ahead of the plain pivot-heavy one; stacked, the first that
      -- matched would hide the others, so one guard takes every kit that is supported, each with the weight its phase gave it
      | pivotHeavy && not (null switchAbilities) =
          Gen.frequency
            ([(3, Gen.element switchAbilities)] ++ [(3, Gen.element damageAbilities) | not (null damageAbilities)]
              ++ [(4, Gen.element pipelineAbilities) | not (null pipelineAbilities)] ++ [(2, Gen.element suppressAbilities) | not (null suppressAbilities)]
              ++ [(3, Gen.element abilities)])
      | otherwise = Gen.element abilities
    -- slice 8d
    abilities8d = [a | a <- ["flamebody", "static", "roughskin", "toxicchain", "synchronize", "magician", "pickpocket", "berserk", "moxie", "shielddust", "baddreams"], a `elem` abilities]
    switchAbilities = [a | a <- ["regenerator", "naturalcure"], a `elem` abilities]
    -- slice 8a
    statAbilities = [a | a <- ["intimidate", "dauntlessshield", "defiant", "contrary", "clearbody", "guarddog", "innerfocus", "bigpecks", "mirrorarmor", "keeneye", "weakarmor", "justified", "gooey", "speedboost"], a `elem` abilities]
    -- slice 8b
    damageAbilities =
      [ a | a <- ["multiscale", "sharpness", "tintedlens", "guts", "transistor", "sniper", "heatproof", "purifyingsalt", "waterbubble", "flashfire", "supremeoverlord", "vesselofruin", "unaware"]
      , a `elem` abilities ]
    -- slice 8f
    suppressAbilities = [a | a <- ["moldbreaker", "neutralizinggas", "magicbounce"], a `elem` abilities]
    -- every ability and item the engine accepts ("noability" and the empty item among them)
    abilities = supportedAbilities dx
    items = supportedItems dx
    natures = M.keys (dxNatureIx dx)
    -- every real type, and Stellar, which a quarter of the sets take (its rules are the rarest to reach at random)
    teraTypes = [t | t <- V.toList (dxTypeNames dx), t `notElem` ["Stellar", "???"]]
    genTeam = do
      n <- if abilityHeavy then Gen.int (Range.linear 1 3) else Gen.int (Range.linear 1 6)
      sets <- Gen.list (Range.singleton n) genSet
      either (\e -> error ("genTeams: parseTeam rejected a generated team: " ++ e)) pure
        (parseTeam dx (toJSONArray sets))
    toJSONArray = Array . V.fromList
    genSet = do
      sp <- pickSpecies
      ms <- nub <$> Gen.list (Range.linear 1 4) (if guardHeavy then move8c else pickMove)
      nat <- Gen.element natures
      -- (slice 8d: mostly level 100 for the ability-heavy teams, so that a Moxie or Berserk holder's hits take foes down)
      lvl <- if abilityHeavy then Gen.frequency [(3, pure 100), (1, Gen.int (Range.linear 1 100))] else Gen.int (Range.linear 1 100)
      evs <- Gen.list (Range.singleton 6) (Gen.int (Range.linear 0 252))
      ab <- if guardHeavy then ability8c else pickAbility
      it <- if guardHeavy then item8c else pickItem
      tera <- Gen.frequency [(3, Gen.element teraTypes), (1, pure "Stellar")]
      pure (object
        [ "species" .= sp, "teraType" .= tera, "moves" .= ms, "nature" .= nat, "level" .= lvl, "ability" .= ab, "item" .= it
        , "evs" .= object [K.fromText k .= v | (k, v) <- zip ["hp", "atk", "def", "spa", "spd", "spe"] evs]
        ])

-- | slice 9d: teams of one to three Pokemon, mostly level 100, weighted toward the moves that lock or delay their user (the moves with a
-- @lockedmove@ or @mustrecharge@ self effect, a charge turn, or @breaksProtect@, read off the dex), Power Herb and the Choice items, and the moves
-- that meet them (the protect family, Substitute, Encore, Taunt, Sucker Punch, Thunder Wave, the weathers): a uniform draw over every move
-- seldom puts a locked Pokemon in front of a foe that acts on the lock.
genLockTeams :: Dex -> Gen (Team, Team)
genLockTeams dx = (,) <$> genTeam <*> genTeam
  where
    moves = supportedMoves dx
    items = supportedItems dx
    abilities = supportedAbilities dx
    natures = M.keys (dxNatureIx dx)
    teraTypes = [t | t <- V.toList (dxTypeNames dx), t `notElem` ["Stellar", "???"]]
    lockKit = [ mvId mv | mv <- V.toList (dxMoves dx), mvSupported mv
              , any (`elem` [ELockedMove, EMustRecharge]) (mrSelf (mvRule mv)) || mrBreaksProtect (mvRule mv) || isJust (moveSpec mv POwn EvTryMove) ]
    meets = [m | m <- ["protect", "spikyshield", "banefulbunker", "substitute", "encore", "taunt", "suckerpunch", "thunderwave", "sunnyday", "raindance", "sandstorm", "snowscape", "recover", "swordsdance"], m `elem` moves]
    keptItems = [i | i <- ["powerherb", "choiceband", "choicespecs", "choicescarf", "leftovers", "rockyhelmet", ""], i `elem` items]
    pickMove = Gen.frequency ([(5, Gen.element lockKit) | not (null lockKit)] ++ [(3, Gen.element meets) | not (null meets)] ++ [(2, Gen.element moves)])
    pickItem = Gen.frequency ([(4, Gen.element keptItems) | not (null keptItems)] ++ [(2, Gen.element items)])
    genTeam = do
      n <- Gen.int (Range.linear 1 3)
      sets <- Gen.list (Range.singleton n) genSet
      either (\e -> error ("genLockTeams: parseTeam rejected a generated team: " ++ e)) pure (parseTeam dx (Array (V.fromList sets)))
    genSet = do
      sp <- Gen.element (supportedSpecies dx)
      ms <- nub <$> Gen.list (Range.linear 1 4) pickMove
      nat <- Gen.element natures
      lvl <- Gen.frequency [(3, pure 100), (1, Gen.int (Range.linear 1 100))]
      evs <- Gen.list (Range.singleton 6) (Gen.int (Range.linear 0 252))
      ab <- Gen.element abilities
      it <- pickItem
      tera <- Gen.element teraTypes
      pure (object
        [ "species" .= sp, "teraType" .= tera, "moves" .= ms, "nature" .= nat, "level" .= lvl, "ability" .= ab, "item" .= it
        , "evs" .= object [K.fromText k .= v | (k, v) <- zip ["hp", "atk", "def", "spa", "spd", "spe"] evs]
        ])

-- | slice 9g: the one-off moves of the phase (the ones the engine accepts; Axe Kick is not among them yet), and the moves of the same rules that the
-- phase's rules let in (Self-Destruct, Blood Moon, Wicked Blow, Frost Breath, Surging Strikes).
oneOffMoves :: [T.Text]
oneOffMoves =
  [ "dragondarts", "gigatonhammer", "bloodmoon", "flowertrick", "wickedblow", "frostbreath", "surgingstrikes", "firstimpression", "upperhand", "highjumpkick"
  , "supercellslam", "steelbeam", "explosion", "mistyexplosion", "selfdestruct", "memento", "bellydrum", "clangoroussoul", "takeheart", "sparklingaria", "growth"
  , "burningjealousy" ]

-- | slice 10h: the moves and abilities that rewrite a Pokemon's types, ability, stats or move slots.
rewriteMoves :: [T.Text]
rewriteMoves =
  [ "acupressure", "conversion", "conversion2", "doodle", "doubleshock", "entrainment", "forestscurse", "gastroacid", "guardsplit", "guardswap", "heartswap", "lastresort"
  , "magicpowder", "mimic", "powersplit", "powertrick", "ragefist", "reflecttype", "retaliate", "roleplay", "simplebeam", "sketch", "soak", "speedswap", "terablast", "terastarstorm" ]

rewriteAbilities :: [T.Text]
rewriteAbilities = ["trace", "receiver", "powerofalchemy", "lingeringaroma"]

-- | slice 10h: teams of one to four Pokemon weighted toward the rewrite moves ('rewriteMoves') and the ability copiers ('rewriteAbilities'), with the moves they meet (strong
-- attacks, boosts, Substitute, Protect, Roost, switching moves), abilities worth copying and any Tera type, Stellar included (Tera Blast), so that every rewrite is reached
-- within a few turns of a playout.
genRewriteTeams :: Dex -> Gen (Team, Team)
genRewriteTeams dx = (,) <$> genTeam <*> genTeam
  where
    moves = supportedMoves dx
    kit = [m | m <- rewriteMoves, m `elem` moves]
    support = [m | m <- ["protect", "substitute", "swordsdance", "nastyplot", "calmmind", "roost", "earthquake", "thunderbolt", "surf", "icebeam", "closecombat", "uturn", "willowisp", "toxic", "psychic", "knockoff"], m `elem` moves]
    abilities = supportedAbilities dx
    kitAbilities = [a | a <- rewriteAbilities ++ ["intimidate", "levitate", "pressure", "neutralizinggas", "magicguard", "contrary", "unburden", "moldbreaker", "libero", "protean"], a `elem` abilities]
    items = supportedItems dx
    natures = M.keys (dxNatureIx dx)
    teraTypes = V.toList (dxTypeNames dx) ++ ["Stellar", "Stellar"]
    pickMove = Gen.frequency ([(7, Gen.element kit) | not (null kit)] ++ [(4, Gen.element support) | not (null support)] ++ [(1, Gen.element moves)])
    pickAbility = Gen.frequency ([(4, Gen.element kitAbilities) | not (null kitAbilities)] ++ [(2, Gen.element abilities)])
    genTeam = do
      n <- Gen.int (Range.linear 1 4)
      sets <- Gen.list (Range.singleton n) genSet
      either (\e -> error ("genRewriteTeams: parseTeam rejected a generated team: " ++ e)) pure (parseTeam dx (Array (V.fromList sets)))
    genSet = do
      sp <- Gen.element (supportedSpecies dx)
      ms <- nub <$> Gen.list (Range.linear 2 4) pickMove
      nat <- Gen.element natures
      lvl <- Gen.frequency [(4, pure 100), (1, Gen.int (Range.linear 1 100))]
      ab <- pickAbility
      it <- Gen.element items
      tera <- Gen.element [t | t <- teraTypes, t /= "???"]
      pure (object ["species" .= sp, "teraType" .= tera, "moves" .= ms, "nature" .= nat, "level" .= lvl, "ability" .= ab, "item" .= it])

-- | slice 10k: the moves of the phase (the ones the engine accepts; Splash is not among them), and three of phase 10j that the same translation lets in (Hypnosis,
-- Confuse Ray, Flatter).
tenKMoves :: [T.Text]
tenKMoves =
  [ "lastrespects", "metalburst", "moongeistbeam", "orderup", "photongeyser", "pollenpuff", "powerswap", "psychup", "quash", "ragepowder", "revelationdance", "reversal"
  , "sandsearstorm", "sandtomb", "shadowforce", "shellsidearm", "sing", "skyattack", "sleeppowder", "snipeshot", "snore", "spite", "spitup", "spore", "steelroller"
  , "sunsteelstrike", "supersonic", "swagger", "swallow", "sweetkiss", "teeterdance", "thundercage", "topsyturvy", "toxicthread", "triattack", "triplekick", "waterpledge"
  , "watershuriken", "waterspout", "wildboltstorm", "wrap", "hypnosis", "confuseray", "flatter" ]

-- | slice 9g: teams of one to three Pokemon, mostly level 100, weighted toward the one-off moves and what meets them (Protect, Substitute, a burn,
-- a boost, Sunny Day, Misty Terrain, the screens, Encore and Taunt, priority moves) and the abilities that change their outcome (Magic Guard,
-- Contrary, Clear Body, Mirror Armor, Defiant, Shield Dust, Shell Armor, Sturdy, Pressure), so that the exploding, crashing, self-damaging and
-- once-only moves are reached at every few turns; a uniform draw over the moves seldom reaches them.
genOneOffTeams :: Dex -> Gen (Team, Team)
genOneOffTeams = genOneOffTeamsWith oneOffMoves

-- | 'genOneOffTeams' with another list of the moves it is weighted toward.
genOneOffTeamsWith :: [T.Text] -> Dex -> Gen (Team, Team)
genOneOffTeamsWith kitMoves dx = (,) <$> genTeam <*> genTeam
  where
    moves = supportedMoves dx
    kit = [m | m <- kitMoves, m `elem` moves]
    support = [m | m <- ["protect", "substitute", "willowisp", "swordsdance", "sunnyday", "mistyterrain", "reflect", "lightscreen", "toxic", "recover", "taunt", "encore", "suckerpunch", "quickattack", "closecombat"], m `elem` moves]
    abilities = supportedAbilities dx
    kitAbilities = [a | a <- ["magicguard", "contrary", "clearbody", "mirrorarmor", "defiant", "shielddust", "shellarmor", "sturdy", "pressure", "flashfire", "waterabsorb"], a `elem` abilities]
    items = supportedItems dx
    natures = M.keys (dxNatureIx dx)
    teraTypes = [t | t <- V.toList (dxTypeNames dx), t `notElem` ["Stellar", "???"]]
    pickMove = Gen.frequency ([(6, Gen.element kit) | not (null kit)] ++ [(3, Gen.element support) | not (null support)] ++ [(2, Gen.element moves)])
    pickAbility = Gen.frequency ([(3, Gen.element kitAbilities) | not (null kitAbilities)] ++ [(3, Gen.element abilities)])
    genTeam = do
      n <- Gen.int (Range.linear 1 3)
      sets <- Gen.list (Range.singleton n) genSet
      either (\e -> error ("genOneOffTeams: parseTeam rejected a generated team: " ++ e)) pure (parseTeam dx (Array (V.fromList sets)))
    genSet = do
      sp <- Gen.element (supportedSpecies dx)
      ms <- nub <$> Gen.list (Range.linear 1 4) pickMove
      nat <- Gen.element natures
      lvl <- Gen.frequency [(3, pure 100), (1, Gen.int (Range.linear 1 100))]
      ab <- pickAbility
      it <- Gen.element items
      tera <- Gen.element teraTypes
      pure (object ["species" .= sp, "teraType" .= tera, "moves" .= ms, "nature" .= nat, "level" .= lvl, "ability" .= ab, "item" .= it])

-- | slice 8f: the reflectable status moves whose only effect is on their target (a status, a stat drop, Taunt, Encore, a hazard, Roar or
-- Whirlwind: no self effect, no self-switch, no move handler of their own). Magic Bounce sends them back and leaves its holder
-- untouched. (Defog, Strength Sap and Parting Shot are reflectable too, but their bounced use changes the bouncer or its side.)
bounceMoves :: Dex -> [T.Text]
bounceMoves dx = [mvId mv | mv <- V.toList (dxMoves dx), mvSupported mv, let r = mvRule mv, mrReflectable r, mvStatus mv, null (mrSelf r), not (mrSelfSwitch r), all plain (mrOnHit r)]
  where
    plain e = case e of EStatus _ -> True; EBoost _ -> True; EOwnVolatile -> True; _ -> False

-- | slice 8f: a pair of one-Pokemon teams for the Magic Bounce property. The first has a 'bounceMoves' move in its first slot and an ability
-- that does not suppress Magic Bounce or react to the bounced move; the second holds Magic Bounce.
genBounceTeams :: Dex -> Gen (Team, Team)
genBounceTeams dx = do
  used <- Gen.element (bounceMoves dx)
  holderKnows <- Gen.bool
  (,) <$> one (Just used) [] <*> one Nothing [used | holderKnows]
  where
    abilities = supportedAbilities dx
    items = supportedItems dx
    -- the user's ability is any but these: Mold Breaker and Neutralizing Gas suppress Magic Bounce, Mirror Armor reflects the bounced drop
    -- back onto the bouncer (mirrorarmor.onTryBoost, source = the bouncer) and Synchronize gives it the status the bounced move inflicted
    -- (synchronize.onAfterSetStatus): the bouncer is changed, correctly, and those interactions are 8g's.
    -- Pressure is in the sample, and half the holders know the bounced move: the bounced use must not take PP from the bouncer's slot.
    -- (slice 10a: Teravolt, Turboblaze and Mycelium Might set `move.ignoreAbility` too, abilities.ts 4980-4991, 5204-5215, 2795-2812, so a reflectable status move lands on the holder)
    banned = ["moldbreaker", "neutralizinggas", "mirrorarmor", "synchronize", "teravolt", "turboblaze", "myceliummight", "imposter"]
    -- (slice 10x: an Imposter user copies the holder's moves as it comes in, so its first slot is no longer the move under test)
    one :: Maybe T.Text -> [T.Text] -> Gen Team
    one user known = do
      sp <- Gen.element (supportedSpecies dx)
      rest <- Gen.list (Range.linear 1 3) (Gen.element (supportedMoves dx))
      ab <- case user of
        Just _ -> Gen.frequency ([(1, pure "pressure") | "pressure" `elem` abilities] ++ [(4, Gen.element [a | a <- abilities, a `notElem` banned])])
        Nothing -> pure "magicbounce"
      it <- Gen.element items
      nat <- Gen.element (M.keys (dxNatureIx dx))
      lvl <- Gen.int (Range.linear 1 100)
      tera <- Gen.element [t | t <- V.toList (dxTypeNames dx), t `notElem` ["Stellar", "???"]]
      let ms = nub (maybe id (:) user (known ++ rest))
          set = object ["species" .= sp, "teraType" .= tera, "moves" .= ms, "nature" .= nat, "level" .= lvl, "ability" .= ab, "item" .= it]
      either (\e -> error ("genBounceTeams: parseTeam rejected a generated team: " ++ e)) pure (parseTeam dx (Array (V.singleton set)))

-- | slice 9c: teams of one to three Pokemon, mostly level 100, with the volatile moves of the phase (Psychic Noise, Curse, Salt Cure, Destiny Bond, the binding moves, Leech Seed,
-- Magnet Rise, Smack Down, Throat Chop, Focus Energy, Stockpile, Fairy Lock, Heal Bell, Skill Swap, Worry Seed) on most sets, with the moves and items that meet them (recovery and
-- drain moves, Leftovers, sound moves, Ground moves, Rapid Spin, Substitute, the hazards, statuses) and an ability that answers them (Levitate, Magic Guard, Soundproof, Good as
-- Gold, Magic Bounce, Intimidate, Neutralizing Gas, Mold Breaker): a uniform draw over every move seldom reaches them.
genVolatileTeams :: Dex -> Gen (Team, Team)
genVolatileTeams dx = (,) <$> team <*> team
  where
    moves = supportedMoves dx
    present ids = [m | m <- ids, m `elem` moves]
    kit = present
      [ "psychicnoise", "curse", "saltcure", "destinybond", "infestation", "whirlpool", "firespin", "magmastorm", "leechseed", "magnetrise", "smackdown", "throatchop", "focusenergy"
      , "stockpile", "fairylock", "healbell", "skillswap", "worryseed" ]
    meets = present
      [ "recover", "roost", "gigadrain", "drainpunch", "hypervoice", "earthquake", "rapidspin", "mortalspin", "substitute", "stealthrock", "spikes", "toxic", "willowisp", "thunderwave"
      , "protect", "uturn", "stoneedge", "taunt", "swordsdance" ]
    abilities = supportedAbilities dx
    items = supportedItems dx
    answering = [a | a <- ["levitate", "magicguard", "soundproof", "goodasgold", "magicbounce", "intimidate", "neutralizinggas", "moldbreaker"], a `elem` abilities]
    keepers = [i | i <- ["leftovers", "blacksludge", "choicescarf", "rockyhelmet", "ejectbutton", ""], i `elem` items]
    team = do
      n <- Gen.int (Range.linear 1 3)
      sets <- Gen.list (Range.singleton n) set
      either (\e -> error ("genVolatileTeams: parseTeam rejected a generated team: " ++ e)) pure (parseTeam dx (Array (V.fromList sets)))
    set = do
      sp <- Gen.element (supportedSpecies dx)
      k1 <- Gen.element kit
      k2 <- Gen.frequency [(1, Gen.element kit), (1, Gen.element meets), (1, Gen.element moves)]
      rest <- Gen.list (Range.linear 0 2) (Gen.frequency [(2, Gen.element meets), (1, Gen.element moves)])
      let ms = nub (k1 : k2 : rest)
      nat <- Gen.element (M.keys (dxNatureIx dx))
      lvl <- Gen.frequency [(3, pure 100), (1, Gen.int (Range.linear 1 100))]
      evs <- Gen.list (Range.singleton 6) (Gen.int (Range.linear 0 252))
      ab <- Gen.frequency ([(2, Gen.element answering) | not (null answering)] ++ [(3, Gen.element abilities)])
      it <- Gen.frequency ([(2, Gen.element keepers) | not (null keepers)] ++ [(2, Gen.element items)])
      tera <- Gen.element [t | t <- V.toList (dxTypeNames dx), t `notElem` ["Stellar", "???"]]
      pure (object
        [ "species" .= sp, "teraType" .= tera, "moves" .= ms, "nature" .= nat, "level" .= lvl, "ability" .= ab, "item" .= it
        , "evs" .= object [K.fromText k .= v | (k, v) <- zip ["hp", "atk", "def", "spa", "spd", "spe"] evs]
        ])

-- | slice 9c: whether some Pokemon of the battle knows Skill Swap or Worry Seed, the moves that change an ability in play.
swapMovesIn :: Dex -> Battle -> Bool
swapMovesIn dx b = or [mvId (dxMoves dx V.! msMove ms) `elem` ["skillswap", "worryseed", "roleplay", "entrainment", "doodle", "simplebeam"] | side <- [bP1 b, bP2 b], x <- SV.toList (sMons side), ms <- SV.toList (monMoves x) ++ SV.toList (monBaseMoves x)]
  -- slice 10z: a Pokemon that transformed after it used one of them still has it in 'monBaseMoves'
  -- slice 10h: Role Play, Entrainment, Doodle and Simple Beam change an ability in play too, and so do Trace and Lingering Aroma (abilities.ts 5120, 2388)
  || or [abilityId dx (monAbility x) `elem` ["trace", "lingeringaroma"] || abilityId dx (monBaseAbility x) `elem` ["trace", "lingeringaroma"] | side <- [bP1 b, bP2 b], x <- SV.toList (sMons side)]
-- | slice 9e: teams of 2 to 6 with the slot-condition moves (Wish, Healing Wish, Lunar Dance, Future Sight) on most sets, and the moves and items that meet
-- them: Stealth Rock, Spikes and the status moves (a switch-in that needs Healing Wish), the pivots and Roar-like moves (more switch-ins), Substitute
-- and Protect (a Future Sight that lands on them), Life Orb, Leftovers, Rocky Helmet and Eject Button, Shedinja (1 HP: it faints to a Life Orb or a
-- Rocky Helmet), and levels that let a faint come early (a user that fainted or switched out before its Future Sight lands, a holder that faints
-- before a Wish does). A separate generator, so that the other teams' shares are unchanged.
genSlotTeams :: Dex -> Gen (Team, Team)
genSlotTeams dx = (,) <$> genTeam <*> genTeam
  where
    moves = supportedMoves dx
    abilities = supportedAbilities dx
    items = supportedItems dx
    has xs = [x | x <- xs, x `elem` moves]
    slotMoves = has ["wish", "healingwish", "lunardance", "futuresight"]
    kit = has [ "stealthrock", "spikes", "toxicspikes", "toxic", "willowisp", "thunderwave", "substitute", "protect", "uturn", "voltswitch", "flipturn", "roar", "whirlwind"
              , "dragontail", "recover", "tackle", "earthquake", "psychic", "shadowball", "closecombat", "knockoff", "suckerpunch", "quickattack" ]
    pickMove = if null slotMoves then Gen.element moves else Gen.frequency [(5, Gen.element slotMoves), (4, Gen.element kit), (3, Gen.element moves)]
    pickItem = Gen.frequency [(3, Gen.element (filter (`elem` items) ["lifeorb", "leftovers", "rockyhelmet", "ejectbutton", "blacksludge", "heavydutyboots", ""])), (2, Gen.element items)]
    pickSpecies = Gen.frequency ([(1, pure "shedinja") | "shedinja" `elem` supportedSpecies dx] ++ [(12, Gen.element (supportedSpecies dx))])
    teraTypes = [t | t <- V.toList (dxTypeNames dx), t `notElem` ["Stellar", "???"]]
    genTeam = do
      n <- Gen.int (Range.linear 2 6)
      sets <- Gen.list (Range.singleton n) genSet
      either (\e -> error ("genSlotTeams: parseTeam rejected a generated team: " ++ e)) pure (parseTeam dx (Array (V.fromList sets)))
    genSet = do
      sp <- pickSpecies
      ms <- nub <$> Gen.list (Range.linear 1 4) pickMove
      nat <- Gen.element (M.keys (dxNatureIx dx))
      lvl <- Gen.frequency [(3, pure 100), (2, Gen.int (Range.linear 1 100)), (2, Gen.int (Range.linear 1 15))]
      ab <- Gen.element abilities
      it <- pickItem
      tera <- Gen.element teraTypes
      pure (object ["species" .= sp, "teraType" .= tera, "moves" .= ms, "nature" .= nat, "level" .= lvl, "ability" .= ab, "item" .= it])

-- | slice 9h: the berries and Quick Claw of the phase, as the engine accepts them.
berryItems :: Dex -> [T.Text]
berryItems dx = [i | i <- ["sitrusberry", "lumberry", "chestoberry", "custapberry", "keeberry", "lansatberry", "salacberry", "quickclaw"] ++ resistBerryItems dx, i `elem` supportedItems dx]

-- | slice 9h: the resist berries.
resistBerryItems :: Dex -> [T.Text]
resistBerryItems dx = [i | i <- ["shucaberry", "colburberry", "tangaberry", "chopleberry", "roseliberry"], i `elem` supportedItems dx]

-- | slice 10c: the twelve resist berries of the phase.
resistBerries10c :: [T.Text]
resistBerries10c = ["babiriberry", "chartiberry", "cobaberry", "habanberry", "kasibberry", "kebiaberry", "occaberry", "passhoberry", "payapaberry", "rindoberry", "wacanberry", "yacheberry"]

-- | slice 10c: the other berries of the phase (the status, pinch, healing and recoil berries, Chilan, Micle, Leppa, Enigma, Maranga and the six that only Bug Bite,
-- Pluck and Fling eat), as the engine accepts them. Their effects draw (Starf Berry, the confusion berries), so the 9h properties that count draws leave them out.
berryItems10c :: Dex -> [T.Text]
berryItems10c dx =
  [ i | i <- resistBerries10c ++ [ "chilanberry", "cheriberry", "aspearberry", "rawstberry", "pechaberry", "persimberry", "ganlonberry", "liechiberry", "petayaberry", "apicotberry", "starfberry"
             , "micleberry", "oranberry", "aguavberry", "figyberry", "iapapaberry", "magoberry", "wikiberry", "leppaberry", "enigmaberry", "jabocaberry", "rowapberry"
             , "marangaberry", "grepaberry", "hondewberry", "kelpsyberry", "pomegberry", "qualotberry", "tamatoberry" ]
      , i `elem` supportedItems dx ]

-- | slice 10c: whether a berry may be eaten in a step in which the Pokemon pays @cost@ HP: its Update berry's trigger holds once the cost is paid ('berryTriggersAfter'), a Cud Chew
-- holder remembers a berry (eaten again at the Residual, abilities.ts 742-766), or a Harvest holder with no item has a berry as its @lastItem@ (brought back at the Residual,
-- abilities.ts 1801-1816, and eaten by the Update that follows).
berryMayEat :: Dex -> Mon -> Int -> Bool
berryMayEat dx m cost =
  berryTriggersAfter dx m cost
    || (abilityId dx (monAbility m) == "cudchew" && esA (monAbilityState m) >= 0)
    || (abilityId dx (monAbility m) == "harvest" && monItem m == noItem && monLastItem m /= noItem && maybe False cnIsBerry (dxItems dx V.!? monLastItem m))

-- | slice 10c: the berries with an @onUpdate@ trigger ('updateTrigger').
updateBerryItems :: [T.Text]
updateBerryItems =
  [ "sitrusberry", "lumberry", "chestoberry", "lansatberry", "salacberry", "oranberry", "ganlonberry", "liechiberry", "petayaberry", "apicotberry", "starfberry", "aguavberry"
  , "figyberry", "iapapaberry", "magoberry", "wikiberry", "cheriberry", "aspearberry", "rawstberry", "pechaberry", "persimberry", "leppaberry" ]

-- | slice 10c: whether the Update berry a Pokemon holds has its trigger after it pays @cost@ HP (Substitute, Belly Drum, Clangorous Soul: the berry then eats in the same
-- step, items.ts @onUpdate@). The Gluttony half needs the ability and its flag.
berryTriggersAfter :: Dex -> Mon -> Int -> Bool
berryTriggersAfter dx m cost =
  monItem m /= noItem && itemId dx (monItem m) `elem` updateBerryItems
    && updateTrigger (itemId dx (monItem m)) m {monHp = monHp m - cost} (abilityId dx (monAbility m) == "gluttony" && esA (monAbilityState m) == 1)
         (any (\(Volatile i _) -> i == fromEnum CConfusion) (SV.toList (monVolatiles m)))

-- | slice 10c: the berries whose trigger is an @onUpdate@ (items.ts) and the condition that makes it hold, for the decision-point invariant of 'checkBattle'. Gluttony's half
-- ('gluttonyHalf') is for the pinch berries, which read `pokemon.hp <= pokemon.maxhp / 4 || (hp <= maxhp / 2 && hasAbilityByName('gluttony') && abilityState.gluttony)`.
updateTrigger :: T.Text -> Mon -> Bool -> Bool -> Bool
updateTrigger berry m gluttonyHalf confused = case berry of
  "sitrusberry" -> monHp m * 2 <= monMaxHp m
  "oranberry" -> monHp m * 2 <= monMaxHp m
  _ | berry `elem` ["lansatberry", "salacberry", "ganlonberry", "liechiberry", "petayaberry", "apicotberry", "starfberry", "aguavberry", "figyberry", "iapapaberry", "magoberry", "wikiberry"] ->
        monHp m * 4 <= monMaxHp m || (monHp m * 2 <= monMaxHp m && gluttonyHalf)
  "lumberry" -> monStatus m /= StatusNone || confused
  "chestoberry" -> monStatus m == StatusSlp
  "cheriberry" -> monStatus m == StatusPar
  "aspearberry" -> monStatus m == StatusFrz
  "rawstberry" -> monStatus m == StatusBrn
  "pechaberry" -> monStatus m == StatusPsn || monStatus m == StatusTox
  "persimberry" -> confused
  "leppaberry" -> monHp m > 0 && any ((== 0) . msPP) (SV.toList (monMoves m))
  _ -> False

-- | slice 9h: teams of one to three Pokemon, mostly level 100, with a berry or Quick Claw on most sets and the moves that meet them (Bug Bite, Fling,
-- Recycle, the item moves, Substitute, status moves, strong hits of the types the resist berries halve and multi-hit moves) and the abilities that
-- act on an eaten or removed item (Unburden, Berserk, Magician, Pickpocket, Synchronize, Sturdy). The events of berries (a pinch at a quarter of the HP,
-- a super effective hit, a status) are rare in uniform random play.
genBerryTeams :: Dex -> Gen (Team, Team)
genBerryTeams dx = (,) <$> genTeam <*> genTeam
  where
    moves = supportedMoves dx
    items = supportedItems dx
    abilities = supportedAbilities dx
    kit = [ m | m <- [ "bugbite", "bugbite", "fling", "fling", "recycle", "recycle", "knockoff", "thief", "trick", "switcheroo", "substitute", "toxic", "willowisp", "thunderwave"
                     , "toxicspikes", "earthquake", "closecombat", "darkpulse", "bugbuzz", "moonblast", "drainpunch", "bulletseed", "doublehit", "poltergeist", "recover", "uturn"
                     , "swordsdance", "stealthrock", "tackle", "bodyslam", "flamethrower" ], m `elem` moves ]
    abilityKit = [a | a <- ["unburden", "berserk", "magician", "pickpocket", "synchronize", "sturdy", "moldbreaker"], a `elem` abilities]
    flingItems = [i | i <- ["flameorb", "toxicorb", "rockyhelmet", "leftovers", "lifeorb", "choiceband", "redcard", "ejectbutton"], i `elem` items]
    natures = M.keys (dxNatureIx dx)
    teraTypes = [t | t <- V.toList (dxTypeNames dx), t `notElem` ["Stellar", "???"]]
    genTeam = do
      n <- Gen.int (Range.linear 1 3)
      sets <- Gen.list (Range.singleton n) genSet
      either (\e -> error ("genBerryTeams: parseTeam rejected a generated team: " ++ e)) pure (parseTeam dx (Array (V.fromList sets)))
    genSet = do
      sp <- Gen.element (supportedSpecies dx)
      ms <- nub <$> Gen.list (Range.linear 1 4) (Gen.frequency [(5, Gen.element kit), (2, Gen.element moves)])
      nat <- Gen.element natures
      lvl <- Gen.frequency [(3, pure 100), (1, Gen.int (Range.linear 1 100))]
      evs <- Gen.list (Range.singleton 6) (Gen.int (Range.linear 0 252))
      ab <- Gen.frequency ([(2, Gen.element abilityKit) | not (null abilityKit)] ++ [(3, Gen.element abilities)])
      it <- Gen.frequency ([(8, Gen.element (berryItems dx)) | not (null (berryItems dx))] ++ [(2, Gen.element flingItems) | not (null flingItems)] ++ [(1, Gen.element items)])
      tera <- Gen.frequency [(3, Gen.element teraTypes), (1, pure "Stellar")]
      pure (object
        [ "species" .= sp, "teraType" .= tera, "moves" .= ms, "nature" .= nat, "level" .= lvl, "ability" .= ab, "item" .= it
        , "evs" .= object [K.fromText k .= v | (k, v) <- zip ["hp", "atk", "def", "spa", "spd", "spe"] evs]
        ])

-- | slice 10c: teams of one to three Pokemon, mostly level 100, with a berry on most sets (the 9h berries and the other berries of the phase, 'berryItems10c'), the moves that
-- meet them (Bug Bite, Pluck, Fling, Recycle, Incinerate, Belch, Stuff Cheeks, Teatime, Sunny Day, strong hits, status moves and confusing moves) and the abilities that act on an
-- eaten berry or on eating (Gluttony, Ripen, Cheek Pouch, Cud Chew, Harvest, Unnerve, Anger Shell, Berserk, Neutralizing Gas, and the doubles-only Battery, Friend Guard and
-- Healer). A pinch, a weakness, a status and a spent move, which most of the berries need, are rare in uniform random play.
genEatTeams :: Dex -> Gen (Team, Team)
genEatTeams dx = (,) <$> genTeam <*> genTeam
  where
    moves = supportedMoves dx
    items = supportedItems dx
    abilities = supportedAbilities dx
    kit = [ m | m <- [ "bugbite", "pluck", "fling", "recycle", "incinerate", "belch", "stuffcheeks", "teatime", "sunnyday", "toxic", "willowisp", "thunderwave", "substitute"
                     , "earthquake", "closecombat", "darkpulse", "bugbuzz", "moonblast", "bulletseed", "doublehit", "psybeam", "hurricane", "icebeam", "tackle", "bodyslam"
                     , "recover", "knockoff", "trick", "irondefense", "uturn" ], m `elem` moves ]
    abilityKit = [a | a <- ["gluttony", "ripen", "cheekpouch", "cudchew", "harvest", "unnerve", "angershell", "berserk", "neutralizinggas", "battery", "friendguard", "healer", "pressure"], a `elem` abilities]
    allBerries = filter (/= "quickclaw") (berryItems dx) ++ berryItems10c dx
    -- the abilities whose events are rare (a pinch at half the HP, a berry brought back, a berry eaten again) get a share of their own
    eaters = [a | a <- ["gluttony", "harvest", "cudchew", "cheekpouch", "ripen"], a `elem` abilities]
    pinchBerries = [i | i <- ["ganlonberry", "liechiberry", "petayaberry", "apicotberry", "starfberry", "lansatberry", "salacberry", "aguavberry", "figyberry", "iapapaberry", "magoberry", "wikiberry"], i `elem` items]
    natures = M.keys (dxNatureIx dx)
    teraTypes = [t | t <- V.toList (dxTypeNames dx), t `notElem` ["Stellar", "???"]]
    genTeam = do
      n <- Gen.int (Range.linear 1 3)
      sets <- Gen.list (Range.singleton n) genSet
      either (\e -> error ("genEatTeams: parseTeam rejected a generated team: " ++ e)) pure (parseTeam dx (Array (V.fromList sets)))
    genSet = do
      sp <- Gen.element (supportedSpecies dx)
      ms <- nub <$> Gen.list (Range.linear 1 4) (Gen.frequency [(5, Gen.element kit), (2, Gen.element moves)])
      nat <- Gen.element natures
      lvl <- Gen.frequency [(3, pure 100), (2, Gen.int (Range.linear 1 100))]
      evs <- Gen.list (Range.singleton 6) (Gen.int (Range.linear 0 252))
      -- a Gluttony holder with a pinch berry is a share of its own: its half-HP eat is a rare step
      gluttonous <- Gen.frequency [(1, pure True), (6, pure False)]
      ab <- if gluttonous && "gluttony" `elem` abilities then pure "gluttony"
        else Gen.frequency ([(3, Gen.element abilityKit) | not (null abilityKit)] ++ [(3, Gen.element eaters) | not (null eaters)] ++ [(2, Gen.element abilities)])
      it <- if gluttonous && not (null pinchBerries) then Gen.element pinchBerries
        else Gen.frequency ([(9, Gen.element allBerries) | not (null allBerries)] ++ [(1, Gen.element items)])
      tera <- Gen.frequency [(3, Gen.element teraTypes), (1, pure "Stellar")]
      pure (object
        [ "species" .= sp, "teraType" .= tera, "moves" .= ms, "nature" .= nat, "level" .= lvl, "ability" .= ab, "item" .= it
        , "evs" .= object [K.fromText k .= v | (k, v) <- zip ["hp", "atk", "def", "spa", "spd", "spe"] evs]
        ])

-- | slice 9i: teams of one to three Pokemon, mostly level 100, with the held items of the phase (Air Balloon, Focus Sash, Loaded Dice, Covert Cloak,
-- Weakness Policy, Mental Herb, Mirror Herb, Throat Spray, Wide Lens, Scope Lens, Sticky Barb, Clear Amulet, Punching Glove, Metronome) on most sets,
-- and the moves and abilities that meet them (Ground moves, hazards, Substitute, item moves, Taunt and Encore, boosts, sound, punch, contact and
-- multi-hit moves, Sturdy, Unburden, Contrary, Magic Guard, Pickpocket, Intimidate, Mold Breaker, Magic Bounce, Soundproof): their events are rare in
-- uniform random play.
genItemTeams :: Dex -> Gen (Team, Team)
genItemTeams dx = do
  (,) <$> genTeam <*> genTeam
  where
    moves = supportedMoves dx
    items = supportedItems dx
    abilities = supportedAbilities dx
    newItems = [i | i <- [ "airballoon", "focussash", "loadeddice", "covertcloak", "weaknesspolicy", "mentalherb", "mirrorherb", "throatspray", "widelens", "scopelens"
                         , "stickybarb", "clearamulet", "punchingglove", "metronome" ], i `elem` items]
    -- the moves that meet each item (a contact or strong attack, a sound move, a boost, a hazard, Taunt ...)
    -- (every item that a cover looks for has its moves in the one kit that every set draws from)
    observed = [i | i <- ["airballoon", "focussash", "weaknesspolicy", "throatspray", "mentalherb", "mirrorherb", "stickybarb", "metronome"], i `elem` newItems]
    kit = nub [m | f <- observed, m <- kitOf f, m `elem` moves]
    kitOf f = case f of
      "airballoon" -> ["earthquake", "bulldoze", "spikes", "stealthrock", "toxicspikes", "substitute", "tackle", "bodyslam", "bulletseed"]
      "focussash" -> ["closecombat", "stoneedge", "crunch", "bulletseed", "iciclespear", "endure", "substitute", "toxic", "earthquake"]
      "loadeddice" -> ["bulletseed", "iciclespear", "rockblast", "substitute", "tackle"]
      "covertcloak" -> ["icywind", "crunch", "thunder", "gunkshot", "snarl", "bodyslam", "tackle"]
      "weaknesspolicy" -> ["closecombat", "stoneedge", "earthquake", "icepunch", "firepunch", "thunder", "swordsdance", "nastyplot", "substitute", "bulletseed"]
      "mentalherb" -> ["taunt", "encore", "taunt", "encore", "tackle", "swordsdance"]
      "mirrorherb" -> ["swordsdance", "nastyplot", "shellsmash", "partingshot", "tackle", "uturn"]
      "throatspray" -> ["hypervoice", "metalsound", "roar", "howl", "partingshot", "tackle", "substitute"]
      "widelens" -> ["stoneedge", "focusblast", "thunder", "gunkshot", "icywind", "tackle"]
      "scopelens" -> ["stoneedge", "closecombat", "crunch", "bulletseed", "tackle"]
      "stickybarb" -> ["tackle", "bodyslam", "closecombat", "knockoff", "thief", "crunch"]
      "clearamulet" -> ["icywind", "snarl", "partingshot", "metalsound", "closecombat", "tackle"]
      "punchingglove" -> ["icepunch", "firepunch", "drainpunch", "bulletpunch", "tackle", "bodyslam"]
      _ -> ["tackle", "bodyslam", "crunch", "closecombat"]
    -- the item moves, which take an item before it can be used, are a share of their own, so that the others reach their items
    itemMoves = [m | m <- ["knockoff", "trick", "thief", "switcheroo"], m `elem` moves]
    abilityKit = [a | a <- ["sturdy", "unburden", "contrary", "magicguard", "intimidate", "moldbreaker", "magicbounce", "soundproof", "roughskin", "shielddust"], a `elem` abilities]
    thieves = [a | a <- ["pickpocket", "magician"], a `elem` abilities]
    species = supportedSpecies dx
    natures = M.keys (dxNatureIx dx)
    teraTypes = [t | t <- V.toList (dxTypeNames dx), t `notElem` ["Stellar", "???"]]
    pickMove = Gen.frequency ([(12, Gen.element kit) | not (null kit)] ++ [(4, Gen.element moves)] ++ [(1, Gen.element itemMoves) | not (null itemMoves)])
    pickItem = Gen.frequency ([(12, Gen.element observed) | not (null observed)] ++ [(2, Gen.element newItems) | not (null newItems)] ++ [(3, pure ""), (1, Gen.element items)])
    pickAbility = Gen.frequency ([(5, Gen.element abilityKit) | not (null abilityKit)] ++ [(1, Gen.element thieves) | not (null thieves)] ++ [(3, Gen.element abilities)])
    genTeam = do
      n <- Gen.int (Range.linear 1 2)
      sets <- Gen.list (Range.singleton n) genSet
      either (\e -> error ("genItemTeams: parseTeam rejected a generated team: " ++ e)) pure (parseTeam dx (Array (V.fromList sets)))
    genSet = do
      sp <- Gen.element species
      ms <- nub <$> Gen.list (Range.linear 2 4) pickMove
      nat <- Gen.element natures
      lvl <- Gen.frequency [(8, pure 100), (1, Gen.int (Range.linear 1 100))]
      evs <- Gen.list (Range.singleton 6) (Gen.int (Range.linear 0 252))
      ab <- pickAbility
      it <- pickItem
      tera <- Gen.element teraTypes
      pure (object
        [ "species" .= sp, "teraType" .= tera, "moves" .= ms, "nature" .= nat, "level" .= lvl, "ability" .= ab, "item" .= it
        , "evs" .= object [K.fromText k .= v | (k, v) <- zip ["hp", "atk", "def", "spa", "spd", "spe"] evs]
        ])

-- | slice 10a: teams of one or two Pokemon, weighted toward the abilities of the phase (a share of the sets hold one of the modifier abilities of
-- 'modifierAbilityKit'), the moves that meet them (priority moves for Armor Tail and Dazzling, punches, pulses, sound, contact, recoil, the weather and
-- terrain setters, Low Kick and the weight moves, Body Press and Foul Play for the Ruin abilities, the status moves for Quick Feet and Marvel Scale)
-- and the items that status their holder (Flame Orb, Toxic Orb), with the genders set on most sets (Rivalry).
genModifierTeams :: Dex -> Gen (Team, Team)
genModifierTeams dx = (,) <$> genTeam <*> genTeam
  where
    moves = supportedMoves dx
    items = supportedItems dx
    abilities = supportedAbilities dx
    species = supportedSpecies dx
    kit = [m | m <- [ "quickattack", "suckerpunch", "extremespeed", "aquajet", "machpunch", "icepunch", "firepunch", "drainpunch", "aurasphere", "darkpulse", "hypervoice"
                    , "bodyslam", "closecombat", "bravebird", "flareblitz", "highjumpkick", "earthquake", "rockslide", "ironhead", "dragonclaw", "flamethrower", "surf"
                    , "thunderbolt", "icebeam", "sandstorm", "sunnyday", "snowscape", "electricterrain", "grassyterrain", "lowkick", "grassknot", "heavyslam", "bodypress"
                    , "foulplay", "thunderwave", "willowisp", "toxic", "roar", "dragontail", "swordsdance", "nastyplot", "recover", "drainpunch", "gigadrain", "hurricane"
                    , "growl", "tackle", "stoneedge", "focusblast", "thunder", "substitute", "protect", "rest", "dynamicpunch" ]
         , m `elem` moves]
    modifierAbilityKit = [a | a <- [ "adaptability", "analytic", "armortail", "battlearmor", "beadsofruin", "compoundeyes", "dazzling", "dragonsmaw", "flareboost", "fluffy", "furcoat"
                                   , "galewings", "grasspelt", "hadronengine", "heavymetal", "hustle", "hypercutter", "icescales", "illuminate", "ironfist", "lightmetal"
                                   , "longreach", "marvelscale", "megalauncher", "merciless", "myceliummight", "orichalcumpulse", "punkrock", "quickdraw", "quickfeet"
                                   , "reckless", "rivalry", "rockypayload", "sandforce", "sandveil", "seedsower", "shadowshield", "simple", "snowcloak", "solarpower"
                                   , "stakeout", "stamina", "steamengine", "steelyspirit", "stormdrain", "suctioncups", "superluck", "surgesurfer", "swordofruin"
                                   , "tabletsofruin", "tangledfeet", "tanglinghair", "teravolt", "thermalexchange", "thickfat", "toughclaws", "toxicboost", "triage"
                                   , "turboblaze", "vitalspirit", "voltabsorb", "watercompaction", "waterveil", "wellbakedbody", "whitesmoke", "wonderskin", "commander"
                                   , "minus", "plus", "powerspot", "propellertail", "stalwart", "symbiosis", "telepathy" ]
                       , a `elem` abilities]
    modItems = [i | i <- ["flameorb", "toxicorb", "quickclaw", "custapberry", "sitrusberry", "lifeorb", "leftovers", "lumberry", ""], i `elem` items]
    natures = M.keys (dxNatureIx dx)
    teraTypes = [t | t <- V.toList (dxTypeNames dx), t `notElem` ["Stellar", "???"]]
    pickMove = if null kit then Gen.element moves else Gen.frequency [(5, Gen.element kit), (1, Gen.element moves)]
    pickAbility = Gen.frequency ([(7, Gen.element modifierAbilityKit) | not (null modifierAbilityKit)] ++ [(1, Gen.element abilities)])
    pickItem = Gen.frequency ([(3, Gen.element modItems) | not (null modItems)] ++ [(1, Gen.element items)])
    genTeam = do
      n <- Gen.int (Range.linear 1 2)
      sets <- Gen.list (Range.singleton n) genSet
      either (\e -> error ("genModifierTeams: parseTeam rejected a generated team: " ++ e)) pure (parseTeam dx (Array (V.fromList sets)))
    genSet = do
      sp <- Gen.element species
      ms <- nub <$> Gen.list (Range.linear 2 4) pickMove
      nat <- Gen.element natures
      lvl <- Gen.frequency [(8, pure 100), (1, Gen.int (Range.linear 1 100))]
      evs <- Gen.list (Range.singleton 6) (Gen.int (Range.linear 0 252))
      ab <- pickAbility
      -- (a Quick Feet, Flare Boost or Toxic Boost holder mostly holds the orb that gives it its status)
      it <- if ab `elem` ["quickfeet", "flareboost", "toxicboost"] && not (null orbs)
        then Gen.frequency [(3, Gen.element orbs), (1, pickItem)] else pickItem
      tera <- Gen.element teraTypes
      gender <- Gen.element (["M", "F", "M", "F", ""] :: [T.Text])
      pure (object
        ([ "species" .= sp, "teraType" .= tera, "moves" .= ms, "nature" .= nat, "level" .= lvl, "ability" .= ab, "item" .= it
         , "evs" .= object [K.fromText k .= v | (k, v) <- zip ["hp", "atk", "def", "spa", "spd", "spe"] evs]
         ] ++ ["gender" .= gender | not (T.null gender)]))
    orbs = [i | i <- ["flameorb", "toxicorb"], i `elem` items]

-- | slice 10e: teams of one or two Pokemon, mostly level 100, with the abilities and items of the phase (Sheer Force, Serene Grace, Stench, Skill Link, Scrappy, Mind's Eye,
-- Unseen Fist, Strong Jaw, Galvanize, Pixilate; King's Rock, Razor Fang, Absorb Bulb, Cell Battery, Luminous Moss, Snowball, Adrenaline Orb, Blunder Policy, Room Service,
-- White Herb, Normal Gem, Focus Band, Big Root, Shell Bell, Destiny Knot, Binding Band, Grip Claw) on most sets, and the moves that meet them: moves with secondaries, multi-hit
-- moves, Normal, Fighting, Water, Electric and Ice moves, biting, contact and punching moves, the protect family, Trick Room, Intimidate, drains and the binding moves.
genEditTeams :: Dex -> Gen (Team, Team)
genEditTeams dx = (,) <$> genTeam <*> genTeam
  where
    moves = supportedMoves dx
    items = supportedItems dx
    abilities = supportedAbilities dx
    editItems = [i | i <- ["kingsrock", "razorfang", "absorbbulb", "cellbattery", "luminousmoss", "snowball", "adrenalineorb", "blunderpolicy", "roomservice", "whiteherb", "normalgem"
                         , "focusband", "bigroot", "shellbell", "destinyknot", "bindingband", "gripclaw", "lifeorb", "redcard", "ejectbutton", "keeberry", "throatspray"], i `elem` items]
    editAbilities = [a | a <- ["sheerforce", "serenegrace", "stench", "skilllink", "scrappy", "mindseye", "unseenfist", "strongjaw", "galvanize", "pixilate"], a `elem` abilities]
    sideAbilities = [a | a <- ["intimidate", "clearbody", "innerfocus", "contrary", "berserk", "pickpocket", "magician", "cutecharm", "disguise"], a `elem` abilities]
    kit = [ m | m <- [ "ceaselessedge", "stoneaxe", "rapidspin", "mortalspin", "sparklingaria", "flamethrower", "icebeam", "thunderbolt", "surf", "hydropump", "icepunch", "firepunch"
                     , "ironhead", "airslash", "psychic", "closecombat", "superpower", "overheat", "dracometeor", "bodyslam", "extremespeed", "crunch", "firefang", "icefang"
                     , "tripleaxel", "populationbomb", "doublekick", "iciclespear", "bulletseed", "tailslap", "drainpunch", "gigadrain", "leechseed", "strengthsap"
                     , "whirlpool", "firespin", "infestation", "magmastorm", "protect", "spikyshield", "banefulbunker", "trickroom", "charm", "screech", "doubleteam", "sandattack"
                     , "attract", "trick", "fling", "recycle", "explosion", "uturn", "weatherball", "raindance", "toxic", "substitute", "thief", "focusblast", "thunder", "hurricane"
                     , "shellsmash", "swordsdance", "growl", "tackle", "hypervoice", "weatherball", "terrainpulse", "electricterrain" ]
          , m `elem` moves ]
    species = supportedSpecies dx
    natures = M.keys (dxNatureIx dx)
    teraTypes = [t | t <- V.toList (dxTypeNames dx), t `notElem` ["Stellar", "???"]]
    pickMove = Gen.frequency ([(12, Gen.element kit) | not (null kit)] ++ [(4, Gen.element moves)])
    -- the items whose events a cover looks for are drawn twice as often as the rest of the phase's (a Shell Bell needs a hit, a Normal Gem a Normal move, a stat item its type)
    focusItems = [i | i <- ["normalgem", "shellbell", "whiteherb", "absorbbulb", "cellbattery", "luminousmoss", "snowball", "adrenalineorb", "blunderpolicy", "roomservice"], i `elem` items]
    pickItem = Gen.frequency ([(10, Gen.element focusItems) | not (null focusItems)] ++ [(6, Gen.element editItems) | not (null editItems)] ++ [(2, pure ""), (1, Gen.element items)])
    pickAbility = Gen.frequency ([(8, Gen.element editAbilities) | not (null editAbilities)] ++ [(3, Gen.element sideAbilities) | not (null sideAbilities)] ++ [(2, Gen.element abilities)])
    genTeam = do
      n <- Gen.int (Range.linear 1 2)
      sets <- Gen.list (Range.singleton n) genSet
      either (\e -> error ("genEditTeams: parseTeam rejected a generated team: " ++ e)) pure (parseTeam dx (Array (V.fromList sets)))
    genSet = do
      sp <- Gen.element species
      ms <- nub <$> Gen.list (Range.linear 2 4) pickMove
      nat <- Gen.element natures
      lvl <- Gen.frequency [(8, pure 100), (1, Gen.int (Range.linear 1 100))]
      evs <- Gen.list (Range.singleton 6) (Gen.int (Range.linear 0 252))
      ab <- pickAbility
      it <- pickItem
      tera <- Gen.element teraTypes
      pure (object
        [ "species" .= sp, "teraType" .= tera, "moves" .= ms, "nature" .= nat, "level" .= lvl, "ability" .= ab, "item" .= it
        , "evs" .= object [K.fromText k .= v | (k, v) <- zip ["hp", "atk", "def", "spa", "spd", "spe"] evs]
        ])

-- | slice 10f: teams of one to three Pokemon, mostly level 100 (and some at a low level, for the OHKO moves' level gate), with the moves of the phase (the two-turn moves, Gravity, the
-- OHKO moves, Lock-On, Minimize, Glaive Rush, the protect-like moves, Charge, Aqua Ring, Ingrain, Disable, Fury Cutter, Echoed Voice, Ally Switch, Follow Me and the rest) on most sets,
-- with the moves, items and abilities that meet them (the moves that reach a Pokemon in the semi-invulnerable turn, the ones that force a switch, Smack Down, Magnet Rise, the
-- Electric moves, Rain Dance, the contact moves, Power Herb, Focus Sash, Air Balloon, Sturdy, No Guard, Mental Herb, Leftovers, Big Root): a uniform draw over every move seldom
-- reaches them.
genTenFTeams :: Dex -> Gen (Team, Team)
genTenFTeams dx = (,) <$> team <*> team
  where
    moves = supportedMoves dx
    present ids = [m | m <- ids, m `elem` moves]
    kit = present
      [ "allyswitch", "aquaring", "beakblast", "bounce", "burningbulwark", "charge", "defensecurl", "detect", "dig", "disable", "dive", "echoedvoice", "electroshot", "fissure", "fly"
      , "focuspunch", "followme", "freezeshock", "furycutter", "glaiverush", "gravapple", "gravity", "guillotine", "horndrill", "iceburn", "ingrain", "lockon", "minimize" ]
    meets = present
      [ "earthquake", "surf", "gust", "twister", "thunder", "hurricane", "smackdown", "skyuppercut", "roar", "dragontail", "magnetrise", "thunderbolt", "raindance", "stomp", "bodyslam"
      , "tackle", "quickattack", "outrage", "substitute", "protect", "thunderwave", "willowisp", "taunt", "highjumpkick", "focusblast", "leechseed", "toxic", "swordsdance" ]
    abilities = supportedAbilities dx
    items = supportedItems dx
    answering = [a | a <- ["noguard", "noguard", "sturdy", "levitate", "moldbreaker", "pressure", "magicbounce"], a `elem` abilities]
    keepers = [i | i <- ["powerherb", "focussash", "airballoon", "leftovers", "bigroot", "mentalherb", "rockyhelmet", "lumberry", ""], i `elem` items]
    team = do
      n <- Gen.int (Range.linear 1 3)
      sets <- Gen.list (Range.singleton n) set
      either (\e -> error ("genTenFTeams: parseTeam rejected a generated team: " ++ e)) pure (parseTeam dx (Array (V.fromList sets)))
    set = do
      sp <- Gen.element (supportedSpecies dx)
      k1 <- Gen.element kit
      k2 <- Gen.frequency [(2, Gen.element kit), (1, Gen.element meets), (1, Gen.element moves)]
      rest <- Gen.list (Range.linear 0 2) (Gen.frequency [(2, Gen.element meets), (1, Gen.element kit), (1, Gen.element moves)])
      let ms = nub (k1 : k2 : rest)
      nat <- Gen.element (M.keys (dxNatureIx dx))
      lvl <- Gen.frequency [(3, pure 100), (2, Gen.int (Range.linear 1 100))]
      evs <- Gen.list (Range.singleton 6) (Gen.int (Range.linear 0 252))
      ab <- Gen.frequency ([(3, Gen.element answering) | not (null answering)] ++ [(3, Gen.element abilities)])
      it <- Gen.frequency ([(3, Gen.element keepers) | not (null keepers)] ++ [(2, Gen.element items)])
      tera <- Gen.element [t | t <- V.toList (dxTypeNames dx), t `notElem` ["Stellar", "???"]]
      pure (object
        [ "species" .= sp, "teraType" .= tera, "moves" .= ms, "nature" .= nat, "level" .= lvl, "ability" .= ab, "item" .= it
        , "evs" .= object [K.fromText k .= v | (k, v) <- zip ["hp", "atk", "def", "spa", "spd", "spe"] evs]
        ])

-- | slice 10x: teams of two to four Pokemon weighted toward the nine entries of the phase (Transform, Imposter, Illusion, Revival Blessing, Imprison, Copycat, Instruct,
-- Fusion Bolt, Fusion Flare), the species that hold them (Ditto, Zoroark, Zoroark-Hisui, Blissey) and the ones they meet (Ogerpon, Terapagos, Mimikyu, Weezing-Galar with
-- Neutralizing Gas), the moves that make them matter (Substitute, Encore, boosting moves, the charge and recharge moves, Protect, Quick Claw), and levels low enough that members
-- faint, so that there is something to revive.
genCallerTeams :: Dex -> Gen (Team, Team)
genCallerTeams dx = (,) <$> genTeam <*> genTeam
  where
    moves = supportedMoves dx
    items = supportedItems dx
    abilities = supportedAbilities dx
    mine = [m | m <- ["transform", "copycat", "instruct", "imprison", "revivalblessing", "fusionbolt", "fusionflare"], m `elem` moves]
    kit = [m | m <- ["substitute", "encore", "protect", "swordsdance", "nastyplot", "calmmind", "focusenergy", "hyperbeam", "solarbeam", "extremespeed", "explosion", "tackle", "earthquake", "thunderwave", "recover", "terrainpulse", "sleeptalk", "outrage"], m `elem` moves]
    abilityKit = [a | a <- ["imposter", "illusion", "neutralizinggas", "intimidate", "pressure", "disguise", "protosynthesis", "magicbounce"], a `elem` abilities]
    itemKit = [i | i <- ["quickclaw", "choicescarf", "focussash", "wellspringmask", "cornerstonemask", "lightball", "leftovers", "assaultvest", "boosterenergy"], i `elem` items]
    speciesKit = [s | s <- ["ditto", "ditto", "zoroark", "zoroarkhisui", "blissey", "ogerpon", "ogerponwellspring", "ogerponcornerstone", "terapagos", "mimikyu", "weezinggalar", "gyarados", "pikachu", "latias", "arceus", "minior"], M.member s (dxSpeciesIx dx), s `elem` supportedSpecies dx]
    species = supportedSpecies dx
    natures = M.keys (dxNatureIx dx)
    teraTypes = [t | t <- V.toList (dxTypeNames dx), t `notElem` ["Stellar", "???"]]
    pickMove = Gen.frequency ([(7, Gen.element mine) | not (null mine)] ++ [(6, Gen.element kit) | not (null kit)] ++ [(3, Gen.element moves)])
    pickAbility = Gen.frequency ([(5, Gen.element abilityKit) | not (null abilityKit)] ++ [(3, Gen.element abilities)])
    pickItem = Gen.frequency ([(5, Gen.element itemKit) | not (null itemKit)] ++ [(3, pure ""), (1, Gen.element items)])
    pickSpecies = Gen.frequency ([(8, Gen.element speciesKit) | not (null speciesKit)] ++ [(3, Gen.element species)])
    genTeam = do
      n <- Gen.int (Range.linear 2 4)
      sets <- Gen.list (Range.singleton n) genSet
      either (\e -> error ("genCallerTeams: parseTeam rejected a generated team: " ++ e)) pure (parseTeam dx (Array (V.fromList sets)))
    genSet = do
      sp <- pickSpecies
      ms <- nub <$> Gen.list (Range.linear 2 4) pickMove
      nat <- Gen.element natures
      lvl <- Gen.frequency [(5, pure 100), (3, Gen.int (Range.linear 1 40)), (1, Gen.int (Range.linear 1 100))]
      evs <- Gen.list (Range.singleton 6) (Gen.int (Range.linear 0 252))
      ab <- pickAbility
      it <- pickItem
      tera <- Gen.element teraTypes
      pure (object
        [ "species" .= sp, "teraType" .= tera, "moves" .= ms, "nature" .= nat, "level" .= lvl, "ability" .= ab, "item" .= it
        , "evs" .= object [K.fromText k .= v | (k, v) <- zip ["hp", "atk", "def", "spa", "spd", "spe"] evs]
        ])

-- | slice 7e: a Pokemon with a choicelock volatile and a Choice item (Showdown: the lock is live; a lock with no Choice item is stale and is
-- dropped by the next BeforeMove or DisableMove event).
choiceLockLive :: Dex -> Battle -> Mon -> Bool
choiceLockLive dx b m = choiceLocked dx m && not (ignoringItem dx b m)

-- | slice 10g: 'choiceLockLive' counts a lock whose item is not ignored: choicelock's @onDisableMove@ returns before it disables the other slots when
-- `pokemon.ignoringItem()` (data/conditions.ts 351-353; Klutz, Magic Room, Embargo).
choiceLocked :: Dex -> Mon -> Bool
choiceLocked dx m = any (\(Volatile i _) -> i == fromEnum CChoiceLock) (SV.toList (monVolatiles m)) && itemId dx (monItem m) `elem` ["choiceband", "choicespecs", "choicescarf"]

-- | slice 9b: teams of one to three Pokemon, mostly level 100, weighted toward sleep, confusion and attraction: Rest and Sleep Talk, the moves that
-- confuse (Hurricane, Strange Steam, Alluring Voice, Dynamic Punch, Psybeam, Water Pulse) and the boosts Alluring Voice answers, Attract, the contact
-- moves Cute Charm answers, the poisoning moves of Poison Puppeteer, Bad Dreams, Sweet Veil, Misty and Electric Terrain, Facade and Hex, with the genders
-- set outright on most sets (Attract and Cute Charm need a man and a woman). Their events are rare in uniform random play.
genSleepTeams :: Dex -> Gen (Team, Team)
genSleepTeams dx = (,) <$> genTeam <*> genTeam
  where
    moves = supportedMoves dx
    items = supportedItems dx
    abilities = supportedAbilities dx
    species = supportedSpecies dx
    kit = [m | m <- [ "rest", "rest", "sleeptalk", "sleeptalk", "attract", "alluringvoice", "hurricane", "strangesteam", "dynamicpunch", "psybeam", "waterpulse"
                    , "swordsdance", "nastyplot", "dragondance", "calmmind", "toxic", "willowisp", "malignantchain", "poisonjab", "banefulbunker", "facade", "hex"
                    , "substitute", "mistyterrain", "electricterrain", "raindance", "tackle", "bodyslam", "closecombat", "knockoff", "earthquake", "recover", "protect" ]
         , m `elem` moves]
    sleepAbilities = [a | a <- ["cutecharm", "cutecharm", "poisonpuppeteer", "baddreams", "baddreams", "sweetveil", "naturalcure", "magicguard", "sturdy", "pressure", "prankster"
                              , "synchronize", "poisonheal", "magicbounce", "libero", "unaware", "berserk"], a `elem` abilities]
    sleepItems = [i | i <- ["leftovers", "lifeorb", "choicescarf", "choiceband", "rockyhelmet", "flameorb", "toxicorb", ""], i `elem` items]
    sleepSpecies = [sp | sp <- ["clefable", "clefairy", "pecharunt", "darkrai", "gengar", "snorlax", "togekiss", "gyarados", "tornadus", "tauros"], sp `elem` species]
    natures = M.keys (dxNatureIx dx)
    teraTypes = [t | t <- V.toList (dxTypeNames dx), t `notElem` ["Stellar", "???"]]
    pickMove = if null kit then Gen.element moves else Gen.frequency [(5, Gen.element kit), (2, Gen.element moves)]
    pickAbility = Gen.frequency ([(3, Gen.element sleepAbilities) | not (null sleepAbilities)] ++ [(2, Gen.element abilities)])
    pickItem = Gen.frequency ([(3, Gen.element sleepItems) | not (null sleepItems)] ++ [(2, Gen.element items)])
    pickSpecies = Gen.frequency ([(2, Gen.element sleepSpecies) | not (null sleepSpecies)] ++ [(3, Gen.element species)])
    genTeam = do
      n <- Gen.int (Range.linear 1 3)
      sets <- Gen.list (Range.singleton n) genSet
      either (\e -> error ("genSleepTeams: parseTeam rejected a generated team: " ++ e)) pure (parseTeam dx (Array (V.fromList sets)))
    genSet = do
      sp <- pickSpecies
      ms0 <- nub <$> Gen.list (Range.linear 2 4) pickMove
      -- a role: Rest with Sleep Talk (a sleeper that can talk), Attract with an Attract-proof Cute Charm foe in mind, or none
      role <- Gen.frequency [(4, pure (1 :: Int)), (2, pure 2), (4, pure 0)]
      let roleMoves = case role of
            1 -> [m | m <- ["rest", "sleeptalk"], m `elem` moves]
            2 -> [m | m <- ["attract"], m `elem` moves]
            _ -> []
          ms = take 4 (nub (roleMoves ++ ms0))
      nat <- Gen.element natures
      lvl <- Gen.frequency [(3, pure 100), (1, Gen.int (Range.linear 1 100))]
      evs <- Gen.list (Range.singleton 6) (Gen.int (Range.linear 0 252))
      ab <- if role == 2 && "cutecharm" `elem` abilities then Gen.frequency [(1, pure "cutecharm"), (1, pickAbility)] else pickAbility
      it <- pickItem
      tera <- Gen.element teraTypes
      gender <- Gen.element (["M", "F", "M", "F", ""] :: [T.Text])
      pure (object
        ([ "species" .= sp, "teraType" .= tera, "moves" .= ms, "nature" .= nat, "level" .= lvl, "ability" .= ab, "item" .= it
         , "evs" .= object [K.fromText k .= v | (k, v) <- zip ["hp", "atk", "def", "spa", "spd", "spe"] evs]
         ] ++ ["gender" .= gender | not (T.null gender)]))

-- | slice 7f: the disabling effects on a Pokemon's move slots (see 'checkBattle'): Encore (its encored move, when it knows it), Taunt, a live
-- Choice lock (its locked moves) and an Assault Vest.
disablers :: Dex -> Battle -> Mon -> (Maybe Int, Bool, [Int], Bool)
disablers dx b m =
  ( case [esA st | Volatile i st <- vols, i == fromEnum CEncore, any ((== esA st) . msMove) (SV.toList (monMoves m))] of e : _ -> Just e; [] -> Nothing
  , any (\(Volatile i _) -> i == fromEnum CTaunt) vols
  , [esA st | choiceLockLive dx b m, Volatile i st <- vols, i == fromEnum CChoiceLock]
  -- (slice 10g: the vest's onDisableMove is an item handler, which an ignored item does not run, battle.ts 881: Klutz, Magic Room, Embargo)
  , monItem m /= noItem && itemId dx (monItem m) == "assaultvest" && not (ignoringItem dx b m)
  )
  where vols = SV.toList (monVolatiles m)

-- | Whether a slot has PP and every disabling effect allows it.
slotAllowed :: Dex -> Battle -> Mon -> MoveSlot -> Bool
slotAllowed dx b m ms = msPP ms > 0 && maybe True (== msMove ms) encored && not (taunted && status && mvId mv /= "mefirst")
  && (null locks || msMove ms `elem` locks) && not (vest && status)
  -- slice 9c: Heal Block disables the moves with the `heal` flag (healblock.onDisableMove), Throat Chop the sound moves (throatchop.onDisableMove)
  && not (holds CHealBlock && mrHeal (mvRule mv)) && not (holds CThroatChop && mrSound (mvRule mv))
  -- slice 9g: battle.ts 1712-1714, a `cantusetwice` move (Gigaton Hammer, Blood Moon) is disabled while it is the move last used
  && not (mrCantUseTwice (mvRule mv) && monLastMove m == msMove ms)
  -- slice 10c: a move's own `onDisableMove` (battle.ts 1711, data/moves.ts 1204 and 18267): Belch is disabled until the Pokemon has eaten a berry (`ateBerry`), Stuff Cheeks
  -- while the item it holds is no berry (`getItem().isBerry`, held or ignored)
  && not (mvId mv == "belch" && not (monAteBerry m)) && not (mvId mv == "stuffcheeks" && not (monItem m /= noItem && maybe False cnIsBerry (dxItems dx V.!? monItem m)))
  -- slice 10f: Gravity disables the moves with the `gravity` flag (gravity.condition.onDisableMove, data/moves.ts 7827-7833) and Disable the move it remembers (disable.condition.onDisableMove)
  && not (dxGravity dx >= 0 && any (\(CondEntry gi _) -> gi == dxGravity dx) (SV.toList (fPseudo (bField b))) && moveHasFlag FlGravity (mvRule mv))
  && not (or [esA st == msMove ms | Volatile i st <- SV.toList (monVolatiles m), i == fromEnum CDisable])
  -- slice 10g: Torment disables the move last used (`pokemon.disableMove(pokemon.lastMove.id)`, data/moves.ts 19733-19735; Struggle has no slot)
  && not (holds CTorment && monLastMove m >= 0 && monLastMove m == msMove ms)
  where
    holds c = any (\(Volatile i _) -> i == fromEnum c) (SV.toList (monVolatiles m))
    (encored, taunted, locks, vest) = disablers dx b m
    mv = dxMoves dx V.! msMove ms
    status = mvStatus mv

-- | slice 10x. Whether a Pokemon's move slots across a step are the same ones, which lose PP only by use: its transformed state is the same at both ends, its base slots are, and
-- it is no Imposter holder (one that was switched out and back in by the step, a Roar after a pivot, transforms again at the switch-in and has fresh copies).
slotsKept :: Dex -> Mon -> Mon -> Bool
slotsKept dx m0 m1 = monTransformed m0 == monTransformed m1 && (not (monTransformed m0) || (monBaseMoves m0 == monBaseMoves m1 && abilityId dx (monSetAbility m1) /= "imposter"))

-- | slice 10x. Whether a member of either side knows Revival Blessing (in its slots or the base slots it keeps while transformed): the move is the only way back for a fainted member,
-- and a Transform can copy it from the foe, so the user's own side need not hold it afterwards.
battleRevives :: Dex -> Battle -> Bool
battleRevives dx b = any (\m -> any (\ms -> mvId (dxMoves dx V.! msMove ms) == "revivalblessing") (SV.toList (monMoves m) ++ SV.toList (monBaseMoves m))) (concatMap (SV.toList . sMons) [bP1 b, bP2 b])

-- | slice 10x. Whether Imprison (data/moves.ts 9509-9522) covers a move slot of the active Pokemon of a side: the foe in play, with HP, holds the volatile and knows the slot's
-- move (Struggle aside). The move request's DisableMove event has made it a hidden disable.
imprisonedSlot :: Battle -> Player -> MoveSlot -> Bool
imprisonedSlot b p ms = sHasActive fs && monHp foe > 0 && any (\(Volatile i _) -> i == fromEnum CImprison) (SV.toList (monVolatiles foe)) && any ((== msMove ms) . msMove) (SV.toList (monMoves foe))
  where
    q = if p == P1 then P2 else P1
    fs = sideOf q b
    foe = activeMon q b

-- | slice 7f: a move request with an active Pokemon under at least two of the disabling effects.
multiDisabled :: Dex -> Battle -> Int
multiDisabled dx b = case request b of
  Awaiting MoveRequest _ _ -> length [() | p <- [P1, P2], sHasActive (sideOf p b), let (e, t, l, v) = disablers dx b (activeMon p b), length (filter id [e /= Nothing, t, not (null l), v]) >= 2]
  _ -> 0

-- | A battle at team preview.
startBattle :: Dex -> Team -> Team -> Sample Battle
startBattle dx = newBattle dx gen9ou

-- | A uniformly random legal choice for each side being asked.
pickBoth :: Battle -> Bool -> Bool -> Sample (Maybe Choice, Maybe Choice)
pickBoth b a1 a2 = (,) <$> pick P1 a1 <*> pick P2 a2
  where
    pick _ False = pure Nothing
    pick p True = do
      let cs = legalChoices b p
      i <- roll 0 (length cs)
      pure (case drop i cs of (c : _) -> Just c; [] -> Nothing)

-- | What a playout went through, counted by 'checkStep' (the properties' coverage statements read it).
data Seen = Seen
  { seenDrags :: !Int
  -- ^ forced switches (drags)
  , seenRegen :: !Int
  -- ^ a Regenerator holder that was below max HP and chose to switch out
  , seenCure :: !Int
  -- ^ a Natural Cure holder with a status that left the field
  , seenEject :: !Int
  -- ^ an Eject Button used up
  , seenRedCard :: !Int
  -- ^ a Red Card used up
  , seenPack :: !Int
  -- ^ an Eject Pack used up
  , seenPackIn :: !Int
  -- ^ an Eject Pack used up by a Pokemon in the step that switched it in (Sticky Web)
  -- slice 7a
  , seenStall :: !Int
  -- ^ a Pokemon holding a @stall@ volatile after a step: a protect move succeeded
  , seenStallClimb :: !Int
  -- ^ a @stall@ volatile with a counter of 9 or more: a protect move succeeded again with the volatile in place
  -- slice 7e
  , seenLocked :: !Int
  -- ^ a Pokemon with a live choicelock at a move request
  , seenLockStruggle :: !Int
  -- ^ one of those with no usable move left (the locked move out of PP): Struggle
  -- slice 7c
  , seenEncore :: !Int
  -- ^ a step that ends at a move request with an active Pokemon encored
  , seenTaunt :: !Int
  -- ^ the same with an active Pokemon taunted
  -- slice 7b
  , seenSub :: !Int
  -- ^ a Pokemon in play before and after the step that had no Substitute before and has one after
  , seenSubHit :: !Int
  -- ^ a Pokemon in play before and after the step with a Substitute at both ends, whose HP went down
  -- slice 7f
  , seenMultiDisable :: !Int
  -- ^ a move request with an active Pokemon under two or more of the disabling effects (encore, taunt, choicelock, Assault Vest)
  -- slice 8a
  , seenShieldBoost :: !Int
  -- ^ a Pokemon whose Dauntless Shield boost was spent during the step
  , seenIntimidateIn :: !Int
  -- ^ an Intimidate holder that switched in (was benched before the step, is in play with HP after it)
  , seenDropAbility :: !Int
  -- ^ a Pokemon in play before and after the step, holding Clear Body, Guard Dog, Inner Focus, Big Pecks, Mirror Armor, Defiant or Contrary, that ended with a stage other than zero
  -- slice 8c
  , seenGuarded :: !Int
  -- ^ a Magic Guard holder with burn, poison or toxic that went through a step in play
  , seenAbsorbed :: !Int
  -- ^ a Water Absorb holder that is in play before and after the step with more HP
  -- slice 8d
  , seenMoxie :: !Int
  -- ^ a Moxie holder in play before and after the step, with HP after it, whose Attack stage rose in a step where the foe in play before it fainted
  , seenThief :: !Int
  -- ^ a Magician or Pickpocket holder with no item before the step and an item after it
  , seenBerserk :: !Int
  -- ^ a Berserk holder in play before and after the step, with HP after it, that lost HP and whose Special Attack stage rose
  -- slice 8e
  , seenPressure :: !Int
  -- ^ a move slot that lost 2 PP in one step (its move's use, and a foe's Pressure)
  , seenTypeChange :: !Int
  -- ^ an active Libero or Protean holder that has used the ability after a step
  -- slice 8f
  , seenGasOn :: !Int
  -- ^ a step that ended with an unfainted Neutralizing Gas holder in play beside an unfainted Pokemon of the other side
  , seenGasLeft :: !Int
  -- ^ a Neutralizing Gas holder in play and unfainted before the step that is out of play after it
  , seenBounceTried :: !Int
  -- ^ a side chose a reflectable status move into an unsuppressed Magic Bounce holder that did not switch
  , seenBreaker :: !Int
  -- ^ a Mold Breaker user chose a move against a Pokemon with a breakable ability that is not ignored
  -- slice 9b
  , seenAsleep :: !Int
  -- ^ a Pokemon in play and asleep after the step
  , seenWoke :: !Int
  -- ^ a Pokemon in play, asleep before the step, awake and unfainted after it
  , seenSleepTalk :: !Int
  -- ^ a side whose active Pokemon was asleep chose a move slot that holds Sleep Talk
  , seenConfused :: !Int
  -- ^ a Pokemon in play with the confusion volatile after the step
  , seenConfusionEnded :: !Int
  -- ^ a Pokemon in play before and after the step with confusion before it and none after it
  , seenAttracted :: !Int
  -- ^ a Pokemon in play with the attract volatile after the step
  -- slice 9c: a Pokemon in play after the step that holds the volatile
  , seenHealBlock :: !Int
  , seenLeechSeed :: !Int
  , seenBound :: !Int
  -- ^ partiallytrapped
  , seenStockpile :: !Int
  , seenRisen :: !Int
  -- ^ magnetrise
  , seenSmacked :: !Int
  -- ^ smackdown
  , seenTrappedAtRequest :: !Int
  -- ^ a step that ends at a move request with an active Pokemon trapped and not hard-locked: a binding move or Fairy Lock
  , seenDestinyFaint :: !Int
  -- ^ a Pokemon with Destiny Bond that was in play with HP before the step and fainted in it, with the foe's Pokemon in play before the step fainted too
  -- slice 9d
  , seenLockedMove :: !Int
  -- ^ a step that ends at a move request with an active Pokemon holding @lockedmove@
  , seenRecharge :: !Int
  -- ^ the same with @mustrecharge@
  , seenCharge :: !Int
  -- ^ the same with @twoturnmove@
  , seenRechargeRan :: !Int
  -- ^ a Pokemon that held @mustrecharge@ before the step and is the same Pokemon in play with HP after it (its turn was the recharge)
  , seenChargeRan :: !Int
  -- ^ the same with @twoturnmove@ (its second turn, or an abort)
  , seenLockedRan :: !Int
  -- ^ the same with @lockedmove@
  -- slice 9e
  , seenSlotSet :: !Int
  -- ^ a slot condition that was not in a slot before the step and is there after it
  , seenWishLanded :: !Int
  -- ^ a Wish that was in a slot before the step and is gone after it, with the slot's Pokemon in play at both ends and its HP higher after
  , seenSlotWaited :: !Int
  -- ^ a Healing Wish or Lunar Dance in a slot before and after a step in which the Pokemon in the slot changed (one that did not need it came in)
  , seenSlotUsed :: !Int
  -- ^ a Healing Wish or Lunar Dance that was in a slot before the step and is gone after it
  , seenFutureHit :: !Int
  -- ^ a futuremove that was in a slot before the step and is gone after it
  , seenFutureFromFainted :: !Int
  -- ^ the same where the user that set the future move had fainted before the step
  , seenFutureEmptySlot :: !Int
  -- ^ a futuremove in a slot whose Pokemon has fainted at the end of a step
  -- slice 9f
  , seenCounterOk :: !Int
  -- ^ a step that ended at a move request with an active Pokemon whose last move was Counter or Mirror Coat and whose result this turn was true
  , seenEndeavorOk :: !Int
  -- ^ the same for Endeavor
  , seenMultiAccOk :: !Int
  -- ^ the same for Triple Axel and Population Bomb
  , seenPowerOk :: !Int
  -- ^ the same for Payback, Temper Flare, Stomping Tantrum, Avalanche, Eruption, Electro Ball and Beat Up
  -- slice 9g
  , seenBoom :: !Int
  -- ^ a Pokemon of the active slot that used Explosion, Misty Explosion or Self-Destruct in the step (the step checks it fainted)
  , seenHammerOff :: !Int
  -- ^ a move request with an active Pokemon whose last move is a `cantusetwice` move that it knows, with its slot disabled
  , seenSelfCost :: !Int
  -- ^ a Pokemon of the active slot that used Belly Drum or Clangorous Soul in the step
  , seenCrashMove :: !Int
  -- ^ a Pokemon of the active slot that used High Jump Kick, Supercell Slam or Steel Beam in the step
  -- slice 9h
  , seenEaten :: !Int
  -- ^ a Pokemon that held a berry before the step and none after, with that berry as its @lastItem@ and @ateBerry@ set
  , seenResistEaten :: !Int
  -- ^ the same for a resist berry
  , seenCustapEaten :: !Int
  -- ^ the same for Custap Berry
  , seenRecycled :: !Int
  -- ^ a Pokemon with no item and a @lastItem@ before the step that holds that item after it, with no @lastItem@
  , seenFedBerry :: !Int
  -- ^ a Pokemon with no berry before the step whose @ateBerry@ rose (Bug Bite's user, or a target that a flung berry was thrown at)
  , seenFlung :: !Int
  -- ^ a Pokemon that knows Fling and held an item before the step, with none after it and that item as its @lastItem@
  -- slice 10c
  , seenBerry10c :: !Int
  -- ^ a Pokemon that held one of the berries of 'berryItems10c' before the step and ate it (none after, it as @lastItem@, @ateBerry@ set)
  , seenGluttonyHalf :: !Int
  -- ^ a Gluttony holder that ate a pinch berry above a quarter of its HP in the step
  , seenHarvest :: !Int
  -- ^ a Harvest holder with no item before the step that holds its @lastItem@ berry after it, with no @lastItem@
  , seenCudChewAte :: !Int
  -- ^ a Cud Chew holder whose remembered berry was eaten again in the step (the memory cleared, @ateBerry@ set)
  -- slice 9i
  , seenBalloon :: !Int
  -- ^ an Air Balloon that was held at the start of the step and is gone at its end, its holder in play before and after (a pop; no item move in play)
  , seenSash :: !Int
  -- ^ a Focus Sash that was gone after the step, its holder in play before and after it (no item move in play)
  , seenPolicy :: !Int
  -- ^ a Weakness Policy that was gone after the step, its holder in play before and after it (no item move in play)
  , seenSpray :: !Int
  -- ^ a Throat Spray that was used: gone, its holder in play before and after with a higher Special Attack stage (no item move in play)
  , seenMental :: !Int
  -- ^ a Mental Herb that was gone after the step, its holder in play before and after with no taunt or encore at the end (no item move in play)
  , seenMirror :: !Int
  -- ^ a Mirror Herb that was gone after the step, its holder in play before and after with a higher stage (no item move in play)
  , seenBarb :: !Int
  -- ^ a Sticky Barb whose holder lost it in a step in which a Pokemon of the other side holds one after it (no item move in play)
  , seenMetronome :: !Int
  -- ^ a Pokemon holding a Metronome volatile whose count of consecutive uses is 2 or more after the step
  -- slice 10a
  , seenRuin :: !Int
  -- ^ a step that ended with a holder of Beads, Sword or Tablets of Ruin and a Pokemon of the other side in play with HP
  , seenQuickFeet :: !Int
  -- ^ a step that ended with a Quick Feet holder in play with a status
  , seenPriorityBlock :: !Int
  -- ^ a step that ended with an Armor Tail or Dazzling holder in play with HP, beside a Pokemon of the other side in play with HP
  -- slice 10e
  , seenGem :: !Int
  -- ^ a Normal Gem that was gone after the step, its holder in play before and after it (no item move in play)
  , seenReactive :: !Int
  -- ^ an Absorb Bulb, Cell Battery, Luminous Moss, Snowball, Adrenaline Orb, Blunder Policy or Room Service that was gone after the step with its holder in play before and after
  , seenWhite :: !Int
  -- ^ a White Herb that was gone after the step, its holder in play before and after it, with no negative stage at the end
  , seenBell :: !Int
  -- ^ a Shell Bell holder that was in play before and after the step and has more HP after it
  -- slice 10f
  , seenGravityUp :: !Int
  -- ^ Gravity is up after the step
  , seenSemiHeld :: !Int
  -- ^ a Pokemon in play after the step holds the volatile of Fly, Bounce, Dig or Dive (its semi-invulnerable turn)
  , seenRingHeld :: !Int
  -- ^ the same with Aqua Ring or Ingrain
  , seenDisableHeld :: !Int
  , seenLockOnHeld :: !Int
  , seenGlaiveHeld :: !Int
  , seenOhkoChosen :: !Int
  -- ^ a side chose an OHKO move in the step
  -- slice 10h
  , seenTypeMove :: !Int
  -- ^ a Pokemon of the active slot that used Soak, Magic Powder, Conversion, Conversion 2, Reflect Type, Double Shock or Forest's Curse in the step
  , seenAbilityMove :: !Int
  -- ^ the same for Role Play, Entrainment, Doodle, Simple Beam or Gastro Acid
  , seenStatMove :: !Int
  -- ^ the same for Guard Split, Power Split, Speed Swap, Power Trick, Guard Swap, Heart Swap or Acupressure
  , seenSlotMove :: !Int
  -- ^ the same for Mimic, Sketch or Last Resort
  , seenPowerMove :: !Int
  -- ^ the same for Rage Fist, Retaliate, Tera Blast or Tera Starstorm
  , seenAddedType :: !Int
  -- ^ a Pokemon in play with an added type after the step
  , seenMimicked :: !Int
  -- ^ a Pokemon with a Mimic slot (its move slots differ from its base slots) after the step
  , seenStatsRewritten :: !Int
  -- ^ a Pokemon in play whose stored stats differ from its base stored stats after the step
  , seenTraced :: !Int
  -- ^ a Pokemon whose base ability is Trace and whose ability is another after the step
  -- slice 10k
  , seenTenKSleep :: !Int
  -- ^ a Pokemon of the active slot that used Spore, Sleep Powder, Sing or Hypnosis in the step
  , seenTenKStage :: !Int
  -- ^ the same for Power Swap, Psych Up and Topsy-Turvy
  , seenTenKStock :: !Int
  -- ^ the same for Spit Up and Swallow
  , seenTenKCharge :: !Int
  -- ^ the same for Shadow Force and Sky Attack
  , seenTenKAny :: !Int
  -- ^ the same for any move of the phase
  -- slice 10x
  , seenRevived :: !Int
  -- ^ a member that a revive request's choice named, fainted before the step and alive after it
  , seenReviveLast :: !Int
  -- ^ the same for a user with no other live member (its side could not switch: the request is made for the move alone, battle.ts 2943-2951)
  , seenTransformed :: !Int
  -- ^ a Pokemon whose transformed state was off before the step and on after it
  , seenImposterIn :: !Int
  -- ^ the same for a Pokemon that came in during the step (it was benched at its start): an Imposter at a switch-in
  , seenReverted :: !Int
  -- ^ a Pokemon transformed before the step and not after it (a switch-out or a faint)
  , seenMasked :: !Int
  -- ^ a Pokemon in play after the step wearing an Illusion mask
  , seenUnmasked :: !Int
  -- ^ a Pokemon in play before and after the step that wore a mask before it and none after it (a hit, Terastallization or Neutralizing Gas)
  , seenImprisoned :: !Int
  -- ^ a move request with an active Pokemon holding a move that the foe's Imprison covers
  , seenCopied :: !Int
  -- ^ a Pokemon that knows Copycat and ends the step with a move last used that is in none of its slots (Copycat called it)
  , seenInstructed :: !Int
  -- ^ a move slot that lost PP twice in the step with a foe in play that knows Instruct and no Pressure holder on the other side
  , seenFusion :: !Int
  -- ^ a Pokemon that knows Fusion Bolt or Fusion Flare and used a move of the pair (its move last used is one of them)
  }
  deriving (Eq, Show)

-- (by field name, so that each phase's fields join in a block of their own)
instance Semigroup Seen where
  x <> y =
    Seen
      { seenDrags = f seenDrags
      , seenRegen = f seenRegen
      , seenCure = f seenCure
      , seenEject = f seenEject
      , seenRedCard = f seenRedCard
      , seenPack = f seenPack
      , seenPackIn = f seenPackIn
      -- slice 7a
      , seenStall = f seenStall
      , seenStallClimb = f seenStallClimb
      -- slice 7e
      , seenLocked = f seenLocked
      , seenLockStruggle = f seenLockStruggle
      -- slice 7c
      , seenEncore = f seenEncore
      , seenTaunt = f seenTaunt
      -- slice 7b
      , seenSub = f seenSub
      , seenSubHit = f seenSubHit
      -- slice 7f
      , seenMultiDisable = f seenMultiDisable
      -- slice 8a
      , seenShieldBoost = f seenShieldBoost
      , seenIntimidateIn = f seenIntimidateIn
      , seenDropAbility = f seenDropAbility
      -- slice 8c
      , seenGuarded = f seenGuarded
      , seenAbsorbed = f seenAbsorbed
      -- slice 8d
      , seenMoxie = f seenMoxie
      , seenThief = f seenThief
      , seenBerserk = f seenBerserk
      -- slice 8e
      , seenPressure = f seenPressure
      , seenTypeChange = f seenTypeChange
      -- slice 8f
      , seenGasOn = f seenGasOn
      , seenGasLeft = f seenGasLeft
      , seenBounceTried = f seenBounceTried
      , seenBreaker = f seenBreaker
      -- slice 9b
      , seenAsleep = f seenAsleep
      , seenWoke = f seenWoke
      , seenSleepTalk = f seenSleepTalk
      , seenConfused = f seenConfused
      , seenConfusionEnded = f seenConfusionEnded
      , seenAttracted = f seenAttracted
      -- slice 9c
      , seenHealBlock = f seenHealBlock
      , seenLeechSeed = f seenLeechSeed
      , seenBound = f seenBound
      , seenStockpile = f seenStockpile
      , seenRisen = f seenRisen
      , seenSmacked = f seenSmacked
      , seenTrappedAtRequest = f seenTrappedAtRequest
      , seenDestinyFaint = f seenDestinyFaint
      -- slice 9d
      , seenLockedMove = f seenLockedMove
      , seenRecharge = f seenRecharge
      , seenCharge = f seenCharge
      , seenRechargeRan = f seenRechargeRan
      , seenChargeRan = f seenChargeRan
      , seenLockedRan = f seenLockedRan
      -- slice 9e
      , seenSlotSet = f seenSlotSet
      , seenWishLanded = f seenWishLanded
      , seenSlotWaited = f seenSlotWaited
      , seenSlotUsed = f seenSlotUsed
      , seenFutureHit = f seenFutureHit
      , seenFutureFromFainted = f seenFutureFromFainted
      , seenFutureEmptySlot = f seenFutureEmptySlot
      -- slice 9f
      , seenCounterOk = f seenCounterOk
      , seenEndeavorOk = f seenEndeavorOk
      , seenMultiAccOk = f seenMultiAccOk
      , seenPowerOk = f seenPowerOk
      -- slice 9g
      , seenBoom = f seenBoom
      , seenHammerOff = f seenHammerOff
      , seenSelfCost = f seenSelfCost
      , seenCrashMove = f seenCrashMove
      -- slice 9h
      , seenEaten = f seenEaten
      , seenResistEaten = f seenResistEaten
      , seenCustapEaten = f seenCustapEaten
      , seenRecycled = f seenRecycled
      , seenFedBerry = f seenFedBerry
      , seenFlung = f seenFlung
      -- slice 10c
      , seenBerry10c = f seenBerry10c
      , seenGluttonyHalf = f seenGluttonyHalf
      , seenHarvest = f seenHarvest
      , seenCudChewAte = f seenCudChewAte
      -- slice 9i
      , seenBalloon = f seenBalloon
      , seenSash = f seenSash
      , seenPolicy = f seenPolicy
      , seenSpray = f seenSpray
      , seenMental = f seenMental
      , seenMirror = f seenMirror
      , seenBarb = f seenBarb
      , seenMetronome = f seenMetronome
      -- slice 10a
      , seenRuin = f seenRuin
      , seenQuickFeet = f seenQuickFeet
      , seenPriorityBlock = f seenPriorityBlock
      -- slice 10e
      , seenGem = f seenGem
      , seenReactive = f seenReactive
      , seenWhite = f seenWhite
      , seenBell = f seenBell
      -- slice 10f
      , seenGravityUp = f seenGravityUp
      , seenSemiHeld = f seenSemiHeld
      , seenRingHeld = f seenRingHeld
      , seenDisableHeld = f seenDisableHeld
      , seenLockOnHeld = f seenLockOnHeld
      , seenGlaiveHeld = f seenGlaiveHeld
      , seenOhkoChosen = f seenOhkoChosen
      -- slice 10h
      , seenTypeMove = f seenTypeMove
      , seenAbilityMove = f seenAbilityMove
      , seenStatMove = f seenStatMove
      , seenSlotMove = f seenSlotMove
      , seenPowerMove = f seenPowerMove
      , seenAddedType = f seenAddedType
      , seenMimicked = f seenMimicked
      , seenStatsRewritten = f seenStatsRewritten
      , seenTraced = f seenTraced
      -- slice 10k
      , seenTenKSleep = f seenTenKSleep
      , seenTenKStage = f seenTenKStage
      , seenTenKStock = f seenTenKStock
      , seenTenKCharge = f seenTenKCharge
      , seenTenKAny = f seenTenKAny
      -- slice 10x
      , seenRevived = f seenRevived
      , seenReviveLast = f seenReviveLast
      , seenTransformed = f seenTransformed
      , seenImposterIn = f seenImposterIn
      , seenReverted = f seenReverted
      , seenMasked = f seenMasked
      , seenUnmasked = f seenUnmasked
      , seenImprisoned = f seenImprisoned
      , seenCopied = f seenCopied
      , seenInstructed = f seenInstructed
      , seenFusion = f seenFusion
      }
    where
      f g = g x + g y

instance Monoid Seen where
  mempty =
    Seen
      { seenDrags = 0
      , seenRegen = 0
      , seenCure = 0
      , seenEject = 0
      , seenRedCard = 0
      , seenPack = 0
      , seenPackIn = 0
      -- slice 7a
      , seenStall = 0
      , seenStallClimb = 0
      -- slice 7e
      , seenLocked = 0
      , seenLockStruggle = 0
      -- slice 7c
      , seenEncore = 0
      , seenTaunt = 0
      -- slice 7b
      , seenSub = 0
      , seenSubHit = 0
      -- slice 7f
      , seenMultiDisable = 0
      -- slice 8a
      , seenShieldBoost = 0
      , seenIntimidateIn = 0
      , seenDropAbility = 0
      -- slice 8c
      , seenGuarded = 0
      , seenAbsorbed = 0
      -- slice 8d
      , seenMoxie = 0
      , seenThief = 0
      , seenBerserk = 0
      -- slice 8e
      , seenPressure = 0
      , seenTypeChange = 0
      -- slice 8f
      , seenGasOn = 0
      , seenGasLeft = 0
      , seenBounceTried = 0
      , seenBreaker = 0
      -- slice 9b
      , seenAsleep = 0
      , seenWoke = 0
      , seenSleepTalk = 0
      , seenConfused = 0
      , seenConfusionEnded = 0
      , seenAttracted = 0
      -- slice 9c
      , seenHealBlock = 0
      , seenLeechSeed = 0
      , seenBound = 0
      , seenStockpile = 0
      , seenRisen = 0
      , seenSmacked = 0
      , seenTrappedAtRequest = 0
      , seenDestinyFaint = 0
      -- slice 9d
      , seenLockedMove = 0
      , seenRecharge = 0
      , seenCharge = 0
      , seenRechargeRan = 0
      , seenChargeRan = 0
      , seenLockedRan = 0
      -- slice 9e
      , seenSlotSet = 0
      , seenWishLanded = 0
      , seenSlotWaited = 0
      , seenSlotUsed = 0
      , seenFutureHit = 0
      , seenFutureFromFainted = 0
      , seenFutureEmptySlot = 0
      -- slice 9f
      , seenCounterOk = 0
      , seenEndeavorOk = 0
      , seenMultiAccOk = 0
      , seenPowerOk = 0
      -- slice 9g
      , seenBoom = 0
      , seenHammerOff = 0
      , seenSelfCost = 0
      , seenCrashMove = 0
      -- slice 9h
      , seenEaten = 0
      , seenResistEaten = 0
      , seenCustapEaten = 0
      , seenRecycled = 0
      , seenFedBerry = 0
      , seenFlung = 0
      -- slice 10c
      , seenBerry10c = 0
      , seenGluttonyHalf = 0
      , seenHarvest = 0
      , seenCudChewAte = 0
      -- slice 9i
      , seenBalloon = 0
      , seenSash = 0
      , seenPolicy = 0
      , seenSpray = 0
      , seenMental = 0
      , seenMirror = 0
      , seenBarb = 0
      , seenMetronome = 0
      -- slice 10a
      , seenRuin = 0
      , seenQuickFeet = 0
      , seenPriorityBlock = 0
      -- slice 10e
      , seenGem = 0
      , seenReactive = 0
      , seenWhite = 0
      , seenBell = 0
      -- slice 10f
      , seenGravityUp = 0
      , seenSemiHeld = 0
      , seenRingHeld = 0
      , seenDisableHeld = 0
      , seenLockOnHeld = 0
      , seenGlaiveHeld = 0
      , seenOhkoChosen = 0
      -- slice 10h
      , seenTypeMove = 0
      , seenAbilityMove = 0
      , seenStatMove = 0
      , seenSlotMove = 0
      , seenPowerMove = 0
      , seenAddedType = 0
      , seenMimicked = 0
      , seenStatsRewritten = 0
      , seenTraced = 0
      -- slice 10k
      , seenTenKSleep = 0
      , seenTenKStage = 0
      , seenTenKStock = 0
      , seenTenKCharge = 0
      , seenTenKAny = 0
      -- slice 10x
      , seenRevived = 0
      , seenReviveLast = 0
      , seenTransformed = 0
      , seenImposterIn = 0
      , seenReverted = 0
      , seenMasked = 0
      , seenUnmasked = 0
      , seenImprisoned = 0
      , seenCopied = 0
      , seenInstructed = 0
      , seenFusion = 0
      }

-- | Play with random legal choices, checking every state on the way, until the battle ends (or the cap).
--
-- The result carries what the playout went through ('Seen'), which 'checkStep' finds.
playChecked :: Dex -> Team -> Team -> Sample (Either String (Battle, Seen))
playChecked dx t1 t2 = startBattle dx t1 t2 >>= go 0 mempty
  where
    go :: Int -> Seen -> Battle -> Sample (Either String (Battle, Seen))
    go n seen b
      | n > stepCap = pure (Left ("no result within " ++ show stepCap ++ " decision steps"))
      | Left e <- checkBattle dx b = pure (Left e)
      | otherwise = case request b of
          Finished _ -> pure (Right (b, seen))
          Awaiting _ a1 a2 -> do
            cs <- pickBoth b a1 a2
            (r, msgs) <- runLogged (const 0) (step dx b cs) -- (logged: 'checkStep' reads the lines it needs)
            case r of
              Left e -> pure (Left ("step rejected legal choices " ++ show cs ++ ": " ++ show e))
              Right b' -> either (\e -> pure (Left (e ++ "\n  step " ++ show cs ++ "\n  before " ++ glance b ++ "\n  after  " ++ glance b'))) (\d -> go (n + 1) (seen <> d) b') (checkStep dx msgs b b' cs)
    -- the Pokemon of both sides, as (species, HP, item, active, switch flag): what a failed step started from and left
    glance bb = show [ (spId (speciesData dx (monSpecies m)), monHp m, itemId dx (monItem m), monActive m, monSwitchFlag m) | p <- [P1, P2], m <- SV.toList (sMons (sideOf p bb)) ]

-- | Play a script of choices (one pair for each decision point, the checks of 'playChecked' on every state and step). The battle and the last step's log after the script, or 'Nothing' when
-- the battle ended or a choice of the script was not accepted before it ran out (a move that missed and changed what is asked: the caller sets the case aside).
playScript :: Dex -> Team -> Team -> [(Maybe Choice, Maybe Choice)] -> Sample (Either String (Maybe (Battle, [Msg])))
playScript dx t1 t2 script0 = startBattle dx t1 t2 >>= go script0 []
  where
    go :: [(Maybe Choice, Maybe Choice)] -> [Msg] -> Battle -> Sample (Either String (Maybe (Battle, [Msg])))
    go script lastMsgs b
      | Left e <- checkBattle dx b = pure (Left e)
      | otherwise = case (request b, script) of
          (Finished _, []) -> pure (Right (Just (b, lastMsgs)))
          (Finished _, _) -> pure (Right Nothing)
          (_, []) -> pure (Right (Just (b, lastMsgs)))
          (_, cs : rest) -> do
            (r, msgs) <- runLogged (const 0) (step dx b cs)
            case r of
              Left _ -> pure (Right Nothing)
              Right b' -> either (\e -> pure (Left (e ++ "\n  step " ++ show cs))) (\_ -> go rest msgs b') (checkStep dx msgs b b' cs)

-- | slice 10z. Whether a Pokemon that started a step might eat a Leppa Berry in it: it holds one, has one in its Cud Chew state, or has one to get back (Recycle, Harvest).
leppaMayEat :: Dex -> Mon -> Bool
leppaMayEat dx m0 =
  (monItem m0 /= noItem && itemId dx (monItem m0) == "leppaberry")
    || (abilityId dx (monAbility m0) == "cudchew" && esA (monAbilityState m0) >= 0 && itemId dx (esA (monAbilityState m0)) == "leppaberry")
    || (monLastItem m0 /= noItem && itemId dx (monLastItem m0) == "leppaberry") -- (slice 10z: the hand need not be empty at the start: a Bug Bite empties it first, then Harvest gives the Leppa back)

-- | slice 10z. A slot that the Pokemon used in a step: its PP went down, or it went up because the Leppa Berry the Pokemon ate after the use restored 10 PP to the slot
-- that the use took to 0 (items.ts 3370-3388: onUpdate eats it when a slot has no PP, onEat restores the first slot with none, 10 PP, 20 with Ripen). So the slot ends above where it began.
slotUsedIn :: Dex -> Mon -> MoveSlot -> MoveSlot -> Bool
slotUsedIn dx m0 ms ms' = msPP ms' < msPP ms || (msPP ms' > msPP ms && leppaMayEat dx m0)

-- | slice 10z. Whether a Pokemon of side @q@ used a move with @wanted@ in the step, from what its slots show (it spends PP on a use, 'slotUsedIn'):
--
-- * a Pokemon whose slots stayed: a slot of that move was used, or a slot of Sleep Talk or Copycat was and some Pokemon of the battle knows the move (Sleep Talk calls one of its
--   own moves and Copycat the last move used, and the called move spends no PP of its own, battle-actions.ts 436);
-- * a Pokemon whose slots a Transform (or an Imposter) replaced or a revert gave back in the step: slot PP cannot be compared, so it counts when it knew the move at the start of the step,
--   at its end, or as its own (pokemon.ts 1331-1346 replaces the slots with the target's, `baseMoveSlots` keeps its own).
usesMove :: Dex -> Battle -> Battle -> Player -> (MoveData -> Bool) -> Bool
usesMove dx b b' q wanted = or
  [ if slotsKept dx m0 m1
      then any (\(ms, ms') -> (wanted (mvOf ms) || wanted (mvOf ms')) && slotMayBeUsed m0 ms ms') slots
           || (any (\(ms, ms') -> mvId (mvOf ms) `elem` ["sleeptalk", "copycat"] && slotMayBeUsed m0 ms ms') slots && knownInBattle)
           -- (slice 10z: Metronome calls any move that has the `metronome` flag, whoever knows it: moves.ts 11804-11815, `useMove(randomMove, pokemon)`, which spends no PP of its own)
           || (any (\(ms, ms') -> mvId (mvOf ms) == "metronome" && slotMayBeUsed m0 ms ms') slots && any (\mv -> moveHasFlag FlMetronome (mvRule mv) && wanted mv) (V.toList (dxMoves dx)))
      else any (wanted . mvOf) (SV.toList (monMoves m0) ++ SV.toList (monMoves m1) ++ SV.toList (monBaseMoves m0) ++ SV.toList (monBaseMoves m1))
           -- (slice 10z: a transformed Pokemon's copy of Copycat, Sleep Talk or Metronome calls a move all the same, and the move it calls need not be one it knew: moves.ts 2861-2870,
           -- 16889, 11803-11815)
           || (any (\ms -> mvId (mvOf ms) `elem` ["sleeptalk", "copycat"]) (SV.toList (monMoves m0) ++ SV.toList (monMoves m1) ++ SV.toList (monBaseMoves m0) ++ SV.toList (monBaseMoves m1)) && knownInBattle)
           || (any (\ms -> mvId (mvOf ms) == "metronome") (SV.toList (monMoves m0) ++ SV.toList (monMoves m1) ++ SV.toList (monBaseMoves m0) ++ SV.toList (monBaseMoves m1))
               && any (\mv -> moveHasFlag FlMetronome (mvRule mv) && wanted mv) (V.toList (dxMoves dx)))
  | (m0, m1) <- zip (SV.toList (sMons (sideOf q b))) (SV.toList (sMons (sideOf q b')))
  , let slots = zip (SV.toList (monMoves m0)) (SV.toList (monMoves m1)) ]
  where
    mvOf ms = dxMoves dx V.! msMove ms
    -- (a slot that holds another move at the end than at the start was rewritten in the step: Mimic put a copy in it, or a faint or a switch-out gave the original back
    -- (pokemon.ts 1541), so its PP cannot be compared and it counts as used)
    slotMayBeUsed m0 ms ms' = msMove ms /= msMove ms' || slotUsedIn dx m0 ms ms'
    knownInBattle = or [wanted (mvOf ms) | sd <- [bP1 b, bP2 b], x <- SV.toList (sMons sd), ms <- SV.toList (monMoves x) ++ SV.toList (monBaseMoves x)]

-- | slice 10j, 10z. A foe of @p@ used Eerie Spell in the step (data/moves.ts 4464-4485: its secondary takes 3 PP from the slot of the target's last move).
eerieSpellRan :: Dex -> Battle -> Battle -> Player -> Bool
eerieSpellRan dx b b' p = usesMove dx b b' (other p) ((== "eeriespell") . mvId)

-- | slice 10z. The foe of @p@ used Instruct in the step (data/moves.ts 9668-9673), which makes @p@'s Pokemon use its last move a second time and nothing but a use of Instruct does.
instructedBy :: Dex -> Battle -> Battle -> Player -> Bool
instructedBy dx b b' p = usesMove dx b b' (other p) ((== "instruct") . mvId)

-- | What one decision step may do to a Stellar Pokemon's @stellarBoostedTypes@ (pokemon.ts 504 sets it in the constructor
-- and nothing ever clears or removes from it, so a switch or a faint keeps it): it never loses a type, and a Pokemon that
-- is on the bench before and after the step does not change it.
--
-- Switching (slice 6a): a step that ends at a switch request is in the middle of a turn (or at its end, before @endTurn@), so the
-- turn counter has not advanced; and a Pokemon that was flagged by a self-switch move (alive, 'SwitchMove') and whose side then
-- chose its replacement is benched afterwards with no queued action left, except a @runSwitch@ (@queue.cancelAction@ keeps those,
-- and none can be its own).
--
-- Forced switches (slice 6b): a side whose active Pokemon, after the step, is not the one its choice put there (the one it had, or the
-- target of its @switch@) was dragged out by a Roar, Whirlwind, Dragon Tail or Circle Throw, which no other effect does yet. The one it
-- had is then benched, without a flag or queued action (@queue.cancelAction@), and the one that replaced it was on the bench before the
-- step (or the one the side's own switch benched during it), unfainted and not active (@getRandomSwitchable@ lists only those).
--
-- Switch-out effects (slice 6c), for each Pokemon in the active slot before the step with HP: a Regenerator holder that chose to
-- switch and is benched afterwards has healed exactly a third of its max HP, up to the maximum (nothing hurts it between the
-- choice, which runs first, and the bench); a Natural Cure holder that is benched afterwards with HP, by any path (a choice, a pivot,
-- an item, a drag), has no status; a fainted Pokemon never regains HP. Eject Button and Red Card, in a step where no Pokemon in play
-- knows an item-removal move (Knock Off, Thief, Trick, Switcheroo): an Eject Button that is gone left its holder flagged and still
-- in the active slot (the step ends at the switch request the item made), or the holder fainted; a Red Card that is gone has
-- forced the attacker out, so the attacker is no longer active, in a step where no Pokemon in play knows a forcing move that
-- could bring it back.
-- Returns what the step went through.
checkStep :: Dex -> [Msg] -> Battle -> Battle -> (Maybe Choice, Maybe Choice) -> Either String Seen
checkStep dx msgs b b' cs = lockStepOk dx b b' >>= \lk -> mappend lk <$> checkStep9 dx msgs b b' cs

-- | slice 9d. What a step does to the locks (docs/handlers.md, 9d findings), for each Pokemon that is in play with HP both before the step and after it
-- (the same Pokemon: a faint or a switch ends its volatiles through 'clearVolatile', which is no concern here):
--
-- * a Pokemon that held @mustrecharge@ spent the turn recharging: no move slot lost PP, its last move is the one it had, the volatile is gone, and
--   its move result of the turn was @null@ (the move rotated into 'monMoveLastTurnResult' at the step's end), whatever the step's end is;
-- * a Pokemon that held @lockedmove@ or @twoturnmove@ at the start used its locked move without paying PP (no slot lost any, not even to a Pressure
--   foe: `sourceEffect` is the lock, which has no `pp`, battle-actions.ts 540-541);
-- * a Pokemon that held @twoturnmove@ at the start has neither it nor its move's volatile at a move request after the step: the second turn (or an
--   abort) removed it at the Residual.
--
-- The covers read what each of them saw.
-- | slice 10k, 10z. A Pokemon of either side used Spite in the step (or Sleep Talk or Copycat called it): it takes up to 4 PP from the slot of its target's last move
-- (data/moves.ts 17646-17660), whatever that Pokemon is doing, and a Magic Bounce holder sends it back at its user (abilities.ts 2441; Spite is `reflectable`).
spiteUsed :: Dex -> Battle -> Battle -> Bool
spiteUsed dx b b' = any (\q -> usesMove dx b b' q ((== "spite") . mvId)) [P1, P2]

lockStepOk :: Dex -> Battle -> Battle -> Either String Seen
lockStepOk dx b b' = mconcat <$> mapM one [P1, P2]
  where
    one p
      | sHasActive (sideOf p b) && sHasActive (sideOf p b') && activeOrig (sideOf p b) == activeOrig (sideOf p b'), m0 <- activeMon p b, m1 <- activeMon p b'
      , monHp m0 > 0, monHp m1 > 0, monActive m1 = do
          let holds m c = any (\(Volatile i _) -> i == fromEnum c) (SV.toList (monVolatiles m))
              -- (slice 10z: a slot's PP changed for another reason than a use: it went up. Only a Leppa Berry does that, items.ts 3370-3388, and a foe's Unnerve holder that leaves
              -- in the step lets its Update eat the berry that the last turn's use of the slot took to 0; and a foe's Fling of its Leppa Berry makes the Pokemon eat it, items.ts fling, 3370-3388)
              ppSpent = or [msPP ms' < msPP ms || (msPP ms' > msPP ms && not (leppaMayEat dx m0 || any (leppaMayEat dx) (SV.toList (sMons (sideOf (other p) b))))) | (ms, ms') <- zip (SV.toList (monMoves m0)) (SV.toList (monMoves m1))]
              -- (slice 10j: a foe's Eerie Spell takes 3 PP from the slot of the Pokemon's last move, data/moves.ts 4481, whatever the Pokemon is doing)
              eerieOn = eerieSpellRan dx b b' p
              who = show p ++ ": "
              moveRequest = case request b' of Awaiting MoveRequest _ _ -> True; _ -> False
              -- (a step that starts at a switch request is the rest of a turn: the lock was made in it, and its turn comes at the next move request)
              startsTurn = case request b of Awaiting MoveRequest _ _ -> True; _ -> False
              -- (a foe in the middle of a Petal Dance runs it through `runMove` again each turn, and a lock costs no PP, so no slot of the foe shows the use: its `lockedmove` names it)
              foeLockedDance = sHasActive (sideOf (other p) b) && or [moveHasFlag FlDance (mvRule (dxMoves dx V.! esB st)) | Volatile vi st <- SV.toList (monVolatiles (activeMon (other p) b)), vi == fromEnum CLockedMove, esB st >= 0]
              ran c = startsTurn && holds m0 c
          if ran CMustRecharge
            then do
              -- (slice 10k: or the foe's Spite took PP from the slot of its last move: 'spiteUsed')
              if (not ppSpent || eerieOn || spiteUsed dx b b') && monLastMove m0 == monLastMove m1 then Right () else Left (who ++ "a recharging Pokemon spent PP or changed its last move")
              if holds m1 CMustRecharge && moveRequest then Left (who ++ "a recharging Pokemon still holds mustrecharge at a move request") else Right ()
              -- (a Magic Bounce holder's bounce of a foe's move is its own `useMove`, which rewrites its `moveThisTurnResult` after the recharge
              -- wrote null: battle-actions.ts 434-438, the base's Magic Bounce property)
              let bouncer = any (\m -> abilityId dx (monAbility m) == "magicbounce") [m0, m1]
                  -- (slice 10z: a Dancer holder that recharges runs a dance move of the foe's through `runMove` first (battle-actions.ts 374-401), a use that writes its own
                  -- `moveThisTurnResult` (the mustrecharge `BeforeMove` stops it with null, `useMove` writes the rest) before the recharge action does)
                  dancing = any (\m -> abilityId dx (monAbility m) == "dancer") [m0, m1] && (usesMove dx b b' (other p) (moveHasFlag FlDance . mvRule) || foeLockedDance)
              if moveRequest && not bouncer && not dancing && monMoveLastTurnResult m1 /= MoveNull then Left (who ++ "the recharge turn's result is not null (the Pokemon's moves and ability, the foe's, the result: " ++ show ([mvId (dxMoves dx V.! msMove ms) | ms <- SV.toList (monMoves m0)], abilityId dx (monAbility m0), [mvId (dxMoves dx V.! msMove ms) | ms <- SV.toList (monMoves (activeMon (other p) b))], abilityId dx (monAbility (activeMon (other p) b)), monMoveLastTurnResult m1) ++ ")") else Right ()
            else Right ()
          -- (slice 10x: Instruct makes the locked Pokemon move twice in a turn, and a lock's last turn ends after its first use (lockedmove.onAfterMove, data/conditions.ts 274-276: `duration === 1`
          -- removes the volatile), so the second use is an ordinary one that costs PP)
          let instructed = instructedBy dx b b' p
          -- (slice 10z: a Dancer holder in the middle of a two-turn move that copies a foe's dance move runs it through `runMove` first, whose BeforeMove can fail (a confusion self-hit,
          -- full paralysis, an attraction, battle-actions.ts 311-318); the failed one runs MoveAborted, which removes `twoturnmove` (data/conditions.ts 320-322), and the
          -- Pokemon's own move in the turn is then a fresh first turn that costs PP and charges again)
          -- (a copied dance move also runs the holder's AfterMove, where a lock on its last turn ends (`lockedmove.onAfterMove`, data/conditions.ts 270-274: duration 1): the holder's own
          -- Outrage in the turn is then a fresh first use, which costs PP and locks again)
          let dancerAborted = abilityId dx (monAbility m0) == "dancer" && (usesMove dx b b' (other p) (moveHasFlag FlDance . mvRule) || foeLockedDance)
          if (ran CLockedMove || ran CTwoTurnMove) && ppSpent && not (spiteUsed dx b b') && not eerieOn && not instructed && not dancerAborted then Left (who ++ "a locked move cost PP: " ++ show ([(mvId (dxMoves dx V.! msMove ms), msPP ms, msPP ms') | (ms, ms') <- zip (SV.toList (monMoves m0)) (SV.toList (monMoves m1))], [mvId (dxMoves dx V.! msMove ms) | ms <- SV.toList (monMoves (activeMon (other p) b))], [abilityId dx (monAbility x) | x <- [m0, m1, activeMon (other p) b]], [condName (toEnum vi) | Volatile vi _ <- SV.toList (monVolatiles m0)], [condName (toEnum vi) | Volatile vi _ <- SV.toList (monVolatiles m1)], [mvId (dxMoves dx V.! msMove ms) | ms <- SV.toList (monBaseMoves m0)])) else Right ()
          if ran CTwoTurnMove && moveRequest && not dancerAborted && (holds m1 CTwoTurnMove || any (holds m1) ([CMeteorBeam, CSolarBeam, CSolarBlade, CPhantomForce] ++ [CFly, CBounce, CDig, CDive, CFreezeShock, CIceBurn, CElectroShot] {- slice 10f -} ++ [CShadowForce, CSkyAttack] {- slice 10k -}))
            then Left (who ++ "a charging Pokemon still holds twoturnmove or its move's volatile at a move request after its second turn") else Right ()
          pure mempty
            { seenRechargeRan = fromEnum (ran CMustRecharge)
            , seenChargeRan = fromEnum (ran CTwoTurnMove)
            , seenLockedRan = fromEnum (ran CLockedMove)
            }
      | otherwise = Right mempty

-- | The rest of 'checkStep'.
checkStep9 :: Dex -> [Msg] -> Battle -> Battle -> (Maybe Choice, Maybe Choice) -> Either String Seen
checkStep9 dx msgs b b' (c1, c2) = (mappend (stallSeen <> seen8d <> pressureSeen <> seen9b <> seen9c <> seen9f <> seen9g <> seen9h <> seen9i <> seen10a <> seen10e <> seen10f <> seen10h <> seen10k <> seen10x) <$>) $ pressureOk >> boomOk >> metronomeOk >> sleepOk9b >> reviveOk >> slotStep >>= \slotSeen -> fmap (<> slotSeen) $ mapM_ one [(p, i) | (p, side) <- [(P1, bP1), (P2, bP2)], i <- [0 .. SV.length (sMons (side b)) - 1]] >> turnOk >> itemsNeverCreated >> (((,) <$> drag (P1, c1) <*> drag (P2, c2)) >>= \ds -> pivotsOk ds >> switchOuts >>= \so -> pure (so <> mempty {seenDrags = length (filter id [fst ds, snd ds]), seenEncore = volatileAtRequest CEncore, seenTaunt = volatileAtRequest CTaunt, seenLocked = length lockedNow, seenLockStruggle = length (filter (mustStruggle b) lockedNow), seenMultiDisable = multiDisabled dx b', seenLockedMove = volatileAtRequest CLockedMove, seenRecharge = volatileAtRequest CMustRecharge, seenCharge = volatileAtRequest CTwoTurnMove} <> suppressionSeen))
  where
    -- slice 10g. The Metronome volatile (items.ts, the item's condition): a holder in play with HP has it from its switch-in (the item's onStart, which Klutz and Magic Room do not
    -- gate: `eventid !== 'Start'`) or from the moment it was given the item, and loses it only when its onTryMove finds `!pokemon.hasItem('metronome')`, which an ignored item
    -- (Klutz, Magic Room, Embargo) makes true. So a holder that lacks it after a step lacked it before the step too (the volatile does not come back until the next switch-in or
    -- set), or the item was ignored before or after the step (the removal happens inside it; a Magic Room that ends in the step was up before it).
    metronomeOk = mapM_ metOne [Actor p i | p <- [P1, P2], i <- [0 .. SV.length (sMons (sideOf p b')) - 1]]
    metOne a = do
      let m0 = monOf b a
          m1 = monOf b' a
          live m = monActive m && monHp m > 0 && holdsRaw dx "metronome" m
          has m = any (\(Volatile i _) -> i == fromEnum CMetronome) (SV.toList (monVolatiles m))
          lackedBefore = live m0 && not (has m0)
      -- (and not once the battle has ended: a replacement that a hazard knocks out at the same SwitchIn event ends it, and `fieldEvent` then runs no later handler (battle.ts, `if (this.ended)
      -- return` after `resolveFaints`), so the other side's replacement, with a Metronome item and 1 HP, is in play without the Start that adds the volatile: slice 9j)
      let ended = case request b' of Finished _ -> True; _ -> False
      -- (slice 10z: a Magic Room that one side puts up and the other side's use takes down again inside the step ignores the item in between (items.ts metronome `onTryMove`, `hasItem`
      -- asks `ignoringItem`, pokemon.ts 2065): the holder's move that runs while the room is up removes the volatile, and neither end of the step shows the room)
      let roundTrip = and [usesMove dx b b' q ((== "magicroom") . mvId) | q <- [P1, P2]]
      if live m1 && not (has m1) && not lackedBefore && not (ignoringItem dx b m0 || ignoringItem dx b' m1) && not ended && not roundTrip
        then Left (show a ++ ": a Metronome holder in play lost or never got its volatile with its item not ignored") else Right ()
    -- slice 9e. Slot conditions across a step (side.slotConditions[0], collected through the Pokemon in the slot, battle.ts 1152-1168). A Healing Wish or
    -- Lunar Dance goes only where a Pokemon switches in (its onSwitchIn runs its onSwap), so the Pokemon in the slot is another one after the step, unless a
    -- drag later in the step brought the first back (a forcing move or a Red Card in play); a Wish or a Future Sight goes only at a Residual, so the turn
    -- counter went up across the step (or the step ended before endTurn, at a switch request or the end of the battle). What the step went through is counted for the playouts' coverage statements.
    slotName i = maybe "" cnId (dxFieldConds dx V.!? i)
    slotIds bb p = [slotName i | CondEntry i _ <- SV.toList (sSlotConds (sideOf p bb))]
    occupant bb p = if sHasActive (sideOf p bb) then Just (activeActor p bb) else Nothing
    -- (slice 10e, found by the long tier: a Red Card that went off in the step, whose holder came in during it, as a pivot's or a switch's replacement, is no Pokemon active at
    -- the start. Its drag of a Future Sight's user, which is also a switch-in, can put the Pokemon that was there before back into the slot. The item is gone at the end)
    -- (slice 10i: and a Red Card holder that came in during the step, a replacement a Future Sight then hit: its drag takes the foe out and can bring it back, items.ts redcard
    -- @onAfterMoveSecondary@; the holder is on the bench at the step's start, so 'inPlay' misses it)
    mayDragBack = forcing || any (itemIs "redcard") inPlay || or [itemIs "redcard" m0 && monItem m1 == noItem | p <- [P1, P2], (m0, m1) <- pairs p]
      || or [itemIs "redcard" m0 | q <- [P1, P2], (m0, m1) <- zip (SV.toList (sMons (sideOf q b))) (SV.toList (sMons (sideOf q b'))), monActive m1 || monActive m0]
    slotStep = mconcat <$> mapM slotSide [P1, P2]
    slotSide p = do
      let before = slotIds b p
          after = slotIds b' p
          gone = [n | n <- before, n `notElem` after]
          new = [n | n <- after, n `notElem` before]
          swapped = occupant b p /= occupant b' p
          -- (a Residual that ends in a switch request, or in the end of the battle, stops before endTurn: the turn counter has not advanced yet)
          turned = bTurn b' /= bTurn b || (case request b' of Awaiting MoveRequest _ _ -> False; _ -> True)
          who = show p ++ " slot condition "
          occ0 = fmap (monOf b) (occupant b p)
          occ1 = fmap (monOf b') (occupant b' p)
          futureSource bb = case [st | CondEntry i st <- SV.toList (sSlotConds (sideOf p bb)), slotName i == "futuremove"] of
            st : _ -> Just (Actor (if esB st `rem` 16 >= 8 then P2 else P1) (esB st `rem` 8)) -- (slice 10j: +16 is Doom Desire's)
            [] -> Nothing
      mapM_ (\n ->
        if n `elem` ["healingwish", "lunardance"] && not swapped && not mayDragBack
          then Left (who ++ show n ++ " went while the Pokemon in the slot stayed")
          else if n `elem` ["wish", "futuremove"] && not turned
            then Left (who ++ show n ++ " went in a step that did not end the turn")
            else Right ()) gone
      pure mempty
        { seenSlotSet = length new
        , seenWishLanded = fromEnum ("wish" `elem` gone && maybe False (\(m0, m1) -> monActive m1 && monHp m0 > 0 && monHp m1 > monHp m0) ((,) <$> occ0 <*> occ1))
        , seenSlotWaited = length [() | n <- after, n `elem` before, n `elem` ["healingwish", "lunardance"], swapped]
        , seenSlotUsed = length [() | n <- gone, n `elem` ["healingwish", "lunardance"]]
        , seenFutureHit = length [() | "futuremove" <- gone]
        , seenFutureFromFainted = fromEnum ("futuremove" `elem` gone && maybe False (monFainted . monOf b) (futureSource b))
        , seenFutureEmptySlot = fromEnum ("futuremove" `elem` after && maybe False monFainted occ1)
        }
    -- slice 9f: the step ended at a move request (the turn is over) with a Pokemon in play whose last move was one of the names and whose result this turn
    -- was true: `moveLastTurnResult` is the turn's `moveThisTurnResult` after the turn's `endTurn`, undefined for a Pokemon that did not move
    seen9f =
      let usedOk names = case request b' of
            Awaiting MoveRequest _ _ ->
              length [ () | p <- [P1, P2], sHasActive (sideOf p b'), let m = activeMon p b'
                          , monLastMove m >= 0, mvId (dxMoves dx V.! monLastMove m) `elem` names, monMoveLastTurnResult m == MoveTrue ]
            _ -> 0
       in mempty
            { seenCounterOk = usedOk ["counter", "mirrorcoat"]
            , seenEndeavorOk = usedOk ["endeavor"]
            , seenMultiAccOk = usedOk ["tripleaxel", "populationbomb"]
            , seenPowerOk = usedOk ["payback", "temperflare", "stompingtantrum", "avalanche", "eruption", "electroball", "beatup"]
            }
    -- slice 9g. The moves a Pokemon of the active slot used in the step: the slots whose PP dropped (a use costs 1 PP, or 2 under Pressure, and nothing else
    -- takes PP: 'pressureOk' checks it). `selfdestruct: 'always'` (battle-actions.ts 568) faints the user before the hit steps, hit or miss, whatever the
    -- target does: a user of Explosion, Misty Explosion or Self-Destruct has fainted when the step ends.
    usedNowP = [ (p, m1, [dxMoves dx V.! msMove ms | (ms, ms') <- zip (SV.toList (monMoves m0)) (SV.toList (monMoves m1)), msPP ms' < msPP ms])
              -- (slice 10x: a Pokemon whose slots a Transform replaced, or a revert gave back, has slots that are not the ones it began the step with)
              | p <- [P1, P2], (m0, m1) <- zip (SV.toList (sMons (sideOf p b))) (SV.toList (sMons (sideOf p b'))), monActive m0, slotsKept dx m0 m1 ]
    usedNow = [(m1, mvs) | (_, m1, mvs) <- usedNowP]
    boomMove mv = mrSelfDestruct (mvRule mv) == SelfDestructAlways
    -- slice 10d: a Damp holder in play (and not suppressed) stops these moves at TryMove, before the user faints (data/abilities.ts 811-818:
    -- `onAnyTryMove`, `effect.id` explosion, mindblown, mistyexplosion or selfdestruct -> false, with `cant|holder|ability: Damp|Explosion|[of] user`). The step runs
    -- under the log, so the stop is shown by that line, not guessed from who is in play at the start or the end of the step (a Damp holder dragged in after the move
    -- and fainted by a hazard, or one in play at the end that came in after the user's move, did not stop it). Mold Breaker, Neutralizing Gas and the rest that
    -- keep Damp from acting leave no line, and the user faints.
    dampStops p = or [idPlayer i == p | MCant _ es ts <- msgs, any isDamp es, TOf i <- ts]
    isDamp e = case e of
      Full (EAbility a) -> abilityId dx a == "damp"
      _ -> False
    boomOk = case [(abilityId dx (monAbility m1), monHp m1, [mvId mv | mv <- mvs]) | (p, m1, mvs) <- usedNowP, any boomMove mvs, not (monFainted m1), not (dampStops p)] of
      [] -> Right ()
      offenders -> Left ("a user of Explosion, Misty Explosion or Self-Destruct had not fainted at the end of the step, and no Damp line says it was stopped: " ++ show offenders ++ " (in play at the start: " ++ show [(abilityId dx (monAbility x), monHp x, monStatus x) | p' <- [P1, P2], x <- SV.toList (sMons (sideOf p' b)), monActive x] ++ ")")
    usedNamed names = length [() | (_, mvs) <- usedNow, any ((`elem` names) . mvId) mvs]
    seen9g = mempty
      { seenBoom = length [() | (_, mvs) <- usedNow, any boomMove mvs]
      , seenSelfCost = usedNamed ["bellydrum", "clangoroussoul"]
      , seenCrashMove = usedNamed ["highjumpkick", "supercellslam", "steelbeam"]
      , seenHammerOff = length
          [ ()
          | Awaiting MoveRequest _ _ <- [request b'], p <- [P1, P2], sHasActive (sideOf p b'), let m = activeMon p b', not (monFainted m)
          , any (\ms -> mrCantUseTwice (mvRule (dxMoves dx V.! msMove ms)) && monLastMove m == msMove ms && msDisabled ms) (SV.toList (monMoves m)) ]
      }
    -- slice 10k: the moves of the phase that a Pokemon of the active slot used in the step
    seen10k = mempty
      { seenTenKSleep = usedNamed ["spore", "sleeppowder", "sing", "hypnosis"]
      , seenTenKStage = usedNamed ["powerswap", "psychup", "topsyturvy"]
      , seenTenKStock = usedNamed ["spitup", "swallow"]
      , seenTenKCharge = usedNamed ["shadowforce", "skyattack"]
      , seenTenKAny = usedNamed tenKMoves
      }
    -- slice 8f: what the step went through in suppression and reflection
    suppressionSeen =
      let gasHolders bb = [Actor p (activeOrig (sideOf p bb)) | p <- [P1, P2], sHasActive (sideOf p bb), let m = activeMon p bb, not (monFainted m), abilityId dx (monAbility m) == "neutralizinggas"]
          unfaintedPair bb = and [sHasActive (sideOf p bb) && not (monFainted (activeMon p bb)) | p <- [P1, P2]]
          bounceTried p = case (chose p, chose (otherP p)) of
            (Just (Move j), foeChoice) | not (isSwitch foeChoice), unfaintedPair b ->
              let um = activeMon p b
                  reflect = case monMoves um SV.!? (j - 1) of
                    Just ms -> let mv = dxMoves dx V.! msMove ms in mvStatus mv && mrReflectable (mvRule mv)
                    Nothing -> False
               in reflect && abilityId dx (monAbility um) /= "moldbreaker" && hasAbilityByName dx b (activeActor (otherP p) b) "magicbounce"
            _ -> False
          breaker p = case chose p of
            Just (Move _) | unfaintedPair b ->
              let foeA = activeActor (otherP p) b
                  breakable = maybe False cnBreakable (dxAbilities dx V.!? monAbility (monOf b foeA))
               in abilityId dx (monAbility (activeMon p b)) == "moldbreaker" && hasAbilityByName dx b (activeActor p b) "moldbreaker" && breakable && hasAbilityByName dx b foeA (abilityId dx (monAbility (monOf b foeA)))
            _ -> False
       in mempty
            { seenGasOn = fromEnum (not (null (gasHolders b')) && unfaintedPair b')
            , seenGasLeft = length [() | a <- gasHolders b, not (monActive (monOf b' a))]
            , seenBounceTried = length (filter bounceTried [P1, P2])
            , seenBreaker = length (filter breaker [P1, P2])
            }
    -- slice 9b: sleep, confusion and attraction across one step, for each Pokemon in play before and after it. While it stays asleep its counter never goes
    -- up (only the BeforeMove of its own move changes it, by a decrement; Rest fails against a sleeper), and it loses PP in no slot but Sleep Talk's (every
    -- other move is stopped before PP is deducted; the move Sleep Talk calls takes none, and a Pressure foe's extra PP comes off Sleep Talk's slot,
    -- battle-actions.ts 336-352, 540-551). A confusion that stays goes down by at most one.
    sleepOk9b = mapM_ asleepStep [(p, i) | p <- [P1, P2], i <- [0 .. SV.length (sMons (sideOf p b)) - 1]]
    asleepStep (p, i) = case (sMons (sideOf p b) SV.!? i, sMons (sideOf p b') SV.!? i) of
      (Just m0, Just m1) | monActive m0 && monActive m1 && not (monFainted m0) && not (monFainted m1) -> do
        let who = show p ++ " member " ++ show i ++ ": "
            -- (slice 10k: Snore is `sleepUsable` too, data/moves.ts 17156, so a sleeper goes on with it: conditions.ts slp onBeforeMove, `move.sleepUsable`)
            sleepTalkSlots = [j | (j, ms) <- zip [0 :: Int ..] (SV.toList (monMoves m0)), let mvd = dxMoves dx V.! msMove ms, mvId mvd == "sleeptalk" || mrSleepUsable (mvRule mvd)]
            -- (slice 10x: a Transform, or its revert, replaces the slots: none of them is a slot that lost PP)
            lost = [j | slotsKept dx m0 m1, (j, ms, ms') <- zip3 [0 :: Int ..] (SV.toList (monMoves m0)) (SV.toList (monMoves m1)), msPP ms' < msPP ms]
        -- (a sleeper whose counter reaches 0 wakes in its BeforeMove and then goes on with its move: a Rest puts it to sleep again with a new counter,
        -- and the PP of Rest's slot is the one that went down; so a side that chose Rest is left out)
        let chosenSlot = case chose p of
              Just (Move j) -> Just (j - 1)
              Just (MoveTera j) -> Just (j - 1)
              _ -> Nothing
            usedRest = case chosenSlot >>= \j -> monMoves m0 SV.!? j of
              Just ms -> mvId (dxMoves dx V.! msMove ms) == "rest"
              Nothing -> False
        -- (slice 9j: a Rest that runs in a step where its user has no choice of its own, the second half of a turn that a pivot or a faint split, also leaves a fresh
        -- state: time and startTime both 3 (rest.onHit, moves.ts 14988-14994), the sleep that woke at that move's BeforeMove being a new one)
        let freshRest = esA (monStatusState m1) == 3 && esB (monStatusState m1) == 3 && esOrder (monStatusState m1) /= esOrder (monStatusState m0)
        -- (slice 10d: an Effect Spore holder in play puts a sleeper that woke at its BeforeMove and then made a contact move to sleep again (abilities.ts 1161-1175:
        -- `source.trySetStatus('slp', target)` after the move's hit), a new state with time and startTime equal (conditions.ts 52-69, slp.onStart))
        let freshSpore = esA (monStatusState m1) == esB (monStatusState m1) && esOrder (monStatusState m1) /= esOrder (monStatusState m0)
              && or [abilityId dx (monAbility x) == "effectspore" | bb <- [b, b'], p' <- [P1, P2], x <- SV.toList (sMons (sideOf p' bb)), monActive x || monFainted x {- slice 10z: a holder that the contact hit knocked out still answers it: DamagingHit runs for a fainted target, abilities.ts 1161 -}]
        -- (slice 10j: a sleeper whose counter reached 0 woke at its BeforeMove, and a foe's Hypnosis, Dark Void or Dire Claw, which run later in the step, put it to sleep again:
        -- a new state, `time` equal to `startTime` (conditions.ts 52-69), which only a Pokemon whose foe knows one of those moves can have. Slice 10i: and a foe's Relic Song
        -- (moves.ts 14939, `secondary: {chance: 10, status: 'slp'}`) does the same)
        -- (slice 10j: or its own Hypnosis or Dark Void, sent back by a Magic Bounce holder on the foe's team: abilities.ts 2440-2460)
        let knowsSleep names sd = or [mvId (dxMoves dx V.! msMove ms) `elem` names | x <- SV.toList (sMons sd), ms <- SV.toList (monMoves x) ++ SV.toList (monBaseMoves x)] {- slice 10z: a transformed Pokemon still knew its own moves -}
            bounceOn sd = any (\x -> any (\f -> abilityId dx (f x) == "magicbounce") [monAbility, monSetAbility, monBaseAbility]) (SV.toList (sMons sd))
            freshSleep = esA (monStatusState m1) == esB (monStatusState m1) && esOrder (monStatusState m1) /= esOrder (monStatusState m0)
              && (knowsSleep ["hypnosis", "darkvoid", "direclaw", "relicsong"] (sideOf (otherP p) b) || (knowsSleep ["hypnosis", "darkvoid"] (sideOf p b) && bounceOn (sideOf (otherP p) b)))
        -- (slice 10k: the sleeper wakes at its own BeforeMove (conditions.ts slp onBeforeMove, `pokemon.cureStatus()`) and a later sleep move of the foe, which knows one
        -- (a rule with the status `slp`: Spore, Sleep Powder, Sing, Hypnosis, data/moves.ts 17755, 16855, 16509), puts it to sleep again in the same step: a new status state
        -- (a new effect order) with its own `random(2, 5)` start time, conditions.ts slp onStart)
        -- (a Pokemon of either side that used a move it knows with the status: the foe's, even a foe that switched in first, or the sleeper's own, a Magic Bounce holder's reflection)
        let sleepRule mvd = EStatus Slp `elem` mrOnHit (mvRule mvd)
            foeSleepMove = usedBy (otherP p) sleepRule || usedBy p sleepRule
            reslept = foeSleepMove && esOrder (monStatusState m1) /= esOrder (monStatusState m0)
        if monStatus m0 == StatusSlp && monStatus m1 == StatusSlp && not usedRest && not freshRest && not freshSpore && not freshSleep && not reslept && not (instructAgainst p {- slice 10x: an instructed Rest or Sleep Talk is a use the choice does not show -})
          then do
            if esA (monStatusState m1) > esA (monStatusState m0) || esA (monStatusState m1) < esA (monStatusState m0) - (if instructAgainst p then 4 else 2) {- slice 10x: Instruct makes its target move twice -} || esB (monStatusState m1) /= esB (monStatusState m0)
              then Left (who ++ "the sleep counter went up or down by more than a turn's step (Early Bird's two), or its start time changed, while it stayed asleep: " ++ show (monStatusState m0, monStatusState m1, chose p, itemId dx (monItem m0), itemId dx (monLastItem m1), abilityId dx (monAbility m0), [mvId (dxMoves dx V.! msMove ms) | ms <- SV.toList (monMoves m0)])
                ++ " the foe's members (ability, item, moves): " ++ show [(abilityId dx (monAbility x), itemId dx (monItem x), [mvId (dxMoves dx V.! msMove ms) | ms <- SV.toList (monMoves x)]) | x <- SV.toList (sMons (sideOf (otherP p) b))]) else Right ()
            -- (slice 10j: a foe's Eerie Spell takes 3 PP from the slot of the sleeper's last move, moves.ts 4481)
            -- (slice 10z: a sleeper that left and came back in the step (a drag after its switch-out) has its slots given back, `moveSlots = baseMoveSlots` (pokemon.ts 1541): a slot that Mimic
            -- had replaced is the original one again, with that move's PP, so the slots are not the same ones to compare)
            let slotsReplaced = map msMove (SV.toList (monMoves m0)) /= map msMove (SV.toList (monMoves m1))
            if all (`elem` sleepTalkSlots) lost || eerieHit p || spiteBy p || slotsReplaced then Right () else Left (who ++ "a sleeper lost PP in a slot that is not Sleep Talk's: " ++ show lost)
            -- (slice 10k: and the foe's Spite takes 4 PP from the slot of the sleeper's last move, data/moves.ts 17646-17660; 'spiteBy')
          else Right ()
        let conf m = [esA st | Volatile k st <- SV.toList (monVolatiles m), k == fromEnum CConfusion]
            addsConfusion mvd = EConfuse `elem` mrOnHit (mvRule mvd) || any (elem EConfuse . secTarget) (mrSecondaries (mvRule mvd))
            confusedAgain = usedBy (otherP p) addsConfusion || usedBy p addsConfusion
        -- (a confusion that ends at its holder's BeforeMove can be added again by a later hit in the same step, with a new counter, so only the
        -- other bound holds: it goes down by at most one in a step, as its holder moves at most once)
        case (conf m0, conf m1) of
          -- (slice 10k: confusion that a Lum or Persim Berry cured, or a switch-out, can be put on again by a foe's confusion move later in the step, with a fresh
          -- `random(2, 6)` counter (conditions.ts confusion onStart; battle-actions.ts 1294): Trick brings the berry in and Confuse Ray lands after it. So the bound is
          -- for a step where no Pokemon of either side used a move that adds confusion (a move's `volatileStatus`, or a secondary's), a Magic Bounce holder's
          -- reflection included)
          -- (slice 10z: a Dancer holder moves a second time when the foe uses a dance move that did something (battle-actions.ts 374-401: `runMove` with `externalMove`, which runs
          -- `BeforeMove`, so the confusion counter ticks again), and Metronome's called dance move counts as one: 'usedBy')
          (k0 : _, k1 : _) | k1 < k0 - (1 + fromEnum (instructAgainst p) + fromEnum (abilityId dx (monAbility m0) == "dancer" && usedBy (otherP p) (moveHasFlag FlDance . mvRule)))
                           {- slice 10x: Instruct makes its target move twice -}, not confusedAgain -> Left (who ++ "the confusion counter went down by more than one")
          _ -> Right ()
      _ -> Right ()
    seen9b = mempty
      { seenAsleep = length [() | p <- [P1, P2], m <- inPlayAfter p, monStatus m == StatusSlp]
      , seenWoke = length [() | p <- [P1, P2], (m0, m1) <- pairs p, monActive m0, monActive m1, monStatus m0 == StatusSlp, monStatus m1 == StatusNone, not (monFainted m1)]
      , seenSleepTalk = length [() | p <- [P1, P2], Just (Move j) <- [chose p], sHasActive (sideOf p b), let m = activeMon p b, monStatus m == StatusSlp
                                  , Just ms <- [monMoves m SV.!? (j - 1)], mvId (dxMoves dx V.! msMove ms) == "sleeptalk"]
      , seenConfused = length [() | p <- [P1, P2], m <- inPlayAfter p, any (\(Volatile k _) -> k == fromEnum CConfusion) (SV.toList (monVolatiles m))]
      , seenConfusionEnded = length [() | p <- [P1, P2], (m0, m1) <- pairs p, monActive m0, monActive m1, not (monFainted m1), hasVol CConfusion m0, not (hasVol CConfusion m1)]
      , seenAttracted = length [() | p <- [P1, P2], m <- inPlayAfter p, hasVol CAttract m]
      }
    inPlayAfter p = [activeMon p b' | sHasActive (sideOf p b'), not (monFainted (activeMon p b'))]
    hasVol c m = any (\(Volatile k _) -> k == fromEnum c) (SV.toList (monVolatiles m))
    -- slice 10f: what the step went through with the moves of the phase (Gravity up, a semi-invulnerable turn, Aqua Ring or Ingrain, Disable, Lock-On, Glaive Rush, an OHKO
    -- move chosen), read from the state after it and the choices
    seen10f = mempty
      { seenGravityUp = fromEnum (dxGravity dx >= 0 && any (\(CondEntry gi _) -> gi == dxGravity dx) (SV.toList (fPseudo (bField b'))))
      , seenSemiHeld = sum (map heldAfter [CFly, CBounce, CDig, CDive])
      , seenRingHeld = heldAfter CAquaRing + heldAfter CIngrain
      , seenDisableHeld = heldAfter CDisable
      , seenLockOnHeld = heldAfter CLockOn
      , seenGlaiveHeld = heldAfter CGlaiveRush
      , seenOhkoChosen = length [() | (p, Just ch) <- [(P1, c1), (P2, c2)], ohkoChoice p ch]
      }
    ohkoChoice p ch = case ch of
      Move i -> isOhko p i
      MoveTera i -> isOhko p i
      _ -> False
    isOhko p i = sHasActive (sideOf p b) && (case monMoves (activeMon p b) SV.!? (i - 1) of
      Just ms -> mrOhko (mvRule (dxMoves dx V.! msMove ms)) /= NoOhko
      Nothing -> False)
    -- slice 9c: the volatiles of the volatile moves held by a Pokemon in play after the step, a trapped Pokemon at a move request, and Destiny Bond taking the foe's Pokemon
    -- down in the step it fainted
    seen9c = mempty
      { seenHealBlock = heldAfter CHealBlock
      , seenLeechSeed = heldAfter CLeechSeed
      , seenBound = heldAfter CPartiallyTrapped
      , seenStockpile = heldAfter CStockpile
      , seenRisen = heldAfter CMagnetRise
      , seenSmacked = heldAfter CSmackDown
      , seenTrappedAtRequest = case request b' of
          Awaiting MoveRequest _ _ -> length [() | p <- [P1, P2], sHasActive (sideOf p b'), let m = activeMon p b', monTrapped m, not (hardLocked m)]
          _ -> 0
      , seenDestinyFaint = length [() | p <- [P1, P2], (m0, m1) <- pairs p, monActive m0, monHp m0 > 0, hasVolatile CDestinyBond m0, monFainted m1, foeDown p]
      }
    heldAfter c = length [() | p <- [P1, P2], sHasActive (sideOf p b'), hasVolatile c (activeMon p b')]
    hasVolatile c m = any (\(Volatile i _) -> i == fromEnum c) (SV.toList (monVolatiles m))
    -- slice 9h: what the step did with berries, from the Pokemon of both sides before and after it ('Seen')
    allPairs = [(m0, m1) | p <- [P1, P2], (m0, m1) <- zip (SV.toList (sMons (sideOf p b))) (SV.toList (sMons (sideOf p b')))]
    itemId' m = if monItem m == noItem then "" else itemId dx (monItem m)
    isResist m = itemId' m `elem` resistBerryItems dx
    isBerry m = itemId' m `elem` filter (/= "quickclaw") (berryItems dx)
    ateIt m0 m1 = monItem m0 /= noItem && monItem m1 == noItem && monLastItem m1 == monItem m0 && monAteBerry m1
    seen9h = mempty
      { seenEaten = length [() | (m0, m1) <- allPairs, isBerry m0, ateIt m0 m1]
      , seenResistEaten = length [() | (m0, m1) <- allPairs, isResist m0, ateIt m0 m1]
      , seenCustapEaten = length [() | (m0, m1) <- allPairs, itemId' m0 == "custapberry", ateIt m0 m1]
      , seenRecycled = length [() | (m0, m1) <- allPairs, monItem m0 == noItem, monLastItem m0 /= noItem, monItem m1 == monLastItem m0, monLastItem m1 == noItem]
      , seenFedBerry = length [() | (m0, m1) <- allPairs, not (isBerry m0), not (monAteBerry m0), monAteBerry m1]
      , seenFlung = length [() | (m0, m1) <- allPairs, "fling" `elem` knownMoves m0, monItem m0 /= noItem, monItem m1 == noItem, monLastItem m1 == monItem m0]
      -- slice 10c
      , seenBerry10c = length [() | (m0, m1) <- allPairs, itemId' m0 `elem` berryItems10c dx, ateIt m0 m1]
      , seenGluttonyHalf = length [() | (m0, m1) <- allPairs, abilityId dx (monAbility m0) == "gluttony", itemId' m0 `elem` ["ganlonberry", "liechiberry", "petayaberry", "apicotberry", "starfberry", "lansatberry", "salacberry"]
                                      , ateIt m0 m1, monHp m1 * 4 > monMaxHp m1]
      , seenHarvest = length [() | (m0, m1) <- allPairs, abilityId dx (monAbility m0) == "harvest", monItem m0 == noItem, monItem m1 /= noItem, monItem m1 == monLastItem m0, monLastItem m1 == noItem]
      , seenCudChewAte = length [() | (m0, m1) <- allPairs, abilityId dx (monAbility m0) == "cudchew", esA (monAbilityState m0) >= 0, esA (monAbilityState m1) == -1, monAteBerry m1]
      }
    -- slice 7c: the step ended at a move request with an active Pokemon that has the volatile
    volatileAtRequest c = case request b' of
      Awaiting MoveRequest _ _ | or [fromEnum c `elem` [i | Volatile i _ <- SV.toList (monVolatiles (monOf b' (activeActor p b')))] | p <- [P1, P2], sHasActive (sideOf p b')] -> 1
      _ -> 0
    chose p = if p == P1 then c1 else c2
    -- slice 10x. The orig of the member that this step's revive choice names: the side's active Pokemon holds the revive flag at the request, and the choice is `switch N`
    reviveOf p = case chose p of
      Just (Switch k) | sHasActive (sideOf p b), monSwitchFlag (activeMon p b) == SwitchRevive -> sSlots (sideOf p b) U.!? (k - 1)
      _ -> Nothing
    -- slice 8e: Pressure. A move slot loses PP only by a use of its move (1), and a foe's Pressure adds 1 (battle-actions.ts 540-551): no
    -- slot loses more than 2 in a step (a Pokemon moves once; a second Pressure holder cannot exist in singles), none gains PP, and a slot
    -- that loses 2 has a Pressure holder on the other side. The Pokemon that used the move was in play at the start of the step (a switch-in
    -- or a drag during it has no queued move, and a switch request ends the step), and it used one move: only one of its slots lost PP.
    -- (slice 10c: a Leppa Berry eaten in the step restores 10 PP (20 with Ripen) to one slot, capped at the maximum (items.ts 3370-3388): a gain of 1 to 20. Only a Pokemon that held
    -- the berry at the start of the step, or whose foe side did (a member of it in play takes it with Bug Bite or Pluck, or gives it by Fling, or switches in with it during the step
    -- and is bitten), can gain: those gains are not drops)
    holdsLeppa m = monItem m /= noItem && itemId dx (monItem m) == "leppaberry"
    -- (a Cud Chew holder eats its remembered berry again two turns later, abilities.ts 742-766: the berry is in the ability state, not the item slot)
    chewsLeppa m0 = abilityId dx (monAbility m0) == "cudchew" && esA (monAbilityState m0) >= 0 && itemId dx (esA (monAbilityState m0)) == "leppaberry"
    -- (Recycle and Harvest hand the Pokemon its `lastItem` back, and the Update that follows may eat it)
    -- (slice 10z: a Pokemon with a Harvest, or a Recycle, in the step need not have an empty hand at its start: a Bug Bite or a Knock Off empties it first, and the Residual of Harvest
    -- (abilities.ts harvest onResidual: `!pokemon.item && isBerry(lastItem)`) gives the Leppa back, which the Update eats)
    recallsLeppa m0 = monLastItem m0 /= noItem && itemId dx (monLastItem m0) == "leppaberry"
    -- (slice 10z: a foe member with a Leppa Berry to get back counts too: its Recycle hands the berry back in the step and the Bug Bite or Pluck that follows eats it, items.ts 3370-3388)
    leppaGain p m0 d = d < 0 && d >= -20 && (holdsLeppa m0 || chewsLeppa m0 || recallsLeppa m0 || any (\x -> holdsLeppa x || recallsLeppa x) (SV.toList (sMons (sideOf (otherP p) b))))
    ppDrops = [ (p, msPP ms - msPP ms')
              | p <- [P1, P2]
              , (m0, m1) <- zip (SV.toList (sMons (sideOf p b))) (SV.toList (sMons (sideOf p b')))
              , (ms, ms') <- zip (SV.toList (monMoves m0)) (SV.toList (monMoves m1)), msMove ms == msMove ms'
              , slotsKept dx m0 m1 -- slice 10x: a Transform or its revert replaces the slots (pokemon.ts 1331-1346, 1536)
              , not (leppaGain p m0 (msPP ms - msPP ms')) ]
    -- (slice 10h: a slot whose move changed in the step is a rewritten one: Mimic and Sketch put the copied move, with its own PP (moves.ts mimic 11848, sketch 16557), in the slot,
    -- a switch-out puts a Mimic slot's original back (pokemon.ts clearVolatile 1541), and the Rusted Sword or Shield's battle-start forme change replaces Iron Head's slot with Behemoth Blade
    -- or Bash with the PP of its own move (conditions.ts 886-940, slice 10b). Its PP is compared with nothing: only the slots that kept their move are)
    ppDropsOfMon = [ (p, [msPP ms - msPP ms' | (ms, ms') <- zip (SV.toList (monMoves m0)) (SV.toList (monMoves m1)), msMove ms == msMove ms', msPP ms /= msPP ms', not (leppaGain p m0 (msPP ms - msPP ms'))], monActive m0)
                   | p <- [P1, P2], (m0, m1) <- zip (SV.toList (sMons (sideOf p b))) (SV.toList (sMons (sideOf p b'))), slotsKept dx m0 m1 ]
    -- (slice 9c: Skill Swap and Worry Seed move Pressure between the Pokemon during a step: DeductPP reads the foe's Pressure when the move is used (battle-actions.ts 543-546),
    -- after a faster Skill Swap (battle.ts 1325-1359) may have handed it over. So a holder at either end counts, and with a swap move known in play any holder anywhere at the start)
    foeHasPressure p = any (\m -> abilityIs "pressure" m) (SV.toList (sMons (sideOf (otherP p) b)))
      || any (\m -> abilityIs "pressure" m) (SV.toList (sMons (sideOf (otherP p) b')))
      || (swapMovesIn dx b && any (\q -> any (\m -> abilityIs "pressure" m) (SV.toList (sMons (sideOf q b)))) [P1, P2])
      -- slice 10x: a Transform or an Imposter makes its user hold the foe's Pressure for as long as it stays in play and transformed (it may have left again by the step's end)
      || (any (\x -> abilityId dx (monSetAbility x) == "imposter" || any (\ms -> mvId (dxMoves dx V.! msMove ms) == "transform") (SV.toList (monMoves x) ++ SV.toList (monBaseMoves x))) (concatMap (SV.toList . sMons) [bP1 b, bP2 b])
          && any (\x -> abilityId dx (monSetAbility x) == "pressure" || abilityIs "pressure" x) (concatMap (SV.toList . sMons) [bP1 b, bP2 b]))
    -- slice 9e: Lunar Dance restores the PP of every move of the Pokemon that switches into its slot (data/moves.ts 10586-10589), a Pokemon that was on the bench
    -- at the start of the step: so a side whose slot held one at the start may see PP rise on a bench member (slice 9j: or on a Pokemon that was active at the start, switched
    -- out and dragged back in by the same step's Dragon Tail, which the waiting condition then restores: moves.ts 10586-10589 runs for any switch-in to the slot)
    lunarWaiting p = any (\(CondEntry i _) -> maybe "" cnId (dxFieldConds dx V.!? i) == "lunardance") (SV.toList (sSlotConds (sideOf p b)))
    -- slice 10j. Eerie Spell (data/moves.ts 4473-4485): the secondary's `target.deductPP(move.id, 3)` takes 3 more PP from the slot of the target's last move, on top of the
    -- target's own use of a move (1) and a Pressure (1): up to 5 in one slot, and from two slots when the target had not moved yet (its last move is an earlier turn's, the move
    -- it then uses another slot). The exemption is the side whose foe's Eerie Spell lost PP in the step.
    eerieHit p = eerieSpellRan dx b b' p
    -- slice 10k. Spite (data/moves.ts 17646-17660): `target.deductPP(move.id, 4)` takes up to 4 PP from the slot of its target's last move, on top of that Pokemon's own use
    -- of a move in the step (1, or 2 under Pressure), and that slot need not be the one it uses in the step. So a side whose foe's active Pokemon knows Spite and lost PP in
    -- the step (it used a move: Spite, or one that called it, Sleep Talk's) may lose up to 6 PP in a slot, and in two slots. It covers that case only.
    -- ('usedBy q pred': a Pokemon of side q, in play or not at the start, used a move with @pred@ in the step, whatever way it came (its own slot, a Sleep Talk's or Copycat's call, a copy
    -- that a Transform made): 'usesMove'. A foe that came in mid-step through a pivot or a forced switch counts. Slice 10z: Copycat's call of a sleep or confusion move that another
    -- Pokemon used before it, which a Magic Bounce holder sends back at the copier, is a use that puts its user to sleep or confuses it, and it knows no such move itself)
    usedBy q predicate = usesMove dx b b' q predicate
    -- (Spite and the sleep moves are `reflectable`: a Magic Bounce holder sends one back at its user, whose own slot Spite then takes the PP from and whom the sleep move
    -- then puts to sleep, abilities.ts 2441 magicbounce onTryHit; so a user of the move on either side counts)
    spiteBy _ = spiteUsed dx b b'
    -- slice 10x, 10z. Instruct (data/moves.ts 9668-9673) makes its target use its last move a second time in the step, from the same slot (`deductPP`) and under the same
    -- Pressure. 'instructedBy': the foe used Instruct in the step (its slot lost PP, or a caller's did), so no Pokemon is instructed in a step where none was used.
    instructAgainst p = instructedBy dx b b' p
    -- slice 10z. The most PP the slots of side @p@ lose in a step, by cause (replacing slice 10x's blanket 12 for a battle with a Transform or an Imposter in it):
    --
    -- * its own uses of the slot: a Pokemon moves once in a step (a step ends at the next request, so a pivot's replacement has no queued move), twice when the foe used Instruct
    --   on it (above), each costing 1 and a Pressure holder on the foe's side 1 more (battle-actions.ts 540-551);
    -- * the foe's Eerie Spell (3 PP, moves.ts 4481) taking PP from the slot of the Pokemon's last move, once per use of it: the foe uses moves once, twice when @p@ used Instruct on it;
    -- * Spite (4 PP, moves.ts 17646-17660), once per use by the foe, and, where a Magic Bounce holder is in the battle (abilities.ts 2441: Spite is `reflectable`), each use by @p@ too:
    --   Copycat copies a Spite used a moment before, and its bounce lands on the copier's own last-move slot. So up to the uses of both sides.
    --   With both Eerie Spell and Spite in the step the two sums add (a loose bound for that case: they are the foe's moves, and @p@'s Spite is bounced).
    -- A Pokemon whose slots a Transform replaced or a revert gave back in the step is not compared (`slotsKept`), and the foe's use of its copied move is read from what it knew (`usesMove`).
    usesOf q = 1 + fromEnum (instructedBy dx b b' q) -- (the uses of side q's Pokemon: one, and one more when the foe used Instruct on it)
    bounceIn = or [abilityId dx (f x) == "magicbounce" | bb <- [b, b'], sd <- [bP1 bb, bP2 bb], x <- SV.toList (sMons sd), f <- [monAbility, monBaseAbility, monSetAbility]]
    spiteHits p = if bounceIn then usesOf p + usesOf (otherP p) else usesOf (otherP p)
    eerieTakes p = if eerieHit p then 3 * usesOf (otherP p) else 0
    spiteTakes p = if spiteBy p then 4 * spiteHits p else 0
    dropLimit p = usesOf p * (if foeHasPressure p then 2 else 1) + eerieTakes p + spiteTakes p
    -- (how many slots of one Pokemon can lose PP: one per use of its own (an instructed Pokemon that had not moved yet repeats its previous turn's move, from another slot than the one it then uses),
    -- and one per hit of the foe's Eerie Spell or of a Spite, which take it from the slot of its last move at the time)
    -- (slice 10z: a Pokemon that knows one move in two slots, which no legal team has (the validator refuses a repeated move) and no battle effect makes (Mimic and Sketch fail for a move the
    -- user knows, moves.ts mimic, sketch), loses its Pressure PP from the first slot of that move, not the one it used: `deductPP` finds the slot by id, `getMoveData`, pokemon.ts 711-719, 909-923)
    repeatedMove p = any (\x -> let ids = [msMove ms | ms <- SV.toList (monMoves x)] in length ids /= length (nub ids)) (SV.toList (sMons (sideOf p b)))
    slotLimit p = usesOf p + (if eerieHit p then usesOf (otherP p) else 0) + (if spiteBy p then spiteHits p else 0) + (if repeatedMove p && foeHasPressure p then usesOf p else 0)
    pressureOk = case [(p, d) | (p, d) <- ppDrops, (d < 0 && not (lunarWaiting p)) || d > dropLimit p] of
      [] -> case [p | (p, ds, wasActive) <- ppDropsOfMon, not (null ds), not (lunarWaiting p && (not wasActive || all (< 0) ds)), not wasActive || length ds > slotLimit p] of
        [] -> Right ()
        p : _ -> Left (show p ++ ": a Pokemon that was not in play at the start of the step, or that used one move, lost PP in more than one slot or at all: " ++ show [(q, ds, wasActive) | (q, ds, wasActive) <- ppDropsOfMon, not (null ds)]
          ++ " " ++ show [(q, [(mvId (dxMoves dx V.! msMove ms), msPP ms, msPP ms') | (ms, ms') <- zip (SV.toList (monMoves m0)) (SV.toList (monMoves m1))], chose q) | q <- [P1, P2], (m0, m1) <- zip (SV.toList (sMons (sideOf q b))) (SV.toList (sMons (sideOf q b'))), monActive m0])
      (p, d) : _ -> Left (show p ++ ": a move slot lost " ++ show d ++ " PP in one step (more than 2, a gain, or 2 with no Pressure holder on the other side) "
        ++ show [(q, [(mvId (dxMoves dx V.! msMove ms), msPP ms, msPP ms') | (ms, ms') <- zip (SV.toList (monMoves m0)) (SV.toList (monMoves m1))], monTransformed m0, monTransformed m1, monActive m0, monActive m1, chose q) | q <- [P1, P2], (m0, m1) <- zip (SV.toList (sMons (sideOf q b))) (SV.toList (sMons (sideOf q b')))])
    pressureSeen = mempty {seenPressure = length [() | (_, 2) <- ppDrops], seenTypeChange = length [() | p <- [P1, P2], sHasActive (sideOf p b'), let m = activeMon p b', abilityIs "libero" m || abilityIs "protean" m, esA (monAbilityState m) == 1]}
    -- slice 7a: the stall volatiles after the step (the protect volatiles themselves end with the turn, so only stall shows)
    stalls = [st | p <- [P1, P2], m <- SV.toList (sMons (sideOf p b')), Volatile i st <- SV.toList (monVolatiles m), i == fromEnum CStall]
    stallSeen = mempty {seenStall = length stalls, seenStallClimb = length [() | st <- stalls, esA st >= 9]}
    -- slice 7e: the sides whose active Pokemon holds a live choicelock at a move request (the step starts from one)
    lockedNow = [p | Awaiting MoveRequest _ _ <- [request b], p <- [P1, P2], sHasActive (sideOf p b), choiceLockLive dx b (activeMon p b)]
    abilityIs name m = abilityId dx (monAbility m) == name
    itemIs name m = monItem m /= noItem && itemId dx (monItem m) == name
    knownMoves m = [mvId (dxMoves dx V.! msMove ms) | ms <- SV.toList (monMoves m)]
    inPlay = [monOf b (activeActor p b) | p <- [P1, P2], sHasActive (sideOf p b)]
    -- (slice 9h: Fling takes the user's own item: its volatile removes it at the Update after the hit, data/moves.ts 5774-5782)
    -- (slice 10j: Covet takes the target's item as Thief does, data/moves.ts 3102-3131)
    -- (slice 10z: Corrosive Gas takes the target's item too, data/moves.ts 2927-2934, and Metronome can call Knock Off and Fling, moves.ts 11804-11815)
    removers = ["knockoff", "thief", "trick", "switcheroo", "fling", "covet", "corrosivegas", "metronome"]
    -- (slice 8d: Magician and Pickpocket take an item too, but only a holder that was in play during the step: active at its start or at its
    -- end, which includes one that came in during it (a pivot's replacement or a drag). A Pokemon that came in and left again inside one step
    -- cannot be told from the two states, but a switch-in during a step ends it at the next request, and a drag leaves the dragged one in play.)
    -- (slice 10z: Copycat calls the battle's last move (moves.ts 2861-2870), which may be a Trick or Switcheroo used by a Pokemon that has since fainted: the copier swaps items with the Red Card holder)
    stealing = any (any (`elem` removers) . knownMoves) inPlay
      || (any (("copycat" `elem`) . knownMoves) inPlay
          && any (\x -> any (`elem` removers) [mvId (dxMoves dx V.! msMove ms) | ms <- SV.toList (monMoves x) ++ SV.toList (monBaseMoves x)]) (concatMap (SV.toList . sMons) [bP1 b, bP2 b]))
      || or [ abilityIs "magician" m0 || abilityIs "pickpocket" m0 || abilityIs "magician" m1 || abilityIs "pickpocket" m1
            | p <- [P1, P2], (m0, m1) <- zip (SV.toList (sMons (sideOf p b))) (SV.toList (sMons (sideOf p b')))
            -- (in play during the step: active at its start or end, or benched at both with its HP or item changed: it switched in, was hit or stole, and was gone or fainted by the end)
            , monActive m0 || monActive m1 || monHp m0 /= monHp m1 || monItem m0 /= monItem m1 ]
    -- (a later forced switch in the same step, a Roar after a Red Card, can bring the attacker back in)
    forcing = any (any (`elem` ["roar", "whirlwind", "dragontail", "circlethrow", "metronome" {- slice 10z: can call each, moves.ts 11804-11815 -}]) . knownMoves) inPlay
      -- slice 10x: Copycat calls the battle's last move, which may be a Roar or Dragon Tail used by a Pokemon that has since left (moves.ts 2861-2870); an Instruct or Imposter copy
      -- repeats or copies one in the same way, and each drags (a revived member can come in: battle.ts 1584-1587 samples every unfainted member)
      || (any (("copycat" `elem`) . knownMoves) inPlay
          && any (\x -> any (`elem` ["roar", "whirlwind", "dragontail", "circlethrow"]) [mvId (dxMoves dx V.! msMove ms) | ms <- SV.toList (monMoves x) ++ SV.toList (monBaseMoves x)]) (concatMap (SV.toList . sMons) [bP1 b, bP2 b]))
    switchOuts = mconcat <$> mapM switchOut [(p, i) | p <- [P1, P2], i <- [0 .. SV.length (sMons (sideOf p b)) - 1]]
    switchOut (p, i) = case (sMons (sideOf p b) SV.!? i, sMons (sideOf p b') SV.!? i) of
      (Just m0, Just m1) -> do
        let who = show p ++ " " ++ show (monSpecies m0) ++ ": "
            wasOn = monActive m0 && monHp m0 > 0
            inPlay2 = wasOn && monActive m1 && monHp m1 > 0 -- slice 8c
            benched = not (monActive m1) && monHp m1 > 0
            foe = otherP p
            fainted0 = monFainted m0
            foeBefore = if sHasActive (sideOf foe b) then U.head (sSlots (sideOf foe b)) else (-1)
            foeAfter = if sHasActive (sideOf foe b') then monActive (monOf b' (Actor foe foeBefore)) else False
            healed = min (monMaxHp m0) (monHp m0 + monMaxHp m0 `quot` 3)
        -- (slice 10x: the member a revive request named, battle.ts 2822-2838)
        if fainted0 && monHp m1 /= 0 && reviveOf p /= Just i then Left (who ++ "a fainted Pokemon regained HP") else Right ()
        -- (slice 10h: a Pokemon under Gastro Acid has its ability ignored, so `singleEvent('SwitchOut', ability)` is skipped by the gate, battle.ts 624-627)
        -- (and the ability may be replaced within the step before the holder leaves, by Lingering Aroma on a contact hit or by Skill Swap and kin ('swapMovesIn'): the
        -- SwitchOut event then runs the new ability, and the switch-out's clearVolatile restores the old one, so neither state shows it: battle-actions.ts 100, 134;
        -- pokemon.ts 1544)
        let rewritten = swapMovesIn dx b
        let regen = wasOn && benched && abilityIs "regenerator" m0 && isSwitch (chose p) && noGas p && not (SV.any (\(Volatile gi _) -> gi == fromEnum CGastroAcid) (monVolatiles m0)) && not rewritten
        -- (slice 10z: a healing berry that the holder eats before it leaves adds its heal first: the foe's Unnerve holder switching out first (or any other block ending in the step)
        -- lets the Update after that switch action eat it, and the holder's own switch-out comes after (battle.ts 2913-2927, items.ts 4423-4433 oranberry onUpdate/onEat, abilities.ts unnerve
        -- onEnd; the Regenerator heal is then of the raised HP, abilities.ts regenerator onSwitchOut). The holder's ability is Regenerator, so no Ripen)
        let berryHeals = case itemId' m0 of
              "oranberry" -> [10]
              "sitrusberry" -> [monMaxHp m0 `quot` 4]
              berry | berry `elem` ["figyberry", "wikiberry", "magoberry", "aguavberry", "iapapaberry"] -> [monMaxHp m0 `quot` 3]
              _ -> []
            healedOk = monHp m1 == healed || (monItem m1 == noItem && monHp m1 `elem` [min (monMaxHp m0) (min (monMaxHp m0) (monHp m0 + h) + monMaxHp m0 `quot` 3) | h <- berryHeals])
        if regen && not healedOk
          then Left (who ++ "Regenerator holder switched out from " ++ show (monHp m0) ++ " HP and has " ++ show (monHp m1) ++ ", not " ++ show healed)
          else Right ()
        -- (the ability can change within the step: a Terastallizing Ogerpon takes Embody Aspect before it pivots out, so the
        -- holder must still have Natural Cure after the step)
        -- (slice 10h: Gastro Acid ignores the ability here too: `singleEvent('SwitchOut', ability)` is gated by `ignoringAbility`, battle.ts 624-627)
        let cure = wasOn && benched && abilityIs "naturalcure" m0 && abilityIs "naturalcure" m1 && noGas p && not (SV.any (\(Volatile gi _) -> gi == fromEnum CGastroAcid) (monVolatiles m0)) && not rewritten
        if cure && monStatus m1 /= StatusNone then Left (who ++ "Natural Cure holder switched out with the status " ++ show (monStatus m1)) else Right ()
        let ejected = not stealing && wasOn && itemIs "ejectbutton" m0 && monItem m1 == noItem
            -- (slice 8a: a Guard Dog attacker is not forced out: its DragOut returns null, while the Red Card is still used up)
            -- (slice 10i: or one that took the ability in the step, from a Skill Swap the Red Card holder used before the hit: abilities.ts guarddog @onDragOut@ returns null)
            guardDogFoe = (sHasActive (sideOf foe b) && (abilityIs "guarddog" (monOf b (Actor foe foeBefore)) || abilityIs "suctioncups" (monOf b (Actor foe foeBefore)))) -- (slice 10a: Suction Cups' onDragOut is null too, abilities.ts 4693-4703)
              || (sHasActive (sideOf foe b') && abilityIs "guarddog" (monOf b' (activeActor foe b')))
            -- (slice 10f: Ingrain's `onDragOut` returns null (data/moves.ts 9634-9637), so a Red Card's `DragOut` does not move an attacker that holds it)
            ingrainFoe = sHasActive (sideOf foe b) && any (\(Volatile vi _) -> vi == fromEnum CIngrain) (SV.toList (monVolatiles (monOf b (Actor foe foeBefore))))
            -- A Future Sight set on the holder's slot lands in this step's Residual, and its source is the Pokemon in the user's slot then (conditions.ts 397-418), which may
            -- be one that switched in during the step, not the one active at its start. The Red Card forces that one out (items.ts redcard onAfterMoveSecondary, the drag in
            -- the action tail, battle.ts runAction), and the drag can bring the start-of-step Pokemon back in. So in the step where a futuremove lands the tracked foe is not the attacker.
            -- (the step where it lands: the futuremove is on the holder's side before the step and gone after it)
            hasFuture bb = any (\(CondEntry ci _) -> maybe "" cnId (dxFieldConds dx V.!? ci) == "futuremove") (SV.toList (sSlotConds (sideOf p bb)))
            futureLanding = hasFuture b && not (hasFuture b')
            carded = not stealing && not forcing && wasOn && itemIs "redcard" m0 && monItem m1 == noItem
            -- an Eject Pack that is gone (slice 6d) was used because its holder dropped a stage, and the use flagged the holder: it is
            -- still in the active slot with the flag, or it was benched by the switch (a Red Card drag clears the flag) or fainted
            packed = not stealing && monHp m0 > 0 && itemIs "ejectpack" m0 && monItem m1 == noItem
            -- (a Red Card on the foe drags the holder out in the action tail, which clears the flag, and a Roar or the like later in the
            -- same turn can drag it back in: the pack is gone, and the holder is active and unflagged, as in Showdown, where a switch-out
            -- clears both flags. That needs a forcing move and a Red Card in play)
            draggedBack = forcing && any (itemIs "redcard") inPlay
            packedStillIn = monActive m1 && monHp m1 > 0 && monSwitchFlag m1 /= SwitchForced && not draggedBack
        if ejected && not ((monActive m1 && monSwitchFlag m1 == SwitchForced && monHp m1 > 0) || monFainted m1)
          then Left (who ++ "Eject Button used up, but its holder is neither flagged to switch nor fainted (moves of both actives: "
                 ++ show [[mvId (dxMoves dx V.! msMove ms) | ms <- SV.toList (monMoves (monOf b (activeActor q b)))] | q <- [P1, P2]] ++ ")") else Right ()
        if carded && foeAfter && not guardDogFoe && not ingrainFoe && not futureLanding then Left (who ++ "Red Card used up, but the attacker was not forced out") else Right ()
        if packed && packedStillIn then Left (who ++ "Eject Pack used up, but its holder is neither flagged to switch, nor benched, nor fainted") else Right ()
        -- slice 8a: pokemon.shieldBoost is set once and never reset (not by a switch-out nor by a faint)
        if monShieldBoost m0 && not (monShieldBoost m1) then Left (who ++ "lost its Dauntless Shield boost") else Right ()
        pure mempty
          { seenRegen = fromEnum (regen && monHp m0 < monMaxHp m0)
          , seenCure = fromEnum (cure && monStatus m0 /= StatusNone)
          , seenEject = fromEnum ejected
          , seenRedCard = fromEnum carded
          , seenPack = fromEnum packed
          , seenPackIn = fromEnum (packed && not (monActive m0))
          -- slice 7b
          , seenSub = fromEnum (monActive m0 && monActive m1 && monHp m1 > 0 && not (subOf m0) && subOf m1)
          , seenSubHit = fromEnum (monActive m0 && monActive m1 && subOf m0 && subOf m1 && subHp m1 < subHp m0)
          -- slice 8a
          , seenShieldBoost = fromEnum (not (monShieldBoost m0) && monShieldBoost m1)
          , seenIntimidateIn = fromEnum (not (monActive m0) && monActive m1 && monHp m1 > 0 && abilityIs "intimidate" m1)
          , seenDropAbility = fromEnum (monActive m0 && monActive m1 && monHp m1 > 0 && any (`abilityIs` m1) ["clearbody", "guarddog", "innerfocus", "bigpecks", "mirrorarmor", "defiant", "contrary"] && monBoosts m1 /= noBoosts)
          -- slice 8c (the ability can change within the step: it is read at both ends)
          , seenGuarded = fromEnum (inPlay2 && abilityIs "magicguard" m0 && abilityIs "magicguard" m1 && monStatus m0 `elem` [StatusBrn, StatusPsn, StatusTox])
          , seenAbsorbed = fromEnum (inPlay2 && abilityIs "waterabsorb" m0 && abilityIs "waterabsorb" m1 && monHp m1 > monHp m0)
          }
      _ -> Right mempty
    isSwitch c = case c of Just (Switch _) -> True; _ -> False
    -- slice 8d. Nothing supported creates an item: an item that a Pokemon holds after a step it held before the step, or a Pokemon of the
    -- other side did (Trick, Thief, Magician and Pickpocket move items between the sides; Knock Off and the consumed items only remove them).
    swapperIn = or [mvId (dxMoves dx V.! msMove ms) `elem` ["trick", "switcheroo"] | sd <- [bP1 b, bP2 b], x <- SV.toList (sMons sd), ms <- SV.toList (monMoves x) ++ SV.toList (monBaseMoves x)]
    itemsNeverCreated = mapM_ itemOk [(p, i) | p <- [P1, P2], i <- [0 .. SV.length (sMons (side' p)) - 1]]
    itemOk (p, i) = case (sMons (side0 p) SV.!? i, sMons (side' p) SV.!? i) of
      (Just m0, Just m1)
        -- (slice 9h: Recycle puts back the item the Pokemon last used, data/moves.ts 14831-14842: 'monLastItem' of the state before the step)
        | monItem m1 /= noItem && monItem m1 /= monItem m0 && monItem m1 /= monLastItem m0 && monItem m1 `notElem` [monItem x | x <- SV.toList (sMons (side0 (otherP p)))]
          -- (and Recycle on the other side first, then a Thief, Magician, Pickpocket or Trick takes the restored item in the same step)
          && monItem m1 `notElem` [monLastItem x | x <- SV.toList (sMons (side0 (otherP p)))]
          -- (slice 10z: and an item of the Pokemon's own side that a Trick or Switcheroo sent to the foe in the step, the foe's use of it (a Red Card's, hit by the Pokemon that sent it) left as its
          -- `lastItem`, and the Pickup of the Pokemon that came in then took back: moves.ts trick, items.ts redcard onAfterMoveSecondary, abilities.ts pickup onResidual)
          && not (monItem m1 `elem` [monItem x | x <- SV.toList (sMons (side0 p))] && swapperIn) ->
            Left (show p ++ " member " ++ show i ++ " holds " ++ show (itemId dx (monItem m1)) ++ " after a step in which neither it nor the other side had it")
      _ -> Right ()
    -- slice 8f: Neutralizing Gas suppresses Regenerator and Natural Cure (their SwitchOut handlers are skipped for an ignored ability), so
    -- those two checks hold only when no unfainted Neutralizing Gas holder is in play on the other side at the start or at the end of the
    -- step: the holder that is there at the switch-out (the foe's own switch can come first in the step) is in play at one of the two
    -- A holder can also be in play at the switch-out and gone from both ends: every switch runs before any runSwitch (battle-queue.ts
    -- 182-183, switch 103 and runSwitch 101), so a foe's gas holder that switches in first suppresses the switch-out, then faints
    -- to a hazard in its own runSwitch (fieldEvent('SwitchIn'), battle-actions.ts 237). It had HP before the step and is fainted after.
    noGas p = null ([() | bb <- [b, b'], sHasActive (sideOf (otherP p) bb), let m = activeMon (otherP p) bb, not (monFainted m), abilityId dx (monAbility m) == "neutralizinggas"]
      ++ [() | (m0, m1) <- zip (SV.toList (sMons (sideOf (otherP p) b))) (SV.toList (sMons (sideOf (otherP p) b'))), abilityId dx (monAbility m0) == "neutralizinggas", monHp m0 > 0, monFainted m1])
    -- slice 8d: the three events the ability phase's covers count (see 'Seen')
    seen8d = mempty
      { seenMoxie = length [() | p <- [P1, P2], (m0, m1) <- pairs p, abilityIs "moxie" m0, monActive m0, monActive m1, monHp m1 > 0, bsAtk (monBoosts m1) > bsAtk (monBoosts m0), foeDown p]
      , seenThief = length [() | p <- [P1, P2], (m0, m1) <- pairs p, abilityIs "magician" m0 || abilityIs "pickpocket" m0, monItem m0 == noItem, monItem m1 /= noItem]
      , seenBerserk = length [() | p <- [P1, P2], (m0, m1) <- pairs p, abilityIs "berserk" m0, monActive m0, monActive m1, monHp m1 > 0, monHp m1 < monHp m0, bsSpa (monBoosts m1) > bsSpa (monBoosts m0)]
      }
    pairs p = zip (SV.toList (sMons (side0 p))) (SV.toList (sMons (side' p)))
    -- slice 9i: what the step did with the items of the phase. A Pokemon in play before and after the step that held the item before and holds
    -- nothing after it used it up (or lost it: no Pokemon in play knows an item move, and the ability thieves are not counted, 'stealing').
    seen9i =
      let inBoth m0 m1 = monActive m0 && monActive m1 && monHp m0 > 0 && monHp m1 > 0
          gone name m0 m1 = not stealing && inBoth m0 m1 && itemIs name m0 && monItem m1 == noItem
          count f = length [() | p <- [P1, P2], (m0, m1) <- pairs p, f m0 m1]
       in mempty
            { seenBalloon = count (gone "airballoon")
            , seenSash = count (gone "focussash")
            , seenPolicy = count (gone "weaknesspolicy")
            , seenSpray = count (\m0 m1 -> gone "throatspray" m0 m1 && bsSpa (monBoosts m1) > bsSpa (monBoosts m0))
            , seenMental = count (\m0 m1 -> gone "mentalherb" m0 m1 && not (hasVol CTaunt m1) && not (hasVol CEncore m1))
            , seenMirror = count (\m0 m1 -> gone "mirrorherb" m0 m1 && any (> 0) (boostList (monBoosts m1) `zipDiff` boostList (monBoosts m0)))
            , seenBarb = if not stealing && or [itemIs "stickybarb" m0 && monItem m1 == noItem | p <- [P1, P2], (m0, m1) <- pairs p]
                           && or [itemIs "stickybarb" m1 | p <- [P1, P2], (_, m1) <- pairs p, sHasActive (side' p), monItem m1 /= noItem] then 1 else 0
            , seenMetronome = length [() | p <- [P1, P2], m <- SV.toList (sMons (side' p)), Volatile i st <- SV.toList (monVolatiles m), i == fromEnum CMetronome, esA st >= 2]
            }
    -- slice 10a: what the state after the step holds of the phase's abilities (each ability is read as the state has it)
    seen10a =
      let live p = [m | sHasActive (side' p), let m = activeMon p b', monHp m > 0]
          holders names p = [m | m <- live p, any (`abilityIs` m) names]
          facing names = length [() | p <- [P1, P2], not (null (holders names p)), not (null (live (otherP p)))]
       in mempty
            { seenRuin = facing ["beadsofruin", "swordofruin", "tabletsofruin"]
            , seenQuickFeet = length [() | p <- [P1, P2], m <- holders ["quickfeet"] p, monStatus m /= StatusNone]
            , seenPriorityBlock = facing ["armortail", "dazzling"]
            }
    -- slice 10e: what the step did with the items of the phase (as 'seen9i': a Pokemon in play before and after it that held the item and holds nothing after used it up)
    seen10e =
      let inBoth m0 m1 = monActive m0 && monActive m1 && monHp m0 > 0 && monHp m1 > 0
          gone name m0 m1 = not stealing && inBoth m0 m1 && itemIs name m0 && monItem m1 == noItem
          count f = length [() | p <- [P1, P2], (m0, m1) <- pairs p, f m0 m1]
       in mempty
            { seenGem = count (gone "normalgem")
            , seenReactive = count (\m0 m1 -> any (\n -> gone n m0 m1) ["absorbbulb", "cellbattery", "luminousmoss", "snowball", "adrenalineorb", "blunderpolicy", "roomservice"])
            , seenWhite = count (\m0 m1 -> gone "whiteherb" m0 m1 && not (any (< 0) (boostList (monBoosts m1))))
            , seenBell = count (\m0 m1 -> inBoth m0 m1 && itemIs "shellbell" m0 && monHp m1 > monHp m0)
            }
    -- slice 10h: what the step did with the rewrite moves and abilities. The moves a Pokemon of the active slot used are the slots whose PP dropped ('usedNow'); a Mimic or
    -- Sketch that rewrote a slot is seen through the move that stands in the Mimic slot afterwards ('seenMimicked'), and the states are read after the step.
    seen10h = mempty
      { seenTypeMove = usedNamed ["soak", "magicpowder", "conversion", "conversion2", "reflecttype", "doubleshock", "forestscurse"]
      , seenAbilityMove = usedNamed ["roleplay", "entrainment", "doodle", "simplebeam", "gastroacid"]
      , seenStatMove = usedNamed ["guardsplit", "powersplit", "speedswap", "powertrick", "guardswap", "heartswap", "acupressure"]
      , seenSlotMove = usedNamed ["mimic", "sketch", "lastresort"]
      , seenPowerMove = usedNamed ["ragefist", "retaliate", "terablast", "terastarstorm"]
      , seenAddedType = length [() | p <- [P1, P2], m <- SV.toList (sMons (side' p)), monActive m, not (monFainted m), monAddedType m /= noType]
      , seenMimicked = length [() | p <- [P1, P2], m <- SV.toList (sMons (side' p)), mtMimicMask (monTurn m) /= 0]
      , seenStatsRewritten = length [() | p <- [P1, P2], m <- SV.toList (sMons (side' p)), monActive m, monStats m /= monBaseStoredStats m]
      , seenTraced = length [() | p <- [P1, P2], m <- SV.toList (sMons (side' p)), abilityId dx (monBaseAbility m) == "trace", abilityId dx (monAbility m) /= "trace"]
      }
    -- slice 10x. What the step did with Revival Blessing, Transform, Illusion, Imprison, Copycat, Instruct and Fusion Bolt and Flare. The revive: the member that the
    -- side's revive choice named (battle.ts 2822-2838) has not fainted after the step, has half its maximum HP (`sethp(maxhp / 2)`, truncated, at least 1) as nothing can
    -- hurt a member of the bench in the rest of the turn, has no status, the side has one more Pokemon left, and the user's flag and the slot condition are gone.
    reviveOk = mapM_ one10x [P1, P2]
    one10x p = case reviveOf p of
      Nothing -> Right ()
      Just o -> do
        let m0 = monOf b (Actor p o)
            m1 = monOf b' (Actor p o)
            who = show p ++ " revive of member " ++ show o ++ ": "
            user0 = activeActor p b
        if monFainted m0 then Right () else Left (who ++ "the member had not fainted")
        -- (a battle that ended in the step, a foe's Life Orb or Rocky Helmet after the revive, has nothing more to say)
        if bResult b' /= Ongoing then Right () else do
         -- (the revived member is not fainted after the step; and it has no status unless it came in during the step. A drag-in (Dragon Tail, Roar, Whirlwind, Circle Throw, Red Card) of
         -- the revived member, which `getRandomSwitchable` samples as it is unfainted (battle.ts 1584-1597, `possibleSwitches`), puts it on the field before the Residual, where its own held Flame Orb or
         -- Toxic Orb gives it a status (items.ts 2163-2165 `onResidual`: `pokemon.trySetStatus('brn', pokemon)`), as it would any switch-in's. A Showdown trace (revive, then the foe's Dragon Tail
         -- drags the member in, then its Flame Orb burns it: `|-heal|` 12/25, `|drag|`, `|-status|...|brn|[from] item: Flame Orb`), 21 of 24 seeds, matches the engine. A member still on the
         -- bench, which no step event entered, keeps the full check: not fainted, no status. One that came in may also faint on entry, to Stealth Rock or Spikes at half its HP.)
         let entered = not (null [() | msg <- msgs, Just i <- [joined msg], idPlayer i == p, idTeam i == o])
             joined msg = case msg of MSwitch i _ _ _ -> Just i; MDrag i _ _ _ -> Just i; _ -> Nothing
         if entered || not (monFainted m1) then Right () else Left (who ++ "still fainted on the bench")
         if entered || monStatus m1 == StatusNone then Right () else Left (who ++ "on the bench with a status")
         -- (a member that came in during the rest of the turn, dragged in by a Roar that samples every unfainted member (battle.ts 1584-1587), has its waiting Healing Wish or Lunar Dance
         -- or the hit that follows: a hand-made trace with a Roar after the Blessing, 20 of 60 with the revived member dragged in, matches the engine)
         if entered || monActive m1 || monHp m1 == max 1 (monMaxHp m1 `quot` 2) then Right () else Left (who ++ "HP " ++ show (monHp m1) ++ " of " ++ show (monMaxHp m1) ++ " is not half, truncated " ++ show (monActive m1, monActive m0, U.toList (sSlots (sideOf p b)), U.toList (sSlots (sideOf p b')), [(monHp x, monFainted x, monActive x) | x <- SV.toList (sMons (sideOf p b))], [(monHp x, monFainted x, monActive x) | x <- SV.toList (sMons (sideOf p b'))], [(q, chose q) | q <- [P1, P2]], bTurn b, bTurn b', request b', [cnId c | CondEntry ci _ <- SV.toList (sSlotConds (sideOf p b)), Just c <- [dxFieldConds dx V.!? ci]]))
         -- (less the members that fainted in the rest of the turn: the user at the Residual, for one)
         let newFaints = length [() | (n0, n1) <- pairs p, not (monFainted n0), monFainted n1]
         if sLeft (sideOf p b') == sLeft (sideOf p b) + 1 - newFaints then Right () else Left (who ++ "pokemonLeft did not rise by one, less the faints of the step")
         if monSwitchFlag (monOf b' user0) /= SwitchRevive && not (any (\(CondEntry ci _) -> maybe "" cnId (dxFieldConds dx V.!? ci) == "revivalblessing") (SV.toList (sSlotConds (sideOf p b')))) then Right () else Left (who ++ "the revive flag or its slot condition outlived the revive")
    seen10x =
      let revives = [ (p, m1) | p <- [P1, P2], Just o <- [reviveOf p], let m1 = monOf b' (Actor p o), not (monFainted m1) ]
          instr q = instructAgainst q && not (foeHasPressure q)
       in mempty
            { seenRevived = length revives
            , seenReviveLast = length [() | (p, _) <- revives, sLeft (sideOf p b) == 1]
            , seenTransformed = length [() | p <- [P1, P2], (m0, m1) <- pairs p, not (monTransformed m0), monTransformed m1]
            , seenImposterIn = length [() | p <- [P1, P2], (m0, m1) <- pairs p, not (monActive m0), monActive m1, monTransformed m1]
            , seenReverted = length [() | p <- [P1, P2], (m0, m1) <- pairs p, monTransformed m0, not (monTransformed m1)]
            , seenMasked = length [() | p <- [P1, P2], m1 <- SV.toList (sMons (side' p)), monActive m1, monIllusion m1 /= -1]
            , seenUnmasked = length [() | p <- [P1, P2], (m0, m1) <- pairs p, monActive m0, monActive m1, monIllusion m0 /= -1, monIllusion m1 == -1]
            , seenImprisoned = case request b' of
                Awaiting MoveRequest _ _ -> length [() | p <- [P1, P2], sHasActive (side' p), any (imprisonedSlot b' p) (SV.toList (monMoves (activeMon p b')))]
                _ -> 0
            , seenCopied = length [() | p <- [P1, P2], (_, m1) <- pairs p, "copycat" `elem` knownMoves m1, monLastMoveUsed m1 >= 0, monLastMoveUsed m1 `notElem` map msMove (SV.toList (monMoves m1)), mvId (dxMoves dx V.! monLastMoveUsed m1) /= "struggle"]
            , seenInstructed = length [() | (p, ds, _) <- ppDropsOfMon, any (>= 2) ds, instr p]
            , seenFusion = length [() | p <- [P1, P2], (_, m1) <- pairs p, monLastMoveUsed m1 >= 0, mvId (dxMoves dx V.! monLastMoveUsed m1) `elem` ["fusionbolt", "fusionflare"]]
            }
    boostList bs = [bsAtk bs, bsDef bs, bsSpa bs, bsSpd bs, bsSpe bs, bsAccuracy bs, bsEvasion bs]
    zipDiff xs ys = zipWith (-) xs ys
    -- the foe's Pokemon in play before the step had HP and has fainted after it
    foeDown p = sHasActive (sideOf (otherP p) b) && let a = activeActor (otherP p) b in monHp (monOf b a) > 0 && monFainted (monOf b' a)
    subOf m = any (\(Volatile i _) -> i == fromEnum CSubstitute) (SV.toList (monVolatiles m))
    subHp m = sum [esA st | Volatile i st <- SV.toList (monVolatiles m), i == fromEnum CSubstitute]
    otherP p = if p == P1 then P2 else P1
    drag (p, c) = do
      let s = sideOf p b
          s' = sideOf p b'
          expected = case c of
            Just (Switch k) -> sSlots s U.!? (k - 1)
            Just _ | sHasActive s -> sSlots s U.!? 0
            _ -> Nothing
          actual = if sHasActive s' then sSlots s' U.!? 0 else Nothing
      case (expected, actual) of
        (Just e, Just a) | e /= a -> do
          let who = show p ++ " dragged-out member " ++ show e ++ ": "
              out = monOf b' (Actor p e)
              queued = [x | x <- SV.toList (bQueue b'), acActor x == Just (Actor p e), acKind x /= KRunSwitch]
              inn = monOf b (Actor p a)
          if monActive out then Left (who ++ "still active") else Right ()
          if monForceSwitchFlag out then Left (who ++ "still has its force-switch flag") else Right ()
          if monHp out <= 0 then Left (who ++ "has no HP") else Right ()
          if null queued then Right () else Left (who ++ "has queued actions: " ++ show queued)
          -- (a side that chose a switch had its old active benched during the step, and the drag may bring that one back)
          let switched = case c of Just (Switch _) -> True; _ -> False
          if monFainted inn || monHp inn <= 0 || (monActive inn && not switched)
            then Left (show p ++ " member " ++ show a ++ " was dragged in but was active or fainted before the step")
            else Right ()
          pure True
        _ -> pure False
    turnOk = case request b' of
      Awaiting SwitchRequest _ _ | bTurn b' /= bTurn b -> Left ("the turn counter went from " ++ show (bTurn b) ++ " to " ++ show (bTurn b') ++ " across a switch request")
      _ -> Right ()
    pivotsOk ds = case request b of
      Awaiting SwitchRequest _ _ -> mapM_ (pivoted ds) [(p, o) | p <- [P1, P2], o <- activeOrigs p]
      _ -> Right ()
    activeOrigs p = [i | (i, m) <- zip [0 ..] (SV.toList (sMons (sideOf p b))), monActive m, (case monSwitchFlag m of SwitchMove _ -> True; _ -> False), monHp m > 0]
    -- (a drag later in the step can bring the pivoted Pokemon back, a bench member like any other, and a hazard can then faint it)
    pivoted ds (p, o) =
      let m' = monOf b' (Actor p o)
          queued = [a | a <- SV.toList (bQueue b'), acActor a == Just (Actor p o), acKind a /= KRunSwitch]
          dragged = (if p == P1 then fst else snd) ds
       in if monActive m' && not dragged then Left (show p ++ " member " ++ show o ++ " is still active after its self-switch")
          else if monHp m' <= 0 && not dragged then Left (show p ++ " member " ++ show o ++ " has no HP after its self-switch")
          else if not (null queued) then Left (show p ++ " member " ++ show o ++ " has queued actions after its self-switch: " ++ show queued)
          else Right ()
    side' p = if p == P1 then bP1 b' else bP2 b'
    side0 p = if p == P1 then bP1 b else bP2 b
    -- slice 9e: the member i of side p set a future move that stands in the other side's slot at the start of the step
    futureFrom p i = or [ esB st `rem` 16 == playerIx p * 8 + i -- (slice 10j: +16 is Doom Desire's)
                        | CondEntry j st <- SV.toList (sSlotConds (sideOf (otherP p) b)), maybe "" cnId (dxFieldConds dx V.!? j) == "futuremove" ]
    one (p, i) = case (sMons (side0 p) SV.!? i, sMons (side' p) SV.!? i) of
      (Just m0, Just m1)
        | monStellarBoosted m0 .&. complement (monStellarBoosted m1) /= 0 -> Left (show p ++ " member " ++ show i ++ " lost a boosted type")
        -- (slice 9e: the hit of a Future Sight is made by its user whether or not it is in play, and a Stellar user spends its boost on it: battle-actions.ts
        -- 1836-1840, `pokemon.stellarBoostedTypes.push(type)` in modifyDamage. So a bench member whose Future Sight stood in the foe's slot at the start may change it)
        | not (monActive m0) && not (monActive m1) && monStellarBoosted m0 /= monStellarBoosted m1 && not (futureFrom p i) ->
            Left (show p ++ " member " ++ show i ++ " changed its boosted types on the bench")
      _ -> Right ()

-- | Advance with random legal choices for at least @n@ steps and until the predicate holds, or the end.
advanceWhile :: Dex -> Int -> (Battle -> Bool) -> Battle -> Sample (Either String Battle)
advanceWhile dx n p b = case request b of
  Finished _ -> pure (Right b)
  Awaiting _ a1 a2
    | n <= 0 && p b -> pure (Right b)
    | n < negate stepCap -> pure (Right b)
    | otherwise -> do
        cs <- pickBoth b a1 a2
        r <- step dx b cs
        case r of
          Left e -> pure (Left ("step rejected legal choices " ++ show cs ++ ": " ++ show e))
          Right b' -> advanceWhile dx (n - 1) p b'

-- | State invariants and the decision-point contract: each side asked has legal choices and a side not asked
-- has none; HP in 0..maxHp (so no heal passes the maximum), PP in 0..maxPP, stages in -6..6, fainted means HP 0; getTypes is the species' own, less Flying under a Roost.
checkBattle :: Dex -> Battle -> Either String ()
checkBattle dx b = do
  case request b of
    Awaiting _ a1 a2 -> do
      ask P1 a1
      ask P2 a2
    Finished _ -> mapM_ (\p -> if null (legalChoices b p) then Right () else Left ("choices after the end for " ++ show p)) [P1, P2]
  mapM_ side [(P1, bP1 b), (P2, bP2 b)]
  switchFlags
  -- the force-switch flag (slice 6b) is set by a forceSwitch move and consumed by the action tail of the same action
  mapM_ (\(p, s) -> if any monForceSwitchFlag (SV.toList (sMons s)) then Left (show p ++ ": a force-switch flag at a decision point") else Right ())
    [(P1, bP1 b), (P2, bP2 b)]
  -- slice 8 base: battle.activeMove is set while a move is used and cleared by the action tail (battle.ts 2875), so no decision point
  -- has one
  case bActiveMove b of
    Nothing -> Right ()
    Just mu -> Left ("a move in use at a decision point: " ++ show mu)
  -- slice 8d: the faint queue is resolved by the action tail, so it is empty at every decision point
  -- (slice 9e: battle.ts 2571, `if (this.ended) return`: once the battle has ended nothing resolves the queue, so a faint that the hit which ended it queued stays:
  -- a Future Sight that knocks out the last Pokemon of a side, whose user's Life Orb then knocks that user out too)
  if SV.null (bFaintQueue b) || bResult b /= Ongoing then Right () else Left ("a faint queue at a decision point: " ++ show (bFaintQueue b))
  conditions
  choiceLocks
  disableRules
  suppression
  slotConditions
  itemRules -- slice 9i
  formeStats -- slice 10 base
  trapRules -- slice 10g
  tenIRules -- slice 10i
  transformRules -- slice 10x
  heardMasks -- speed pass 2
  clearedWhenOut -- clearVolatile
  where
    -- @clearVolatile@ (pokemon.ts 1530-1582) runs when a Pokemon switches out (battle-actions.ts 134) and when it faints (battle.ts 2612), and nothing writes the fields it resets while
    -- the Pokemon is off the field, so at every decision point each Pokemon that is not active has them as 'clearVolatileTurnState' leaves them (the move results, @attackedBy@,
    -- @newlySwitched@, @hurtThisTurn@, @volatileStaleness@, the transform, the Tera bar, the move slots and the request fields), and as Showdown's own values say for the rest (no stat stages, no
    -- volatiles, no last move, the base ability and species). A Pokemon that has been replaced in the slot also has the three flags of battle-actions.ts 140-142 down, and a fainted one no status (146).
    clearedWhenOut = mapM_ outOne [Actor p i | p <- [P1, P2], i <- [0 .. SV.length (sMons (sideOf p b)) - 1]]
    outOne a@(Actor p i) = do
      let m = monOf b a
          cleared = clearVolatileTurnState m
          who = show p ++ " member " ++ show i ++ " out of play: "
          t = monTurn m
          t' = monTurn cleared
          replaced = i /= U.head (sSlots (sideOf p b))
          check what ok = if ok then Right () else Left (who ++ what)
      if monActive m then Right () else do
        -- (@attackedBy@ and @moveThisTurnResult@ of a fainted Pokemon, or of a revived one when the battle has Revival Blessing (the revive leaves them), are no matter: both are written after the faint that @clearVolatile@ goes with, in the same action, and nothing clears them
        -- again. A hit that knocks its target out is followed by @resolveFaints@ (battle-actions.ts 1038) and then @gotAttacked@ (1055); a user that faints in its own move (recoil, Explosion,
        -- Rocky Helmet) has the move's result written when @useMoveInner@ returns (438), after the faint. The same holds for the forme: Relic Song's @onAfterMoveSecondarySelf@ changes a Meloetta that
        -- fainted in its own move, with no regard to its HP, and nothing changes it back.)
        let late = monFainted m || battleRevives dx b
            turnFields x = (if late then MoveUndefined else mtMoveThisTurnResult x, mtMoveLastTurnResult x, if late then SV.empty else mtAttackedBy x, mtNewlySwitched x, mtHurtThisTurn x, mtVolatileStaleness x)
        check ("move results, attackedBy, newlySwitched, hurtThisTurn or volatileStaleness not cleared: " ++ show (turnFields t, monFainted m, monHp m, monSwitchFlag m, spId (speciesData dx (monSpecies m)))) (turnFields t == turnFields t')
        check "transform, Tera bar, base slots or request fields not cleared" $
          (mtTransformed t, mtNoTera t, mtHidden t, mtBaseMoves t, mtMimicMask t) == (mtTransformed t', mtNoTera t', mtHidden t', mtBaseMoves t', mtMimicMask t')
        check ("stat stages, volatiles or last moves not cleared: " ++ show (monBoosts m, monVolatiles m, monLastMove m, monLastMoveUsed m)) $
          monBoosts m == noBoosts && SV.null (monVolatiles m) && monLastMove m == -1 && monLastMoveUsed m == -1 && monLastMoveUsedType m == noType
        check ("ability or species is not the base one: " ++ show (spId (speciesData dx (monSpecies m)), spId (speciesData dx (monBaseSpecies m)), abilityId dx (monAbility m), abilityId dx (monBaseAbility m), monFainted m, monHp m, monTransformed m, monFormeFlags m)) (late || (monAbility m == monBaseAbility m && monSpecies m == monBaseSpecies m))
        check "Booster Energy's started flag is set (itemState.started is deleted: pokemon.ts 1579)" (monItem m /= dxItBoosterenergy dx || esA (monItemState m) /= 1)
        check "a fainted Pokemon is still terastallized" (not (monFainted m && monTerastallized m))
        if not replaced then Right () else do
          check "usedItemThisTurn, statsRaisedThisTurn or statsLoweredThisTurn still set" (not (mtUsedItemThisTurn t || mtStatsRaisedThisTurn t || mtStatsLoweredThisTurn t))
          check "a fainted Pokemon that was replaced keeps a status" (not (monFainted m) || monStatus m == StatusNone)
    -- speed pass 2 (work package 2). The event masks stored on every Pokemon, side and the field ('Engine.State.monHeard', 'sCondsHeard', 'sSlotHeard', 'sReach', 'fHeard') are the unions of
    -- the 'Engine.Dex.cnEvents' of the effects the state holds: each equals the mask recomputed from the state. And what they exist for: 'eventHeard' (which ORs them) agrees with
    -- 'eventHeardScan' (which loads each effect) for every event, for each active Pokemon as the target, with no source, its own side's active Pokemon and the foe's as the source.
    heardMasks = do
      mapM_ (\(p, s) -> do
        mapM_ (\(i, m) -> same (show p ++ " member " ++ show i ++ ": monHeard") (monHeard m) (monHeardMask dx m)) (zip [0 :: Int ..] (SV.toList (sMons s)))
        same (show p ++ ": sCondsHeard") (sCondsHeard s) (sideCondsHeardMask dx s)
        same (show p ++ ": sSlotHeard") (sSlotHeard s) (slotCondsHeardMask dx s)
        same (show p ++ ": sReach") (sReach s) (sideUnion s)) [(P1, bP1 b), (P2, bP2 b)]
      same "fHeard" (fHeard (bField b)) (fieldHeardMask dx (bField b))
      mapM_ (\(t, src, ev) ->
        let fast = eventHeard dx b ev t src
            scan = eventHeardScan dx b ev t src
         in if fast == scan then Right () else Left ("eventHeard " ++ show ev ++ " for " ++ show t ++ " (source " ++ show src ++ "): stored masks say " ++ show fast ++ ", the scan says " ++ show scan))
        [ (Actor p (activeOrig (sideOf p b)), src, ev)
        | p <- [P1, P2], sHasActive (sideOf p b)
        , src <- [Nothing, Just (activeActor P1 b), Just (activeActor P2 b)]
        , ev <- [minBound .. maxBound] ]
    same what stored recomputed = if stored == recomputed then Right () else Left (what ++ ": stored " ++ show stored ++ ", recomputed " ++ show recomputed)
    -- slice 10g. The @trapped@ and @trapper@ volatiles are linked (pokemon.ts 2033-2040, 2070-2081): the 'esB' of each is the 'actorCode' of the Pokemon it is linked to,
    -- which holds the other volatile linked back, and the link goes with either Pokemon's switch-out or faint (@clearVolatile@). So at a decision point a linked volatile
    -- names a Pokemon in play whose own linked volatile names this one. A @trapper@ always has a link; a @trapped@ one has none only for No Retreat's own (`addVolatile('trapped')`).
    trapRules = mapM_ trapOne [Actor p i | p <- [P1, P2], i <- [0 .. SV.length (sMons (sideOf p b)) - 1]]
    trapOne a@(Actor p i) = do
      let m = monOf b a
          me = playerIx p * 8 + i
          who = show p ++ " member " ++ show i ++ ": "
          partner code = Actor (if code >= 8 then P2 else P1) (code `rem` 8)
      mapM_ (\(Volatile vi st) -> do
        let isTrapped = vi == fromEnum CTrapped
            isTrapper = vi == fromEnum CTrapper
            back = if isTrapped then fromEnum CTrapper else fromEnum CTrapped
        if isTrapper && esB st < 0 then Left (who ++ "a trapper volatile with no link") else Right ()
        if (isTrapped || isTrapper) && esB st >= 0
          then do
            let q = partner (esB st)
                qm = monOf b q
                qOk = case [esB qst | Volatile qi qst <- SV.toList (monVolatiles qm), qi == back] of
                  (c : _) -> c == me
                  [] -> False
            if monActive qm && qOk then Right () else Left (who ++ "a link to a Pokemon that is not in play or does not link back: " ++ show (esB st))
          else Right ()) (SV.toList (monVolatiles m))
    -- slice 10i. The state of the formes and of the once-only flags of slice 10i, for every member (docs/handlers.md, "10i findings"; every line is Showdown's):
    -- * stored stats and maximum HP: a forme change recomputes the stored stats from the set's spread on the new species (pokemon.ts 1409-1445), so they are the current species'
    --   (LATENT(10h): Power Trick, Guard Split and Power Split edit them; Transform copies them: 10x), and a permanent change runs @updateMaxHp@ (1520-1528): the maximum HP is the
    --   base species' HP from the set. A non-permanent one does not (Meteor Minior keeps it), and Shedinja's fixed 1 is no stat.
    -- * the species: a member of the families of this slice is its set's species, or one of the formes that the abilities and moves of the slice give. A change that does not last
    --   (Shields Down, Hunger Switch, Gulp Missile, Relic Song: non-permanent, undone at the switch-out and the faint) leaves 'monBaseSpecies' alone; a permanent one (Zero to Hero,
    --   Tera Shift and the Stellar Tera forme, Ice Face, Shaymin-Sky's freeze, Morpeko's Terastallization) moves it. LATENT(10x): Transform copies a species without moving it.
    -- * the ability a forme needs: Meteor Minior, Eiscue-Noice and Palafin-Hero can only come from their ability, which no effect removes (@failskillswap@ and @cantsuppress@:
    --   abilities.ts 4240-4284, 1970-2025, 5628-5647).
    -- * the once-only flags (Battle Bond, Supersweet Syrup, Intrepid Sword) are set by the ability, not by anything else: its holder, or its set, or a Skill Swap, as the Dauntless Shield
    --   boost is.
    -- * Tera Shell's @resisted@ ('esA' 1) is only on a Terapagos-Terastal that has the ability; Ice Face's @busted@ ('esA' 1) only on an Eiscue or Eiscue-Noice; Slow Start's counter is
    --   0 to 5.
    tenIRules = mapM_ tenIOne [Actor p i | p <- [P1, P2], i <- [0 .. SV.length (sMons (sideOf p b)) - 1]]
    tenIOne a@(Actor p i) = do
      let m = monOf b a
          who = show p ++ " member " ++ show i ++ ": "
          spread = sSetSpreads (sideOf p b) SV.! i
          cur = speciesData dx (monSpecies m)
          base = speciesData dx (monBaseSpecies m)
          setSp = speciesData dx (spSpecies spread)
          setId = spId setSp
          fam = spBaseSpecies setSp
          id' = spId
          abilityNow = abilityId dx (monAbility m)
          members = concatMap (SV.toList . sMons) [bP1 b, bP2 b]
          holdsEver n x = any (\f -> abilityId dx (f x) == n) [monAbility, monSetAbility, monBaseAbility]
          -- (slice 10h, stacking: Role Play, Entrainment, Doodle and Trace move an ability too: 'abilityMoverIn')
          skillSwapIn = abilityMoverIn dx b
          flagOk n flag = not flag || holdsEver n m || (skillSwapIn && any (holdsEver n) members)
          speciesOk = case fam of
            "Minior" -> id' base == setId && id' cur `elem` [setId, "miniormeteor"]
            "Morpeko" -> setId == "morpeko" && id' base `elem` ["morpeko", "morpekohangry"] && id' cur `elem` ["morpeko", "morpekohangry"]
            "Cramorant" -> id' base == setId && id' cur `elem` ["cramorant", "cramorantgulping", "cramorantgorging"]
            "Meloetta" -> id' base == setId && id' cur `elem` ["meloetta", "meloettapirouette"]
            "Eiscue" -> setId == "eiscue" && id' base `elem` ["eiscue", "eiscuenoice"] && id' cur == id' base
            "Palafin" -> setId == "palafin" && id' base `elem` ["palafin", "palafinhero"] && id' cur == id' base
            "Terapagos" -> setId == "terapagos" && id' base `elem` ["terapagos", "terapagosterastal", "terapagosstellar"] && id' cur == id' base
            "Shaymin" -> (setId == "shayminsky" && id' base `elem` ["shayminsky", "shaymin"] || setId == "shaymin" && id' base == "shaymin") && id' cur == id' base
            _ -> True
          needs forme n = if id' cur == forme && abilityNow /= n then Left (who ++ T.unpack forme ++ " without " ++ T.unpack n) else Right ()
      if monBaseAbility m == monSetAbility m || (monBaseSpecies m /= spSpecies spread && abilityId dx (monBaseAbility m) == spAbility0 base) then Right ()
        else Left (who ++ "the base ability is neither the set's nor the base species' first")
      -- (slice 10x: a transformed Pokemon wears its target's species)
      if speciesOk || monTransformed m then Right () else Left (who ++ "species " ++ T.unpack (id' cur) ++ " with base " ++ T.unpack (id' base) ++ " is no forme of " ++ T.unpack setId)
      -- (slice 10h and 10i: the current species' stats from the set, up to the stats a move of the battle writes: 'statEditsAllowed')
      -- (slice 10x: a transformed Pokemon has the target's stored stats, all but HP, whatever its species: pokemon.ts 1319-1322)
      -- (slice 10z, LATENT in 'revertForme': a member that wore a forme and then transformed into its own base species keeps that forme's stored stats after its switch-out, where
      -- `setSpecies(baseSpecies)` recomputes them (pokemon.ts 1581, 1424-1428): with a Transform at work in the battle the stats of any forme of the family pass)
      let familyOk = callerIn dx b && or [statEditsAllowed dx b m (snd (spreadStats (bFormat b) dx spread sp')) | sp' <- V.toList (dxSpecies dx), spBaseSpecies sp' == spBaseSpecies base]
      if monTransformed m || familyOk || statEditsAllowed dx b m (snd (spreadStats (bFormat b) dx spread cur)) then Right () else Left (who ++ "stored stats are not the current species' from the set")
      if spMaxHp base /= 0 || monMaxHp m == fst (spreadStats (bFormat b) dx spread base) then Right () else Left (who ++ "maximum HP is not the base species' from the set")
      needs "miniormeteor" "shieldsdown"
      needs "eiscuenoice" "iceface"
      needs "palafinhero" "zerotohero"
      -- (Gulp Missile is no @failskillswap@ ability: a Skill Swap can take it from a Cramorant in a Gulping or Gorging forme, abilities.ts 1746-1771)
      if flagOk "battlebond" (monBondTriggered m) then Right () else Left (who ++ "a Battle Bond boost on another ability")
      if flagOk "supersweetsyrup" (monSyrupTriggered m) then Right () else Left (who ++ "a Supersweet Syrup trigger on another ability")
      if flagOk "intrepidsword" (monSwordBoost m) then Right () else Left (who ++ "an Intrepid Sword boost on another ability")
      -- (for a Pokemon in play: a benched or fainted one keeps the state of the ability it had in play, which a switch-out and a faint leave alone (pokemon.ts clearVolatile) while
      -- they put the set's ability back: a terastallized Ogerpon holding Ice Face has Embody Aspect's state, 'esA' 1, after its faint)
      let st = esA (monAbilityState m)
      if monActive m && abilityNow == "terashell" && st == 1 && id' cur /= "terapagosterastal" then Left (who ++ "Tera Shell resisted on another species") else Right ()
      if monActive m && abilityNow == "iceface" && st == 1 && spBaseSpecies cur /= "Eiscue" then Left (who ++ "Ice Face busted on another species") else Right ()
      if abilityNow == "slowstart" && monActive m && (st < (-1) || st > 5) then Left (who ++ "Slow Start's counter out of range") else Right ()
    -- slice 10x. Transform, Illusion and the revive request at a decision point. A transformed Pokemon is in play with HP (the switch-out and the faint give the base
    -- slots back and clear the flag: pokemon.ts 1536, 1543), holds the slots it had when it transformed in 'monBaseMoves', and its own slots are the copies of
    -- another's with `min(5, pp)` for both PP and maximum, enabled at the copy (pokemon.ts 1331-1346); a Pokemon that is not transformed has no base slots stored and
    -- no Tera bar. A Pokemon that cannot Terastallize because it copied Ogerpon or Terapagos (1399) has been transformed. The disguise of Illusion names another member
    -- of the party. A revive flag (State.hs) and the revivalblessing slot condition go together.
    transformRules = mapM_ trOne [Actor p i | p <- [P1, P2], i <- [0 .. SV.length (sMons (sideOf p b)) - 1]]
    trOne a@(Actor p i) = do
      let m = monOf b a
          who = show p ++ " member " ++ show i ++ ": "
          s = sideOf p b
          copied = monTransformed m
      -- (slice 10z: once the battle has ended a Pokemon can stay in play at 0 HP, unfainted: `resolveFaints` returns at once when `ended` (battle.ts 2571), as 'hp 0 but not fainted' says; a
      -- Future Sight or a hazard that knocked out the last Pokemon of a side ends it so)
      if not copied || (monActive m && not (monFainted m) && (monHp m > 0 || bResult b /= Ongoing)) then Right () else Left (who ++ "transformed, yet out of play or without HP")
      -- (slice 10h: Mimic's saved slots are base slots too: 'mtMimicMask')
      if copied || ((SV.null (monBaseMoves m) || mtMimicMask (monTurn m) /= 0) && not (monNoTera m)) then Right () else Left (who ++ "not transformed, yet it holds base slots or a Tera bar")
      if not copied || not (SV.null (monBaseMoves m)) then Right () else Left (who ++ "transformed with no base slots stored")
      if not (monNoTera m) || copied then Right () else Left (who ++ "barred from Terastallizing without a transform")
      if not copied || all (\ms -> msMaxPP ms == min 5 (mvPP (dxMoves dx V.! msMove ms)) && msPP ms <= msMaxPP ms) (SV.toList (monMoves m))
        then Right () else Left (who ++ "a copied slot is not min(5, pp): " ++ show [(msMove ms, msPP ms, msMaxPP ms) | ms <- SV.toList (monMoves m)])
      if not copied || (SV.length (monBaseMoves m) >= 1 && SV.length (monBaseMoves m) <= 4) then Right () else Left (who ++ "base slots out of 1 to 4")
      let ill = monIllusion m
      if ill == -1 || (ill >= 0 && ill < SV.length (sMons s) && ill /= i) then Right () else Left (who ++ "an Illusion that is no other member: " ++ show ill)
      -- a live Pokemon with the ability, in play and not suppressed, has the mask when it came in (the last member that had not fainted, down to slot 1: ability 2057-2071):
      -- it can lose it (a hit, Tera, the gas), so only the converse is checked: a mask names a member of the same side, and no Pokemon off the field that has fainted keeps one
      if not (monFainted m) || ill == -1 then Right () else Left (who ++ "a fainted Pokemon keeps its Illusion")
      let flagged = monSwitchFlag m == SwitchRevive
          hasCond = any (\(CondEntry ci _) -> maybe "" cnId (dxFieldConds dx V.!? ci) == "revivalblessing") (SV.toList (sSlotConds s))
      if flagged == (hasCond && i == U.head (sSlots s)) then Right () else Left (who ++ "the revive flag and the revivalblessing condition do not go together")
      -- a revive request offers the fainted members of the side (side.ts 976-987), in slot order, and nothing else
      if not flagged || (case request b of Awaiting SwitchRequest _ _ -> True; _ -> False) then Right () else Left (who ++ "a revive flag outside a switch request")
      if not flagged || legalChoices b p == [Switch (k + 1) | k <- [0 .. U.length (sSlots s) - 1], Just fm <- [slotMon s k], monFainted fm]
        then Right () else Left (who ++ "a revive request that does not offer exactly the fainted members: " ++ show (legalChoices b p))
    -- slice 10 base. The forme state of every member, in play or not (pokemon.ts 1409-1445, 1530-1582): @baseStoredStats@ is the stats of @baseSpecies@ computed from the
    -- set's spread (@spreadModify@, which nothing but a forme change or a faint's formeRegression moves); a Pokemon whose species is its base species has them as its
    -- stored stats, its cached speed is the stored Spe unless it is in play (@updateSpeed@ changes it there), and the types it has not been given are its species'.
    -- The set's spread on the side matches the Pokemon's level.
    formeStats = mapM_ formeOne [Actor p i | p <- [P1, P2], i <- [0 .. SV.length (sMons (sideOf p b)) - 1]]
    formeOne a@(Actor p i) = do
      let m = monOf b a
          who = show p ++ " member " ++ show i ++ ": "
          spread = sSetSpreads (sideOf p b) SV.! i
          -- (slice 10i: `setSpecies` writes `baseStoredStats` for every change that is not a Transform (pokemon.ts 1428), a non-permanent one included, so they are the stats of the
          -- species the Pokemon has now; 'revertForme' recomputes from the base species when it goes back)
          expected = snd (spreadStats (bFormat b) dx spread (speciesData dx (monSpecies m)))
      if spLevel spread == monLevel m then Right () else Left (who ++ "the set's level is not the Pokemon's")
      -- (slice 10x: a Transform leaves `baseStoredStats` as they were (`if (!isTransform)`, pokemon.ts 1428), those of the forme the Pokemon wore when it transformed, one of its family's)
      -- (slice 10z, LATENT in 'revertForme': a member that wore a forme and then transformed into its own base species keeps the forme's `baseStoredStats` after its switch-out, where
      -- `setSpecies(baseSpecies)` recomputes them (pokemon.ts 1581, 1424-1428): so with a Transform at work in the battle any stats of the family pass. No legal Pokemon has both a
      -- non-permanent forme change and Transform or Imposter)
      let familyStats = [snd (spreadStats (bFormat b) dx spread sp') | monTransformed m || callerIn dx b, sp' <- V.toList (dxSpecies dx), spBaseSpecies sp' == spBaseSpecies (speciesData dx (monBaseSpecies m))]
      if monBaseStoredStats m == expected || monBaseStoredStats m `elem` familyStats then Right () else Left (who ++ "baseStoredStats " ++ show (monBaseStoredStats m) ++ " is not the species' " ++ show expected)
      -- slice 10h. The stored stats of a Pokemon in play may differ from the set's, by the moves that write them ('statEditsAllowed')
      let statsOk = statEditsAllowed dx b m (monBaseStoredStats m)
      if monSpecies m /= monBaseSpecies m || monTransformed m || statsOk then Right () else Left (who ++ "a base-species Pokemon's stored stats differ from baseStoredStats" ++ (if monActive m then " beyond what a stat move in the battle writes" else " while benched or fainted"))
      if monActive m || monSpeed m == stSpe (monStats m) then Right () else Left (who ++ "a benched Pokemon's cached speed is not its stored Spe")
    -- slice 9i. The held items' state at a decision point. An active Air Balloon holder is never grounded (pokemon.ts 2181; a popped balloon is
    -- gone from the item slot). A Mirror Herb's table (items.ts 4168) is empty or holds one to seven distinct stats, each with a positive total, and
    -- is kept as 'mirrorPack' packs it. An active Pokemon with HP that holds the Metronome item has its volatile: the item's onStart adds it at every
    -- switch-in and whenever the item is set on a Pokemon in play (the volatile outlives a lost item until the next move, not the other way round).
    itemRules = mapM_ itemOne [Actor p i | p <- [P1, P2], i <- [0 .. SV.length (sMons (sideOf p b)) - 1]]
    itemOne a@(Actor p i) = do
      let m = monOf b a
          who = show p ++ " member " ++ show i ++ ": "
          st = monItemState m
          table = mirrorBoostsOf st
          stats = map fst table
      -- (a Smack Down volatile grounds first, pokemon.ts 2170-2171: a Pokemon it grounded may be given a balloon later)
      -- (slice 10g: `hasItem('airballoon')` is false while the item is ignored (Klutz, Magic Room, Embargo: pokemon.ts 900-907), and then the holder is grounded, pokemon.ts 2174)
      -- (slice 10f: Gravity and Ingrain ground it first as well, pokemon.ts 2170-2172: the field's Gravity and the holder's own Ingrain)
      let groundedFirst = any (\(Volatile vi _) -> vi `elem` [fromEnum CSmackDown, fromEnum CIngrain]) (SV.toList (monVolatiles m))
            || (dxGravity dx >= 0 && any (\(CondEntry gi _) -> gi == dxGravity dx) (SV.toList (fPseudo (bField b))))
      if monActive m && holdsRaw dx "airballoon" m && not (ignoringItem dx b m) && isGrounded dx b a && not groundedFirst then Left (who ++ "an Air Balloon holder is grounded") else Right ()
      if holdsRaw dx "mirrorherb" m && ((esB st < 0 && esA st /= -1) || (esB st >= 0 && (null table || any ((<= 0) . snd) table || length (nub stats) /= length stats || mirrorPack table st /= st)))
        then Left (who ++ "a Mirror Herb's state is not a table of distinct positive boosts: " ++ show (esA st, esB st)) else Right ()
      -- (slice 10g: the Metronome volatile is checked across a step, 'checkStep9': Klutz and Magic Room make the item ignored, and the volatile's onTryMove removes it then)
    -- slice 9e. Slot conditions at a decision point. An id appears once in a slot (Showdown's @slotConditions[0]@ is keyed by id), in insertion order, so the
    -- @effectOrder@s are increasing and behind the battle's counter. Only the four of the slice exist, none with a duration. A Healing Wish or a Lunar Dance
    -- waits only after its user fainted (the move's @selfdestruct: 'ifHit'@), so the side has lost a Pokemon. A Wish's state holds a positive amount and the turn
    -- (mod 256) it was made in; it is gone at the first Residual after that turn, so at a decision point the turn counter is that turn or the next, unless it was
    -- made on the 256th turn, whose value 255 the counter never exceeds again (it never resolves). A future move's state holds the turn it comes due on, one more
    -- than the turn it was set in (`(turn - 1) + 2`), and the user, who is on the other side; it is gone at the first Residual whose overflowed turn count
    -- reaches that, so at a decision point the turn counter is at most one past it, unless it is 256 or more (set from the 255th turn: it never resolves).
    slotConditions = mapM_ slotCondOf [(P1, bP1 b), (P2, bP2 b)]
    slotCondOf (p, s) = do
      let es = SV.toList (sSlotConds s)
          who = show p ++ " slot condition "
          name i = maybe "" cnId (dxFieldConds dx V.!? i)
          turn = bTurn b
      if length (nub [i | CondEntry i _ <- es]) == length es then Right () else Left (who ++ "appears twice")
      let orders = [esOrder st | CondEntry _ st <- es]
      if and (zipWith (<) orders (drop 1 orders)) && all (< max 1 (bEffectOrder b)) orders then Right () else Left (who ++ "effect orders " ++ show orders)
      mapM_ (\(CondEntry i st) -> do
        let n = name i
        if n `elem` ["wish", "healingwish", "lunardance", "futuremove", "revivalblessing" {- slice 10x -}] then Right () else Left (who ++ show n ++ " is not a slot condition")
        if esDuration st == (if n == "revivalblessing" then 1 else 0) then Right () else Left (who ++ show n ++ " has a duration")
        -- slice 10x. data/moves.ts 15135-15138 (`duration: 1`) and battle.ts 2822-2838: the revive request's condition is added by the move, which flags its user, and goes with the
        -- revive action, so it is in the slot exactly while the side's active Pokemon waits to revive (a switch request that asks it)
        if n == "revivalblessing" && not (sHasActive s && maybe False ((== SwitchRevive) . monSwitchFlag) (slotMon s 0)) then Left (who ++ "revivalblessing without a flagged Pokemon") else Right ()
        if n `elem` ["healingwish", "lunardance"] && sLeft s >= SV.length (sMons s) && not (battleRevives dx b {- slice 10x: a revive can bring back the member whose faint the wish waits for -}) then Left (who ++ show n ++ " waits but nobody on the side has fainted") else Right ()
        if n == "wish"
          -- (view slice: 'esA' is the amount in its low 10 bits and the wisher's team index above them)
          then if (esA st .&. 1023) >= 1 && (esA st `shiftR` 10) >= 0 && (esA st `shiftR` 10) < SV.length (sMons s) && esB st >= 0 && esB st < 256 && (esB st == 255 || (turn - 1) `mod` 256 `elem` [esB st, (esB st + 1) `mod` 256])
                 then Right () else Left (who ++ "wish with amount " ++ show (esA st .&. 1023) ++ " by team member " ++ show (esA st `shiftR` 10) ++ " from turn " ++ show (esB st) ++ " at turn " ++ show turn)
          else Right ()
        if n == "futuremove"
          then if esA st >= 2 && (esA st >= 256 || turn <= esA st + 1) && esB st >= 0 && esB st < 32 && ((esB st `rem` 16) `quot` 8) /= playerIx p && (esB st `rem` 8) < 6 {- slice 10j: +16 is Doom Desire's -}
                 then Right () else Left (who ++ "future move due at turn " ++ show (esA st) ++ " with user " ++ show (esB st) ++ " at turn " ++ show turn)
          else Right ()) es
    -- slice 8f. Ability suppression (pokemon.ts 879-895) at a decision point. Nothing else can suppress an ability (Gastro Acid and
    -- Transform are not supported): a Pokemon not in play always is ignored, and one in play is ignored exactly when an unfainted
    -- Pokemon in play other than itself has Neutralizing Gas, unless its own ability is `cantsuppress`, it holds an Ability Shield, or it
    -- is the gas. The gas is never `ending` while its holder is in play.
    suppression = mapM_ one [Actor p i | p <- [P1, P2], i <- [0 .. SV.length (sMons (sideOf p b)) - 1]]
      where
        gasName = "neutralizinggas"
        -- (slice 10h: a gas holder under Gastro Acid does not count: pokemon.ts 891, `!pokemon.volatiles['gastroacid']`)
        gasHolders = [a | p <- [P1, P2], sHasActive (sideOf p b), let a = activeActor p b, not (monFainted (monOf b a)), not (monTransformed (monOf b a)), abilityId dx (monAbility (monOf b a)) == gasName
                        , not (SV.any (\(Volatile i _) -> i == fromEnum CGastroAcid) (monVolatiles (monOf b a)))]
        one a@(Actor p i) = do
          let m = monOf b a
              who = show p ++ " member " ++ show i ++ " (" ++ T.unpack (abilityId dx (monAbility m)) ++ "): "
              ignored = ignoringAbility dx b a
              -- (slice 10z: `this.hasItem('Ability Shield')` (pokemon.ts 888) is false while the item is ignored, `hasItem` asking `ignoringItem()` first (Embargo, Magic Room): a shield that is ignored protects nothing)
              immune = maybe False cnCantSuppress (dxAbilities dx V.!? monAbility m) || (holdsRaw dx "abilityshield" m && not (ignoringItem dx b m)) || abilityId dx (monAbility m) == gasName
              -- slice 10h: pokemon.ts 886, `if (this.volatiles['gastroacid']) return true`, after the `cantsuppress` return and before the Ability Shield and gas clauses
              gastro x = SV.any (\(Volatile gi _) -> gi == fromEnum CGastroAcid) (monVolatiles x)
              cantSup = maybe False cnCantSuppress (dxAbilities dx V.!? monAbility m)
              -- (slice 10x: pokemon.ts 883, a transformed Pokemon whose ability has `notransform` is ignored whatever the gas; the Pokemon that is a gas holder itself
              -- keeps no immunity from a transformed one: `gasHolders` leaves it out)
              noTransform = monTransformed m && maybe False (`cnHasFlag` "notransform") (dxAbilities dx V.!? monAbility m)
              expected = not (monActive m) || noTransform || (not cantSup && gastro m) || (any (/= a) gasHolders && not immune)
          if ignored == expected then Right () else Left (who ++ "ignoringAbility is " ++ show ignored ++ ", not " ++ show expected)
          if a `elem` gasHolders && esA (monAbilityState m) == 1 then Left (who ++ "an active Neutralizing Gas is ending at a decision point") else Right ()
    -- slice 7f. At a move request the moves offered are exactly the slots that every disabling effect allows at once, or Struggle (move 1)
    -- when there are none. The effects are the four whose onDisableMove disables slots (the rule of each, from its Showdown handler):
    -- an encore (every slot but the encored move, when the Pokemon knows it: data/conditions.ts encore.onDisableMove), a taunt (Status
    -- moves but Me First: taunt.onDisableMove), a live choicelock (every slot but the locked move) and an Assault Vest (Status moves);
    -- and a slot with no PP is unusable. Both directions are checked, so an effect that is missed and one that is applied twice both fail.
    disableRules = case request b of
      Awaiting MoveRequest _ _ -> mapM_ offerOk [p | p <- [P1, P2], sHasActive (sideOf p b), not (monFainted (activeMon p b))]
      _ -> Right ()
    offerOk p = do
      let m = activeMon p b
          slots = zip [1 :: Int ..] (SV.toList (monMoves m))
          allowedVis = [n | (n, ms) <- slots, slotAllowed dx b m ms]
          -- slice 10x. Imprison's hidden disable (data/moves.ts 9509-9515): the slots that share a move with the foe's Imprison user are not accepted, yet the request shows them
          -- enabled (pokemon.ts 1046-1048, a singles Pokemon being the last active one): with none enabled by the visible effects the request is Struggle's (`move 1`); with
          -- some, but every one of them imprisoned, `getMoves()` of `chooseMove` is empty and every move N is Struggle (side.ts 719-728)
          allowed = [n | (n, ms) <- slots, n `elem` allowedVis, not (imprisonedSlot b p ms)]
          -- slice 9d: a hard-locked Pokemon (lockedmove, twoturnmove, mustrecharge) is offered `move 1` alone, whatever disables its slots
          -- (`getMoveRequestData`: `getMoves(lockedMove)`, pokemon.ts 1110-1112)
          expected = if hardLocked m then [1] else if null allowedVis then [1] else if null allowed then map fst slots else allowed
          offered = nub [n | c <- legalChoices b p, n <- case c of Move k -> [k]; MoveTera k -> [k]; _ -> []]
      if sort offered == sort expected then Right ()
        else Left (show p ++ ": offered move slots " ++ show (sort offered) ++ " where the disabling effects allow " ++ show expected
              ++ " (the Pokemon's moves with PP and disabled flag, its volatiles, ability, item, base moves, the foe's moves: " ++ show ([(mvId (dxMoves dx V.! msMove ms), msPP ms, msDisabled ms) | ms <- SV.toList (monMoves m)], [condName (toEnum vi) | Volatile vi _ <- SV.toList (monVolatiles m)], abilityId dx (monAbility m), itemId dx (monItem m), [mvId (dxMoves dx V.! msMove ms) | ms <- SV.toList (monBaseMoves m)], [mvId (dxMoves dx V.! msMove ms) | ms <- SV.toList (monMoves (activeMon (other p) b))]) ++ ")")
    -- slice 7e. At a move request every Pokemon in play has had endTurn's DisableMove event (which drops a stale lock), so a live choicelock
    -- (1) is on a Pokemon holding a Choice item, with the locked move among its slots; and (2) leaves it no other move in 'legalChoices':
    -- the Move and MoveTera choices name the locked slot only, or the single Struggle choice when that slot has no PP left. (Switches stay.)
    choiceLocks = case request b of
      -- (slice 9d: a hard-locked Pokemon is offered move 1 alone, not the locked slot of its Choice lock: 'disableRules' checks it)
      Awaiting MoveRequest _ _ -> mapM_ lockOk [p | p <- [P1, P2], sHasActive (sideOf p b), choiceLockLive dx b (activeMon p b), not (hardLocked (activeMon p b))]
      _ -> Right ()
    lockOk p = do
      let m = activeMon p b
          locked = [esA st | Volatile i st <- SV.toList (monVolatiles m), i == fromEnum CChoiceLock]
          who = show p ++ ": a choicelock "
          slotOf n = monMoves m SV.!? (n - 1)
          named c = case c of Move n -> Just n; MoveTera n -> Just n; _ -> Nothing
          offered = [n | Just n <- map named (legalChoices b p)]
      if any (\l -> any ((== l) . msMove) (SV.toList (monMoves m))) locked then Right () else Left (who ++ "with the locked move not among the move slots")
      -- (slice 10x: a slot Imprison covers changes what is offered: when every slot the lock leaves is imprisoned, every move N is Struggle, which 'disableRules' checks)
      if any (imprisonedSlot b p) (SV.toList (monMoves m)) then Right () else
       if mustStruggle b p
        then if all (== 1) offered then Right () else Left (who ++ "with no usable move offers more than Struggle")
        else if all (\n -> fmap msMove (slotOf n) `elem` map Just locked) offered then Right () else Left (who ++ "that offers a move other than the locked one")
    -- The switch flag (slice 6a): only the Pokemon in the active slot has one (a fainted one is no longer 'isActive' there: faintMessages
    -- sets `isActive = false`); a self-switch move's flag (SwitchMove) is on an active Pokemon with HP, a faint's (SwitchForced) on a
    -- fainted one, an Eject Button's on an active one with HP and no item. A flag outlives no decision point except the switch request that asks for it, and a switch request asks exactly
    -- the sides whose active-slot Pokemon is flagged (and that have a Pokemon left).
    switchFlags = do
      let flagged p = [(i, m) | (i, m) <- zip [0 :: Int ..] (SV.toList (sMons (sideOf p b))), monSwitchFlag m /= NoSwitch]
      mapM_ (\(p, (i, m)) -> do
        if U.head (sSlots (sideOf p b)) == i then Right () else Left (show p ++ ": a switch flag on member " ++ show i ++ ", not the one in the active slot")
        case monSwitchFlag m of
          SwitchMove _ | monHp m <= 0 || not (monActive m) -> Left (show p ++ ": a self-switch flag on a Pokemon with no HP or off the field")
          -- slice 10x: a revive request's flag is on a live active Pokemon whose side has a fainted member to revive, and the slot condition that goes with it
          SwitchRevive | monHp m <= 0 || not (monActive m) || not (any monFainted (SV.toList (sMons (sideOf p b)))) ->
            Left (show p ++ ": a revive flag on a Pokemon with no HP, off the field, or whose side has nobody fainted")
          -- (an Eject Button's flag, slice 6c: set on a live active holder together with its use of the item, so the holder has no item)
          SwitchForced | not (monFainted m) && not (monActive m && monHp m > 0 && monItem m == noItem) ->
            Left (show p ++ ": a forced-switch flag on a Pokemon that has not fainted and is not an Eject Button holder that used its item")
          _ -> Right ())
        [(p, im) | p <- [P1, P2], im <- flagged p]
      case request b of
        Awaiting SwitchRequest a1 a2 -> do
          let want p = sLeft (sideOf p b) > 0 && not (null (flagged p))
          if (a1, a2) == (want P1, want P2) then Right () else Left ("a switch request asks " ++ show (a1, a2) ++ " but the flagged sides are " ++ show (want P1, want P2))
          if a1 || a2 then Right () else Left "a switch request that asks no side"
          mapM_ (\p -> if all isSwitch (legalChoices b p) then Right () else Left (show p ++ ": a choice other than a switch at a switch request")) [P1, P2]
        Awaiting _ _ _ -> if null (flagged P1) && null (flagged P2) then Right () else Left "a switch flag at a team preview or a move request"
        Finished _ -> Right ()
    isSwitch c = case c of Switch _ -> True; _ -> False
    -- Side conditions and the field. Showdown's @sideConditions@ is an object keyed by id, so an id appears once, in
    -- insertion order; each state took its @effectOrder@ from a counter that only grows, so the orders along the
    -- insertion order are strictly increasing, and the battle's counter is ahead of every state's order. Court Change keeps this: it
    -- moves the states themselves (data/moves.ts 3070-3093), and every side condition the engine has is in its list, so each side
    -- ends with the other's whole sequence (a state left behind would be followed by arrivals of lower order). Layers
    -- (Spikes 3, Toxic Spikes 2: the @onSideRestart@ guards, data/moves.ts) are in 1..max for exactly those
    -- conditions; other conditions have none. A weather or terrain that is absent has the empty state.
    conditions = do
      mapM_ sideConds [(P1, bP1 b), (P2, bP2 b)]
      let f = bField b
      pseudo <- pure (SV.toList (fPseudo f))
      if distinct [i | CondEntry i _ <- pseudo] then Right () else Left "a pseudo-weather appears twice"
      mapM_ (\(CondEntry i st) -> durationOk "pseudo-weather " (maybe "" cnId (dxFieldConds dx V.!? i)) i st) pseudo
      -- (clearWeather resets the state but keeps its target, so the empty state may have the bit set)
      if fWeather f == noCond && (fWeatherState f) {esHasTarget = False} /= noEffectState then Left "no weather but a weather state" else Right ()
      -- a weather in place has 1..8 turns left (5, or 8 with the setter's rock) and the countdown has not reached 0
      if fWeather f /= noCond then durationOk "weather " (maybe "" cnId (dxFieldConds dx V.!? fWeather f)) (fWeather f) (fWeatherState f) else Right ()
      if fTerrain f == noCond && (fTerrainState f) {esHasTarget = False} /= noEffectState then Left "no terrain but a terrain state" else Right ()
      -- a terrain in place has 1..8 turns left (5, or 8 with Terrain Extender)
      if fTerrain f /= noCond then durationOk "terrain " (maybe "" cnId (dxFieldConds dx V.!? fTerrain f)) (fTerrain f) (fTerrainState f) else Right ()
      let orders = [esOrder st | (_, s) <- [(P1, bP1 b), (P2, bP2 b)], CondEntry _ st <- SV.toList (sConds s)]
            ++ [esOrder st | CondEntry _ st <- pseudo]
            ++ [esOrder st | (_, s) <- [(P1, bP1 b), (P2, bP2 b)], m <- SV.toList (sMons s)
                           , st <- [monStatusState m, monAbilityState m, monItemState m] ++ [v | Volatile _ v <- SV.toList (monVolatiles m)]]
      -- the first state takes order 0, so before any state exists the counter 0 is ahead of the default order 0
      if all (< max 1 (bEffectOrder b)) orders then Right () else Left ("an effect order reaches the battle's counter " ++ show (bEffectOrder b))
    sideConds (p, s) = do
      let es = SV.toList (sConds s)
          who = show p ++ " side condition "
      if distinct [i | CondEntry i _ <- es] then Right () else Left (who ++ "appears twice")
      let orders = [esOrder st | CondEntry _ st <- es]
      if and (zipWith (<) orders (drop 1 orders))
        then Right ()
        else Left (who ++ "effect orders " ++ show orders ++ " are not strictly increasing")
      mapM_ (\(CondEntry i st) -> do
        let name = maybe "" cnId (dxFieldConds dx V.!? i)
            layers = esA st
            bound = lookup name [("spikes", 3), ("toxicspikes", 2)]
        case bound of
          Just hi | layers < 1 || layers > hi -> Left (who ++ show name ++ " has " ++ show layers ++ " layers, outside 1.." ++ show hi)
          Nothing | layers /= -1 -> Left (who ++ show name ++ " has layers " ++ show layers)
          _ -> Right ()
        durationOk who name i st) es
    distinct xs = length xs == length (nub xs)
    -- A condition with a duration (condition.duration, data/moves.ts) is in place only with 1 or more turns left: the
    -- residual countdown ends it at 0. Its duration is at most the static one, except the screens, whose
    -- durationCallback gives 8 with a Light Clay user (the weathers: 8 with their rock, the terrains with Terrain Extender). A condition with no duration has none.
    durationOk who name i st = do
      let base = maybe 0 cnDuration (dxFieldConds dx V.!? i)
          hi = if name `elem` ["reflect", "lightscreen", "auroraveil", "sunnyday", "raindance", "sandstorm", "snowscape", "electricterrain", "grassyterrain", "mistyterrain", "psychicterrain"] then 8 else base
          d = esDuration st
      if (base == 0 && d /= 0) || (base /= 0 && (d < 1 || d > hi))
        then Left (who ++ show name ++ " has duration " ++ show d ++ ", outside its bounds (static " ++ show base ++ ")")
        else Right ()
    ask p asked = case (asked, null (legalChoices b p)) of
      (True, True) -> Left (show p ++ " is asked but has no legal choices")
      (False, False) -> Left (show p ++ " is not asked but has legal choices")
      _ -> Right ()
    side (p, s) = do
      mapM_ (mon p (sTeraUsed s)) (SV.toList (sMons s))
      -- Terastallization: at most one member is terastallized, and none unless the side has used its Tera (a member that
      -- fainted lost `terastallized` but the side keeps having used it)
      let terad = length (filter monTerastallized (SV.toList (sMons s)))
      if terad <= 1 && (sTeraUsed s || terad == 0)
        then Right ()
        else Left (show p ++ ": " ++ show terad ++ " terastallized members with sTeraUsed " ++ show (sTeraUsed s))
      -- slice 8b: side.totalFainted counts the faints (battle.ts 2601), and a faint is final, so it is the number of fainted members
      let fallen = length (filter monFainted (SV.toList (sMons s)))
      -- (slice 10x: a faint is final but for Revival Blessing (battle.ts 2822-2838), which brings a member back and leaves the count: a side with the move may have more faints than fainted members)
      if sTotalFainted s == fallen || (sTotalFainted s > fallen && battleRevives dx b) then Right () else Left (show p ++ ": totalFainted " ++ show (sTotalFainted s) ++ " with " ++ show fallen ++ " fainted members")
      -- a Supreme Overlord holder's count is the faints at its switch-in: at most 5, and at most the faints so far
      -- (only a Pokemon in play: `clearVolatile` puts `ability = baseAbility` back on a Pokemon that left but keeps its ability state (pokemon.ts 1544, 1581), which `switchIn` makes
      -- fresh (battle-actions.ts 185). So a benched Overlord holder that Skill Swap had given Berserk may still carry that state's `checkedBerserk`, which the engine keeps in the same slot)
      mapM_ (\m -> if monActive m && abilityId dx (monAbility m) == "supremeoverlord" && esA (monAbilityState m) > min 5 (sTotalFainted s)
                     then Left (show p ++ ": Supreme Overlord with fallen " ++ show (esA (monAbilityState m)) ++ " and totalFainted " ++ show (sTotalFainted s)) else Right ())
        (SV.toList (sMons s))
      -- a Tera choice is legal only together with the move of the same slot
      let cs = legalChoices b p
      if and [Move n `elem` cs | MoveTera n <- cs] then Right () else Left (show p ++ ": a Tera choice without its move")
    mon p sTeraUsed' m = do
      let who = show p ++ " " ++ show (monSpecies m) ++ ": "
          bad what = Left (who ++ what)
      if monHp m < 0 || monHp m > monMaxHp m then bad ("hp " ++ show (monHp m) ++ " outside 0.." ++ show (monMaxHp m)) else Right ()
      mapM_ (\ms -> if msPP ms < 0 || msPP ms > msMaxPP ms then bad ("pp " ++ show (msPP ms) ++ " outside 0.." ++ show (msMaxPP ms)) else Right ())
        (SV.toList (monMoves m))
      let bs = monBoosts m
          stages = [bsAtk bs, bsDef bs, bsSpa bs, bsSpd bs, bsSpe bs, bsAccuracy bs, bsEvasion bs]
      if any (\x -> x < -6 || x > 6) stages then bad ("stage outside -6..6: " ++ show stages) else Right ()
      -- slice 8a: only a Dauntless Shield holder has spent the boost
      -- (slice 9c: Skill Swap can hand the ability to a Pokemon whose set has another, and it spends the boost there; nothing resets it)
      -- (the tightest rule the state supports: the boost is spent only by a holder, and the ability reaches a Pokemon that has none of its own only by Skill Swap (Worry Seed
      -- gives Insomnia). So a Pokemon with the boost has the ability now, or its set has it, or a Skill Swap is in play (a Pokemon may have held it and swapped it back, which
      -- no single state tells apart) and some Pokemon in the battle has it as its set, base or current ability)
      let shield x = any (\f -> abilityId dx (f x) == "dauntlessshield") [monAbility, monSetAbility, monBaseAbility]
          -- (slice 10h: Role Play, Entrainment, Doodle and Trace copy an ability too: abilities.ts 5120, moves.ts 15328, 4865, 3819)
          skillSwapIn = abilityMoverIn dx b
      if monShieldBoost m && not (shield m || (skillSwapIn && any shield (concatMap (SV.toList . sMons) [bP1 b, bP2 b]))) then bad "a Dauntless Shield boost on another ability" else Right ()
      if monFainted m && monHp m /= 0 then bad "fainted with hp > 0" else Right ()
      -- slice 9 base: the per-turn state (docs/handlers.md, 9-base findings). `endTurn` (battle.ts 1690-1727) puts it in order for the Pokemon
      -- in play just before the move request: a request after it finds no Pokemon newly switched, no move result of this turn, every attacker of
      -- the Pokemon still in play and no longer `thisTurn`, and (past turn 1) the item, raised and lowered flags down. A Pokemon on the bench had its
      -- `attackedBy` emptied by `clearVolatile` (a fainted one's holds what the faint's own hit pushed). A trapped Pokemon is a hard-locked one (no
      -- other trapping exists yet: 9c adds it). Nothing makes a Pokemon stale (the eat path and Skill Swap are 9h and 9c), `pendingStaleness` is only
      -- ever `internal` (`setItem` with no source), and sleep has no way in before 9b.
      let moveRequest = case request b of Awaiting MoveRequest _ _ -> True; _ -> False
          inPlay = monActive m && not (monFainted m)
      -- (slice 10x: a revived member keeps what its faint's hit pushed: nothing clears `attackedBy` at the revive)
      if not (monActive m) && not (monFainted m) && not (SV.null (monAttackedBy m)) && not (battleRevives dx b) then bad "a benched Pokemon with attackedBy entries" else Right ()
      if moveRequest && inPlay && any (\at -> atThisTurn at || not (monActive (monOf b (atSource at)))) (SV.toList (monAttackedBy m))
        then bad "an attackedBy entry that is thisTurn or from a Pokemon that is not in play, at a move request" else Right ()
      if moveRequest && inPlay && (monNewlySwitched m || monMoveThisTurnResult m /= MoveUndefined)
        then bad "newlySwitched, or a move result this turn, at a move request" else Right ()
      if moveRequest && inPlay && bTurn b >= 2 && (monUsedItemThisTurn m || monStatsRaisedThisTurn m || monStatsLoweredThisTurn m)
        then bad "usedItemThisTurn, statsRaisedThisTurn or statsLoweredThisTurn at a move request past turn 1" else Right ()
      -- (slice 9c: pokemon.trapped is what endTurn's TrapPokemon event and a hard lock left: a Pokemon that is not a Ghost type is trapped by a Fairy Lock in play and by
      -- a partiallytrapped volatile whose source is in play, 'NFairyLockTrap' and 'NPartiallyTrappedTrap', and (slice 10f) by Ingrain, and by nothing else)
      let ghostM = hasTypeNamed dx "Ghost" m
          fairyUp = any (\(CondEntry i _) -> Just i == M.lookup "fairylock" (dxFieldIx dx)) (SV.toList (fPseudo (bField b)))
          partialUp = or [monActive (monOf b (Actor (if code >= 8 then P2 else P1) (code `rem` 8))) | Volatile i st <- SV.toList (monVolatiles m), i == fromEnum CPartiallyTrapped, let code = esA st]
          -- slice 10b: a Shed Shell holder (not ignoring the item) is untrapped by its own TrapPokemon handler, which runs last (priority -10, items.ts 5657-5665:
          -- `pokemon.trapped = false`), after Fairy Lock's and the binding volatile's (priority 0)
          shedShell = monItem m /= noItem && itemId dx (monItem m) == "shedshell" && not (ignoringItem dx b m)
          trappedExpected = hardLocked m || (not shedShell && not ghostM && (fairyUp || partialUp || ingrained || trapVolatile || abilityTrap))
          -- (slice 10f: Ingrain's `onTrapPokemon` (data/moves.ts 9630-9632) traps its holder too)
          ingrained = any (\(Volatile i _) -> i == fromEnum CIngrain) (SV.toList (monVolatiles m))
          -- (slice 10g: the other sources, which `TrapPokemon` (battle.ts 1743-1744) gathers: the @trapped@ volatile (Mean Look, Spirit Shackle, No Retreat: conditions.ts 208), and a
          -- foe's Shadow Tag on a Pokemon without it, Arena Trap on a grounded one, Magnet Pull on a Steel type (abilities.ts 4157, 196, 2517), each only while both are in play
          -- (`isAdjacent`, pokemon.ts 2050-2054: neither has fainted). A Ghost type cannot be trapped at all (`tryTrap`, pokemon.ts 1629, 2291).)
          trapVolatile = any (\(Volatile i _) -> i == fromEnum CTrapped) (SV.toList (monVolatiles m))
          abilityTrap = foeTrapsByAbility dx b p
      if moveRequest && inPlay && monTrapped m /= trappedExpected then bad ("trapped " ++ show (monTrapped m) ++ " at a move request, but the lock and the traps in play give " ++ show trappedExpected) else Right ()
      -- (slice 9c: Skill Swap makes its foe-side target externally stale (`volatileStaleness`), until it leaves the field)
      -- (slice 9h: the eat path promotes a pending internal staleness for a restorative berry (Sitrus Berry), so an internally stale Pokemon has eaten one;
      -- nothing makes a Pokemon externally stale before Skill Swap and Worry Seed (9c), or a Leppa Berry that is not on the whitelist)
      -- (slice 10j: Floral Healing and Heal Pulse make the Pokemon they heal on the foe's side externally stale, `target.staleness = 'external'`, data/moves.ts 5841, 8422: so a
      -- Pokemon is stale in that way only when a Pokemon of the other side's team knows one of them.)
      -- A Magic Bounce holder on the foe's team sends the move back (abilities.ts 2440-2460: both are reflectable): then the Pokemon of the user's team is healed by the foe.
      let knowsHeal sd = or [mvId (dxMoves dx V.! msMove ms) `elem` ["floralhealing", "healpulse", "copycat", "instruct", "mimic", "metronome" {- slice 10z: both have the metronome flag, moves.ts 11804-11815 -}] | x <- SV.toList (sMons sd), ms <- SV.toList (monMoves x) ++ SV.toList (monBaseMoves x)]
          -- (slice 10x, stacking: Copycat calls the last move used in the battle and Instruct repeats a move, so either can be the heal: moves.ts copycat, instruct)
          -- (slice 10z: a foe that has transformed since still used its own base moves: 'monBaseMoves'; and a Mimic copies the heal the target just used into a slot of its own, which a later use heals the target with: moves.ts mimic 11848)
          bounceOn sd = any (\x -> any (\f -> abilityId dx (f x) == "magicbounce") [monAbility, monSetAbility, monBaseAbility]) (SV.toList (sMons sd))
          -- (slice 10x, stacking: a foe that transformed into the heal's knower (a Transform copies the moves of the target, which is on this side) heals this side's Pokemon too)
          transformOn sd = any (\x -> any (\ms -> mvId (dxMoves dx V.! msMove ms) == "transform") (SV.toList (monMoves x) ++ SV.toList (monBaseMoves x)) || abilityId dx (monSetAbility x) == "imposter") (SV.toList (sMons sd))
          -- (slice 10z: a foe that took the Magic Bounce of a holder on this side during the battle held it when it sent the heal back: Entrainment bounced by the holder gives the user the
          -- holder's ability (moves.ts entrainment, `reflectable`; abilities.ts 2440-2460), and Skill Swap, Role Play, Doodle and Trace copy it (moves.ts skillswap, roleplay, doodle; abilities.ts trace), and Metronome may call any of them;
          -- the borrowed ability is gone by the check, once the foe has switched out)
          copiesAbility sd = or [mvId (dxMoves dx V.! msMove ms) `elem` ["entrainment", "skillswap", "roleplay", "doodle", "metronome"] | x <- SV.toList (sMons sd), ms <- SV.toList (monMoves x) ++ SV.toList (monBaseMoves x)]
            || any (\x -> any (\f -> abilityId dx (f x) == "trace") [monAbility, monSetAbility, monBaseAbility]) (SV.toList (sMons sd))
          healedByFoe = knowsHeal (sideOf (other p) b) || (knowsHeal (sideOf p b) && (bounceOn (sideOf (other p) b) || transformOn (sideOf (other p) b) || (bounceOn (sideOf p b) && (copiesAbility (sideOf (other p) b) || copiesAbility (sideOf p b) {- an Entrainment or Skill Swap of this side's holder gives the foe the ability -}))))
      -- (slice 10c: Leppa Berry's staleness is external (moves.ts 1929, 5762, 13459; rulesets.ts 2489): Bug Bite and Pluck make the berry's former holder externally stale, and
      -- Fling the target of a flung one, when the berry is eaten. Only a battle with a Leppa Berry in a set has it)
      let leppaSet = any (\sd -> any (\ix -> ix /= noItem && itemId dx ix == "leppaberry") (U.toList (sSetItems sd))) [bP1 b, bP2 b]
          externalOk = leppaSet || healedByFoe
      if (monStaleness m == StaleExternal && not externalOk) || (monStaleness m /= StaleNone && not (monAteBerry m) && not (monStaleness m == StaleExternal && externalOk)) || (monVolatileStaleness m && not (monActive m && not (monFainted m))) || monPendingStaleness m == StaleExternal
        then bad ("a stale Pokemon (staleness, pending, volatile staleness, ate a berry, active, fainted, Leppa in a set, healed by the foe; item, last item, ability; moves, base moves; species, turn): "
                  ++ show (monStaleness m, monPendingStaleness m, monVolatileStaleness m, monAteBerry m, monActive m, monFainted m, leppaSet, healedByFoe)
                  ++ show (itemId dx (monItem m), itemId dx (monLastItem m), abilityId dx (monAbility m))
                  ++ show ([mvId (dxMoves dx V.! msMove ms) | ms <- SV.toList (monMoves m)], [mvId (dxMoves dx V.! msMove ms) | ms <- SV.toList (monBaseMoves m)])
                  ++ show (monSpecies m, bTurn b)
                  ++ " all moves, own side then the foe's, each as (moves, base moves): "
                  ++ show [[([mvId (dxMoves dx V.! msMove ms) | ms <- SV.toList (monMoves x)], [mvId (dxMoves dx V.! msMove ms) | ms <- SV.toList (monBaseMoves x)]) | x <- SV.toList (sMons (sideOf q b))] | q <- [p, other p]])
        else Right ()
      if monActiveMoveActions m < 0 then bad "a negative activeMoveActions" else Right ()
      -- slice 9b: sleep. Its status state holds the counter (esA, `time`) and the start time (esB, `startTime`): a sleeper has 1 <= time <= startTime
      -- <= 4 (the start is random(2, 5) or Rest's fixed time, and a counter that reaches 0 wakes the Pokemon before it moves); a Pokemon with a
      -- start time that is not asleep fainted asleep (the status is `fnt`, or `''` once replaced: those assignments leave the state alone), and
      -- keeps the state it had
      let sleepState = esB (monStatusState m) /= -1
          sleepTimeOk = esA (monStatusState m) >= 1 && esA (monStatusState m) <= esB (monStatusState m) && esB (monStatusState m) <= 4
      if monStatus m == StatusSlp && not (sleepState && sleepTimeOk) then bad ("asleep with the state " ++ show (monStatusState m)) else Right ()
      if sleepState && monStatus m `notElem` [StatusSlp, StatusFainted, StatusNone] then bad ("a sleep state with the status " ++ show (monStatus m)) else Right ()
      -- (the one exception is Rest on a Pokemon holding a Lum Berry: setStatus runs `AfterSetStatus`, the berry eats and cures the sleep (items.ts 3563-3566, pokemon.ts
      -- 1768; Recycle can have put the Lum back in hand, which clears `lastItem`), and only then does rest.onHit set `statusState.time = 3; startTime = 3` (moves.ts 14988-14994), on the fresh state of a Pokemon with no status)
      -- (slice 10z, narrowing 10j's "the Pokemon knows Rest": the state is written by a Rest (moves.ts 14988-14994) that a Lum Berry cured inside its setStatus, so the battle has a Lum Berry
      -- (every item comes from a set: Trick, Recycle, Pickup, Bug Bite only move them) and a Rest that some Pokemon knows or knew (its user, or a Copycat or Instruct that calls it, or a Transform
      -- or Mimic that copied it). Besides 9j's holder or former holder of a Lum, the berry may be gone from both slots by then: another item replaced `lastItem` later, or a foe's Pickup took the
      -- Lum out of it, abilities.ts 3263-3279)
      let lumSet = any (\sd -> any (\ix -> ix /= noItem && itemId dx ix == "lumberry") (U.toList (sSetItems sd))) [bP1 b, bP2 b]
          restKnown = or [mvId (dxMoves dx V.! msMove ms) == "rest" | sd <- [bP1 b, bP2 b], x <- SV.toList (sMons sd), ms <- SV.toList (monMoves x) ++ SV.toList (monBaseMoves x)]
          restThenLum = monStatus m == StatusNone && esA (monStatusState m) == 3 && esB (monStatusState m) == 3
            && (itemId dx (monLastItem m) == "lumberry" || itemId dx (monItem m) == "lumberry" || (lumSet && restKnown))
      if sleepState && monStatus m /= StatusSlp && not (monFainted m) && not restThenLum && not (battleRevives dx b) then bad ("a sleep state on a Pokemon that is neither asleep nor fainted: " ++ show (monStatus m, monStatusState m, itemId dx (monItem m), itemId dx (monLastItem m), abilityId dx (monAbility m))) else Right ()
      -- (slice 10x: a revived member has `status = ''` and keeps the state its faint left, battle.ts 2828-2829)
      if sleepState && monStatus m /= StatusSlp && not sleepTimeOk then bad ("a stale sleep state " ++ show (monStatusState m)) else Right ()
      -- Only while the battle goes on. Once it has ended, `resolveFaints` returns at once (`if (this.ended) return;`,
      -- battle.ts 2563), but the action's phazing loop still drags a Pokemon in (2866-2873), with no check of `ended`. A Pokemon
      -- dragged onto Stealth Rock after the last foe fainted (a Rocky Helmet against Dragon Tail) stays at 0 HP, not fainted,
      -- and Showdown's final state shows it so.
      if monHp m == 0 && not (monFainted m) && bResult b == Ongoing then bad "hp 0 but not fainted" else Right ()
      if monStatus m == StatusFainted && monHp m /= 0 then bad "status fnt with hp > 0" else Right ()
      -- statuses: toxic's stage is in 0..15 exactly while badly poisoned (its onStart sets 0, residual stops at
      -- 15); the other statuses and a cured Pokemon have a fresh statusState (no stage); only a Pokemon that
      -- fainted badly poisoned keeps a stale stage (faint and the fnt / '' assignments leave statusState alone)
      let stage = esA (monStatusState m)
      -- the volatiles: flinch (duration 1) and the volatiles of Protosynthesis, Quark Drive and Unburden (no duration).
      -- A volatile of an ability lives only on a holder of that ability; the Paradox ones have a best stat in 0..4 and
      -- a fromBooster flag that is 1 only after Booster Energy was used. Trick or Thief can then give the holder another item,
      -- but never a Booster Energy if it has the Paradox tag (boosterenergy.onTakeItem refuses that receiver). The four
      -- untagged holders (Gouging Fire, Raging Bolt, Iron Boulder, Iron Crown) can receive one and keep it in sun or
      -- Electric Terrain, where it is not used.
      let flinched = any (\(Volatile i _) -> i == fromEnum CFlinch) (SV.toList (monVolatiles m))
          chilled = any (\(Volatile i _) -> i == fromEnum CChillyReception) (SV.toList (monVolatiles m))
          volatileOk (Volatile i st)
            | i == fromEnum CFlinch = esDuration st == 1
            | i == fromEnum CProtosynthesis = ability "protosynthesis" && esDuration st == 0 && esA st >= 0 && esA st <= 4 && boosterOk st
            | i == fromEnum CQuarkDrive = ability "quarkdrive" && esDuration st == 0 && esA st >= 0 && esA st <= 4 && boosterOk st
            | i == fromEnum CUnburden = ability "unburden" && esDuration st == 0
            -- roost: one turn (duration 1), and the state keeps the species' types as they were (typeWas, esA and esB)
            | i == fromEnum CRoost = esDuration st == 1
            -- chilly reception: one turn (duration 1); its priorityChargeMove action adds it
            | i == fromEnum CChillyReception = esDuration st == 1
            -- slice 7a: stall (a protect move's counter) is 3 tripled up to 729, and lasts one or two turns (duration 2, 1 after a
            -- residual). Protect, Spiky Shield, Baneful Bunker and Endure last the turn they are added (duration 1) and end at its
            -- Residual, so no decision point but a mid-turn switch request, or the end of the battle, sees one
            | i == fromEnum CStall = esA st `elem` [3, 9, 27, 81, 243, 729] && esDuration st `elem` [1, 2]
            -- (a pivot or an Eject Button that switches its holder out mid-turn leaves a request while the foe's protect volatile, or
            -- Endure, is still up: the move that triggered it was not blocked by it, as it hit the Endure holder or went around)
            | i `elem` map fromEnum [CProtect, CSpikyShield, CBanefulBunker, CEndure] = esDuration st == 1 && (midTurnRequest || finished)
            -- slice 7e: choicelock has no duration; its state is the locked move (a Dex move index, or -1 for Struggle)
            | i == fromEnum CChoiceLock = esDuration st == 0 && esA st >= (-1) && esA st < V.length (dxMoves dx)
            -- slice 7c. encore: 3 turns, or 4 when the target had no move queued, counting down; esA is the encored move, one of
            -- the Pokemon's own slots. taunt: 3 or 4 turns.
            | i == fromEnum CEncore = esDuration st >= 1 && esDuration st <= 4 && any ((== esA st) . msMove) (monMoves m)
            | i == fromEnum CTaunt = esDuration st >= 1 && esDuration st <= 4
            -- substitute (slice 7b): only an active Pokemon with HP has one, it has no duration, and its HP is in 1..floor(maxhp / 4): it
            -- starts at the quarter (onStart) and the cost of making it leaves the holder with more than that, and a hit takes it down
            -- to 0, where it goes
            -- (a holder that fainted as the battle ended, its own Life Orb recoil or a residual that ended it, is queued to faint but not resolved: `resolveFaints` returns at once
            -- once the battle has ended, battle.ts 2563, so it is at 0 HP, unfainted, with its volatiles)
            | i == fromEnum CSubstitute = ((monActive m && not (monFainted m) && monHp m > 0) || (finished && monFaintQueued m && monHp m <= 0)) && esDuration st == 0 && esA st >= 1
              -- (slice 10z: a Baton Pass or Shed Tail hands its Substitute on with the HP it had, `{...pokemon.volatiles[i]}` (pokemon.ts 1274), made from the maximum HP of the member that
              -- made it, a quarter of it, which another member of the side need not have)
              && esA st <= maximum (monMaxHp m : [monMaxHp x | x <- SV.toList (sMons (sideOf p b))]) `quot` 4
            -- slice 8b: flashfire has no duration and lives only on a holder of the ability (the ability's End removes it on a switch-out and a faint)
            | i == fromEnum CFlashFire = ability "flashfire" && esDuration st == 0
            -- slice 9b. confusion: no duration, only an active Pokemon with HP has it (a switch-out and a faint clear it), and its counter is 1..5 (random(2, 6)
            -- counted down; at 0 it ends before the move). attract: no duration, an active Pokemon with HP; its source is a Pokemon of the other side
            -- (esA = side * 8 + position, 'Engine.Dispatch.actorCode') of the other gender (a man and a woman, attract's onStart)
            | i == fromEnum CConfusion = live && esDuration st == 0 && esA st >= 1 && esA st <= 5
            | i == fromEnum CAttract = live && esDuration st == 0 && esA st >= 0 && esA st < 16 && attractSourceOk (esA st)
            -- slice 9c: the volatile moves. Each lives on an active Pokemon with HP; the ones with no countdown have duration 0. Heal Block lasts 5 turns (2 from Psychic
            -- Noise), Throat Chop 2, Magnet Rise 5, partial trapping 5 or 6 (`random(5, 7)`), each counting down to 1 (0 ends it). Leech Seed's 'esA' is its source's side
            -- (0 or 1), a partial trap's the source Pokemon's side and position (side * 8 + position), Stockpile's 'esA' its layers (1..3) and 'esB' the counts of the
            -- stages that moved (def * 4 + spd, each at most the layers)
            | i == fromEnum CHealBlock = inPlay' && esDuration st >= 1 && esDuration st <= 5
            | i == fromEnum CLeechSeed = inPlay' && esDuration st == 0 && esA st `elem` [0, 1]
            | i `elem` map fromEnum [CSaltCure, CCurse, CDestinyBond, CSmackDown, CFocusEnergy] = inPlay' && esDuration st == 0
            -- slice 10x: imprison (data/moves.ts 9503): no duration, no state, on an active Pokemon with HP (its user)
            | i == fromEnum CImprison = inPlay' && esDuration st == 0
            | i == fromEnum CThroatChop = inPlay' && esDuration st >= 1 && esDuration st <= 2
            | i == fromEnum CMagnetRise = inPlay' && esDuration st >= 1 && esDuration st <= 5
            | i == fromEnum CStockpile = inPlay' && esDuration st == 0 && esA st >= 1 && esA st <= 3 && esB st `quot` 4 <= esA st && esB st `rem` 4 <= esA st
            -- slice 10h: Power Trick and Gastro Acid live on an active Pokemon with HP and have no duration or state
            | i `elem` map fromEnum [CPowerTrick, CGastroAcid] = inPlay' && esDuration st == 0
            -- (slice 10e: 'esB' is its @boundDivisor@, 6 with the source's Binding Band at the start, else 8; the duration is 8 with a Grip Claw)
            -- (view slice: the low 4 bits of 'esB' are the divisor; the rest is the move that set the trap plus 1 (0: none), which the `-damage` line names)
            | i == fromEnum CPartiallyTrapped = inPlay' && esDuration st >= 1 && esDuration st <= 8 && (esA st `quot` 8) `elem` [0, 1] && esA st `rem` 8 < 6 && (esB st .&. 15) `elem` [6, 8] && esB st `quot` 16 <= V.length (dxMoves dx)
            -- slice 9d. lockedmove: duration 2, and 1 after a residual (2 only before it, in a mid-turn request or a finished battle; a
            -- restart sets it to 2 again); `trueDuration` (esA) is 2 or 3 at the start and counts down, never past 0; the move (esB) is one the
            -- Pokemon knows. mustrecharge and twoturnmove: duration 2, or 1 after a residual. The charge moves' volatiles: no duration, except
            -- phantomforce's 2 (1 after a residual); each lives with the twoturnmove of its move, which ends it (`onEnd`), and the twoturnmove
            -- needs it (it ends only through its own End, which removes it)
            | i == fromEnum CLockedMove = lockDurationOk st && esA st >= 0 && esA st <= 3 && knows m (esB st)
            | i == fromEnum CMustRecharge = lockDurationOk st
            -- (a mid-turn request can come after the second turn's move took its own volatile, which `onTryMove` removes, and before the
            -- Residual that ends the twoturnmove: the pairing is only required at a move request)
            | i == fromEnum CTwoTurnMove = lockDurationOk st && knows m (esA st) && (not moveRequest || fromEnum (charged (esA st)) `elem` ids)
            | i `elem` map fromEnum [CMeteorBeam, CSolarBeam, CSolarBlade] = esDuration st == 0 && fromEnum CTwoTurnMove `elem` ids
            | i == fromEnum CPhantomForce = lockDurationOk st && fromEnum CTwoTurnMove `elem` ids
            -- slice 9f. counter and mirrorcoat: added by the beforeTurnMove action of a holder that knows the move, they last the turn (duration 1) and
            -- end at its Residual, so no move request sees one. Until a hit is recorded the state is (damage 0, slot null = -1); after it the damage is
            -- twice a hit's damage and the slot is the attacker's side.
            | i == fromEnum CCounter || i == fromEnum CMirrorCoat =
                esDuration st == 1 && not moveRequest && knowsNamed (if i == fromEnum CCounter then "counter" else "mirrorcoat")
                  && ((esA st == 0 && esB st == -1) || (esA st >= 0 && even (esA st) && esB st `elem` [0, 1]))
            -- slice 9i: the Metronome volatile has no duration; esA is numConsecutive and esB the last move (a dex index, -1 for none, -2 Struggle).
            -- It is added by the item's onStart and removed at the next TryMove once the item is gone (a Knock Off leaves it until then).
            | i == fromEnum CMetronome = esDuration st == 0 && esA st >= 0 && esB st >= (-2) && esB st < V.length (dxMoves dx)
            -- slice 10c: the micleberry volatile (items.ts 4095-4107): duration 2 when added, 1 after a residual; only a Pokemon in play has it, and its eating took the berry
            | i == fromEnum CMicleBerry = inPlay' && esDuration st >= 1 && esDuration st <= 2
            -- slice 10e: the gem volatile (conditions.ts 467-475, `duration: 1`, no state): added by a Normal Gem holder's attack, it ends at that turn's Residual, so no
            -- move request sees one
            | i == fromEnum CGem = esDuration st == 1 && not moveRequest
            -- slice 10f. The volatiles of the charge, grounding, accuracy and volatile moves (data/moves.ts @condition@ blocks), each held by an active Pokemon with HP.
            -- Fly, Bounce, Dig and Dive: duration 2, 1 after a residual (as phantomforce), each living with the twoturnmove of its move. Freeze Shock, Ice Burn and Electro
            -- Shot: no duration, the same pairing. Aqua Ring, Ingrain, Charge, Defense Curl, Minimize and Glaive Rush have no duration (Charge ends after an Electric move,
            -- Glaive Rush at its holder's next move). Beak Blast, Focus Punch and Burning Bulwark last the turn they are added (duration 1) and end at its Residual, so a
            -- move request sees none; Beak Blast and Focus Punch are added by the priority-charge action of a holder that knows the move, and Focus Punch's state is its
            -- lost focus (1, or -1 while nothing hit the holder). Disable lasts 5 turns, 4 when the target had a move queued or is the one moving (Cursed Body), counting down
            -- to 1, and remembers a move the holder knows. Fury Cutter: duration 1 or 2, the multiplier (esA) 1, 2 or 4, the holder knows the move. Lock-On: duration 2 or
            -- 1 after a residual, and its state names the Pokemon it locked on (side * 8 + position). Ally Switch: duration 2 or 1, the counter (esA) 3 tripled up to 729.
            -- Follow Me's volatile is never added in singles (its onTry fails the move).
            | i `elem` map fromEnum [CFly, CBounce, CDig, CDive] = lockDurationOk st && fromEnum CTwoTurnMove `elem` ids
            | i `elem` map fromEnum [CFreezeShock, CIceBurn, CElectroShot] = esDuration st == 0 && fromEnum CTwoTurnMove `elem` ids
            -- (livePlay: a battle that ends mid-turn leaves its last Pokemon at 0 HP and not fainted, battle.ts 2563: `resolveFaints` returns once it has ended)
            | i `elem` map fromEnum [CAquaRing, CIngrain, CCharge, CDefenseCurl, CMinimize, CGlaiveRush] = livePlay && esDuration st == 0
            | i == fromEnum CBeakBlast = livePlay && esDuration st == 1 && not moveRequest && knowsNamed "beakblast"
            | i == fromEnum CFocusPunch = livePlay && esDuration st == 1 && not moveRequest && knowsNamed "focuspunch" && esA st `elem` [-1, 1]
            | i == fromEnum CBurningBulwark = livePlay && esDuration st == 1 && (midTurnRequest || finished)
            -- (slice 10h, stacking: Disable's `onStart` accepts the last move whose slot no longer holds it, moves.ts 3680-3690 loops over the slots without requiring a match; Mimic and
            -- Sketch put the copied move in the user's slot (moves.ts 11848, 16557), so the move that stays is Mimic's or Sketch's own id; slice 10x: and a Transform replaces the slots,
            -- the base ones being 'monBaseMoves')
            | i == fromEnum CDisable = livePlay && esDuration st >= 1 && esDuration st <= 5 && (knows m (esA st) || esA st `elem` [ix | n <- ["mimic", "sketch"], Just ix <- [M.lookup n (dxMoveIx dx)]] || any ((== esA st) . msMove) (SV.toList (monBaseMoves m)))
            -- (slice 10x, stacking: Copycat calls the last move used, Instruct repeats it and Transform, Mimic and Sketch copy it, so a Pokemon that does not (or no longer) know Fury Cutter can run it: 'callerIn')
            | i == fromEnum CFuryCutter = livePlay && esDuration st >= 1 && esDuration st <= 2 && esA st `elem` [1, 2, 4] && (knowsNamed "furycutter" || callerIn dx b)
            | i == fromEnum CLockOn = livePlay && esDuration st >= 1 && esDuration st <= 2 && esA st >= 0 && esA st < 16
            | i == fromEnum CAllySwitch = livePlay && esDuration st >= 1 && esDuration st <= 2 && esA st `elem` [3, 9, 27, 81, 243, 729]
            -- slice 10g (the line is data/moves.ts or data/conditions.ts). trapped (conditions.ts 208) has no duration; its link ('esB', an 'actorCode') is checked beside the other Pokemon
            -- ('trapRules'), -1 for No Retreat's own. trapper is the other end of a link and always has one. noretreat (12797) and torment (19708) have none. perishsong (13238)
            -- lasts 4 turns and counts down to 1 (0 ends it, fainting the holder). yawn (21144) lasts 2 and its 'esA' is the source's code. uproar (20217) lasts 3 turns. rollout
            -- (15368) has duration 1 when added and 2 once it has hit and before the Residual that makes it 1; hitCount ('esA') and contactHitCount ('esB') rise together from 0 to
            -- 5. syrupbomb (18768) lasts 4 turns, its 'esA' the source's code. tarshot (18952) has none. silktrap (16409) lasts the turn, so no move request sees one.
            | i == fromEnum CTrapped = inPlay' && esDuration st == 0 && (esB st == -1 || codeOk (esB st))
            | i == fromEnum CTrapper = inPlay' && esDuration st == 0 && codeOk (esB st)
            | i `elem` map fromEnum [CNoRetreat, CTorment, CTarShot] = inPlay' && esDuration st == 0
            | i == fromEnum CPerishSong = inPlay' && esDuration st >= 1 && esDuration st <= 4
            | i == fromEnum CYawn = inPlay' && esDuration st >= 1 && esDuration st <= 2 && codeOk (esA st)
            | i == fromEnum CUproar = inPlay' && esDuration st >= 1 && esDuration st <= 3
            | i == fromEnum CRollout = inPlay' && esDuration st >= 1 && esDuration st <= 2 && esA st >= 0 && esA st <= 5 && esB st == esA st
            | i == fromEnum CSyrupBomb = inPlay' && esDuration st >= 1 && esDuration st <= 4 && codeOk (esA st)
            -- (LATENT(10f): Wind Power adds the charge volatile (data/moves.ts 2267: no duration; it ends after an Electric move), whose bodies are 10f's)
            | i == fromEnum CCharge = inPlay' && esDuration st == 0
            | i == fromEnum CSilkTrap = inPlay' && esDuration st == 1 && not moveRequest && knowsNamed "silktrap"
            -- slice 10i: truant is the empty volatile of Truant's onStart and onBeforeMove (abilities.ts 5183-5203): no duration and no state, on an active Pokemon with HP, and only
            -- where some Pokemon in the battle has or had the ability (a holder that lost it to Skill Swap or Worry Seed keeps the volatile: it has no End)
            | i == fromEnum CTruant = inPlay' && esDuration st == 0 && esA st == -1 && truantAround
            -- slice 10k: Sky Attack's volatile is bare, like Meteor Beam's (no duration; it lives with the twoturnmove), and Shadow Force's is Phantom Force's (duration 2, 1 after a
            -- residual; data/moves.ts 16100-16103)
            | i == fromEnum CSkyAttack = esDuration st == 0 && fromEnum CTwoTurnMove `elem` ids
            | i == fromEnum CShadowForce = lockDurationOk st && fromEnum CTwoTurnMove `elem` ids
            | otherwise = False
          -- (slice 10i: and a Pokemon at 0 HP in play when the battle has ended, a double KO whose faints were not resolved)
          inPlay' = (monActive m && not (monFainted m) && monHp m > 0) || (finished && monActive m && monHp m == 0)
          livePlay = inPlay' -- slice 10f's; slice 10i's 'inPlay'' above covers the same finished-battle case (an active Pokemon at 0 HP whose faint was not resolved)
          -- a live Pokemon flagged to switch out (a pivot's or an Eject Button's switch request) means the turn is not over
          -- (a battle that ends mid-turn, on Spiky Shield's damage for one, never reaches the Residual that removes them)
          finished = case request b of Finished _ -> True; _ -> False
          midTurnRequest = or [monSwitchFlag x /= NoSwitch && monHp x > 0 | p' <- [P1, P2], x <- SV.toList (sMons (sideOf p' b))]
          sp = speciesData dx (monSpecies m)
          -- (slice 9b; a holder that fainted as the battle ended is at 0 HP, queued to faint and unresolved, with its volatiles: `resolveFaints` returns at once once the battle
          -- has ended, battle.ts 2563, as for the Substitute above: the slice 10j set's tie between a Life Orb recoil and a hit)
          live = (monActive m && not (monFainted m) && monHp m > 0) || (finished && monFaintQueued m && monHp m <= 0)
          attractSourceOk code =
            let (sidePlayer, orig) = (if code >= 8 then P2 else P1, code `rem` 8)
                srcs = sMons (sideOf sidePlayer b)
             in sidePlayer /= p && orig < SV.length srcs
                  && (let g = monGender (srcs SV.! orig) in (monGender m == GenderM && g == GenderF) || (monGender m == GenderF && g == GenderM))
          ability name = abilityId dx (monAbility m) == name
          -- slice 10g: an 'actorCode' of a member of either side
          codeOk code = code >= 0 && (code `quot` 8) `elem` [0, 1] && code `rem` 8 < 6 && code `rem` 8 < SV.length (sMons (sideOf (if code >= 8 then P2 else P1) b))
          truantAround = any (\x -> any (\f -> abilityId dx (f x) == "truant") [monAbility, monSetAbility, monBaseAbility]) (concatMap (SV.toList . sMons) [bP1 b, bP2 b])
          knowsNamed name = any (\ms -> mvId (dxMoves dx V.! msMove ms) == name) (SV.toList (monMoves m)) -- slice 9f
          hasVolatile' c' = any (\(Volatile i _) -> i == fromEnum c') (SV.toList (monVolatiles m)) -- slice 10c
          isBerryItem' ix = maybe False cnIsBerry (dxItems dx V.!? ix) -- slice 10c
          boosterOk st = esB st == 0 || (esB st == 1 && (not (spParadox sp) || itemId dx (monItem m) /= "boosterenergy"))
          ids = [i | Volatile i _ <- SV.toList (monVolatiles m)]
          -- slice 9d: duration 1 after a residual; 2 while the turn is not over
          lockDurationOk st = esDuration st == 1 || (esDuration st == 2 && (midTurnRequest || finished))
          -- (slice 10x: Copycat calls the battle's last move, whatever the user's slots hold: the lock or charge it starts names a move that is in none of them)
          -- (slice 10z: a transformed Pokemon's lock or charge may come from a move of its own slots before the Transform: 'monBaseMoves', the Part A warning)
          knows mm ix = any ((== ix) . msMove) ((SV.toList (monMoves mm) ++ SV.toList (monBaseMoves mm)))
            || (any (\ms -> mvId (dxMoves dx V.! msMove ms) == "copycat") ((SV.toList (monMoves mm) ++ SV.toList (monBaseMoves mm))) && not (moveHasFlag FlFailCopycat (mvRule (dxMoves dx V.! ix))))
            -- (slice 10z: Metronome calls any move with the `metronome` flag (data/moves.ts 11804-11811) with `useMove`, so a lock or a charge it starts names a move that is in none of the slots)
            || (any (\ms -> mvId (dxMoves dx V.! msMove ms) == "metronome") ((SV.toList (monMoves mm) ++ SV.toList (monBaseMoves mm))) && moveHasFlag FlMetronome (mvRule (dxMoves dx V.! ix)))
          -- the volatile that a charge move adds under its own id
          charged ix = maybe CPhantomForce id (lookup (mvId (dxMoves dx V.! ix)) [("meteorbeam", CMeteorBeam), ("solarbeam", CSolarBeam), ("solarblade", CSolarBlade), ("phantomforce", CPhantomForce), ("shadowforce", CShadowForce), ("skyattack", CSkyAttack) {- slice 10k -}
            -- slice 10f
            , ("fly", CFly), ("bounce", CBounce), ("dig", CDig), ("dive", CDive), ("freezeshock", CFreezeShock), ("iceburn", CIceBurn), ("electroshot", CElectroShot)])
      -- slice 10f. Gravity (data/moves.ts 7770-7850): once it is up no Pokemon in play is in Fly or Bounce or under Magnet Rise (the field start took those away and a move
      -- with the `gravity` flag cannot be begun). (The moves Gravity and Disable disable are in 'slotAllowed': the moves offered at a request are exactly the allowed ones.)
      let gravityUp' = dxGravity dx >= 0 && any (\(CondEntry gi _) -> gi == dxGravity dx) (SV.toList (fPseudo (bField b)))
          heldNow c = any (\(Volatile vi _) -> vi == fromEnum c) (SV.toList (monVolatiles m))
      if inPlay && gravityUp' && any heldNow [CFly, CBounce, CMagnetRise] then bad "in Fly, Bounce or Magnet Rise under Gravity" else Right ()
      -- slice 9d: a hard lock traps, at the move request that offers it (`getMoveRequestData`: `if (lockedMove) this.trapped = true`)
      if moveRequest && inPlay && hardLocked m && not (monTrapped m) then bad "hard-locked but not trapped at a move request" else Right ()
      if all volatileOk (SV.toList (monVolatiles m)) then Right () else bad ("a volatile that breaks its invariant (id, esA, esB, duration): " ++ show [(i, esA st, esB st, esDuration st) | Volatile i st <- SV.toList (monVolatiles m)] ++ " (moves, base moves, last move; every member's moves: " ++ show ([mvId (dxMoves dx V.! msMove ms) | ms <- SV.toList (monMoves m)], [mvId (dxMoves dx V.! msMove ms) | ms <- SV.toList (monBaseMoves m)], monLastMove m, [[mvId (dxMoves dx V.! msMove ms) | ms <- SV.toList (monMoves x)] | q <- [P1, P2], x <- SV.toList (sMons (sideOf q b))]) ++ ")")
      if length ids == length (nub ids) then Right () else bad "a volatile twice"
      -- a Pokemon with no item has a default item state (useItem clears the state with the item)
      if monItem m == noItem && monItemState m /= noEffectState then bad "no item but an item state" else Right ()
      -- Eject Pack (slice 6d): its `eject` (the item state's esA, 1 when set) is set by a drop and cleared by the next AfterMove, SwitchIn
      -- or Residual event of the same action, used or not, and by the item's End on switch-out and faint. So no Pokemon, on the field or
      -- off it, has it set at a decision point
      -- (slice 10z: unless the item is ignored (Klutz, Embargo, Magic Room), whose handlers are skipped (battle.ts 881-886, and `singleEvent` 615 for its End), so an `eject` that a drop set while
      -- the item still worked stays: on a holder in play whose item is ignored now, and on one that left or fainted while it was ignored (its End was skipped, clearVolatile leaves the item state;
      -- pokemon.ts 1581 and battle.ts faintMessages), which shows as Klutz, a Magic Room in play, or an Embargo that a Pokemon of the battle knows. A Neutralizing Gas holder that the Pack
      -- holder's own Close Combat or Superpower knocks out lifts the gas when `resolveFaints` ends its ability at the end of the hit loop (battle-actions.ts 1039), before the move's AfterMove:
      -- Klutz is back and the Pack, set by the drop, is skipped at it and at every event after.)
      -- (And once the battle has ended: `fieldEvent` resolves the faints after every handler and returns when the battle is over, battle.ts 568-573, so a Sticky Web that drops the speed of a
      -- replacement holder, and the foe's replacement fainting to its hazards in the same switch-in event, end the battle before the Pack's own `onAnySwitchIn` (priority -4) runs.)
      let magicRoomUp = dxMagicRoom dx >= 0 && any (\(CondEntry ci _) -> ci == dxMagicRoom dx) (SV.toList (fPseudo (bField b)))
          embargoKnown = or [mvId (dxMoves dx V.! msMove ms) == "embargo" | sd <- [bP1 b, bP2 b], x <- SV.toList (sMons sd), ms <- SV.toList (monMoves x) ++ SV.toList (monBaseMoves x)]
          ejectKept = if monActive m then ignoringItem dx b m else abilityId dx (monBaseAbility m) == "klutz" || abilityId dx (monAbility m) == "klutz" || magicRoomUp || embargoKnown
      if monItem m /= noItem && itemId dx (monItem m) == "ejectpack" && esA (monItemState m) /= -1 && not ejectKept && bResult b == Ongoing then bad "an Eject Pack with eject set at a decision point" else Right ()
      -- slice 8d: Berserk's checkedBerserk (the ability state's esA) is a flag: -1 before its first Damage or AfterMoveSecondary event, then 0 or 1
      if abilityId dx (monAbility m) `elem` ["berserk", "angershell"] && esA (monAbilityState m) `notElem` [-1, 0, 1]
        then bad ("Berserk's checkedBerserk is " ++ show (esA (monAbilityState m))) else Right ()
      -- slice 9h. A berry whose trigger holds is eaten by the Update that follows every change, so an active Pokemon with HP that holds one at a decision point
      -- is not at its trigger: Sitrus Berry at half HP or less (but for a Berserk holder, whose onTryEatItem refuses it after a single-hit move until the
      -- next Update, abilities.ts 421-429, and one under Neutralizing Gas, which the test does not tell apart), Lansat and Salac Berry at a quarter, Lum
      -- Berry with a status, Chesto Berry asleep. (A Custap Berry and a resist berry have no Update trigger.)
      -- Only at a move request: a switch request that ends an action (a faint, a pivot) leaves the Update that would eat for the action after the switch-in
      -- (battle.ts 2913-2975: `return true` after makeRequest('switch') comes before it), as the engine's afterAction does.
      -- (slice 10c: the trigger table is 'updateTrigger'. Berserk's onTryEatItem returns `checkedBerserk`, false only after a single-hit move's damage until its
      -- AfterMoveSecondary (abilities.ts 415-428): the engine's ability state 0; -1 is "not set yet" (undefined, which blocks nothing) and 1 is true)
      let inPlayReq = moveRequest && monActive m && monHp m > 0 && not (monFainted m)
      -- A Heal Block holder keeps a Sitrus Berry at half HP too: the berry's onTryEatItem runs `TryHeal` (items.ts 5768-5780), which Heal Block's onTryHeal fails
      -- (moves.ts 8279), so the eat is refused each Update.
      let healBlocked = any (\(Volatile i _) -> i == fromEnum CHealBlock) (SV.toList (monVolatiles m))
      -- slice 10c. The other Update berries (data/items.ts), and a Pokemon that Unnerve or Anger Shell keeps from eating. Unnerve (abilities.ts 5260-5277): `onFoeTryEatItem`
      -- returns `!this.effectState.unnerved`, and `eatItem` asks TryEatItem unless forced, so a foe in play with Unnerve (its `hasAbilityByName`) refuses every eat of the Update.
      -- Anger Shell (abilities.ts 143-170) refuses the healing berries as Berserk does. The healing berries (Sitrus, Oran, Aguav, Figy, Iapapa, Mago, Wiki) all ask TryHeal
      -- (Heal Block). Gluttony's half needs the ability (not ignored) and its flag. A confused Pokemon: the confusion volatile.
      let holderActor = Actor p <$> SV.findIndex (== m) (sMons (sideOf p b))
          holderHas name = maybe False (\a -> hasAbilityByName dx b a name) holderActor
          foeUnnerves = (sHasActive (sideOf (other p) b) && hasAbilityByName dx b (activeActor (other p) b) "unnerve") || unnervedBy dx b p -- (slice 10i: As One's Unnerve half, abilities.ts 249-272)
          gluttonous = holderHas "gluttony" && esA (monAbilityState m) == 1
          confusedNow = hasVolatile' CConfusion
          healing = itemId dx (monItem m) `elem` ["sitrusberry", "oranberry", "aguavberry", "figyberry", "iapapaberry", "magoberry", "wikiberry"]
          refusedHeal = healing && (healBlocked || ((holderHas "berserk" || holderHas "angershell") && esA (monAbilityState m) == 0))
          updateBerries = ["sitrusberry", "lumberry", "chestoberry", "lansatberry", "salacberry", "oranberry", "ganlonberry", "liechiberry", "petayaberry", "apicotberry", "starfberry"
                          , "aguavberry", "figyberry", "iapapaberry", "magoberry", "wikiberry", "cheriberry", "aspearberry", "rawstberry", "pechaberry", "persimberry", "leppaberry"]
          holdsTriggered = monItem m /= noItem && itemId dx (monItem m) `elem` updateBerries && updateTrigger (itemId dx (monItem m)) m gluttonous confusedNow
      -- (slice 10g: an ignored item (Klutz, Magic Room, Embargo) is not used: battle.ts 881 skips the handlers of an item that `ignoringItem()`)
      if inPlayReq && holdsTriggered && not (ignoringItem dx b m) && not foeUnnerves && not refusedHeal
        then bad ("holds " ++ show (itemId dx (monItem m)) ++ " at a decision point at " ++ show (monHp m) ++ "/" ++ show (monMaxHp m) ++ " HP with status " ++ show (monStatus m)) else Right ()
      -- slice 10c: the ability states of the phase. Gluttony's flag, Ripen's berryWeaken and Unnerve's unnerved are -1 (never written), 0 or 1; Cud Chew's berry is a berry
      -- item (an index, -1 for none) with a counter of 1 or 2 ('esB' -1 for none): the counter is 2 when the berry is eaten before the residual and 1 during it, and counts down
      -- to 0 where it eats
      if (ability "gluttony" || ability "ripen" || ability "unnerve") && esA (monAbilityState m) `notElem` [-1, 0, 1]
        then bad ("the flag of " ++ show (abilityId dx (monAbility m)) ++ " is " ++ show (esA (monAbilityState m))) else Right ()
      if ability "cudchew" && not ((esA (monAbilityState m) == -1 && esB (monAbilityState m) == -1)
                                   || (esA (monAbilityState m) >= 0 && esB (monAbilityState m) `elem` [1, 2] && itemId dx (esA (monAbilityState m)) /= "" && isBerryItem' (esA (monAbilityState m))))
        then bad ("Cud Chew's memory is (" ++ show (esA (monAbilityState m)) ++ ", " ++ show (esB (monAbilityState m)) ++ ")") else Right ()
      -- slice 10e. Room Service (items.ts 5334-5346) is used by its holder's switch-in, by the Start of an item it is given, and by every change of the pseudo-weathers, while
      -- Trick Room is up; White Herb (items.ts 7682-7740) at its holder's switch-in, after every move and at the Residual, whenever a stage is negative. So an active holder with HP of
      -- either at a move request is not at its trigger (a holder whose item is ignored is, 'hasItemByName': no Klutz, Embargo or Magic Room is accepted yet).
      let trickRoomOn = case M.lookup "trickroom" (dxFieldIx dx) of
            Just ci -> any (\(CondEntry j _) -> j == ci) (fPseudo (bField b))
            Nothing -> False
      -- (slice 10z: an item that was ignored (Klutz, Magic Room) when Trick Room went up, or when it was received, is not used then, and nothing runs it when the ignoring ends: a Skill
      -- Swap or Role Play that takes Klutz away, or a Magic Room taken down, leaves the holder with it and Trick Room up. So with a Klutz holder or a Magic Room user in the battle (items.ts
      -- roomservice `onStart` tests `ignoringItem()`, `onAnyPseudoWeatherChange` runs only on a change of the pseudo-weathers) the check does not apply)
      let itemIgnorable = or [abilityId dx (f x) == "klutz" | x <- concatMap (SV.toList . sMons) [bP1 b, bP2 b], f <- [monAbility, monSetAbility, monBaseAbility]]
            || or [mvId (dxMoves dx V.! msMove ms) == "magicroom" | x <- concatMap (SV.toList . sMons) [bP1 b, bP2 b], ms <- SV.toList (monMoves x) ++ SV.toList (monBaseMoves x)] || callerIn dx b
      if inPlayReq && hasItemByName dx b "roomservice" m && trickRoomOn && not itemIgnorable then bad "holds Room Service with Trick Room up at a decision point" else Right ()
      if inPlayReq && hasItemByName dx b "whiteherb" m && any (< 0) [bsAtk (monBoosts m), bsDef (monBoosts m), bsSpa (monBoosts m), bsSpd (monBoosts m), bsSpe (monBoosts m), bsAccuracy (monBoosts m), bsEvasion (monBoosts m)]
        then bad "holds White Herb with a negative stage at a decision point" else Right ()
      if monStatus m == StatusTox && (stage < 0 || stage > 15) then bad ("badly poisoned with stage " ++ show stage) else Right ()
      -- (slice 10x: a revived member has `status = ''` and keeps the statusState its faint left, battle.ts 2828-2829: it may hold a toxic stage, in play again too)
      if monStatus m /= StatusTox && stage /= -1 && not sleepState && not ((monFainted m || battleRevives dx b) && stage >= 0 && stage <= 15)
        then bad ("stage " ++ show stage ++ " with status " ++ show (monStatus m) ++ " on a live Pokemon") else Right ()
      -- the stored types are the species' own (nothing supported changes them); @getTypes()@ ('monTypes') is those, less Flying
      -- under a Roost (Normal when that leaves none), so a Roosted Pokemon never reports the Flying type
      -- slice 8e: a Libero or Protean holder in play that has used the ability (its ability state's esA is 1) holds the one type it took
      -- (setType); every other Pokemon's stored types are its species', and a Pokemon that leaves the field gets them back (clearVolatile)
      -- (slice 9c: the type a Libero or Protean holder took outlives the ability, which Skill Swap and Worry Seed can change: the types stay until the Pokemon leaves the field
      -- (pokemon.ts setType, clearVolatile 1581). So with such a move in play a Pokemon in play with one stored type may hold one the ability gave it)
      let swapMoves = swapMovesIn dx b
          -- a Pokemon whose ability came and went keeps the type it took: only a single stored type that differs from its species' own, with some Pokemon in the battle
          -- that has Libero or Protean as its base ability (the only way to have taken one), is exempt
          speciesTypes = [t | t <- [spType1 sp, spType2 sp], t /= noType]
          someLibero = any (\x -> any (\f -> abilityId dx (f x) `elem` ["libero", "protean"]) [monBaseAbility, monSetAbility]) (concatMap (SV.toList . sMons) [bP1 b, bP2 b]) -- slice 10z: a Tera forme's permanent change replaced the base ability but not the set's
          liberoUsed = monActive m && ((ability "libero" || ability "protean") && esA (monAbilityState m) == 1 || ((swapMoves || monTransformed m) && someLibero && length storedTypes == 1 && storedTypes /= speciesTypes))
          -- slice 10h. The types a Pokemon in play may hold beyond Libero's: Soak, Magic Powder, Conversion, Conversion 2, Reflect Type and Double Shock call `setType` (moves.ts
          -- 17190, 10745, 2798, 2817, 14888, 3951), and Forest's Curse (6131) and Reflect Type give an added type; `clearVolatile`'s `setSpecies(baseSpecies)` (pokemon.ts 1581, 1416)
          -- puts the species' types back and clears the added one at the switch-out and the faint. So only a Pokemon in play with HP may differ, and only when some Pokemon of the
          -- battle knows a move that sets types; an added type needs Forest's Curse or Reflect Type (which copies one).
          knownMoves' = concat [[mvId (dxMoves dx V.! msMove ms) | ms <- SV.toList (monMoves x) ++ SV.toList (monBaseMoves x) {- slice 10z: a transformed user's own moves, which a Soak or Reflect Type it used may have been, are in 'monBaseMoves' -}] | x <- concatMap (SV.toList . sMons) [bP1 b, bP2 b]]
          typeSetterIn = monActive m && not (monFainted m) && any (`elem` ["soak", "magicpowder", "conversion", "conversion2", "reflecttype", "doubleshock", "burnup" {- slice 10z: data/moves.ts 2111-2116 -}, "metronome" {- calls any of them: moves.ts 11804-11815 -}]) knownMoves'
          -- (slice 10x, stacking: a Transform copies the target's added type, pokemon.ts 1316-1317, and Copycat, Instruct, Mimic and Sketch run or copy the move: 'callerIn')
          addedIn = monAddedType m == noType || monTransformed m || (monActive m && not (monFainted m) && (any (`elem` ["forestscurse", "reflecttype"]) knownMoves' || callerIn dx b))
          -- (slice 10 codex: a Transform into an Arceus copies `getTypes(true, true)` (pokemon.ts 1315-1316), which the arceus condition answered from the plate: the copy, whose species is
          -- an Arceus forme, holds one stored type that is its species', Normal or a plate's, though it is no Arceus with Multitype now, `pokemon.transformed` (conditions.ts 859))
          arceusCopy = monTransformed m && spBaseSpecies sp == "Arceus" && length storedTypes == 1
            && all (\t -> t `elem` speciesTypes || Just t `elem` [V.elemIndex n (dxTypeNames dx) | n <- "Normal" : map snd plateTypes10b]) storedTypes
          baseTypes = if liberoUsed || typeSetterIn || arceusCopy then storedTypes else [t | t <- [spType1 sp, spType2 sp], t /= noType]
          -- (slice 10x: a Transform copies the target's stored types, which a Libero or Protean target had changed (pokemon.ts 1316-1317): a copy holds one stored type that is not its species')
          storedTypes = [t | t <- [monType1 m, monType2 m], t /= noType]
          addedTypes = [monAddedType m | monAddedType m /= noType]
          (g1, g2, g3) = monTypes dx m
          gotTypes = [t | t <- [g1, g2, g3], t /= noType]
          flyingId = V.elemIndex "Flying" (dxTypeNames dx)
          normalId = V.elemIndex "Normal" (dxTypeNames dx)
          roosted = fromEnum CRoost `elem` ids
          -- slice 10b. The @arceus@ species condition's Type listener (conditions.ts 856-870, priority 1, so before Roost's): an Arceus in play with Multitype has the one type
          -- of its item's @onPlate@, Normal without one; the stored types are the species' own (setType refuses an Arceus, pokemon.ts 2136). Tera returns before the event.
          multityped = monActive m && not (monTransformed m) && abilityId dx (monAbility m) == "multitype" && spBaseSpecies (speciesData dx (monBaseSpecies m)) == "Arceus"
          plateType = if monItem m == noItem then Nothing else lookup (itemId dx (monItem m)) plateTypes10b
          viaCondition = if multityped then maybe [] pure (V.elemIndex (fromMaybe "Normal" plateType) (dxTypeNames dx)) else baseTypes
          storedExpected = if multityped then speciesTypes else baseTypes
          without = [t | t <- viaCondition, Just t /= flyingId]
          expectedTypes = if roosted then (if null without then maybe [] pure normalId else without) else viaCondition
      -- a terastallized Pokemon's types are exactly its Tera type, except for Stellar, which keeps the types it had; a fainted
      -- one is not terastallized
      let stellar = dxTypeNames dx V.!? monTeraType m == Just "Stellar"
          expected' = if monTerastallized m && not stellar then [monTeraType m] else expectedTypes ++ addedTypes
      if monTerastallized m && (monFainted m || roosted) then bad "terastallized and fainted, or with a Roost" else Right ()
      -- the base ability is the set's, except in a Tera forme, where the forme change made it the forme's first ability, Embody Aspect of its
      -- mask (slice 9a: the formes of the other masks, not only Teal's)
      -- slice 10b: the Crowned formes the Rusted Sword and Shield make at the start of the battle also set `baseAbility = ability` to the forme's first (conditions.ts 886-940)
      -- (slice 10i: the permanent changes of the slice's formes (Zero to Hero, Tera Shift and the Stellar Tera forme, Shaymin-Sky's freeze) do the same; 'tenIRules' holds that case to
      -- its own rule: a Pokemon whose base species is not its set's has the base species' first ability as its base ability, or the set's (Ice Face and Disguise keep it))
      -- (slice 10x: the forme is the base species: a transformed Tera Ogerpon wears another species and keeps its base ability, pokemon.ts 1511)
      let baseSp10x = speciesData dx (monBaseSpecies m)
          teraForme = (spBaseSpecies baseSp10x == "Ogerpon" && spBattleOnly baseSp10x /= "") || (spBaseSpecies baseSp10x `elem` ["Zacian", "Zamazenta"] && "crowned" `T.isSuffixOf` spId baseSp10x)
          tenIFamily = spBaseSpecies baseSp10x `elem` ["Palafin", "Terapagos", "Shaymin", "Eiscue", "Morpeko"]
      if (if teraForme then abilityId dx (monBaseAbility m) == spAbility0 baseSp10x else tenIFamily || monBaseAbility m == monSetAbility m)
        then Right () else bad "the base ability is not the set's, outside a Tera forme"
      -- the types a Stellar boost was spent on: only a Pokemon whose Tera type is Stellar has any, once its side has used its Tera,
      -- and each is a real type. They are spent while terastallized and stay when it faints, so a Pokemon with any is
      -- terastallized or fainted.
      let boosted = monStellarBoosted m
          -- slice 10h: Tera Blast and Tera Starstorm of a Stellar Pokemon have the type Stellar, and `stellarBoostedTypes.push(type)` pushes it (battle-actions.ts 1836-1841),
          -- so the Stellar bit is allowed for a Pokemon that knows either (or may have copied one: Mimic, Sketch, and Copycat or Instruct, which run the last move used, moves.ts copycat, instruct)
          stellarMoveKnown = any (\ms -> mvId (dxMoves dx V.! msMove ms) `elem` ["terablast", "terastarstorm", "mimic", "sketch", "copycat", "instruct", "metronome" {- slice 10z: calls Tera Blast, moves.ts 11804-11815 -}]) (SV.toList (monMoves m) ++ SV.toList (monBaseMoves m) {- slice 10z: a Mimic slot that a later copy replaced is in the saved slots -}) || transformIn dx b {- slice 10x: a Transform copies the moves, and the bit it spent stays after the revert -}
          realTypes = foldr (\(i, t) acc -> if t `notElem` (if stellarMoveKnown then ["???"] else ["Stellar", "???"]) then acc + 2 ^ i else acc) (0 :: Int) (zip [0 :: Int ..] (V.toList (dxTypeNames dx)))
      if boosted == 0 || (stellar && sTeraUsed' && (monTerastallized m || monFainted m || battleRevives dx b {- slice 10x: a revived member lost its Tera at the faint and keeps the types -}) && boosted .&. complement realTypes == 0)
        then Right () else bad ("boosted types " ++ show boosted ++ " without a Stellar Tera type or the side's Tera, or with a type that is not real")
      -- (slice 10z: a Meloetta's Relic Song changes its forme (data/moves.ts 14952-14958), whose `setSpecies` puts the new forme's types in (pokemon.ts 1416): a Libero holder that is a
      -- Meloetta holds Pirouette's two. No legal Meloetta has Libero or Protean)
      let meloettaForme = spBaseSpecies sp == "Meloetta"
      if liberoUsed && not typeSetterIn && not meloettaForme && length storedTypes /= 1 then bad "a Libero or Protean holder that changed type holds other than one type" else Right ()
      if addedIn then Right () else bad "an added type on a Pokemon that is out of play or with no Forest's Curse or Reflect Type in the battle"
      -- (an empty second slot comes after a present one, and the stored types are real or `???`)
      if (g2 /= noType || g3 == noType) && g1 /= noType then Right () else bad ("types out of slot order: " ++ show (g1, g2, g3))
      if storedTypes == storedExpected && gotTypes == expected' && (not roosted || all (\t -> Just t /= flyingId) gotTypes)
        then Right ()
        else bad ("stored types " ++ show storedTypes ++ ", getTypes " ++ show gotTypes ++ " but " ++ show expected')
      -- a Roost never survives to a move request (the Residual of its turn removes it); the exception, as for flinch, is
      -- a battle that ends mid-turn
      case request b of
        Awaiting MoveRequest _ _ | roosted -> bad "Roost at a move request"
        _ -> Right ()
      if roosted && (not (monActive m) || monFainted m || monHp m <= 0) then bad "Roost on a Pokemon that is not active or has no HP" else Right ()
      -- chilly reception's volatile (duration 1) is the same: an active Pokemon with HP, removed by the Residual of its turn (or by the
      -- switch, since its user pivots out)
      if chilled && (not (monActive m) || monFainted m || monHp m <= 0) then bad "chilly reception on a Pokemon that is not active or has no HP" else Right ()
      case request b of
        Awaiting MoveRequest _ _ | chilled -> bad "chilly reception at a move request"
        _ -> Right ()
      -- slice 7c: lastMove, Encore and Taunt. (3) A Pokemon that is not active has no last move and neither volatile (switching out and
      -- fainting are clearVolatile); a last move, when there is one, is one of the dex's moves; activeTurns counts the turns on the field.
      let encored = [st | Volatile i st <- SV.toList (monVolatiles m), i == fromEnum CEncore]
          taunted = not (null [() | Volatile i _ <- SV.toList (monVolatiles m), i == fromEnum CTaunt])
          legalSlots = [n | c <- legalChoices b p, n <- case c of Move k -> [k]; MoveTera k -> [k]; _ -> []]
          slotMove n = msMove <$> (monMoves m SV.!? (n - 1))
      if not (monActive m) && (monLastMove m /= -1 || not (null encored) || taunted)
        then bad "a Pokemon that is not active with a last move, an encore or a taunt" else Right ()
      if monLastMove m < -1 || monLastMove m >= V.length (dxMoves dx) then bad ("last move " ++ show (monLastMove m) ++ " is no move") else Right ()
      if monActiveTurns m < 0 || monActiveTurns m > bTurn b then bad ("active turns " ++ show (monActiveTurns m)) else Right ()
      case request b of
        -- (slice 9d: a hard-locked Pokemon is offered `move 1` alone, whichever its first slot, so neither effect applies: its locked move was
        -- used, or it recharges; pokemon.ts 1110-1112)
        Awaiting MoveRequest _ _ | monActive m, not (monFainted m), not (hardLocked m) -> do
          -- (1) an encored Pokemon whose encored move can be used is offered no other move (a Tera variant of it aside, and switches
          -- are not moves)
          case encored of
            st : _ | any (\ms -> msMove ms == esA st && msPP ms > 0 && not (msDisabled ms)) (monMoves m)
                   , any (\n -> slotMove n /= Just (esA st)) legalSlots -> bad "an encored Pokemon is offered a move other than the encored one"
            _ -> Right ()
          -- (2) a taunted Pokemon is offered no Status move other than Me First (unless every move is disabled: Struggle)
          if taunted && not (mustStruggle b p)
               && any (\n -> maybe False (\mv -> mvStatus mv && mvId mv /= "mefirst") ((dxMoves dx V.!?) =<< slotMove n)) legalSlots
            then bad "a taunted Pokemon is offered a Status move" else Right ()
        _ -> Right ()
      -- flinch (duration 1) lives only on an active Pokemon with HP, and never survives to a move request
      -- (Residual removes it); the one exception is a battle that ends mid-residual
      -- (slice 10i: a double KO that ends the battle in the step leaves both Pokemon at 0 HP before their faints are resolved: the flinch a Zen Headbutt gave one stays)
      if flinched && (case request b of Finished _ -> False; _ -> True) && (not (monActive m) || monFainted m || monHp m <= 0) then bad "flinch on a Pokemon that is not active or has no HP" else Right ()
      case request b of
        Awaiting MoveRequest _ _ | flinched -> bad "flinch at a move request"
        _ -> Right ()

-- | A 'MonadChance' that counts its draws (always returning the lower bound).
newtype Counter a = Counter (State Int a)
  deriving (Functor, Applicative, Monad)

instance MonadChance Counter where
  roll lo _ = Counter (modify' (+ 1) >> pure lo)

instance MonadLog Counter where
  emit _ = pure ()

-- | Run, returning the result and the number of draws made.
runCounter :: Counter a -> (a, Int)
runCounter (Counter m) = runState m 0

-- ---------------------------------------------------------------------------
-- slice 9a

-- | slice 9a: teams of one to four Pokemon weighted toward the formes of the slice and what meets them: Mimikyu with Disguise, Ogerpon in its
-- masked formes (with its mask and a Tera type it can take), Arceus-Ground and -Water with their plates, Latios, Latias and the Pikachu formes with
-- Soul Dew and Light Ball, Hoopa-Unbound and Hoopa with Hyperspace Fury, the Tauros-Paldea formes with Raging Bull, the moves that take items or
-- that break protection, and the protect family. A separate generator, so that the other teams' shares are unchanged.
genFormeTeams :: Dex -> Gen (Team, Team)
genFormeTeams dx = (,) <$> genTeam <*> genTeam
  where
    species = supportedSpecies dx
    moves = supportedMoves dx
    abilities = supportedAbilities dx
    items = supportedItems dx
    ofSpecies = filter (`elem` species)
    have = filter (`elem` moves)
    natures = M.keys (dxNatureIx dx)
    teraTypes = [t | t <- V.toList (dxTypeNames dx), t `notElem` ["Stellar", "???"]]
    attackKit = have ["shadowclaw", "playrough", "earthquake", "surf", "thunderbolt", "closecombat", "knockoff", "suckerpunch", "bulletseed", "iciclespear", "rockblast"
                     , "stoneedge", "seismictoss", "superfang", "uturn", "psychic", "dracometeor", "ivycudgel", "powerwhip", "ragingbull", "drainpunch", "willowisp", "toxic"]
    kit = have ["knockoff", "thief", "trick", "switcheroo", "protect", "spikyshield", "banefulbunker", "endure", "substitute", "hyperspacefury", "hyperspacehole", "feint"
               , "ivycudgel", "ragingbull", "swordsdance", "recover"]
    pickMove = Gen.frequency [(4, Gen.element kit), (4, Gen.element attackKit), (2, Gen.element moves)]
    -- the holders: (species, item, ability, tera types it can take)
    holders =
      [ (sp, it, ab, tera)
      | (sps, it, ab, tera) <-
          [ (["mimikyu"], "", "disguise", teraTypes)
          , (["ogerponwellspring"], "wellspringmask", "waterabsorb", ["Water", "Grass", "Fire", "Rock", "Steel"])
          , (["ogerponcornerstone"], "cornerstonemask", "sturdy", ["Rock", "Grass", "Water", "Fire", "Fairy"])
          , (["ogerpon"], "", "embodyaspectteal", ["Grass", "Water", "Rock", "Fire", "Ground"])
          , (["arceusground"], "earthplate", "noability", teraTypes)
          , (["arceuswater"], "splashplate", "noability", teraTypes)
          , (["latios", "latias"], "souldew", "noability", teraTypes)
          , (["pikachu", "pikachualola", "pikachuhoenn", "pikachuworld"], "lightball", "noability", teraTypes)
          , (["hoopaunbound", "hoopa"], "", "noability", teraTypes)
          , (["taurospaldeacombat", "taurospaldeablaze", "taurospaldeaaqua"], "", "noability", teraTypes) ]
      , sp <- ofSpecies sps, it `elem` items, ab `elem` abilities ]
    genTeam = do
      n <- Gen.int (Range.linear 1 4)
      sets <- Gen.list (Range.singleton n) genSet
      either (\e -> error ("genFormeTeams: parseTeam rejected a generated team: " ++ e)) pure (parseTeam dx (Array (V.fromList sets)))
    genSet = Gen.frequency [(7, holderSet), (3, plainSet)]
    holderSet = do
      (sp, it, ab, teras) <- Gen.element holders
      -- (a share of the holders lose their item or take another, so that a mask or plate is met by a foe that carries something else)
      it' <- Gen.frequency [(8, pure it), (1, Gen.element items), (1, pure "")]
      ms <- nub . ((case sp of
                     "hoopaunbound" -> ["hyperspacefury"]
                     "hoopa" -> ["hyperspacefury"]
                     "ogerponwellspring" -> ["ivycudgel"]
                     "ogerponcornerstone" -> ["ivycudgel"]
                     "mimikyu" -> ["substitute"]
                     _ -> []) ++) <$> Gen.list (Range.linear 1 4) pickMove
      mk sp ms it' ab teras
    plainSet = do
      sp <- Gen.element species
      ms <- nub <$> Gen.list (Range.linear 1 4) pickMove
      ab <- Gen.frequency [(1, Gen.element abilities), (2, Gen.element (filter (`elem` abilities) ["disguise", "embodyaspectwellspring", "embodyaspectcornerstone", "embodyaspecthearthflame", "embodyaspectteal", "noability"]))]
      it <- Gen.frequency [(2, Gen.element items), (1, Gen.element (filter (`elem` items) ["earthplate", "splashplate", "souldew", "lightball", "wellspringmask", "cornerstonemask", "rockyhelmet"]))]
      mk sp ms it ab teraTypes
    mk sp ms it ab teras = do
      nat <- Gen.element natures
      lvl <- Gen.frequency [(3, pure 100), (1, Gen.int (Range.linear 1 100))]
      evs <- Gen.list (Range.singleton 6) (Gen.int (Range.linear 0 252))
      tera <- Gen.element teras
      pure (object
        [ "species" .= sp, "teraType" .= tera, "moves" .= take 4 ms, "nature" .= nat, "level" .= lvl, "ability" .= ab, "item" .= it
        , "evs" .= object [K.fromText k .= v | (k, v) <- zip ["hp", "atk", "def", "spa", "spd", "spe"] evs]
        ])

-- | What a slice 9a playout went through (the coverage statements of its property read it).
data FormeSeen = FormeSeen
  { fsBusted :: !Int
  -- ^ a Mimikyu whose Disguise broke during a step: it was an intact Mimikyu before and is Busted after
  , fsTera :: !Int
  -- ^ an Ogerpon that changed to a Tera forme during a step
  , fsMaskTaken :: !Int
  -- ^ a mask or plate holder that kept its item through a step in which a Pokemon in play on the other side knew an item-taking move
  , fsHyperspace :: !Int
  -- ^ a Hoopa-Unbound whose Hyperspace Fury slot lost PP in a step
  }
  deriving (Eq, Show)

instance Semigroup FormeSeen where
  FormeSeen a b c d <> FormeSeen a' b' c' d' = FormeSeen (a + a') (b + b') (c + c') (d + d')

instance Monoid FormeSeen where
  mempty = FormeSeen 0 0 0 0

-- | 'playChecked' with the slice 9a invariants ('formeStep') checked at every step, and what the playout went through counted.
playFormes :: Dex -> Team -> Team -> Sample (Either String (Battle, FormeSeen))
playFormes dx t1 t2 = startBattle dx t1 t2 >>= go 0 mempty
  where
    go :: Int -> FormeSeen -> Battle -> Sample (Either String (Battle, FormeSeen))
    go n seen b
      | n > stepCap = pure (Left ("no result within " ++ show stepCap ++ " decision steps"))
      | Left e <- checkBattle dx b = pure (Left e)
      | otherwise = case request b of
          Finished _ -> pure (Right (b, seen))
          Awaiting _ a1 a2 -> do
            cs <- pickBoth b a1 a2
            (r, msgs) <- runLogged (const 0) (step dx b cs) -- (logged: 'checkStep' reads the lines it needs)
            case r of
              Left e -> pure (Left ("step rejected legal choices " ++ show cs ++ ": " ++ show e))
              Right b' -> case checkStep dx msgs b b' cs >> formeStep dx b b' of
                Left e -> pure (Left e)
                Right d -> go (n + 1) (seen <> d) b'

-- | The invariants of a step that concern formes, from Showdown's data and rules (nothing is a value taken from the engine):
--
-- * a Pokemon's species changes only by a forme change the slice has: an Ogerpon to its own Tera forme (@battleOnly@ is its species, or Ogerpon for
--   Teal's) while terastallized (pokemon.ts 1449; battle-actions.ts 2010-2014), or a Mimikyu to its Busted forme (abilities.ts 1003-1005), which is
--   permanent: a Busted Pokemon stays Busted. A fainted Ogerpon goes back to its set's forme (battle.ts 2607-2611), so a species change that is
--   not one of these is that regression: the new species has no @battleOnly@ and is the old one's.
-- * a Disguise break leaves the ability alone, and a Mimikyu in play that was intact before and has HP after the step with no way to be
--   hurt but the 1/8 it pays has lost HP.
-- * a mask or plate is never taken: a holder (Ogerpon with a mask, any Arceus with a plate) keeps its item through any step, and an Arceus
--   never gains a plate (items.ts onTakeItem: `source.baseSpecies.baseSpecies === 'Ogerpon'`, `num === 493` of the holder or the taker).
formeStep :: Dex -> Battle -> Battle -> Either String FormeSeen
formeStep dx b b' = mconcat <$> mapM one [(p, i) | p <- [P1, P2], i <- [0 .. SV.length (sMons (sideOf p b)) - 1]]
  where
    spOf m = speciesData dx (monSpecies m)
    isMask it = it `elem` ["wellspringmask", "cornerstonemask"]
    isPlate it = it `elem` ["earthplate", "splashplate"]
    itemOf m = if monItem m == noItem then "" else itemId dx (monItem m)
    takers = ["knockoff", "thief", "trick", "switcheroo", "covet"] -- (slice 10j: Covet is Thief's body)
    knows m = any (\ms -> mvId (dxMoves dx V.! msMove ms) `elem` takers) (SV.toList (monMoves m))
    one (p, i) = case (sMons (sideOf p b) SV.!? i, sMons (sideOf p b') SV.!? i) of
      (Just m0, Just m1) -> do
        let s0 = spOf m0
            s1 = spOf m1
            who = show p ++ " member " ++ show i ++ " (" ++ T.unpack (spId s0) ++ " to " ++ T.unpack (spId s1) ++ "): "
            changed = monSpecies m0 /= monSpecies m1
            -- slice 10x: a Transform makes the species a foe's (pokemon.ts 1291-1313), a switch-out or a faint gives the base species back (1581)
            viaTransform = monTransformed m0 /= monTransformed m1
              && (if monTransformed m1 then any ((== monSpecies m1) . monSpecies) (SV.toList (sMons (sideOf (if p == P1 then P2 else P1) b))) else monSpecies m1 == monBaseSpecies m1)
            toTera = spBaseSpecies s1 == "Ogerpon" && spBattleOnly s1 /= "" && spBattleOnly s0 == "" && monTerastallized m1
              && spBattleOnly s1 == (if spId s0 == "ogerpon" then "ogerpon" else spId s0)
            busted = spBattleOnly s1 == spId s0 && spBaseSpecies s1 == "Mimikyu" && spId s0 `elem` ["mimikyu", "mimikyutotem"]
            regress = spBaseSpecies s0 == "Ogerpon" && spBattleOnly s0 /= "" && T.null (spBattleOnly s1) && monFainted m1
              && spId s1 == (if spBattleOnly s0 == "ogerpon" then "ogerpon" else spBattleOnly s0)
            -- slice 10i: the formes of the slice's abilities and moves, within one family (the state-level rules of 'checkBattle', @tenIRules@, say which are reachable)
            -- slice 10z: a Zacian or Zamazenta holding its Rusted item becomes the Crowned forme as it comes in (conditions.ts 886-940, slice 10b)
            crowned = spBaseSpecies s0 `elem` ["Zacian", "Zamazenta"] && spBaseSpecies s1 == spBaseSpecies s0 && "crowned" `T.isSuffixOf` spId s1 && not ("crowned" `T.isSuffixOf` spId s0)
            tenI = spBaseSpecies s0 == spBaseSpecies s1
              && spBaseSpecies s0 `elem` ["Minior", "Morpeko", "Cramorant", "Meloetta", "Eiscue", "Palafin", "Terapagos", "Shaymin"]
        if changed && not (toTera || busted || regress || tenI || viaTransform || crowned) then Left (who ++ "a species change that is no Tera forme, Disguise break, regression or forme of slice 10i") else Right ()
        if busted && abilityId dx (monAbility m1) /= abilityId dx (monAbility m0) then Left (who ++ "a Disguise break changed the ability") else Right ()
        -- (a Mimikyu that Transform made a copy of a Busted one is the base species again when it leaves: pokemon.ts 1581, as 'viaTransform' says)
        if T.isPrefixOf "mimikyubusted" (spId s0) && not (monTransformed m0) && T.isPrefixOf "mimikyu" (spId s1) && not (T.isPrefixOf "mimikyubusted" (spId s1))
          then Left (who ++ "a Busted Mimikyu is not Busted any more") else Right ()
        let held0 = itemOf m0
            held1 = itemOf m1
            -- (slice 10z: the items' `onTakeItem` asks the holder's `baseSpecies`, which a Transform does not change (items.ts 1180-1184, 1469-1476): an Abomasnow with Imposter that wears
            -- an Ogerpon's species still loses the mask to a Knock Off, and its species is not what guards it)
            baseName m = spBaseSpecies (speciesData dx (monBaseSpecies m))
            guarded = (isMask held0 && baseName m0 == "Ogerpon") || (isPlate held0 && baseName m0 == "Arceus")
        if guarded && held1 /= held0 then Left (who ++ "a " ++ T.unpack held0 ++ " was taken or lost") else Right ()
        -- (an Ogerpon can take a mask from a non-Ogerpon holder with Magician or Pickpocket, not Thief, whose second TakeItem the mask refuses: the mask's handler asks about the holder, so only
        -- the plates, whose handler asks about both sides, are never gained by an Arceus)
        if isPlate held1 && baseName m1 == "Arceus" && held0 /= held1
          then Left (who ++ "gained a " ++ T.unpack held1) else Right ()
        let foeKnows = or [knows (monOf b a) | q <- [P1, P2], q /= p, sHasActive (sideOf q b), let a = activeActor q b]
            hyper = [ () | spId s0 == "hoopaunbound", (x, y) <- zip (SV.toList (monMoves m0)) (SV.toList (monMoves m1))
                         , mvId (dxMoves dx V.! msMove x) == "hyperspacefury", msPP y < msPP x ]
        pure FormeSeen
          { fsBusted = fromEnum (busted && monActive m0)
          , fsTera = fromEnum toTera
          , fsMaskTaken = fromEnum (guarded && foeKnows && monActive m0 && held1 == held0)
          , fsHyperspace = length hyper
          }
      _ -> Right mempty

-- | slice 10i. Whether the foe's active Pokemon makes this one's berries stay uneaten: it has As One (Glastrier or Spectrier) and its ability's @unnerved@ is up ('esA' 1),
-- and it counts (not ignored: As One is @cantsuppress@, so only a Pokemon out of play). abilities.ts 249-272, @onFoeTryEatItem@.
unnervedBy :: Dex -> Battle -> Player -> Bool
unnervedBy dx b p =
  sHasActive foeSide && abilityId dx (monAbility fm) `elem` ["asoneglastrier", "asonespectrier"] && esA (monAbilityState fm) == 1 && monActive fm && not (monFainted fm)
  where
    foeSide = sideOf (case p of P1 -> P2; P2 -> P1) b
    fm = monOf b (activeActor (case p of P1 -> P2; P2 -> P1) b)

-- | The Pokemon's item is the one with this id, whether or not it is ignored (the invariants read the state, not 'Engine.Damage.hasItemByName''s gate).
holdsRaw :: Dex -> T.Text -> Mon -> Bool
holdsRaw dx name m = monItem m /= noItem && itemId dx (monItem m) == name

-- slice 10b

-- | slice 10b. The plates and the type each names (@onPlate@, data/items.ts), written from Showdown's data, not read from the engine.
plateTypes10b :: [(T.Text, T.Text)]
plateTypes10b =
  [ ("dracoplate", "Dragon"), ("dreadplate", "Dark"), ("fistplate", "Fighting"), ("flameplate", "Fire"), ("icicleplate", "Ice"), ("insectplate", "Bug")
  , ("ironplate", "Steel"), ("meadowplate", "Grass"), ("mindplate", "Psychic"), ("pixieplate", "Fairy"), ("skyplate", "Flying"), ("spookyplate", "Ghost")
  , ("stoneplate", "Rock"), ("toxicplate", "Poison"), ("zapplate", "Electric"), ("earthplate", "Ground"), ("splashplate", "Water") ]

-- | slice 10b. The items whose @onTakeItem@ refuses a holder or taker of one base species (items.ts: @baseSpecies.num@ 493 for the plates, 483, 484 and 487 for the crystals,
-- globe and core, 888 and 889 for the Rusted Sword and Shield).
boundItems10b :: [(T.Text, T.Text)]
boundItems10b =
  [(p, "Arceus") | (p, _) <- plateTypes10b] ++
  [ ("adamantcrystal", "Dialga"), ("lustrousglobe", "Palkia"), ("griseouscore", "Giratina"), ("rustedsword", "Zacian"), ("rustedshield", "Zamazenta") ]

-- | slice 10b: teams of one to four Pokemon weighted toward the species and items of the phase: every Arceus forme with Multitype and a plate, a forme's plate or none,
-- Dialga, Palkia and Giratina in their formes with the orbs and crystals, Zacian and Zamazenta with the Rusted items (the forme change at the start of the battle),
-- Ogerpon-Hearthflame with its mask, Flying and Ghost types with Iron Ball, Ring Target and Shed Shell, Utility Umbrella with the weather abilities, Ability Shield with
-- Neutralizing Gas, and the moves that meet them (the item takers, Roost, Smack Down, the binding moves, the weather and powder moves, the weight moves).
genItems10bTeams :: Dex -> Gen (Team, Team)
genItems10bTeams dx = (,) <$> genTeam <*> genTeam
  where
    species = supportedSpecies dx
    moves = supportedMoves dx
    abilities = supportedAbilities dx
    items = supportedItems dx
    ofSpecies = filter (`elem` species)
    have = filter (`elem` moves)
    haveItems = filter (`elem` items)
    natures = M.keys (dxNatureIx dx)
    teraTypes = [t | t <- V.toList (dxTypeNames dx), t `notElem` ["Stellar", "???"]]
    attackKit = have ["earthquake", "surf", "thunderbolt", "knockoff", "suckerpunch", "closecombat", "psychic", "flamethrower", "icebeam", "shadowball", "ironhead", "ivycudgel"
                     , "dragonpulse", "moonblast", "stoneedge", "uturn", "quickattack", "bulldoze", "earthpower"]
    kit = have ["knockoff", "thief", "trick", "switcheroo", "fling", "roost", "smackdown", "whirlpool", "firespin", "sunnyday", "raindance", "sandstorm", "stunspore"
               , "poisonpowder", "skillswap", "worryseed", "lowkick", "grassknot", "heavyslam", "trickroom", "protect", "spikyshield", "substitute", "recycle", "bugbite"]
    pickMove = Gen.frequency [(4, Gen.element kit), (4, Gen.element attackKit), (2, Gen.element moves)]
    arceusForms = ofSpecies ["arceus", "arceusbug", "arceusdark", "arceusdragon", "arceuselectric", "arceusfairy", "arceusfighting", "arceusfire", "arceusflying", "arceusghost"
                            , "arceusgrass", "arceusground", "arceusice", "arceuspoison", "arceuspsychic", "arceusrock", "arceussteel", "arceuswater"]
    plates = haveItems (map fst plateTypes10b)
    flyers = [sp | sp <- species, sp `elem` ["pidgeot", "gyarados", "charizard", "tornadus", "landorus", "zapdos", "rotom", "rillaboom", "toucannon", "dragonite", "salamence", "corviknight", "talonflame"]]
    ghosts = ofSpecies ["gengar", "dragapult", "gholdengo", "mimikyu", "rotom", "sableye", "spiritomb", "dusknoir"]
    weatherAbs = filter (`elem` abilities) ["drought", "drizzle", "sandstream", "snowwarning", "protosynthesis", "swiftswim", "chlorophyll", "sandrush", "slushrush", "noability"]
    holders =
      [ (4, arceusForms, plates ++ [""], ["multitype"], teraTypes)
      , (2, ofSpecies ["dialga", "dialgaorigin"], haveItems ["adamantcrystal", "adamantorb", ""], ["pressure", "noability"], teraTypes)
      , (2, ofSpecies ["palkia", "palkiaorigin"], haveItems ["lustrousglobe", "lustrousorb", ""], ["pressure", "noability"], teraTypes)
      , (2, ofSpecies ["giratina", "giratinaorigin"], haveItems ["griseouscore", "griseousorb", ""], ["pressure", "noability", "levitate"], teraTypes)
      , (3, ofSpecies ["zamazenta", "zacian"], haveItems ["rustedshield", "rustedsword", ""], ["noability", "pressure"], teraTypes)
      , (1, ofSpecies ["ogerponhearthflame"], haveItems ["hearthflamemask"], ["moldbreaker"], ["Fire", "Grass", "Water", "Rock"])
      , (3, flyers, haveItems ["ironball", "ringtarget", "shedtail", "shedshell", "floatstone"], ["noability", "levitate"], teraTypes)
      , (2, ghosts, haveItems ["ringtarget", "ironball", "abilityshield"], ["noability", "disguise", "neutralizinggas"], teraTypes)
      , (2, species, haveItems ["utilityumbrella", "abilityshield", "protectivepads", "safetygoggles", "laggingtail", "eviolite", "muscleband", "razorclaw", "brightpowder", "zoomlens"], weatherAbs, teraTypes)
      , (4, species, haveItems ["shedshell"], ["noability"], teraTypes)
      , (3, species, haveItems ["utilityumbrella"], ["drought", "drizzle", "sandstream", "protosynthesis", "noability"], teraTypes)
      , (2, species, haveItems ["poweranklet", "powerband", "powerbelt", "powerbracer", "powerlens", "powerweight", "floatstone", "laggingtail"], ["noability"], teraTypes) ]
    genTeam = do
      n <- Gen.int (Range.linear 1 4)
      sets <- Gen.list (Range.singleton n) genSet
      either (\e -> error ("genItems10bTeams: parseTeam rejected a generated team: " ++ e)) pure (parseTeam dx (Array (V.fromList sets)))
    genSet = Gen.frequency [(8, holderSet), (2, plainSet), (5, binderSet)]
    -- a Pokemon that knows a binding move (Whirlpool, Fire Spin, Infestation, Magma Storm), so that a Shed Shell holder on the other side is bound
    binderSet = do
      sp <- Gen.element species
      bind <- Gen.element (have ["whirlpool", "firespin", "infestation", "magmastorm"] ++ attackKit)
      ms <- nub . (bind :) <$> Gen.list (Range.linear 0 3) pickMove
      ab <- Gen.element abilities
      it <- Gen.element items
      mk sp ms it ab teraTypes
    holderSet = do
      (_, sps, its, abs', teras) <- Gen.frequency [(w, pure h) | h@(w, sps, its, _, _) <- holders, not (null sps), not (null its)]
      sp <- Gen.element sps
      -- (a share of the holders hold another item, so that a plate or crystal is met by a foe that carries something else, or by another holder's)
      it <- Gen.frequency [(8, Gen.element its), (1, Gen.element items), (1, pure "")]
      ab <- Gen.element (filter (`elem` abilities) abs' ++ ["noability"])
      ms <- nub . ((case sp of
                     "zamazenta" -> ["ironhead"]
                     "zacian" -> ["ironhead"]
                     "ogerponhearthflame" -> ["ivycudgel"]
                     _ -> []) ++) <$> Gen.list (Range.linear 1 4) pickMove
      -- (no Behemoth move on a Pokemon whose Iron Head the Rusted item's forme change swaps for one: the slots would hold it twice, which team acceptance refuses)
      mk sp (take 4 (nub (filter (\m -> m `notElem` ["behemothblade", "behemothbash"]) (filter (`elem` moves) ms) ++ attackKit))) it ab teras
    plainSet = do
      sp <- Gen.element species
      ms <- nub <$> Gen.list (Range.linear 1 4) pickMove
      ab <- Gen.element abilities
      it <- Gen.frequency [(2, Gen.element items), (3, Gen.element (haveItems (map fst plateTypes10b ++ ["adamantorb", "ironball", "ringtarget", "utilityumbrella", "shedshell", "abilityshield", "protectivepads", "safetygoggles", "eviolite", "floatstone", "laggingtail"])))]
      mk sp ms it ab teraTypes
    mk sp ms it ab teras = do
      nat <- Gen.element natures
      lvl <- Gen.frequency [(3, pure 100), (1, Gen.int (Range.linear 1 100))]
      evs <- Gen.list (Range.singleton 6) (Gen.int (Range.linear 0 252))
      tera <- Gen.element teras
      pure (object
        [ "species" .= sp, "teraType" .= tera, "moves" .= take 4 ms, "nature" .= nat, "level" .= lvl, "ability" .= ab, "item" .= it
        , "evs" .= object [K.fromText k .= v | (k, v) <- zip ["hp", "atk", "def", "spa", "spd", "spe"] evs]
        ])

-- | What a slice 10b playout went through (the coverage statements of its property read it): each count is of Pokemon-steps (or decision points) in which it held.
data Seen10b = Seen10b
  { s10Plated :: !Int
  -- ^ an Arceus in play with Multitype whose type is its plate's (differs from its forme's)
  , s10Plateless :: !Int
  -- ^ an Arceus in play with Multitype and no plate, so Normal
  , s10Kept :: !Int
  -- ^ a holder of a species-bound item kept it through a step in which a Pokemon in play on the other side knew an item-taking move
  , s10Crowned :: !Int
  -- ^ a Zamazenta or Zacian holding its Rusted item, in its Crowned forme
  , s10IronBall :: !Int
  -- ^ a Flying-type Iron Ball holder in play
  , s10Umbrella :: !Int
  -- ^ a Utility Umbrella holder in play under a sun or rain
  }
  deriving (Eq, Show)

instance Semigroup Seen10b where
  Seen10b a b c d e f <> Seen10b a' b' c' d' e' f' = Seen10b (a + a') (b + b') (c + c') (d + d') (e + e') (f + f')

instance Monoid Seen10b where
  mempty = Seen10b 0 0 0 0 0 0

-- | 'playChecked' with the slice 10b invariants ('step10b', 'state10b') checked at every state and step.
play10b :: Dex -> Team -> Team -> Sample (Either String (Battle, Seen10b))
play10b dx t1 t2 = startBattle dx t1 t2 >>= go 0 mempty
  where
    go :: Int -> Seen10b -> Battle -> Sample (Either String (Battle, Seen10b))
    go n seen b
      | n > stepCap = pure (Left ("no result within " ++ show stepCap ++ " decision steps"))
      | Left e <- checkBattle dx b = pure (Left e)
      | Left e <- state10b dx b = pure (Left e)
      | otherwise = case request b of
          Finished _ -> pure (Right (b, seen))
          Awaiting _ a1 a2 -> do
            cs <- pickBoth b a1 a2
            (r, msgs) <- runLogged (const 0) (step dx b cs) -- (logged: 'checkStep' reads the lines it needs)
            case r of
              Left e -> pure (Left ("step rejected legal choices " ++ show cs ++ ": " ++ show e))
              Right b' -> case checkStep dx msgs b b' cs >> step10b dx b b' of
                Left e -> pure (Left e)
                Right d -> go (n + 1) (seen <> state10bSeen dx b' <> d) b'

-- | The invariants of one decision point, from Showdown's rules:
--
-- * a Zamazenta or Zacian (base species) holding the Rusted Shield or Sword is its Crowned forme and has no Iron Head slot: its species condition's @onBattleStart@
--   (conditions.ts 886-940) changed it before the first switch-in, the item cannot be taken from or given to it, and Behemoth Blade or Bash took Iron Head's slot;
-- * an Arceus (base species) in play (@isActive@: a Pokemon out of play has no Type listener to run, battle.ts 1075) that is not Terastallized and has Multitype has the
--   one type of its plate (@onPlate@), or Normal without one (conditions.ts 856-870); with the ability gone or another one, its forme's own type.
state10b :: Dex -> Battle -> Either String ()
state10b dx b = mapM_ one [(p, i) | p <- [P1, P2], i <- [0 .. SV.length (sMons (sideOf p b)) - 1]]
  where
    -- the @start@ action (which runs the species conditions' @onBattleStart@) comes after the team preview: it has run once a lead is in play
    started = any (\p -> sHasActive (sideOf p b)) [P1, P2]
    itemOf m = if monItem m == noItem then "" else itemId dx (monItem m)
    baseOf m = spBaseSpecies (speciesData dx (monBaseSpecies m))
    tyName t = if t == noType then Nothing else Just (dxTypeNames dx V.! t)
    one (p, i) = do
      let m = sMons (sideOf p b) SV.! i
          who = show p ++ " member " ++ show i ++ " (" ++ T.unpack (spId (speciesData dx (monSpecies m))) ++ "): "
          held = itemOf m
          -- (slice 10x: a Transform leaves the forme: the Crowned species is `species.id`, and a transformed Zacian or Zamazenta wears another one)
          crowned = started && not (monTransformed m) && ((held == "rustedshield" && baseOf m == "Zamazenta") || (held == "rustedsword" && baseOf m == "Zacian"))
          slots = [mvId (dxMoves dx V.! msMove ms) | ms <- SV.toList (monMoves m)]
      if crowned && not ("crowned" `T.isSuffixOf` spId (speciesData dx (monSpecies m))) then Left (who ++ "holds its Rusted item and is not Crowned") else Right ()
      -- (slice 10z: the swap takes the first slot of Iron Head only (`baseMoves.indexOf('ironhead')`, data/conditions.ts 897): a set that holds it twice, which no legal team does (a repeated
      -- move), keeps the second, beside the Crowned move)
      if crowned && "ironhead" `elem` slots && not (any (`elem` slots) ["behemothblade", "behemothbash"]) then Left (who ++ "a Crowned Pokemon kept Iron Head") else Right ()
      if baseOf m == "Arceus" && monActive m && not (monTerastallized m) && not (monTransformed m) && abilityId dx (monAbility m) == "multitype" && not (any (\(Volatile v _) -> v == fromEnum CRoost) (SV.toList (monVolatiles m)))
        then do
          -- (slice 10h: `getTypes()` appends `addedType` (pokemon.ts 2166: Forest's Curse, Trick-or-Treat): the plate's type is first and alone before it)
          let (t1, t2, t3) = monTypes dx m
              expected = Just (fromMaybe "Normal" (lookup held plateTypes10b))
              added = monAddedType m /= noType
          if t3 /= noType || (t2 /= noType && not added) || tyName t1 /= expected then Left (who ++ "an Arceus with Multitype is typed " ++ show (tyName t1, tyName t2, tyName t3) ++ ", its plate gives " ++ show expected) else Right ()
        else Right ()

-- | What the decision point shows, counted for the coverage statements.
state10bSeen :: Dex -> Battle -> Seen10b
state10bSeen dx b = mconcat [one p i | p <- [P1, P2], i <- [0 .. SV.length (sMons (sideOf p b)) - 1]]
  where
    itemOf m = if monItem m == noItem then "" else itemId dx (monItem m)
    baseOf m = spBaseSpecies (speciesData dx (monBaseSpecies m))
    one p i =
      let m = sMons (sideOf p b) SV.! i
          held = itemOf m
          inPlay = monActive m && monHp m > 0
          multitype = abilityId dx (monAbility m) == "multitype" && baseOf m == "Arceus" && inPlay && not (monTerastallized m)
       in Seen10b
            { s10Plated = fromEnum (multitype && held `elem` map fst plateTypes10b && plateDiffers m held)
            , s10Plateless = fromEnum (multitype && held `notElem` map fst plateTypes10b)
            , s10Kept = 0
            , s10Crowned = fromEnum ((held == "rustedshield" || held == "rustedsword") && "crowned" `T.isSuffixOf` spId (speciesData dx (monSpecies m)))
            , s10IronBall = fromEnum (inPlay && held == "ironball" && hasTypeNamed dx "Flying" m)
            , s10Umbrella = fromEnum (inPlay && held == "utilityumbrella" && maybe False (`elem` dxUmbrellaWeathers dx) (let w = fWeather (bField b) in if w == noCond then Nothing else Just w))
            }
    plateDiffers m held = lookup held plateTypes10b /= Just (typeName' (spT1 m))
    spT1 m = spType1 (speciesData dx (monSpecies m))
    typeName' t = if t == noType then "" else dxTypeNames dx V.! t

-- | The invariants of a step: a holder of a species-bound item (plates and Arceus, crystals, Rusted items) keeps it, and no Pokemon of its species gains one
-- (items.ts @onTakeItem@: `source?.baseSpecies.num === N || pokemon.baseSpecies.num === N` refuses, for TakeItem from any effect, Fling's and Trick's included).
step10b :: Dex -> Battle -> Battle -> Either String Seen10b
step10b dx b b' = mconcat <$> mapM one [(p, i) | p <- [P1, P2], i <- [0 .. SV.length (sMons (sideOf p b)) - 1]]
  where
    itemOf m = if monItem m == noItem then "" else itemId dx (monItem m)
    baseOf m = spBaseSpecies (speciesData dx (monBaseSpecies m))
    takers = ["knockoff", "thief", "trick", "switcheroo"]
    knows m = any (\ms -> mvId (dxMoves dx V.! msMove ms) `elem` takers) (SV.toList (monMoves m))
    one (p, i) = case (sMons (sideOf p b) SV.!? i, sMons (sideOf p b') SV.!? i) of
      (Just m0, Just m1) -> do
        let held0 = itemOf m0
            held1 = itemOf m1
            who = show p ++ " member " ++ show i ++ ": "
            guarded = lookup held0 boundItems10b == Just (baseOf m0)
        if guarded && held1 /= held0 then Left (who ++ "a " ++ T.unpack held0 ++ " left its species' holder") else Right ()
        if held1 /= held0 && lookup held1 boundItems10b == Just (baseOf m1) then Left (who ++ "gained a " ++ T.unpack held1 ++ " of its own species") else Right ()
        let foeKnows = or [knows (monOf b a) | q <- [P1, P2], q /= p, sHasActive (sideOf q b), let a = activeActor q b]
        pure mempty {s10Kept = fromEnum (guarded && foeKnows && monActive m0 && held1 == held0)}
      _ -> Right mempty
-- | slice 10d: teams of one to three Pokemon, mostly level 100, with the 30 abilities of that phase (Aftermath, Aroma Veil, Comatose, Corrosion, Cursed Body, Damp, Early Bird,
-- Earth Eater, Effect Spore, Electromorphosis, Hospitality, Ice Body, Immunity, Lightning Rod, Limber, Liquid Ooze, Magma Armor, Moody, Motor Drive, Oblivious, Opportunist,
-- Own Tempo, Pickup, Poison Point, Poison Touch, Queenly Majesty, Rain Dish, Rattled, Rock Head, Sand Spit) on most sets and the moves and items they meet on a share of the
-- slots (contact, Ground and Electric moves, priority and recoil moves, draining moves, the weathers, boost moves, the explosions, berries and Fling). A generator of its own, so
-- that the shares of the other generators are unchanged.
genTeams10d :: Dex -> Gen (Team, Team)
genTeams10d dx = (,) <$> genTeam <*> genTeam
  where
    abilities = supportedAbilities dx
    moves = supportedMoves dx
    items = supportedItems dx
    species = supportedSpecies dx
    natures = M.keys (dxNatureIx dx)
    teraTypes = [t | t <- V.toList (dxTypeNames dx), t `notElem` ["Stellar", "???"]]
    abilities10d =
      [ a | a <- [ "aftermath", "aromaveil", "comatose", "corrosion", "cursedbody", "damp", "earlybird", "eartheater", "effectspore", "electromorphosis", "hospitality", "icebody"
                 , "immunity", "lightningrod", "limber", "liquidooze", "magmaarmor", "moody", "motordrive", "oblivious", "opportunist", "owntempo", "pickup", "poisonpoint"
                 , "poisontouch", "queenlymajesty", "raindish", "rattled", "rockhead", "sandspit" ], a `elem` abilities ]
    kit10d = [m | m <- [ "earthquake", "thunderbolt", "quickattack", "extremespeed", "aquajet", "suckerpunch", "gigadrain", "drainpunch", "leechseed", "bravebird", "doubleedge"
                       , "toxic", "thunderwave", "willowisp", "attract", "taunt", "encore", "hurricane", "raindance", "snowscape", "swordsdance", "nastyplot", "skillswap"
                       , "explosion", "selfdestruct", "mistyexplosion", "rest", "sleeptalk", "hex", "shadowball", "bugbuzz", "darkpulse", "uturn", "recycle", "fling", "scald", "sandstorm"
                       , "tackle", "bodyslam", "flamethrower", "icebeam" ], m `elem` moves]
    itemKit = [i | i <- ["sitrusberry", "lumberry", "leftovers", "lifeorb", "rockyhelmet", "covertcloak", "focussash", "mentalherb", "airballoon", "electricseed", "damprock", "icyrock", ""], i `elem` items]
    pickAbility = if null abilities10d then Gen.element abilities else Gen.frequency [(5, Gen.element abilities10d), (1, Gen.element abilities)]
    pickMove = if null kit10d then Gen.element moves else Gen.frequency [(5, Gen.element kit10d), (3, Gen.element moves)]
    pickItem = if null itemKit then Gen.element items else Gen.frequency [(3, Gen.element itemKit), (1, Gen.element items)]
    genTeam = do
      n <- Gen.int (Range.linear 1 3)
      sets <- Gen.list (Range.singleton n) genSet
      either (\e -> error ("genTeams10d: parseTeam rejected a generated team: " ++ e)) pure (parseTeam dx (Array (V.fromList sets)))
    genSet = do
      sp <- Gen.element species
      ms <- nub <$> Gen.list (Range.linear 1 4) pickMove
      nat <- Gen.element natures
      lvl <- Gen.frequency [(3, pure 100), (1, Gen.int (Range.linear 1 100))]
      evs <- Gen.list (Range.singleton 6) (Gen.int (Range.linear 0 252))
      ab <- pickAbility
      it <- pickItem
      tera <- Gen.frequency [(3, Gen.element teraTypes), (1, pure "Stellar")]
      pure (object
        [ "species" .= sp, "teraType" .= tera, "moves" .= ms, "nature" .= nat, "level" .= lvl, "ability" .= ab, "item" .= it
        , "evs" .= object [K.fromText k .= v | (k, v) <- zip ["hp", "atk", "def", "spa", "spd", "spe"] evs]
        ])

-- ---------------------------------------------------------------------------
-- slice 10g: trapping, side guards, rooms, weather suppression

-- | slice 10g: teams of one to three Pokemon, mostly level 100, weighted toward the entries of the phase (the trapping abilities and moves, Perish Song, Yawn, Torment, Uproar,
-- Rollout, Syrup Bomb, Tar Shot, the guards, Mist and Safeguard, the rooms, Air Lock, Cloud Nine, Dry Skin, Klutz, Wind Rider) and what they meet (pivots and Eject Button to
-- leave a link, the statuses, stat drops, priority and spread moves, Fire and wind moves, the weathers, items to suppress). Wind Power is left out: its @charge@ volatile is
-- phase 10f's (LATENT(10f)), so a battle that triggers it holds a volatile with no bodies.
genTrapTeams :: Dex -> Gen (Team, Team)
genTrapTeams dx = (,) <$> genTeam <*> genTeam
  where
    species = supportedSpecies dx
    moves = supportedMoves dx
    abilities = supportedAbilities dx
    items = supportedItems dx
    have = filter (`elem` moves)
    haveAb = filter (`elem` abilities)
    natures = M.keys (dxNatureIx dx)
    teraTypes = [t | t <- V.toList (dxTypeNames dx), t `notElem` ["Stellar", "???"]]
    entryMoves = have ["magicroom", "magneticflux", "meanlook", "mist", "noretreat", "perishsong", "quickguard", "rollout", "safeguard", "silktrap", "spiritshackle", "syrupbomb", "tarshot"
                      , "torment", "uproar", "wideguard", "wonderroom", "yawn"]
    partners = have [ "uturn", "flipturn", "voltswitch", "toxic", "willowisp", "thunderwave", "confuseray", "icywind", "snarl", "growl", "taunt", "protect", "substitute", "rest", "sleeptalk"
                    , "tailwind", "sunnyday", "raindance", "sandstorm", "snowscape", "electricterrain", "mistyterrain", "toxicspikes", "suckerpunch", "extremespeed", "aquajet", "machpunch"
                    , "earthquake", "rockslide", "heatwave", "hurricane", "flamethrower", "surf", "psyshock", "bodypress", "closecombat", "tackle", "feint", "trick", "fling", "knockoff", "outrage" ]
    abilityKit = haveAb ["airlock", "arenatrap", "cloudnine", "dryskin", "klutz", "magnetpull", "shadowtag", "windrider", "intimidate", "synchronize", "static", "insomnia", "soundproof", "goodasgold"
                        , "drought", "drizzle", "contrary", "infiltrator", "prankster", "swiftswim", "chlorophyll"]
    itemKit = filter (`elem` items) ["leftovers", "sitrusberry", "lumberry", "choiceband", "choicescarf", "airballoon", "ejectbutton", "mentalherb", "focussash", "lifeorb", "blacksludge", ""]
    pickMove = Gen.frequency ([(8, Gen.element entryMoves) | not (null entryMoves)] ++ [(6, Gen.element partners) | not (null partners)] ++ [(2, Gen.element moves)])
    pickAbility = Gen.frequency ([(6, Gen.element abilityKit) | not (null abilityKit)] ++ [(2, Gen.element abilities)])
    pickItem = Gen.frequency ([(5, Gen.element itemKit) | not (null itemKit)] ++ [(2, Gen.element items)])
    genTeam = do
      n <- Gen.int (Range.linear 1 3)
      sets <- Gen.list (Range.singleton n) genSet
      either (\e -> error ("genTrapTeams: parseTeam rejected a generated team: " ++ e)) pure (parseTeam dx (Array (V.fromList sets)))
    genSet = do
      sp <- Gen.element species
      ms <- nub <$> Gen.list (Range.linear 2 4) pickMove
      nat <- Gen.element natures
      lvl <- Gen.frequency [(8, pure 100), (1, Gen.int (Range.linear 1 100))]
      evs <- Gen.list (Range.singleton 6) (Gen.int (Range.linear 0 252))
      ab <- pickAbility
      it <- pickItem
      tera <- Gen.element teraTypes
      pure (object
        [ "species" .= sp, "teraType" .= tera, "moves" .= ms, "nature" .= nat, "level" .= lvl, "ability" .= ab, "item" .= it
        , "evs" .= object [K.fromText k .= v | (k, v) <- zip ["hp", "atk", "def", "spa", "spd", "spe"] evs]
        ])

-- | What a slice 10g playout went through, by name (the coverage statements of its property read it).
newtype TrapSeen = TrapSeen (M.Map T.Text Int)
  deriving (Eq, Show)

instance Semigroup TrapSeen where
  TrapSeen a <> TrapSeen b = TrapSeen (M.unionWith (+) a b)

instance Monoid TrapSeen where
  mempty = TrapSeen M.empty

-- | 'playChecked' with the slice 10g checks ('trapStep') at every step, and what the playout went through counted.
playTraps :: Dex -> Team -> Team -> Sample (Either String (Battle, TrapSeen))
playTraps dx t1 t2 = startBattle dx t1 t2 >>= go 0 mempty
  where
    go :: Int -> TrapSeen -> Battle -> Sample (Either String (Battle, TrapSeen))
    go n seen b
      | n > stepCap = pure (Left ("no result within " ++ show stepCap ++ " decision steps"))
      | Left e <- checkBattle dx b = pure (Left e)
      | otherwise = case request b of
          Finished _ -> pure (Right (b, seen <> trapState dx b))
          Awaiting _ a1 a2 -> do
            cs <- pickBoth b a1 a2
            (r, msgs) <- runLogged (const 0) (step dx b cs) -- (logged: 'checkStep' reads the lines it needs)
            case r of
              Left e -> pure (Left ("step rejected legal choices " ++ show cs ++ ": " ++ show e))
              Right b' -> case checkStep dx msgs b b' cs >> trapStep dx b b' of
                Left e -> pure (Left e)
                Right d -> go (n + 1) (seen <> trapState dx b <> d) b'

-- | What a decision point holds of the phase: the entries that leave a state to be seen (the side guards and the quick, wide and silk guards last a turn and are never seen).
trapState :: Dex -> Battle -> TrapSeen
trapState dx b = TrapSeen (M.fromListWith (+) (
  concat
  [ [("a Pokemon trapped at a move request with a trapping foe", 1) | moveRequest, monTrapped m, not (hardLocked m), foeTraps]
    ++ [("a linked trapped volatile", 1) | Volatile i st <- vols, i == fromEnum CTrapped, esB st >= 0]
    ++ [("a trapped volatile with no link (No Retreat)", 1) | Volatile i st <- vols, i == fromEnum CTrapped, esB st < 0]
    ++ [("a perishsong volatile", 1) | has CPerishSong]
    ++ [("a yawn volatile", 1) | has CYawn]
    ++ [("a torment volatile", 1) | has CTorment]
    ++ [("an uproar volatile", 1) | has CUproar]
    ++ [("a rollout volatile", 1) | has CRollout]
    ++ [("a syrupbomb volatile", 1) | has CSyrupBomb]
    ++ [("a tarshot volatile", 1) | has CTarShot]
  | p <- [P1, P2], sHasActive (sideOf p b)
  , let a = activeActor p b
        m = monOf b a
        vols = SV.toList (monVolatiles m)
        has c = any (\(Volatile i _) -> i == fromEnum c) vols
        moveRequest = case request b of Awaiting MoveRequest _ _ -> True; _ -> False
        foeA = activeActor (other p) b
        foeTraps = sHasActive (sideOf (other p) b) && any (hasAbilityByName dx b foeA) ["shadowtag", "arenatrap", "magnetpull"] ]
  ++ [ (label, 1) | p <- [P1, P2], CondEntry i _ <- SV.toList (sConds (sideOf p b)), Just n <- [fmap cnId (dxFieldConds dx V.!? i)], Just label <- [lookup n sideLabels] ]
  ++ [ (label, 1) | CondEntry i _ <- SV.toList (fPseudo (bField b)), Just n <- [fmap cnId (dxFieldConds dx V.!? i)], Just label <- [lookup n roomLabels] ]
  ++ [ ("a weather suppressed by Air Lock or Cloud Nine", 1) | fWeather (bField b) /= noCond, suppressedNow ]))
  where
    sideLabels = [("mist", "Mist up"), ("safeguard", "Safeguard up")]
    roomLabels = [("magicroom", "Magic Room up"), ("wonderroom", "Wonder Room up")]
    -- Field#suppressingWeather: a Pokemon in play with HP, ability Air Lock or Cloud Nine that counts (`ignoringAbility`)
    suppressedNow = or [ hasAbilityByName dx b a "airlock" || hasAbilityByName dx b a "cloudnine" | p <- [P1, P2], sHasActive (sideOf p b), let a = activeActor p b, not (monFainted (monOf b a)) ]

-- | The countdowns of the phase across one step (docs/handlers.md, 10g findings), from Showdown's rules: a @perishsong@ volatile has a duration of 4 and counts down at each
-- Residual (battle.ts 548-568), ending at 0 with its @onEnd@ (`target.faint()`, data/moves.ts 13271); a @yawn@ volatile (duration 2) ends the same way
-- (its `onEnd` tries sleep). A Pokemon that is in play with HP before the step and after it, in a step that ended the turn (the turn counter moved: `endTurn` and its Residual
-- came with it), holds the volatile with one less turn left, or, when it had one left, has fainted (perishsong) or no longer has it (yawn). A step that stays inside the turn
-- (a switch request after a faint or a pivot) changes no duration. A step that starts or ends at a switch request is not checked: the Residual can have run before the
-- request (a faint at the Residual) or not yet, and the turn counter says only when `endTurn` came, so only a step from one move request to the next counts a full turn.
trapStep :: Dex -> Battle -> Battle -> Either String TrapSeen
trapStep dx b b' = (<> faintSeen) <$> (if fullTurn then mconcat <$> mapM one [(p, i) | p <- [P1, P2], i <- [0 .. SV.length (sMons (sideOf p b)) - 1]] else Right mempty)
  where
    -- (what the step went through, for the coverage statement: the faint comes with a switch request, so it is read apart from the full-turn check)
    faintSeen = TrapSeen (M.fromList
      [ ("a Pokemon with one perish turn left had fainted by the next decision point", n)
      | let n = length [ () | p <- [P1, P2], i <- [0 .. SV.length (sMons (sideOf p b)) - 1], isMove b, Just m0 <- [sMons (sideOf p b) SV.!? i], Just m1 <- [sMons (sideOf p b') SV.!? i]
                            , monActive m0, monHp m0 > 0, monFainted m1, Volatile vi st <- SV.toList (monVolatiles m0), vi == fromEnum CPerishSong, esDuration st == 1 ]
      , n > 0 ])
    isMove bb = case request bb of Awaiting MoveRequest _ _ -> True; _ -> False
    -- A Pokemon can leave and come back inside one turn, with its volatiles cleared (`clearVolatile`, pokemon.ts 1530-1582): it switches out by choice and a forcing move
    -- (Roar, Whirlwind, Dragon Tail, Circle Throw: battle-actions.ts @dragIn@) or a Red Card drags it back from its side's only other Pokemon. A step with such a
    -- move or item in play is not checked.
    mayDragBack = or [ any (\ms -> mvId (dxMoves dx V.! msMove ms) `elem` ["roar", "whirlwind", "dragontail", "circlethrow"]) (SV.toList (monMoves m)) || (monItem m /= noItem && itemId dx (monItem m) == "redcard")
                     | p <- [P1, P2], sHasActive (sideOf p b), let m = activeMon p b ]
    fullTurn = isMove b && isMove b' && not mayDragBack
    ended = bTurn b' > bTurn b
    one (p, i) = case (sMons (sideOf p b) SV.!? i, sMons (sideOf p b') SV.!? i) of
      (Just m0, Just m1) | monActive m0 && monHp m0 > 0 && monActive m1 && monHp m1 > 0 || (monActive m0 && monHp m0 > 0 && monFainted m1) -> do
        let who = show p ++ " member " ++ show i ++ ": "
            dur c m = case [esDuration st | Volatile vi st <- SV.toList (monVolatiles m), vi == fromEnum c] of
              (d : _) -> Just d
              [] -> Nothing
            check c name = case dur c m0 of
              Nothing -> Right mempty
              Just d
                | not ended -> if monFainted m1 || dur c m1 == Just d then Right mempty else Left (who ++ name ++ " changed its duration inside a turn")
                | monFainted m1 -> Right mempty
                | d > 1 -> if dur c m1 == Just (d - 1) then Right mempty else Left (who ++ name ++ " had " ++ show d ++ " turns and has " ++ show (dur c m1) ++ " after a turn")
                | otherwise -> if dur c m1 == Nothing then Right mempty else Left (who ++ name ++ " had one turn left and still has the volatile")
        a <- check CPerishSong "perishsong"
        y <- check CYawn "yawn"
        pure (a <> y)
      _ -> Right mempty

-- | slice 10g (stacking: one definition for 'checkBattle' and the Shed Shell property). Whether the foe's trapping ability traps the active Pokemon of @p@: a Shadow Tag holder
-- on a Pokemon without it, an Arena Trap holder on a grounded one, a Magnet Pull holder on a Steel type (abilities.ts 4157, 196, 2517), each only while both are in play
-- (`isAdjacent`, pokemon.ts 2050-2054: neither has fainted).
foeTrapsByAbility :: Dex -> Battle -> Player -> Bool
foeTrapsByAbility dx b p =
  sHasActive (sideOf (other p) b) && not (monFainted (monOf b foeA)) && not (monFainted (monOf b va))
    && ((hasAbilityByName dx b foeA "shadowtag" && not (hasAbilityByName dx b va "shadowtag")) || (hasAbilityByName dx b foeA "arenatrap" && isGrounded dx b va)
        || (hasAbilityByName dx b foeA "magnetpull" && hasTypeNamed dx "Steel" (monOf b va)))
  where
    va = activeActor p b
    foeA = activeActor (other p) b

-- ---------------------------------------------------------------------------
-- slice 10i

-- | Teams of one to three Pokemon, over half of the sets holding a forme or boost ability of slice 10i on a species that can use it (Minior with Shields Down, Palafin, Terapagos with
-- Tera Shift, Eiscue, Morpeko with Aura Wheel, Cramorant with Surf, Meloetta with Relic Song, Greninja-Bond, Zacian, Hydrapple, the Calyrexes, Glastrier and Spectrier, Shaymin-Sky)
-- or the free ones (Truant, Slow Start, Stall, Sticky Hold, Flower Veil, Steadfast, Anger Point, Download, Forewarn, ...), and the moves that meet them: Surf, strikes of every kind,
-- multi-hit and critical-hit moves, flinchers, status moves, Ice moves for Shaymin-Sky's freeze, weather and terrain, Substitute, the recovery moves, and the item-takers.
genTenITeams :: Dex -> Gen (Team, Team)
genTenITeams dx = (,) <$> genTeam <*> genTeam
  where
    species = supportedSpecies dx
    moves = supportedMoves dx
    abilities = supportedAbilities dx
    items = supportedItems dx
    have = filter (`elem` moves)
    ofSpecies = filter (`elem` species)
    natures = M.keys (dxNatureIx dx)
    teraTypes = [t | t <- V.toList (dxTypeNames dx), t `notElem` ["Stellar", "???"]]
    attackKit = have [ "surf", "aurawheel", "relicsong", "earthquake", "thunderbolt", "closecombat", "knockoff", "bulletseed", "iciclespear", "populationbomb", "tripleaxel", "icebeam"
                     , "powdersnow", "frostbreath", "flowertrick", "explosion", "selfdestruct", "uturn", "hyperbeam", "gigaimpact", "ironhead", "rockslide", "airslash", "willowisp"
                     , "toxic", "thunderwave", "stealthrock", "freezingglare", "blizzard", "shadowball", "psychic", "bugbite" ]
    kit = have [ "substitute", "recover", "roost", "synthesis", "protect", "snowscape", "sunnyday", "raindance", "electricterrain", "grassyterrain", "trick", "thief", "fling"
               , "focusenergy", "swordsdance", "leechseed", "memento", "rest", "sleeptalk", "icywind", "growl", "confuseray" ]
    pickMove = Gen.frequency [(4, Gen.element attackKit), (3, Gen.element kit), (1, Gen.element moves)]
    freeAbilities = filter (`elem` abilities)
      [ "truant", "slowstart", "stall", "stickyhold", "flowerveil", "steadfast", "angerpoint", "download", "forewarn", "anticipation", "frisk", "fullmetalbody", "shedskin", "soulheart"
      , "competitive", "intrepidsword", "supersweetsyrup", "chillingneigh", "grimneigh", "asoneglastrier", "asonespectrier", "terashell", "costar", "curiousmedicine" ]
    minior = ["minior", "miniorblue", "miniorgreen", "miniorindigo", "miniororange", "miniorviolet", "minioryellow"]
    -- (species, ability, the tera types it takes, moves it carries)
    holders =
      [ (sp, ab, tera, mvs)
      | (sps, ab, tera, mvs) <-
          [ (minior, "shieldsdown", teraTypes, ["recover", "substitute"])
          , (["palafin"], "zerotohero", teraTypes, ["uturn"])
          , (["terapagos"], "terashift", "Stellar" : teraTypes, ["populationbomb", "stealthrock"])
          , (["eiscue"], "iceface", teraTypes, ["snowscape", "substitute"])
          , (["morpeko"], "hungerswitch", teraTypes, ["aurawheel", "aurawheel"])
          , (["cramorant"], "gulpmissile", teraTypes, ["surf", "surf"])
          , (["meloetta"], "noability", teraTypes, ["relicsong", "relicsong"])
          , (["greninjabond"], "battlebond", teraTypes, [])
          , (["zacian"], "intrepidsword", teraTypes, ["uturn"])
          , (["hydrapple"], "supersweetsyrup", teraTypes, ["uturn"])
          , (["calyrexice"], "asoneglastrier", teraTypes, [])
          , (["calyrexshadow"], "asonespectrier", teraTypes, [])
          , (["glastrier"], "chillingneigh", teraTypes, [])
          , (["spectrier"], "grimneigh", teraTypes, [])
          , (["shayminsky"], "noability", ["Water", "Steel", "Fire"], ["substitute"]) ]
      , sp <- ofSpecies sps, ab `elem` abilities ]
    genTeam = do
      n <- Gen.int (Range.linear 1 3)
      lead <- Gen.frequency [(7, holderSet), (3, plainSet)]
      rest <- Gen.list (Range.singleton (n - 1)) genSet
      either (\e -> error ("genTenITeams: parseTeam rejected a generated team: " ++ e)) pure (parseTeam dx (Array (V.fromList (lead : rest))))
    genSet = Gen.frequency [(4, holderSet), (6, plainSet)]
    holderSet = do
      (sp, ab, teras, must) <- Gen.element holders
      it <- Gen.frequency [(5, pure ""), (4, Gen.element items)]
      ms <- (\xs -> nub (must ++ xs)) <$> Gen.list (Range.linear 1 4) pickMove
      mk sp ms it ab teras
    plainSet = do
      sp <- Gen.element species
      ms <- nub <$> Gen.list (Range.linear 1 4) pickMove
      ab <- Gen.frequency [(3, Gen.element (if null freeAbilities then abilities else freeAbilities)), (1, Gen.element abilities)]
      it <- Gen.frequency [(2, Gen.element items), (1, Gen.element (filter (`elem` items) ["sitrusberry", "lumberry", "quickclaw", "stickybarb", "leftovers", "flameorb", "focussash"]))]
      mk sp ms it ab teraTypes
    mk sp ms it ab teras = do
      nat <- Gen.element natures
      lvl <- Gen.frequency [(3, pure 100), (1, Gen.int (Range.linear 1 100))]
      evs <- Gen.list (Range.singleton 6) (Gen.int (Range.linear 0 252))
      tera <- Gen.element teras
      pure (object
        [ "species" .= sp, "teraType" .= tera, "moves" .= take 4 ms, "nature" .= nat, "level" .= lvl, "ability" .= ab, "item" .= it
        , "evs" .= object [K.fromText k .= v | (k, v) <- zip ["hp", "atk", "def", "spa", "spd", "spe"] evs]
        ])

-- | What a slice 10i playout went through (the coverage statements of its property read it): one count per kind of event, each from the states before and after a step.
data TenISeen = TenISeen
  { tsMeteor :: !Int
  -- ^ a Minior changed to Minior-Meteor or back, in play
  , tsHero :: !Int
  -- ^ a Palafin became Palafin-Hero
  , tsTera :: !Int
  -- ^ a Terapagos became Terastal, or a Terastal became Stellar
  , tsShell :: !Int
  -- ^ Tera Shell's @resisted@ went up on a Terapagos-Terastal
  , tsFace :: !Int
  -- ^ an Eiscue became Eiscue-Noice, or an Eiscue-Noice its face again
  , tsHunger :: !Int
  -- ^ a Morpeko changed forme, in play
  , tsGulp :: !Int
  -- ^ a Cramorant became Gulping or Gorging, or went back
  , tsRelic :: !Int
  -- ^ a Meloetta changed forme, in play
  , tsFreeze :: !Int
  -- ^ a Shaymin-Sky became Shaymin
  , tsFlags :: !Int
  -- ^ a Battle Bond, Supersweet Syrup or Intrepid Sword flag went up
  , tsTruant :: !Int
  -- ^ a Truant holder gained the volatile
  , tsBoost :: !Int
  -- ^ a holder of Competitive, Soul-Heart, Steadfast, Anger Point, Chilling Neigh, Grim Neigh or As One gained stages in a step
  }
  deriving (Eq, Show)

instance Semigroup TenISeen where
  TenISeen a1 a2 a3 a4 a5 a6 a7 a8 a9 a10 a11 a12 <> TenISeen b1 b2 b3 b4 b5 b6 b7 b8 b9 b10 b11 b12 =
    TenISeen (a1 + b1) (a2 + b2) (a3 + b3) (a4 + b4) (a5 + b5) (a6 + b6) (a7 + b7) (a8 + b8) (a9 + b9) (a10 + b10) (a11 + b11) (a12 + b12)

instance Monoid TenISeen where
  mempty = TenISeen 0 0 0 0 0 0 0 0 0 0 0 0

-- | 'playChecked' ('checkBattle', which holds the slice's state invariants, and 'checkStep') with the events of the slice counted at every step.
playTenI :: Dex -> Team -> Team -> Sample (Either String (Battle, TenISeen))
playTenI dx t1 t2 = startBattle dx t1 t2 >>= go 0 mempty
  where
    go :: Int -> TenISeen -> Battle -> Sample (Either String (Battle, TenISeen))
    go n seen b
      | n > stepCap = pure (Left ("no result within " ++ show stepCap ++ " decision steps"))
      | Left e <- checkBattle dx b = pure (Left e)
      | otherwise = case request b of
          Finished _ -> pure (Right (b, seen))
          Awaiting _ a1 a2 -> do
            cs <- pickBoth b a1 a2
            (r, msgs) <- runLogged (const 0) (step dx b cs) -- (logged: 'checkStep' reads the lines it needs)
            case r of
              Left e -> pure (Left ("step rejected legal choices " ++ show cs ++ ": " ++ show e))
              Right b' -> case checkStep dx msgs b b' cs of
                Left e -> pure (Left e)
                Right _ -> go (n + 1) (seen <> tenIStep dx b b') b'

-- | The events of a step ('TenISeen'), read from the Pokemon of both states.
tenIStep :: Dex -> Battle -> Battle -> TenISeen
tenIStep dx b b' = mconcat [one (p, i) | p <- [P1, P2], i <- [0 .. SV.length (sMons (sideOf p b)) - 1]]
  where
    idOf m = spId (speciesData dx (monSpecies m))
    abil m = abilityId dx (monAbility m)
    one (p, i) = case (sMons (sideOf p b) SV.!? i, sMons (sideOf p b') SV.!? i) of
      (Just m0, Just m1) ->
        let a0 = idOf m0
            a1 = idOf m1
            inPlay = monActive m0 && monActive m1
            hasVol c m = any (\(Volatile v _) -> v == fromEnum c) (SV.toList (monVolatiles m))
            gained = sum [max 0 (g1 - g0) | (g0, g1) <- zip (boosts (monBoosts m0)) (boosts (monBoosts m1))]
            boosts x = [bsAtk x, bsDef x, bsSpa x, bsSpd x, bsSpe x]
         in mempty
              { tsMeteor = fromEnum (inPlay && a0 /= a1 && "minior" `T.isPrefixOf` a0 && "minior" `T.isPrefixOf` a1)
              , tsHero = fromEnum (a1 == "palafinhero" && a0 /= a1)
              , tsTera = fromEnum (a0 /= a1 && a1 `elem` ["terapagosterastal", "terapagosstellar"])
              , tsShell = fromEnum (a1 == "terapagosterastal" && abil m1 == "terashell" && esA (monAbilityState m0) /= 1 && esA (monAbilityState m1) == 1)
              , tsFace = fromEnum (a0 /= a1 && "eiscue" `T.isPrefixOf` a0 && "eiscue" `T.isPrefixOf` a1)
              , tsHunger = fromEnum (inPlay && a0 /= a1 && "morpeko" `T.isPrefixOf` a0 && "morpeko" `T.isPrefixOf` a1)
              , tsGulp = fromEnum (a0 /= a1 && "cramorant" `T.isPrefixOf` a0 && "cramorant" `T.isPrefixOf` a1)
              , tsRelic = fromEnum (inPlay && a0 /= a1 && "meloetta" `T.isPrefixOf` a0 && "meloetta" `T.isPrefixOf` a1)
              , tsFreeze = fromEnum (a0 == "shayminsky" && a1 == "shaymin")
              , tsFlags = fromEnum (not (monBondTriggered m0) && monBondTriggered m1) + fromEnum (not (monSyrupTriggered m0) && monSyrupTriggered m1)
                  + fromEnum (not (monSwordBoost m0) && monSwordBoost m1)
              , tsTruant = fromEnum (not (hasVol CTruant m0) && hasVol CTruant m1)
              , tsBoost = fromEnum (inPlay && gained > 0 && abil m1 `elem` ["competitive", "soulheart", "steadfast", "angerpoint", "chillingneigh", "grimneigh", "asoneglastrier", "asonespectrier"])
              }
      _ -> mempty

-- | slice 10h (shared at stacking by 'formeStats' and 'tenIRules'). Whether a Pokemon's stored stats are the expected ones, or differ only in stats that a move of the battle
-- writes, and only for a Pokemon in play: Power Split (Attack, Special Attack), Guard Split (Defense, Special Defense), Speed Swap (Speed) and Power Trick (Attack, Defense) write
-- them (moves.ts 13764, 7955, 17434, 13816), and `clearVolatile`'s `setSpecies(baseSpecies)` (pokemon.ts 1581) recomputes them at the switch-out and the faint. A stat may differ
-- only when some Pokemon of the battle knows a move that writes it.
statEditsAllowed :: Dex -> Battle -> Mon -> Stats -> Bool
statEditsAllowed dx b m expected = null differing || (monActive m && not (monFainted m) && all (`elem` writable) differing)
  where
    writable = [s' | (mvs, ss) <- statWriters, any (\x -> any (\ms -> mvId (dxMoves dx V.! msMove ms) `elem` mvs) (SV.toList (monMoves x) ++ SV.toList (monBaseMoves x))) (concatMap (SV.toList . sMons) [bP1 b, bP2 b]), s' <- ss] -- (slice 10x: a Pokemon that transformed after the write no longer has the move in 'monMoves': 'monBaseMoves')
    -- (slice 10z: Metronome calls each of them, which all have the `metronome` flag, and Baton Pass and Shed Tail copy Power Trick's volatile, whose Copy swaps the replacement's
    -- stored Attack and Defense again: pokemon.ts 1285-1288, moves.ts 13826; the Power Trick user is then a member that knows the move)
    statWriters = [(["powersplit", "metronome"], ["atk", "spa"]), (["guardsplit", "metronome"], ["def", "spd"]), (["speedswap", "metronome"], ["spe"]), (["powertrick", "metronome"], ["atk", "def"])] :: [([T.Text], [T.Text])]
    differing = [n | (n, f) <- [("atk", stAtk), ("def", stDef), ("spa", stSpa), ("spd", stSpd), ("spe", stSpe)], f (monStats m) /= f expected] :: [T.Text]

-- | slice 10h (shared at stacking by 'tenIRules' and the Dauntless Shield rule). Whether an ability can move between the Pokemon of the battle: a member knows Skill Swap, Role Play,
-- Entrainment or Doodle (moves.ts 15328, 4865, 3819), or has Trace as its base ability or its set's (abilities.ts 5120; the set's too, because a permanent forme change replaces
-- the base ability, pokemon.ts 1502-1511: an Ogerpon whose set has Trace has Embody Aspect as its base ability once it has Terastallized, and what it traced before stays done).
abilityMoverIn :: Dex -> Battle -> Bool
abilityMoverIn dx b =
  or [mvId (dxMoves dx V.! msMove ms) `elem` ["skillswap", "roleplay", "entrainment", "doodle", "metronome" {- slice 10z: calls Skill Swap, Role Play, moves.ts 11804-11815 -}] | sd <- [bP1 b, bP2 b], x <- SV.toList (sMons sd), ms <- SV.toList (monMoves x) ++ SV.toList (monBaseMoves x)]
    || or [abilityId dx (f x) == "trace" | sd <- [bP1 b, bP2 b], x <- SV.toList (sMons sd), f <- [monBaseAbility, monSetAbility]]
    -- (slice 10x: a Transform or an Imposter copies the ability, whose Start spends the boost on the copy (pokemon.ts 1363, abilities.ts 855); the flag outlives the copy)
    || transformIn dx b

-- | slice 10x, stacking. Whether a move that runs another Pokemon's or an earlier move can be at work in the battle: a member knows Copycat, Instruct, Transform, Mimic or Sketch (or
-- knew one: 'monBaseMoves'), or has Imposter (moves.ts copycat, instruct, transform, mimic, sketch).
callerIn :: Dex -> Battle -> Bool
callerIn dx b =
  or [mvId (dxMoves dx V.! msMove ms) `elem` ["copycat", "instruct", "transform", "mimic", "sketch", "metronome" {- slice 10z: moves.ts 11804-11815 -}] | sd <- [bP1 b, bP2 b], x <- SV.toList (sMons sd), ms <- SV.toList (monMoves x) ++ SV.toList (monBaseMoves x)]
    || transformIn dx b

-- | slice 10x. Whether a Transform or an Imposter can be at work in the battle: a member knows Transform (or knew it: 'monBaseMoves'), or has Imposter as its set ability.
transformIn :: Dex -> Battle -> Bool
transformIn dx b =
  or [mvId (dxMoves dx V.! msMove ms) == "transform" || abilityId dx (monSetAbility x) == "imposter" | sd <- [bP1 b, bP2 b], x <- SV.toList (sMons sd), ms <- SV.toList (monMoves x) ++ SV.toList (monBaseMoves x)]
