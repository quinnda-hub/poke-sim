-- | The canonical form of a battle state: every field of 'Battle' as sections of integers. @ps_canon@ (c-backend/src/ps_canon.c) writes the same sections from
-- the C state, so two states are equal exactly when their sections are. The order and the meaning of the numbers here are the contract between the two.
module Canon (sections, sectionCount, actorCode, choiceCode) where

import Data.Bits (shiftL, (.&.), (.|.))
import qualified Data.Map.Strict as M
import qualified Data.Text as T
import qualified Data.Vector.Strict as SV
import qualified Data.Vector.Unboxed as U

import Engine.Choice (Choice (..))
import Engine.Dex (Dex (..), EvMask (..))
import Engine.Event (EffectKey (..), EffectKind (..))
import Engine.State

-- | Battle, field, the two sides, the twelve Pokemon (absent ones empty), and the stored event masks.
sectionCount :: Int
sectionCount = 17

actorCode :: Actor -> Int
actorCode (Actor p o) = playerIx p * 8 + o

-- | A choice as one integer: its kind in the low three bits, its argument above. A team order holds its positions, three bits each, the lead lowest.
choiceCode :: Maybe Choice -> Int
choiceCode mc = case mc of
  Nothing -> 0
  Just (Team xs) -> 1 .|. (foldr (\x acc -> (acc `shiftL` 3) .|. x) 0 xs `shiftL` 3)
  Just (Move n) -> 2 .|. (n `shiftL` 3)
  Just (MoveTera n) -> 3 .|. (n `shiftL` 3)
  Just (Switch n) -> 4 .|. (n `shiftL` 3)
  Just TestFight -> 5

sections :: Dex -> Battle -> [[Int]]
sections dx b =
  [battle b, field (bField b), side recycle (bP1 b), side recycle (bP2 b)] ++ mons (bP1 b) ++ mons (bP2 b) ++ [heard b]
  where
    mons s = [maybe [] mon (sMons s SV.!? i) | i <- [0 .. 5]]
    recycle = M.findWithDefault (-1) (T.pack "recycle") (dxMoveIx dx)

bool :: Bool -> Int
bool = fromEnum

list :: (a -> [Int]) -> [a] -> [Int]
list f xs = length xs : concatMap f xs

effectState :: EffectState -> [Int]
effectState (EffectState o d a c t) = [o, d, a, c, bool t]

cond :: CondEntry -> [Int]
cond (CondEntry i st) = i : effectState st

battle :: Battle -> [Int]
battle b =
  [bTurn b, request, result, bool (bMidTurn b), bEffectOrder b, bLastMove b, bLastSuccessfulMoveThisTurn b]
    ++ maybe [0] (\m -> [1, actorCode (muUser m), bool (muIgnoreAbility m), muMove m, bool (muHasSheerForce m), bool (muExternal m), muType m]) (bActiveMove b)
    ++ list pure (U.toList (bSpeedOrder b))
    ++ list (\f -> [actorCode (feTarget f), maybe (-1) actorCode (feSource f)] ++ maybe [-1, -1] (\(EffectKey k i) -> [effectKind k, i]) (feEffect f)) (SV.toList (bFaintQueue b))
    ++ list action (SV.toList (bQueue b))
  where
    request = case bRequest b of { ReqNone -> 0; ReqTeamPreview -> 1; ReqMove -> 2; ReqSwitch -> 3 }
    result = case bResult b of { Ongoing -> 0; Won P1 -> 1; Won P2 -> 2; Tied -> 3 }

effectKind :: EffectKind -> Int
effectKind k = case k of
  EffStatus -> 0
  EffVolatile -> 1
  EffAbility -> 2
  EffItem -> 3
  EffSideCond -> 4
  EffWeather -> 5
  EffTerrain -> 6
  EffPseudoWeather -> 7
  EffMove -> 8
  EffRecoil -> 9
  EffDrain -> 10
  EffSlotCond -> 11
  EffCrash -> 12

action :: Action -> [Int]
action a = [kind, acOrder a, acPriority a, acSpeed a, maybe (-1) actorCode (acActor a), acArg a, bool (acPranksterBoosted a), acFractional a, acSource a]
  where
    kind = case acKind a of
      KTeam -> 0
      KStart -> 1
      KInstaSwitch -> 2
      KBeforeTurn -> 3
      KRunSwitch -> 4
      KSwitch -> 5
      KTerastallize -> 6
      KPriorityChargeMove -> 7
      KBeforeTurnMove -> 8
      KMove -> 9
      KResidual -> 10
      KRevivalBlessing -> 11

field :: Field -> [Int]
field f = [fWeather f] ++ effectState (fWeatherState f) ++ [fTerrain f] ++ effectState (fTerrainState f) ++ list cond (SV.toList (fPseudo f))

-- | The last argument of a side's section: the sets' spreads, as far as the C engine keeps them ('ps_spread' and the level): what a replaced set is compared with
-- ('spreadOf s == old' of the damage batch), and whether the set has Recycle (the index is the first argument).
side :: Int -> Side -> [Int]
side recycle s =
  [sLeft s, bool (sHasActive s), bool (sTeraUsed s), sTotalFainted s, sFaintedThisTurn s, sFaintedLastTurn s]
    ++ list pure (U.toList (sSlots s))
    ++ list pure (U.toList (sSetItems s))
    ++ list cond (SV.toList (sConds s))
    ++ list cond (SV.toList (sSlotConds s))
    ++ list spread (SV.toList (sSetSpreads s))
  where
    spread sp =
      let ivs = U.toList (spIvs sp)
          evs = U.toList (spEvs sp)
          low = zipWith (\iv ev -> iv * 4 + ev .&. 3) ivs evs -- the IV and the EVs modulo 4 of a stat, seven bits
          twos (x : y : more) = x * 128 + y : twos more
          twos _ = []
       in [spSpecies sp, spLevel sp, spNature sp] ++ zipWith (\iv ev -> iv + ev `quot` 4) ivs evs ++ twos low ++ [bool (recycle `U.elem` spMoves sp)]

mon :: Mon -> [Int]
mon m =
  [ monSpecies m, monBaseSpecies m, monLevel m, gender, monHp m, monMaxHp m, status ]
    ++ effectState (monStatusState m)
    ++ stats (monStats m) ++ stats (monBaseStoredStats m) ++ boosts (monBoosts m)
    ++ [ monType1 m, monType2 m, monAddedType m, monTeraType m, bool (monTerastallized m), monTypeBits m, monSpeed m
       , bool (monFainted m), bool (monFaintQueued m), bool (monActive m), switchFlag, bool (monForceSwitchFlag m), bool (monTrapped m)
       , monAbility m, monBaseAbility m, monSetAbility m ]
    ++ effectState (monAbilityState m)
    ++ [monItem m] ++ effectState (monItemState m)
    ++ [ monLastMove m, monLastMoveUsed m, monLastMoveUsedType m, monActiveTurns m, bool (monShieldBoost m), bool (monSwordBoost m), bool (monBondTriggered m)
       , bool (monSyrupTriggered m), monFormeFlags m ]
    ++ [ moveResult (mtMoveThisTurnResult t), moveResult (mtMoveLastTurnResult t), bool (mtNewlySwitched t), bool (mtStatsRaisedThisTurn t), bool (mtStatsLoweredThisTurn t)
       , mtActiveMoveActions t, bool (mtUsedItemThisTurn t), stale (mtStaleness t), stale (mtPendingStaleness t), bool (mtVolatileStaleness t), mtLastItem t, mtHurtThisTurn t
       , mtTimesAttacked t, bool (mtAteBerry t), mtMimicMask t, bool (mtTransformed t), bool (mtNoTera t), mtHidden t, mtIllusion t ]
    ++ list slot (SV.toList (monMoves m))
    ++ list slot (SV.toList (mtBaseMoves t))
    ++ list (\(Volatile i st) -> i : effectState st) (SV.toList (monVolatiles m))
    ++ list attacker (readable (SV.toList (mtAttackedBy t)))
  where
    t = monTurn m
    -- the list only grows while the attacker stays in, and of the entries of earlier turns no reader sees more than the last and the last with a number
    -- ('lastAttackedBy', 'Engine.Dispatch.lastDamagedBy'): the C backend keeps just those, so just those are compared
    readable as =
      let (old, new) = (filter (not . atThisTurn) as, filter atThisTurn as)
          n = length old
          keep = [n - 1] ++ take 1 [i | (i, a) <- reverse (zip [0 ..] old), atNumeric a]
       in [a | (i, a) <- zip [0 ..] old, i `elem` keep] ++ new
    gender = case monGender m of { GenderM -> 0; GenderF -> 1; GenderNone -> 2 }
    status = case monStatus m of { StatusNone -> 0; StatusFainted -> 1; StatusBrn -> 2; StatusPar -> 3; StatusPsn -> 4; StatusTox -> 5; StatusFrz -> 6; StatusSlp -> 7 }
    switchFlag = case monSwitchFlag m of { NoSwitch -> 0; SwitchForced -> 1; SwitchRevive -> 2; SwitchMove i -> 3 + (i + 3) }
    stats (Stats a d sa sd sp) = [a, d, sa, sd, sp]
    boosts (Boosts a d sa sd sp ac ev) = [a, d, sa, sd, sp, ac, ev]
    moveResult r = case r of { MoveUndefined -> 0; MoveNull -> 1; MoveFalse -> 2; MoveTrue -> 3 }
    stale r = case r of { StaleNone -> 0; StaleInternal -> 1; StaleExternal -> 2 }
    slot ms = [msMove ms, msPP ms, msMaxPP ms, bool (msDisabled ms), bool (msUsed ms)]
    attacker a = [actorCode (atSource a), atDamage a, bool (atNumeric a), bool (atThisTurn a), atMove a, playerIx (atSlot a), bool (atPhysical a)]

-- | The stored event masks: a cache of the state, compared so that a stale mask in the C backend is found where it goes stale and not where it first matters.
heard :: Battle -> [Int]
heard b = mask (fHeard (bField b)) ++ concat [mask (sCondsHeard s) ++ mask (sSlotHeard s) ++ mask (sReach s) ++ concat [mask (monHeard m) | m <- SV.toList (sMons s)] | s <- [bP1 b, bP2 b]]
  where
    mask (EvMask l h) = [fromIntegral l, fromIntegral h]
