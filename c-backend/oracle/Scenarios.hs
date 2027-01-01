{-# LANGUAGE OverloadedStrings #-}
-- | Named situations for the damage query, one mechanic each. A scenario plays two battles that differ in the mechanic alone and asks one question at the end of both. 'holds'
-- demands that the mechanic moves the reference's answer the way it should, so that a scenario whose setup does not work is an error and not a silent pass; no damage is written
-- down here. The numbers themselves are compared by @ps_replay@, which gets both battles with every question asked at every decision point.
module Scenarios (Scenario (..), Play (..), scenarios, holds) where

import Data.Aeson (Value (..))
import qualified Data.Aeson.Key as K
import qualified Data.Aeson.KeyMap as KM
import qualified Data.Text as T
import qualified Data.Vector as V

import Engine.DamageQuery (DamageCell (..), DamageResult (..))
import Engine.State (Player (..))

-- | The teams, the choices up to the question (as a trace writes them; "" where a player is not asked) and the question: player 1's move slot (from 0), Terastallizing or not, or a cell of
-- a batch, which must be answered on a stand-in state (a switch in that would draw).
data Play = Play { plTeams :: (Value, Value), plChoices :: [(T.Text, T.Text)], plAsk :: (Int, Bool), plCell :: Maybe DamageCell }

-- | What the mechanic does to the highest roll, compared with the battle without it.
data Relation
  = Above -- ^ more damage with the mechanic than without, and some without
  | FromZero -- ^ damage, and sixteen zeros without the mechanic
  | Below -- ^ less, and some
  | Same
  | Immune -- ^ an immunity, and damage without it
  | Reached -- ^ damage, and an immunity without it
  | Certain -- ^ the critical hit is certain, and is not without it
  | Draws -- ^ no answer, for a draw besides the hit's, where the battle without it has one
  | CanCrit -- ^ a critical hit is possible, and is not without it
  | Zeros -- ^ an answer of sixteen zeros, in both
  | Truncated -- ^ a roll is followed by a greater one (the damage is above 65,535), and none is without it
  | Inside -- ^ the first roll is above the last, and both the greatest and the least are between them; without it they are the first and the last

data Scenario = Scenario { scName :: String, scRelation :: Relation, scWith, scWithout :: Play }

-- | Why the reference's two answers do not show the mechanic, or nothing.
holds :: Relation' -> Maybe String
holds (r, a, b) = case r of
  Above | top a > top b, top b > 0 -> Nothing
  FromZero | top a > 0, rolls b == replicate 16 0 -> Nothing
  Below | top a < top b, top a > 0 -> Nothing
  Immune | DamageImmune <- a, top b > 0 -> Nothing
  Reached | top a > 0, DamageImmune <- b -> Nothing
  Same | top a == top b && top a > 0 && a == b -> Nothing
  Certain | odds a == (1, 1), odds b /= (1, 1), top a > 0, top b > 0 -> Nothing
  Draws | DamageUnsupported _ <- a, top b > 0 -> Nothing
  CanCrit | fst (odds a) == 1, top a > 0, critical a, odds b == (0, 1), top b > 0 -> Nothing
  Zeros | rolls a == replicate 16 0, rolls b == replicate 16 0 -> Nothing
  Truncated | rises (rolls a), not (rises (rolls b)), top b > 0 -> Nothing
  Inside | ds@(d : _) <- rolls a, d > last ds, maximum ds > d, minimum ds < last ds, top b > 0, not (rises (rolls b)) -> Nothing
  _ -> Just ("with " ++ show a ++ ", without " ++ show b)
  where
    top x = case x of { DamageRolls (d : _) _ _ -> d; _ -> 0 }
    critical x = case x of { DamageRolls _ (Just cs) _ -> all (> 0) cs; _ -> False }
    rolls x = case x of { DamageRolls ds _ _ -> ds; _ -> [] }
    rises ds = or (zipWith (<) ds (drop 1 ds))
    odds x = case x of { DamageRolls _ _ c -> c; _ -> (0, 1) }

type Relation' = (Relation, DamageResult, DamageResult)

type Set = [(T.Text, Value)]

-- | A Pokemon: species, ability, item, moves; the rest is changed with '#'.
mon :: T.Text -> T.Text -> T.Text -> [T.Text] -> Set
mon s a i ms = [("species", String s), ("ability", String a), ("item", String i), ("moves", Array (V.fromList (map String ms))), ("nature", String "serious"), ("teraType", String "Normal"), ("gender", String "N")]

infixl 5 #
(#) :: Set -> (T.Text, T.Text) -> Set
s # (k, v) = (k, if k == "level" then Number (read (T.unpack v)) else String v) : filter ((/= k) . fst) s

-- | EVs, the others none.
evs :: [(T.Text, Int)] -> Set -> Set
evs es s = ("evs", Object (KM.fromList [(K.fromText k, Number (fromIntegral v)) | (k, v) <- es])) : filter ((/= "evs") . fst) s

team :: [Set] -> Value
team = Array . V.fromList . map (Object . KM.fromList . map (\(k, v) -> (K.fromText k, v)))

-- | One against one: the choices after team preview, then the question.
duel :: Set -> Set -> [(T.Text, T.Text)] -> (Int, Bool) -> Play
duel a b cs ask = Play (team [a], team [b]) (("team 1", "team 1") : cs) ask Nothing

-- | The question at the first turn of a duel, about the first move.
now :: Set -> Set -> Play
now a b = duel a b [] (0, False)

-- | A foe that takes hits, and one with nothing of note about it.
wall, plainFoe :: Set
wall = mon "corviknight" "noability" "" ["roost", "irondefense", "swordsdance", "protect"]
plainFoe = mon "blissey" "noability" "" ["softboiled", "irondefense", "swordsdance", "protect"]

scenarios :: [Scenario]
scenarios =
  [ -- abilities of the attacker
    ability "supreme overlord with a fainted ally" Above (\a -> afterFaint (mon "kingambit" a "" ["kowtowcleave"]) wall) "supremeoverlord"
  , Scenario "last respects with a fainted ally" Above (afterFaint (mon "houndstone" "noability" "" ["lastrespects"]) wall) (now (mon "houndstone" "noability" "" ["lastrespects"]) wall)
  , ability "protosynthesis in the sun" Above (\a -> now (mon "greattusk" a "" ["headsmash"]) (mon "torkoal" "drought" "" ["protect"])) "protosynthesis"
  , item "protosynthesis by booster energy" Above (\i -> now (mon "roaringmoon" "protosynthesis" i ["knockoff"]) plainFoe) "boosterenergy"
  , ability "quark drive on electric terrain" Above (\a -> now (mon "ironvaliant" a "" ["closecombat"]) (mon "pincurchin" "electricsurge" "" ["protect"])) "quarkdrive"
  , item "quark drive by booster energy" Above (\i -> now (mon "ironvaliant" "quarkdrive" i ["closecombat"]) wall) "boosterenergy"
  , ability "sword of ruin" Above (\a -> now (mon "chienpao" a "" ["iciclecrash"]) wall) "swordofruin"
  , ability "beads of ruin" Above (\a -> now (mon "chiyu" a "" ["flamethrower"]) wall) "beadsofruin"
  , ability "tablets of ruin" Below (\a -> now (mon "greattusk" "noability" "" ["closecombat"]) (mon "wochien" a "" ["protect"])) "tabletsofruin"
  , ability "vessel of ruin" Below (\a -> now (mon "gholdengo" "noability" "" ["shadowball"]) (mon "tinglu" a "" ["protect"])) "vesselofruin"
  , ability "sharpness" Above (\a -> now (mon "gallade" a "" ["sacredsword"]) wall) "sharpness"
  , ability "technician" Above (\a -> now (mon "scizor" a "" ["bulletpunch"]) plainFoe) "technician"
  , ability "adaptability" Above (\a -> now (mon "dragalge" a "" ["dracometeor"]) wall) "adaptability"
  , ability "tinted lens" Above (\a -> now (mon "venomoth" a "" ["bugbuzz"]) wall) "tintedlens"
  , ability "orichalcum pulse" Above (\a -> duel (mon "koraidon" a "" ["closecombat", "sunnyday"]) wall [("move 2", "move 4")] (0, False)) "orichalcumpulse"
  , ability "hadron engine" Above (\a -> duel (mon "miraidon" a "" ["dracometeor", "electricterrain"]) wall [("move 2", "move 4")] (0, False)) "hadronengine"
  , ability "guts with a flame orb" Above (\a -> duel (mon "ursaring" a "flameorb" ["bodyslam", "protect"]) wall [("move 2", "move 4")] (0, False)) "guts"
  , ability "scrappy against a ghost" Reached (\a -> now (mon "ursalunabloodmoon" a "" ["hypervoice"]) (mon "dragapult" "noability" "" ["protect"])) "scrappy"
    -- abilities of the target
  , ability "purifying salt" Below (\a -> now (mon "gholdengo" "noability" "" ["shadowball"]) (mon "garganacl" a "" ["protect"])) "purifyingsalt"
  , ability "multiscale" Below (\a -> now (mon "gholdengo" "noability" "" ["shadowball"]) (mon "dragonite" a "" ["protect"])) "multiscale"
  , ability "fluffy" Below (\a -> now (mon "greattusk" "noability" "" ["closecombat"]) (mon "blissey" a "" ["protect"])) "fluffy"
  , Scenario "tera shell at full HP" Below (duel (hitter ["closecombat", "surf", "protect"]) (mon "terapagos" "terashift" "" ["calmmind"]) [("move 3", "move 1")] (0, False)) (duel (hitter ["closecombat", "surf", "protect"]) (mon "terapagos" "terashift" "" ["calmmind"]) [("move 2", "move 1")] (0, False))
  , ability "unaware target after swords dance" Below (\a -> duel (mon "kingambit" "noability" "" ["ironhead", "swordsdance"]) (mon "dondozo" a "" ["protect"]) [("move 2", "move 1")] (0, False)) "unaware"
  , ability "unaware user against iron defense" Above (\a -> duel (mon "skeledirge" a "" ["earthquake", "protect"]) plainFoe [("move 2", "move 2")] (0, False)) "unaware"
  , ability "mold breaker through levitate" Reached (\a -> now (mon "excadrill" a "" ["earthquake"]) (mon "latios" "levitate" "" ["protect"])) "moldbreaker"
  , ability "mold breaker through multiscale" Above (\a -> now (mon "excadrill" a "" ["rockslide"]) (mon "dragonite" "multiscale" "" ["protect"])) "moldbreaker"
    -- Terastallization
  , tera "tera stab, the type it has" (mon "kingambit" "noability" "" ["kowtowcleave"] # ("teraType", "Dark"))
  , tera "tera stab, a new type" (mon "kingambit" "noability" "" ["lowkick", "terablast"] # ("teraType", "Fighting")) 
  , tera "tera stellar, a move of a type it has" (mon "kingambit" "noability" "" ["kowtowcleave"] # ("teraType", "Stellar"))
  , tera "tera blast stellar" (mon "dragonite" "noability" "" ["terablast"] # ("teraType", "Stellar"))
  , Scenario "tera raises a weak move to 60" Same (terastal (mon "corviknight" "noability" "" ["peck"] # ("teraType", "Flying"))) (terastal (mon "corviknight" "noability" "" ["aerialace"] # ("teraType", "Flying")))
  , Scenario "tera does not raise a weak move of priority" Below (terastal (mon "scizor" "noability" "" ["bulletpunch"] # ("teraType", "Steel"))) (terastal (mon "scizor" "noability" "" ["metalclaw"] # ("teraType", "Steel")))
  , Scenario "tera stellar, the boost once for a type" Below (duel stellar (mon "blissey" "noability" "" ["softboiled"]) [("move 1 terastallize", "move 1")] (0, False)) (duel stellar (mon "blissey" "noability" "" ["softboiled"]) [("move 2", "move 1")] (0, True))
  , Scenario "tera changes what the target resists" Above (duel gambit (mon "kingambit" "noability" "" ["protect"] # ("teraType", "Ghost")) [("move 2", "move 1 terastallize")] (0, False)) (duel gambit (mon "kingambit" "noability" "" ["protect"] # ("teraType", "Ghost")) [("move 2", "move 1")] (0, False))
  , tera "ogerpon hearthflame" (mon "ogerponhearthflame" "moldbreaker" "hearthflamemask" ["ivycudgel"] # ("teraType", "Fire"))
    -- terrain and weather
  , field "electric terrain" Above "electricterrain" "thunderbolt" plainFoe
  , field "grassy terrain" Above "grassyterrain" "energyball" plainFoe
  , field "grassy terrain and earthquake" Below "grassyterrain" "earthquake" plainFoe
  , field "psychic terrain" Above "psychicterrain" "psychic" plainFoe
  , field "psychic terrain and expanding force" Above "psychicterrain" "expandingforce" plainFoe
  , field "misty terrain" Below "mistyterrain" "dracometeor" plainFoe
  , field "rain and water" Above "raindance" "surf" plainFoe
  , field "rain and fire" Below "raindance" "flamethrower" plainFoe
  , field "sun and fire" Above "sunnyday" "flamethrower" plainFoe
  , field "sun and hydro steam" Above "sunnyday" "hydrosteam" plainFoe
  , field "sun and weather ball" Above "sunnyday" "weatherball" plainFoe
  , field "sand and a rock type's special defense" Below "sandstorm" "surf" (mon "tyranitar" "noability" "" ["honeclaws"])
  , field "snow and an ice type's defense" Below "snowscape" "closecombat" (mon "baxcalibur" "noability" "" ["honeclaws"])
    -- screens
  , screen "reflect" Below "reflect" "closecombat"
  , screen "light screen" Below "lightscreen" "surf"
  , Scenario "aurora veil" Below (duel (hitter ["surf", "protect"]) (mon "ninetalesalola" "snowwarning" "" ["auroraveil", "protect"]) [("move 2", "move 1")] (0, False)) (duel (hitter ["surf", "protect"]) (mon "ninetalesalola" "snowwarning" "" ["auroraveil", "protect"]) [("move 2", "move 2")] (0, False))
  , screen "brick break ends reflect" Same "reflect" "brickbreak"
  , screen "psychic fangs ends reflect" Same "reflect" "psychicfangs"
    -- critical hits
  , Scenario "wicked blow is always critical" Certain (now (mon "urshifu" "noability" "" ["wickedblow", "darkestlariat"]) plainFoe) ((now (mon "urshifu" "noability" "" ["wickedblow", "darkestlariat"]) plainFoe) {plAsk = (1, False)})
  , ability "flower trick against shell armor" Below (\a -> now (mon "meowscarada" "noability" "" ["flowertrick"]) (mon "blissey" a "" ["protect"])) "shellarmor"
  , item "surging strikes and a scope lens" Same (\i -> now (mon "urshifurapidstrike" "noability" i ["surgingstrikes"]) plainFoe) "scopelens"
  , item "night slash, super luck and a scope lens" Certain (\i -> now (mon "weavile" "superluck" i ["nightslash"]) plainFoe) "scopelens"
    -- which stats a move reads
  , Scenario "body press after iron defense" Above (duel press wall [("move 2", "move 4")] (0, False)) (duel press wall [("move 3", "move 4")] (0, False))
  , Scenario "foul play against swords dance" Above (duel foul plainFoe [("move 2", "move 3")] (0, False)) (duel foul plainFoe [("move 2", "move 1")] (0, False))
  , Scenario "psyshock reads defense" Below (duel psy plainFoe [("move 3", "move 2")] (0, False)) (duel psy plainFoe [("move 3", "move 1")] (0, False))
  , Scenario "psychic does not read defense" Same (duel psy plainFoe [("move 3", "move 2")] (1, False)) (duel psy plainFoe [("move 3", "move 1")] (1, False))
  , Scenario "knock off with an item to knock off" Above (now (hitter ["knockoff"]) (mon "blissey" "noability" "leftovers" ["protect"])) (now (hitter ["knockoff"]) (mon "blissey" "noability" "" ["protect"]))
  , item "acrobatics with an item" Below (\i -> now (hitter ["acrobatics"] # ("item", i)) plainFoe) "leftovers"
    -- several hits: the query's is the first
  , item "loaded dice and bullet seed" Same (\i -> now (hitter ["bulletseed"] # ("item", i)) plainFoe) "loadeddice"
  , item "loaded dice and population bomb" Same (\i -> now (hitter ["populationbomb"] # ("item", i)) plainFoe) "loadeddice"
  , item "muscle band and triple axel" Above (\i -> now (hitter ["tripleaxel"] # ("item", i)) plainFoe) "muscleband"
    -- damage that is no formula's
  , Scenario "seismic toss by level" Below (now (hitter ["seismictoss"] # ("level", "57")) plainFoe) (now (hitter ["seismictoss"]) plainFoe)
  , Scenario "night shade against a normal type" Immune (now (hitter ["nightshade"]) plainFoe) (now (hitter ["nightshade"]) wall)
  , Scenario "super fang after a hit" Below (duel (hitter ["superfang", "surf"]) (mon "blissey" "noability" "" ["growl"]) [("move 2", "move 1")] (0, False)) (now (hitter ["superfang", "surf"]) (mon "blissey" "noability" "" ["growl"]))
  , Scenario "ruination after a hit" Below (duel (hitter ["ruination", "surf"]) (mon "blissey" "noability" "" ["growl"]) [("move 2", "move 1")] (0, False)) (now (hitter ["ruination", "surf"]) (mon "blissey" "noability" "" ["growl"]))
  , Scenario "final gambit by HP" Below (now (hitter ["finalgambit"] # ("level", "50")) wall) (now (hitter ["finalgambit"]) wall)
    -- (4 EVs are 1 HP; what the engine marks a hit without a damage with is no difference of HPs)
  , Scenario "endeavor against 1 HP more, and against the same" FromZero (endeavor 0 4) (endeavor 0 0)
  , Scenario "endeavor against 1 HP less, and 2 HP less" Zeros (endeavor 4 0) (endeavor 8 0)
  , Scenario "endeavor against the same HP, and 1 HP less" Zeros (endeavor 0 0) (endeavor 4 0)
  , Scenario "sheer cold takes everything" Above (now (hitter ["sheercold"]) plainFoe) (now (hitter ["icebeam"]) plainFoe)
    -- immunities
  , Scenario "ground against a flying type" Immune (now (hitter ["earthquake"]) wall) (now (hitter ["earthquake"]) (wall # ("item", "ironball")))
  , field "gravity and a flying type" Reached "gravity" "earthquake" wall
  , Scenario "poison against a steel type" Immune (now (hitter ["sludgebomb"]) wall) (now (hitter ["sludgebomb"]) plainFoe)
  , item "ring target" Reached (\i -> now (hitter ["sludgebomb"]) (wall # ("item", i))) "ringtarget"
  , ability "levitate" Immune (\a -> now (hitter ["earthquake"]) (mon "latios" a "" ["protect"])) "levitate"
    -- charge moves, items, other draws
  , Scenario "charge ends before electro shot's second turn" Same (duel (hitter ["electroshot", "charge", "protect"]) (mon "blissey" "noability" "" ["softboiled", "protect"]) [("move 2", "move 2")] (0, False)) (duel (hitter ["electroshot", "charge", "protect"]) (mon "blissey" "noability" "" ["softboiled", "protect"]) [("move 3", "move 2")] (0, False))
  , Scenario "moongeist beam, asked about under electro shot's lock, goes through shell armor" CanCrit (underLock 0) (underLock 2)
  , Scenario "more damage than 16 bits hold" Truncated (waterfall [("move 2", "move 1"), ("move 2", "move 1")]) (waterfall [("move 2", "move 1"), ("move 3", "move 1")])
  , Scenario "products of more than 32 bits" Inside (passed "1" ("move 1", "move 2")) (passed "100" ("move 4", "move 4"))
  , Scenario "metal burst of a revived stand-in" FromZero (revived ("move 3", "move 1")) (revived ("move 2", "move 2"))
  , Scenario "charge and thunderbolt" Above (duel (hitter ["thunderbolt", "charge", "protect"]) plainFoe [("move 2", "move 4")] (0, False)) (duel (hitter ["thunderbolt", "charge", "protect"]) plainFoe [("move 3", "move 4")] (0, False))
  , item "life orb" Above (\i -> now (hitter ["surf"] # ("item", i)) plainFoe) "lifeorb"
  , item "choice specs" Above (\i -> now (hitter ["surf"] # ("item", i)) plainFoe) "choicespecs"
  , item "assault vest" Below (\i -> now (hitter ["surf"]) (mon "blissey" "noability" i ["softboiled"])) "assaultvest"
  , item "a berry that resists" Below (\i -> now (hitter ["closecombat"]) (mon "kingambit" "noability" i ["protect"])) "chopleberry"
  , Scenario "present draws" Draws (now (hitter ["present"]) plainFoe) (now (hitter ["surf"]) plainFoe)
  , Scenario "fickle beam draws" Draws (now (hitter ["ficklebeam"]) plainFoe) (now (hitter ["surf"]) plainFoe)
  ]
  where
    ability name r play a = Scenario name r (play a) (play "noability")
    item name r play i = Scenario name r (play i) (play "")
    terastal s = (now s wall) {plAsk = (0, True)}
    tera name s = Scenario name Above (terastal s) (now s wall)
    -- a Pokemon with no ability, whose types few of the moves have
    hitter = mon "mew" "noability" ""
    gambit = mon "kingambit" "noability" "" ["kowtowcleave", "protect"]
    stellar = mon "dragonite" "noability" "" ["aerialace", "protect"] # ("teraType", "Stellar")
    press = mon "corviknight" "noability" "" ["bodypress", "irondefense", "protect"]
    foul = mon "mandibuzz" "noability" "" ["foulplay", "protect"]
    psy = mon "gardevoir" "noability" "" ["psyshock", "psychic", "protect"]
    endeavor mine theirs = now (evs [("hp", mine)] (hitter ["endeavor"])) (evs [("hp", theirs)] (mon "mew" "noability" "" ["splash"]))
    underLock slot = duel (hitter ["moongeistbeam", "electroshot", "shadowball"]) (mon "mew" "shellarmor" "" ["splash"]) [("move 2", "move 1")] (slot, False)
    waterfall cs = duel (evs [("atk", 252)] (mon "azumarill" "hugepower" "" ["waterfall", "swordsdance", "protect"] # ("nature", "adamant"))) (mon "geodude" "noability" "" ["splash"] # ("level", "1")) cs (0, False)
    -- the user sets the field, or protects itself
    field name r setter move foe = let me = hitter [move, setter, "protect"] in
      Scenario name r (duel me foe [("move 2", "move 1")] (0, False)) (duel me foe [("move 3", "move 1")] (0, False))
    screen name r move hit = let foe = mon "blissey" "noability" "" [move, "protect"]; me = hitter [hit, "protect"] in
      Scenario name r (duel me foe [("move 2", "move 1")] (0, False)) (duel me foe [("move 2", "move 2")] (0, False))
    -- the lead's Explosion takes itself, and the second Pokemon comes in
    afterFaint s foe = Play (team [mon "electrode" "noability" "" ["explosion"], s], team [foe]) [("team 12", "team 1"), ("move 1", "move 4"), ("switch 2", "")] (0, False) Nothing
    -- Mew raises its Special Attack and lowers the foe's Special Defense by six stages each, and passes the boosts on in the sun, in the turn of the foe's Glaive Rush: a damage of many millions
    -- on a foe of level 1, or none of that on one of level 100. The products that the formula truncates to 32 bits before it divides them pass 2^32.
    passed lvl (up, down) = Play
      ( team [ mon "mew" "noability" "" ["nastyplot", "faketears", "batonpass", "splash"] # ("gender", "")
             , evs [("spa", 240)] (mon "chandelure" "solarpower" "choicespecs" ["blastburn"]) # ("nature", "hardy") # ("teraType", "Fire") # ("gender", "M") ]
      , team [mon "snover" "fluffy" "" ["splash", "sunnyday", "glaiverush"] # ("nature", "hardy") # ("level", lvl) # ("gender", "M")] )
      ([("team 12", "team 1")] ++ replicate 3 (up, "move 1") ++ replicate 2 (down, "move 1") ++ [(down, "move 2"), ("move 3", "move 3"), ("switch 2", "")]) (0, True) Nothing
    -- The lead faints, by the foe or by its own hand, and is revived. Its Metal Burst against the foe's second Pokemon, when both come in with one speed: the switches would draw, and the cell is
    -- answered by the stand-in. What hit a Pokemon last is kept over its faint.
    revived blow = Play
      ( team [mon "mew" "noability" "" ["metalburst", "memento", "splash"] # ("level", "1"), mon "pawmot" "noability" "" ["revivalblessing", "protect"]]
      , team [mon "dragonite" "noability" "" ["surf", "splash"], mon "mew" "noability" "" ["splash"] # ("level", "1")] )
      [("team 12", "team 12"), blow, ("switch 2", ""), ("move 1", "move 2"), ("switch 2", "")] (0, False) (Just (DamageCell P1 0 0 False 1))
