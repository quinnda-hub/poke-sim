{-# LANGUAGE OverloadedStrings #-}
-- | A message as Showdown's line, byte for byte (view slice). @render roster dex msg@ is the text the pinned Showdown
-- writes for the line; "Engine.View.Parse" is its inverse.
module Engine.View.Render
  ( render
  , renderFields
  , identText
  , detailsText
  , previewDetailsText
  , healthText
  , tagText
  ) where

import qualified Data.Text as T

import Engine.Dex (Dex)
import Engine.Format (FormatLines (..), formatLines)
import Engine.Rule (BoostStat)
import Engine.State (Gender (..), Player (..))
import Engine.View.Msg
import Engine.View.Names
import Engine.View.Roster

-- | The line of a message.
render :: Roster -> Dex -> Msg -> T.Text
render r dx m = case m of
  MUnknown t -> t
  _ -> "|" <> T.intercalate "|" (renderFields r dx m)

showT :: Int -> T.Text
showT = T.pack . show

playerId :: Player -> T.Text
playerId P1 = "p1"
playerId P2 = "p2"

-- | A Pokemon (pokemon.ts toString 552): @p1a: Name@ when active, @p1: Name@ when not.
identText :: Roster -> Ident -> T.Text
identText r (Ident p i a) =
  playerId p <> (if a then "a" else "") <> ": " <> nick r p i

-- | A Pokemon's name as the roster has it (a placeholder for one not learned yet).
nick :: Roster -> Player -> Int -> T.Text
nick r p i = maybe ("#" <> showT i) id (monName r p i)

-- | A details string (pokemon.ts getFullDetails 565).
detailsText :: Dex -> Details -> T.Text
detailsText dx (Details s lvl g shiny tera) =
  speciesName dx (detailsSpecies dx s)
    <> (if lvl == 100 then "" else ", L" <> showT lvl)
    <> genderText g
    <> (if shiny then ", shiny" else "")
    <> maybe "" (\t -> ", tera:" <> typeName dx t) tera

genderText :: Gender -> T.Text
genderText GenderM = ", M"
genderText GenderF = ", F"
genderText GenderNone = ""

-- | A details string in team preview (data/rulesets.ts 645-653): no @shiny@, and the formes Showdown hides as @Name-*@.
previewDetailsText :: Dex -> Details -> T.Text
previewDetailsText dx (Details s lvl g _ _) =
  nm <> (if hidden then "-*" else "")
    <> (if lvl == 100 then "" else ", L" <> showT lvl)
    <> genderText g
  where
    sp = previewSpecies dx s
    nm = speciesName dx sp
    hidden = nm `elem` ["Zacian", "Zamazenta", "Greninja", "Gourgeist", "Pumpkaboo", "Xerneas", "Silvally", "Urshifu", "Dudunsparce"]

-- | A health string (pokemon.ts getHealth 2082-2110).
healthText :: Health -> T.Text
healthText (Health hp st) = case hp of
  HpFainted -> "0 fnt"
  HpExact h mx -> showT h <> "/" <> showT mx <> status
  HpPercent n -> showT n <> "/100" <> status
  where
    status = maybe "" (\s -> " " <> statusText s) st

animText :: Dex -> Anim -> T.Text
animText dx a = case a of
  AnimFickleBeamAllOut -> "Fickle Beam All Out"
  AnimIvyCudgel t -> "Ivy Cudgel " <> typeName dx t
  AnimShellSideArm phys -> "Shell Side Arm " <> (if phys then "Physical" else "Special")
  AnimTeraBlast t -> "Tera Blast " <> typeName dx t

-- | A tag as the line writes it.
tagText :: Roster -> Dex -> Maybe Player -> Tag -> T.Text
tagText r dx ctx t = case t of
  TFrom e -> "[from] " <> (case e of Poke i -> identText r i; _ -> effectText dx e)
  TOf i -> "[of] " <> identText r i
  TWisher i -> "[wisher] " <> maybe ("#" <> showT i) (\p -> nick r p i) ctx
  TSilent -> "[silent]"
  TStill -> "[still]"
  TMiss -> "[miss]"
  TNoTarget -> "[notarget]"
  TMsg -> "[msg]"
  TAnim a -> "[anim] " <> animText dx a
  TUpkeep -> "[upkeep]"
  TWeaken -> "[weaken]"
  TDamage -> "[damage]"
  TConsumed -> "[consumed]"
  TEat -> "[eat]"
  TMove i -> "[move] " <> moveName dx i
  TAbility i -> "[ability] " <> abilityName dx i
  TPersistent -> "[persistent]"
  THeavy -> "[heavy]"
  TPartiallyTrapped -> "[partiallytrapped]"
  TFromItem -> "[fromitem]"
  TFatigue -> "[fatigue]"
  TSource -> "[source]"
  TPremajor -> "[premajor]"
  TWeak -> "[weak]"
  TOhko -> "[ohko]"
  TBroken -> "[broken]"
  TForme -> "[forme]"
  TFail -> "[fail]"
  TInterrupt -> "[interrupt]"

-- | The fields of a line after its leading bar.
renderFields :: Roster -> Dex -> Msg -> [T.Text]
renderFields r dx m = case m of
  MBlank -> [""]
  MTime n -> ["t:", showT n]
  MGameType -> ["gametype", "singles"]
  MPlayer p -> let pi' = srInfo (sideOf p r) in ["player", playerId p, piName pi', piAvatar pi', piRating pi']
  MTeamSize p n -> ["teamsize", playerId p, showT n]
  MGen n -> ["gen", showT n]
  MTier -> ["tier", flTier fl]
  MRated t -> ["rated", t]
  MRule i -> ["rule", case drop i (flRules fl) of (x : _) | i >= 0 -> x; _ -> ""]
  MClearPoke -> ["clearpoke"]
  MPoke p d item -> ["poke", playerId p, previewDetailsText dx d, if item then "item" else ""]
  MTeamPreview Nothing -> ["teampreview"]
  MTeamPreview (Just n) -> ["teampreview", showT n]
  MStart -> ["start"]
  MTurn n -> ["turn", showT n]
  MUpkeep -> ["upkeep"]
  MWin p -> ["win", piName (srInfo (sideOf p r))]
  MTie -> ["tie"]
  MSwitch i d h ts -> ["switch", ident i, detailsText dx d, healthText h] ++ tags ts
  MDrag i d h ts -> ["drag", ident i, detailsText dx d, healthText h] ++ tags ts
  MReplace i d -> ["replace", ident i, detailsText dx d]
  MDetailsChange i d ts -> ["detailschange", ident i, detailsText dx d] ++ tags ts
  MFormeChange i s msg ts -> ["-formechange", ident i, speciesName dx s, if msg then "[msg]" else ""] ++ tags ts
  MTransform a b ts -> ["-transform", ident a, ident b] ++ tags ts
  MTerastallize i t -> ["-terastallize", ident i, typeName dx t]
  -- (the recharge placeholder move of a recharge turn that Dancer ended has no dex index, -1: Showdown names it `recharge`, battle-actions.ts 322 `|move|` of the active move)
  MMove i mv tg ts -> ["move", ident i, if mv == rechargeMoveIx then "recharge" else moveName dx mv, target tg] ++ tags ts
  MAnim i mv tg ts -> ["-anim", ident i, moveName dx mv, target tg] ++ tags ts
  MCant i es ts -> ("cant" : ident i : effs es) ++ tags ts
  MPrepare i es ts -> ("-prepare" : ident i : effs es) ++ tags ts
  MMustRecharge i -> ["-mustrecharge", ident i]
  MMiss i Nothing -> ["-miss", ident i]
  MMiss i (Just t) -> ["-miss", ident i, ident t]
  MFail i es ts -> ("-fail" : ident i : effs es) ++ tags ts
  MImmune i es ts -> ("-immune" : ident i : effs es) ++ tags ts
  MBlock i es ts -> ("-block" : ident i : effs es) ++ tags ts
  MCrit i -> ["-crit", ident i]
  MSuperEffective i -> ["-supereffective", ident i]
  MResisted i -> ["-resisted", ident i]
  MHitCount i n -> ["-hitcount", ident i, showT n]
  MOhko -> ["-ohko"]
  MNothing -> ["-nothing"]
  MDamage i h ts -> ["-damage", ident i, healthText h] ++ healthTags i ts
  MHeal i h ts -> ["-heal", ident i, healthText h] ++ healthTags i ts
  MSetHp i h ts -> ["-sethp", ident i, healthText h] ++ healthTags i ts
  MFaint i -> ["faint", ident i]
  MBoost i s n ts -> ["-boost", ident i, stat s, showT n] ++ tags ts
  MUnboost i s n ts -> ["-unboost", ident i, stat s, showT n] ++ tags ts
  MSetBoost i s n ts -> ["-setboost", ident i, stat s, showT n] ++ tags ts
  MSwapBoost a b ss ts -> ["-swapboost", ident a, ident b] ++ [T.intercalate ", " (map stat ss) | not (null ss)] ++ tags ts
  MCopyBoost a b ts -> ["-copyboost", ident a, ident b] ++ tags ts
  MClearBoost i ts -> ["-clearboost", ident i] ++ tags ts
  MClearAllBoost ts -> "-clearallboost" : tags ts
  MClearPositiveBoost a b e -> ["-clearpositiveboost", ident a, ident b, eff e]
  MClearNegativeBoost i ts -> ["-clearnegativeboost", ident i] ++ tags ts
  MInvertBoost i ts -> ["-invertboost", ident i] ++ tags ts
  MStatus i s ts -> ["-status", ident i, statusText s] ++ tags ts
  MCureStatus i s ts -> ["-curestatus", ident i, statusText s] ++ tags ts
  MStart' i es ts -> ("-start" : ident i : effs es) ++ tags ts
  MEnd i es ts -> ("-end" : ident i : effs es) ++ tags ts
  MActivate mi es ts -> ("-activate" : maybe "" ident mi : effs es) ++ tags ts
  MSingleTurn i es ts -> ("-singleturn" : ident i : effs es) ++ tags ts
  MSingleMove i es ts -> ("-singlemove" : ident i : effs es) ++ tags ts
  MSideStart s e ts -> ["-sidestart", side s, eff e] ++ tags ts
  MSideEnd s e ts -> ["-sideend", side s, eff e] ++ tags ts
  MSwapSideConditions -> ["-swapsideconditions"]
  MFieldStart e ts -> ["-fieldstart", eff e] ++ tags ts
  MFieldEnd e ts -> ["-fieldend", eff e] ++ tags ts
  MFieldActivate e ts -> ["-fieldactivate", eff e] ++ tags ts
  MWeather Nothing ts -> ["-weather", "none"] ++ tags ts
  MWeather (Just e) ts -> ["-weather", eff e] ++ tags ts
  MItem i it ts -> ["-item", ident i, itemName dx it] ++ tags ts
  MEndItem i it ts -> ["-enditem", ident i, itemName dx it] ++ tags ts
  MAbility i es ts -> ("-ability" : ident i : effs es) ++ tags ts
  MEndAbility i ts -> ["-endability", ident i] ++ tags ts
  MHint t -> ["-hint", t]
  MHintTo _ t -> ["-hint", t]
  MMessage t -> ["-message", t]
  MBerryCycling (Just p) -> ["-message", piName (srInfo (sideOf p r)) <> berryLoses]
  MBerryCycling Nothing -> ["-message", berryBoth]
  MInactive t -> ["inactive", t]
  MInactiveOff t -> ["inactiveoff", t]
  MServer k fs -> k : fs
  MUnknown t -> [t]
  where
    fl = formatLines (rFormat r)
    ident = identText r
    tags = map (tagText r dx Nothing)
    healthTags i = map (tagText r dx (Just (idPlayer i)))
    eff e = case e of
      Poke i -> ident i
      _ -> effectText dx e
    effs = map eff
    stat :: BoostStat -> T.Text
    stat = statText
    side (Side' p) = playerId p <> ": " <> piName (srInfo (sideOf p r))
    target tg = case tg of
      TgtIdent i -> ident i
      TgtNone -> ""
      TgtNull -> "null"
