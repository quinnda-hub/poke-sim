{-# LANGUAGE OverloadedStrings #-}
-- | Showdown's lines as typed messages (view slice): the inverse of "Engine.View.Render". Parsing is incremental: a
-- 'ParseState' carries the roster learned so far, so the same parser serves the engine's own output (a complete roster) and
-- a live log (the opponent's team learned from team preview's @|poke|@ lines, a nickname bound to its preview entry by
-- species at its first @|switch|@, @|drag|@ or @|replace|@).
--
-- A line of a kind the pinned Showdown does not write in @gen9ou@ singles parses to 'MUnknown'; a line of a known kind that
-- does not fit its shape is a 'ParseError' (with the reason), so a divergence in the format shows rather than hides.
module Engine.View.Parse
  ( ParseState (..)
  , ParseError (..)
  , newParseState
  , parse
  , parseDetails
  , parseHealth
  ) where

import Data.Char (isLower)
import Data.Maybe (isNothing)
import qualified Data.Text as T
import qualified Data.Text.Read as TR
import qualified Data.Vector as V

import Engine.Dex (Dex, SpeciesData (..), speciesData)
import Engine.Format (FormatLines (..), formatLines)
import Engine.Rule (BoostStat, StatusId)
import Engine.State (Gender (..), Player (..))
import Engine.View.Msg
import Engine.View.Names
import Engine.View.Roster

-- | What parsing carries from line to line.
data ParseState = ParseState
  { psChannel :: !Channel
  -- ^ The channel the lines are from: HP is exact (@hp/maxhp@) on the omniscient channel and on a player's own Pokemon, and a percentage elsewhere.
  , psRoster :: !Roster
  , psActive :: !(Maybe Int, Maybe Int)
  -- ^ The team index of each player's active Pokemon (the one the last switch named).
  }
  deriving (Eq, Show)

-- | A line of a known kind that does not parse, with the reason.
data ParseError = ParseError
  { peLine :: !T.Text
  , peReason :: !String
  }
  deriving (Eq, Show)

-- | The state at the start of a log for a channel, with the roster known so far ('emptyRoster' when nothing is).
newParseState :: Channel -> Roster -> ParseState
newParseState ch r = ParseState ch r (Nothing, Nothing)

type R = Either String

activeOf :: Player -> ParseState -> Maybe Int
activeOf P1 = fst . psActive
activeOf P2 = snd . psActive

setActive :: Player -> Int -> ParseState -> ParseState
setActive P1 i st = st {psActive = (Just i, snd (psActive st))}
setActive P2 i st = st {psActive = (fst (psActive st), Just i)}

-- | The reason 'resolve' gives for a Pokemon of a side learned from the log that was named before it appeared and has nothing to bind to: 'parse' reads
-- the line as 'MUnknown' (the roster is as it was), so that a live stream never stops on it.
unseenPokemon :: String
unseenPokemon = "a Pokemon named before it appeared"

-- | Parse one line.
parse :: Dex -> ParseState -> T.Text -> Either ParseError (Msg, ParseState)
parse dx st line = case T.uncons line of
  Just ('|', rest) ->
    case T.splitOn "|" rest of
      (kind : args) -> case parseKind dx st line kind args of
        Left e | e == unseenPokemon -> Right (MUnknown line, st)
        r -> either (Left . ParseError line) Right r
      [] -> Right (MUnknown line, st)
  _ -> Right (MUnknown line, st)

-- ---------------------------------------------------------------------------
-- Pokemon

data RawIdent = RawIdent !Player !Bool !T.Text

-- | @p1a: Name@ or @p1: Name@.
rawIdent :: T.Text -> R RawIdent
rawIdent t = case T.breakOn ": " t of
  (pre, post)
    | not (T.null post), Just (p, a) <- slot pre -> Right (RawIdent p a (T.drop 2 post))
  _ -> Left ("not a Pokemon: " ++ T.unpack t)
  where
    slot s = case T.unpack s of
      "p1" -> Just (P1, False)
      "p2" -> Just (P2, False)
      "p1a" -> Just (P1, True)
      "p2a" -> Just (P2, True)
      _ -> Nothing

-- | The team index of a Pokemon named in a line. With the species of the details the line gives (a switch), an entry whose
-- name is not known yet is bound to the nickname: the first of the entries of that species; without it, the name must be known.
resolve :: Dex -> ParseState -> Maybe Int -> RawIdent -> R (Ident, ParseState)
resolve dx st mdet (RawIdent p act nm) =
  case choice of
    Nothing
      | Nothing <- mdet, not (srKnown (sideOf p (psRoster st))) -> Left unseenPokemon
      | otherwise -> Left ("unknown Pokemon " ++ T.unpack nm ++ " of " ++ show p)
    Just i ->
      let st' = case mons V.!? i of
            Just mi | isNothing (miName mi) -> st {psRoster = modifySide p (\s -> s {srMons = srMons s V.// [(i, mi {miName = Just nm})]}) (psRoster st)}
            _ -> st
       in Right (Ident p i act, st')
  where
    mons = srMons (sideOf p (psRoster st))
    ixs = [0 .. V.length mons - 1]
    named = [i | i <- ixs, Just nm == (mons V.!? i >>= miName)]
    unbound = [i | i <- ixs, Just True == fmap (isNothing . miName) (mons V.!? i)]
    spOk i = case mdet of
      Nothing -> True
      Just sp -> case mons V.!? i of
        Just mi -> baseSpeciesName dx (miSpecies mi) == baseSpeciesName dx sp
        Nothing -> False
    preferActive is = case activeOf p st of
      Just a | a `elem` is -> Just a
      _ -> firstOf is
    firstOf is = case is of
      (i : _) -> Just i
      [] -> Nothing
    choice = case mdet of
      Nothing | null named, not (srKnown (sideOf p (psRoster st))) -> unseen
      Nothing -> if act then preferActive named else firstOf named
      Just _ -> firstJust [preferActive (filter spOk named), firstOf (filter spOk unbound), preferActive named, firstOf unbound]
    -- A Pokemon of a side learned from the log, named before it appeared (the line gives no species to bind by). Showdown does this when an Illusion
    -- user faints disguised: the illusion ends with no @|replace|@ line (data/abilities.ts, illusion.onFaint), and the next line that names the Pokemon
    -- names the user (@|move|...|p1: Zorua|[notarget]@). Resolved (on each such line: the roster is not changed, 'identOf' drops the state) to the one unbound entry whose species can have Illusion, else to the one unbound entry whose
    -- species is the name; otherwise there is nothing to bind to ('unseenPokemon').
    unseen = case [i | i <- unbound, canIllusion i] of
      [i] -> Just i
      _ -> case [i | i <- unbound, Just (miSpecies (mons V.! i)) == speciesIx dx nm] of
        [i] -> Just i
        -- (a set without a nickname is named by its base species: Zorua-Hisui's is "Zorua")
        _ -> case [i | i <- unbound, baseSpeciesName dx (miSpecies (mons V.! i)) == nm] of
          [i] -> Just i
          _ -> Nothing
    canIllusion i = any ((== "illusion") . T.toLower . snd) (spAbilitySlots (speciesData dx (miSpecies (mons V.! i))))
    firstJust xs = case [i | Just i <- xs] of
      (i : _) -> Just i
      [] -> Nothing

identOf :: Dex -> ParseState -> T.Text -> R Ident
identOf dx st t = do
  raw <- rawIdent t
  fst <$> resolve dx st Nothing raw

-- | Resolve the Pokemon of a switch-in, binding its nickname, and make it the player's active one.
switchIdent :: Dex -> ParseState -> Details -> T.Text -> R (Ident, ParseState)
switchIdent dx st d t = do
  raw <- rawIdent t
  (i, st') <- resolve dx st (Just (dSpecies d)) raw
  pure (i, setActive (idPlayer i) (idTeam i) st')

-- ---------------------------------------------------------------------------
-- Details and health

parseDetails :: Dex -> T.Text -> R Details
parseDetails dx t = case T.splitOn ", " t of
  (sp : rest) -> do
    s <- maybe (Left ("unknown species " ++ T.unpack sp)) Right (speciesIx dx sp)
    detailsRest dx s rest
  [] -> Left "empty details"

detailsRest :: Dex -> Int -> [T.Text] -> R Details
detailsRest dx s = go (Details s 100 GenderNone False Nothing)
  where
    go d [] = Right d
    go d (x : xs)
      | Just n <- T.stripPrefix "L" x, Right (l, "") <- TR.decimal n = go d {dLevel = l} xs
      | x == "M" = go d {dGender = GenderM} xs
      | x == "F" = go d {dGender = GenderF} xs
      | x == "shiny" = go d {dShiny = True} xs
      | Just ty <- T.stripPrefix "tera:" x, Just i <- typeIx dx ty = go d {dTera = Just i} xs
      | otherwise = Left ("bad details field " ++ T.unpack x)

-- | A preview line's details: the species may be written @Name-*@.
parsePreviewDetails :: Dex -> T.Text -> R Details
parsePreviewDetails dx t = case T.splitOn ", " t of
  (sp : rest) -> do
    let base = maybe sp id (T.stripSuffix "-*" sp)
    s <- maybe (Left ("unknown species " ++ T.unpack sp)) Right (speciesIx dx base)
    detailsRest dx s rest
  [] -> Left "empty details"

-- | A health string, read as the channel shows the Pokemon of this player.
parseHealth :: ParseState -> Player -> T.Text -> R Health
parseHealth st p t
  | t == "0 fnt" = Right (Health HpFainted Nothing)
  | otherwise = case T.splitOn " " t of
      [hp] -> health hp Nothing
      [hp, s] | Just stt <- parseStatus s -> health hp (Just stt)
      _ -> Left ("bad health " ++ T.unpack t)
  where
    exact = case psChannel st of
      Omniscient -> True
      Spectator -> False
      ForPlayer q -> q == p
    health hp s = case T.splitOn "/" hp of
      [a, b]
        | Right (h, "") <- TR.decimal a, Right (m, "") <- TR.decimal b ->
            if exact then Right (Health (HpExact h m) s) else if m == 100 then Right (Health (HpPercent h) s) else Left ("bad shared health " ++ T.unpack t)
      _ -> Left ("bad health " ++ T.unpack t)

-- ---------------------------------------------------------------------------
-- Tags and effects

isTagField :: T.Text -> Bool
isTagField t = case T.uncons t of
  Just ('[', r) ->
    let (key, post) = T.span isLower r
     in not (T.null key) && (post == "]" || "] " `T.isPrefixOf` post)
  _ -> False

-- | The positional fields and the tags after them.
splitTags :: [T.Text] -> ([T.Text], [T.Text])
splitTags = break isTagField

parseTags :: Dex -> ParseState -> Maybe Player -> [T.Text] -> R [Tag]
parseTags dx st ctx = traverse tag
  where
    tag t = case T.uncons t of
      Just ('[', r)
        | (key, post) <- T.span isLower r, Just v <- T.stripPrefix "]" post -> tagOf key (T.stripPrefix " " v) t
      _ -> Left ("not a tag: " ++ T.unpack t)
    tagOf key mv t = case (key, mv) of
      ("from", Just v) -> TFrom <$> effect dx st v
      ("of", Just v) -> TOf <$> identOf dx st v
      ("wisher", Just v) -> case ctx of
        Just p -> TWisher <$> wisher p v
        Nothing -> Left "wisher without a Pokemon"
      ("move", Just v) -> maybe (Left ("unknown move " ++ T.unpack v)) (Right . TMove) (moveIx dx v)
      ("ability", Just v) -> maybe (Left ("unknown ability " ++ T.unpack v)) (Right . TAbility) (abilityIx dx v)
      ("anim", Just v) -> TAnim <$> parseAnim dx v
      ("silent", Nothing) -> Right TSilent
      ("still", Nothing) -> Right TStill
      ("miss", Nothing) -> Right TMiss
      ("notarget", Nothing) -> Right TNoTarget
      ("msg", Nothing) -> Right TMsg
      ("upkeep", Nothing) -> Right TUpkeep
      ("weaken", Nothing) -> Right TWeaken
      ("damage", Nothing) -> Right TDamage
      ("consumed", Nothing) -> Right TConsumed
      ("eat", Nothing) -> Right TEat
      ("persistent", Nothing) -> Right TPersistent
      ("heavy", Nothing) -> Right THeavy
      ("partiallytrapped", Nothing) -> Right TPartiallyTrapped
      ("fromitem", Nothing) -> Right TFromItem
      ("fatigue", Nothing) -> Right TFatigue
      ("source", Nothing) -> Right TSource
      ("premajor", Nothing) -> Right TPremajor
      ("weak", Nothing) -> Right TWeak
      ("ohko", Nothing) -> Right TOhko
      ("broken", Nothing) -> Right TBroken
      ("forme", Nothing) -> Right TForme
      ("fail", Nothing) -> Right TFail
      ("interrupt", Nothing) -> Right TInterrupt
      _ -> Left ("unknown tag " ++ T.unpack t)
    -- the wisher is named by nickname alone: a Pokemon of the same player
    wisher p v =
      case [i | (i, mi) <- zip [0 ..] (V.toList (srMons (sideOf p (psRoster st)))), miName mi == Just v] of
        (i : _) -> Right i
        [] -> Left ("unknown wisher " ++ T.unpack v)

parseAnim :: Dex -> T.Text -> R Anim
parseAnim dx t
  | t == "Fickle Beam All Out" = Right AnimFickleBeamAllOut
  | Just ty <- T.stripPrefix "Ivy Cudgel " t, Just i <- typeIx dx ty = Right (AnimIvyCudgel i)
  | t == "Shell Side Arm Physical" = Right (AnimShellSideArm True)
  | t == "Shell Side Arm Special" = Right (AnimShellSideArm False)
  | Just ty <- T.stripPrefix "Tera Blast " t, Just i <- typeIx dx ty = Right (AnimTeraBlast i)
  | otherwise = Left ("unknown anim " ++ T.unpack t)

effect :: Dex -> ParseState -> T.Text -> R EffectName
effect dx st t = case parseEffect dx t of
  Just e -> Right e
  Nothing -> case identOf dx st t of
    Right i -> Right (Poke i)
    Left _ -> Left ("unknown effect " ++ show t)

-- | The effect arguments of a line; after @typechange@ or @typeadd@ an argument is a type list.
effects :: Dex -> ParseState -> [T.Text] -> R [EffectName]
effects dx st = go False
  where
    go _ [] = Right []
    go asType (t : ts)
      | asType, Just tl <- parseTypeList dx t = (Literal (LTypes tl) :) <$> go False ts
      | otherwise = do
          e <- effect dx st t
          let next = case e of
                Literal LTypeChange -> True
                Literal LTypeAdd -> True
                _ -> False
          (e :) <$> go next ts

-- ---------------------------------------------------------------------------
-- Kinds

int :: T.Text -> R Int
int t = case TR.signed TR.decimal t of
  Right (n, "") -> Right n
  _ -> Left ("not a number: " ++ show t)

playerOf :: T.Text -> R Player
playerOf "p1" = Right P1
playerOf "p2" = Right P2
playerOf t = Left ("not a player: " ++ T.unpack t)

stat :: T.Text -> R BoostStat
stat t = maybe (Left ("unknown stat " ++ T.unpack t)) Right (parseStat t)

statusOf :: T.Text -> R StatusId
statusOf t = maybe (Left ("unknown status " ++ T.unpack t)) Right (parseStatus t)

parseKind :: Dex -> ParseState -> T.Text -> T.Text -> [T.Text] -> R (Msg, ParseState)
parseKind dx st line kind args = case (kind, args) of
  ("", []) -> ok MBlank
  ("t:", [n]) -> (\v -> (MTime v, st)) <$> int n
  ("gametype", ["singles"]) -> ok MGameType
  ("player", [p, name, avatar, rating]) -> do
    pl <- playerOf p
    let info = PlayerInfo name avatar rating
        st' = st {psRoster = modifySide pl (\s -> s {srInfo = info}) (psRoster st)}
    Right (MPlayer pl, st')
  ("teamsize", [p, n]) -> (\pl v -> (MTeamSize pl v, st)) <$> playerOf p <*> int n
  ("gen", [n]) -> (\v -> (MGen v, st)) <$> int n
  ("tier", [t]) | t == flTier fl -> ok MTier
  ("rated", []) -> ok (MRated "")
  ("rated", [t]) -> ok (MRated t)
  ("rule", [t]) | (i : _) <- [k | (k, x) <- zip [0 ..] (flRules fl), x == t] -> ok (MRule i)
  ("clearpoke", []) ->
    let clear s = if srKnown s then s else s {srMons = V.empty}
     in Right (MClearPoke, st {psRoster = modifySide P1 clear (modifySide P2 clear (psRoster st))})
  ("poke", [p, d, item]) | item == "" || item == "item" -> do
    pl <- playerOf p
    det <- parsePreviewDetails dx d
    let add s = if srKnown s then s else s {srMons = V.snoc (srMons s) (MonInfo Nothing (previewSpecies dx (dSpecies det)))}
    Right (MPoke pl det (item == "item"), st {psRoster = modifySide pl add (psRoster st)})
  ("teampreview", []) -> ok (MTeamPreview Nothing)
  ("teampreview", [n]) -> (\v -> (MTeamPreview (Just v), st)) <$> int n
  ("start", []) -> ok MStart
  ("turn", [n]) -> (\v -> (MTurn v, st)) <$> int n
  ("upkeep", []) -> ok MUpkeep
  ("win", [name]) -> case [p | p <- [P1, P2], piName (srInfo (sideOf p (psRoster st))) == name] of
    (p : _) -> ok (MWin p)
    [] -> Left ("no player named " ++ T.unpack name)
  ("tie", []) -> ok MTie
  ("switch", i : d : h : tgs) -> switching MSwitch i d h tgs
  ("drag", i : d : h : tgs) -> switching MDrag i d h tgs
  ("replace", [i, d]) -> do
    det <- parseDetails dx d
    (iden, st') <- switchIdent dx st det i
    Right (MReplace iden det, st')
  ("detailschange", i : d : tgs) -> do
    iden <- ident i
    det <- parseDetails dx d
    ts <- tags (Just (idPlayer iden)) tgs
    ok (MDetailsChange iden det ts)
  ("-formechange", [i, s, third]) -> formeChange i s third []
  ("-formechange", i : s : third : tgs) -> formeChange i s third tgs
  ("-transform", a : b : tgs) -> do
    x <- ident a
    y <- ident b
    ts <- tags (Just (idPlayer x)) tgs
    ok (MTransform x y ts)
  ("-terastallize", [i, ty]) -> do
    x <- ident i
    t <- maybe (Left ("unknown type " ++ T.unpack ty)) Right (typeIx dx ty)
    ok (MTerastallize x t)
  ("move", i : mv : tg : tgs) -> moveLine MMove i mv tg tgs
  ("-anim", i : mv : tg : tgs) -> moveLine MAnim i mv tg tgs
  ("cant", i : rest) -> withEffs MCant i rest
  ("-prepare", i : rest) -> withEffs MPrepare i rest
  ("-mustrecharge", [i]) -> one MMustRecharge i
  ("-miss", [i]) -> (\x -> (MMiss x Nothing, st)) <$> ident i
  ("-miss", [i, t]) -> (\x y -> (MMiss x (Just y), st)) <$> ident i <*> ident t
  ("-fail", i : rest) -> withEffs MFail i rest
  ("-immune", i : rest) -> withEffs MImmune i rest
  ("-block", i : rest) -> withEffs MBlock i rest
  ("-crit", [i]) -> one MCrit i
  ("-supereffective", [i]) -> one MSuperEffective i
  ("-resisted", [i]) -> one MResisted i
  ("-hitcount", [i, n]) -> (\x v -> (MHitCount x v, st)) <$> ident i <*> int n
  ("-ohko", []) -> ok MOhko
  ("-nothing", []) -> ok MNothing
  ("-damage", i : h : tgs) -> healthLine MDamage i h tgs
  ("-heal", i : h : tgs) -> healthLine MHeal i h tgs
  ("-sethp", i : h : tgs) -> healthLine MSetHp i h tgs
  ("faint", [i]) -> one MFaint i
  ("-boost", i : s : n : tgs) -> boostLine MBoost i s n tgs
  ("-unboost", i : s : n : tgs) -> boostLine MUnboost i s n tgs
  ("-setboost", i : s : n : tgs) -> boostLine MSetBoost i s n tgs
  ("-swapboost", a : b : rest) -> do
    x <- ident a
    y <- ident b
    let (pos, tgs) = splitTags rest
    ss <- case pos of
      [] -> Right []
      [l] -> traverse stat (T.splitOn ", " l)
      _ -> Left "-swapboost: extra fields"
    ts <- tags (Just (idPlayer x)) tgs
    ok (MSwapBoost x y ss ts)
  ("-copyboost", a : b : tgs) -> do
    x <- ident a
    y <- ident b
    ts <- tags (Just (idPlayer x)) tgs
    ok (MCopyBoost x y ts)
  ("-clearboost", i : tgs) -> withTags MClearBoost i tgs
  ("-clearallboost", tgs) -> do
    ts <- tags Nothing tgs
    ok (MClearAllBoost ts)
  ("-clearpositiveboost", [a, b, e]) -> do
    x <- ident a
    y <- ident b
    ef <- effect dx st e
    ok (MClearPositiveBoost x y ef)
  ("-clearnegativeboost", i : tgs) -> withTags MClearNegativeBoost i tgs
  ("-invertboost", i : tgs) -> withTags MInvertBoost i tgs
  ("-status", i : s : tgs) -> statusLine MStatus i s tgs
  ("-curestatus", i : s : tgs) -> statusLine MCureStatus i s tgs
  ("-start", i : rest) -> withEffs MStart' i rest
  ("-end", i : rest) -> withEffs MEnd i rest
  ("-activate", "" : rest) -> do
    let (pos, tgs) = splitTags rest
    es <- effects dx st pos
    ts <- tags Nothing tgs
    ok (MActivate Nothing es ts)
  ("-activate", i : rest) -> do
    x <- ident i
    let (pos, tgs) = splitTags rest
    es <- effects dx st pos
    ts <- tags (Just (idPlayer x)) tgs
    ok (MActivate (Just x) es ts)
  ("-singleturn", i : rest) -> withEffs MSingleTurn i rest
  ("-singlemove", i : rest) -> withEffs MSingleMove i rest
  ("-sidestart", s : e : tgs) -> sideLine MSideStart s e tgs
  ("-sideend", s : e : tgs) -> sideLine MSideEnd s e tgs
  ("-swapsideconditions", []) -> ok MSwapSideConditions
  ("-fieldstart", e : tgs) -> fieldLine MFieldStart e tgs
  ("-fieldend", e : tgs) -> fieldLine MFieldEnd e tgs
  ("-fieldactivate", e : tgs) -> fieldLine MFieldActivate e tgs
  ("-weather", "none" : tgs) -> do
    ts <- tags Nothing tgs
    ok (MWeather Nothing ts)
  ("-weather", e : tgs) -> do
    ef <- effect dx st e
    ts <- tags Nothing tgs
    ok (MWeather (Just ef) ts)
  ("-item", i : it : tgs) -> itemLine MItem i it tgs
  ("-enditem", i : it : tgs) -> itemLine MEndItem i it tgs
  ("-ability", i : rest) -> withEffs MAbility i rest
  ("-endability", i : tgs) -> withTags MEndAbility i tgs
  ("-hint", fs@(_ : _)) -> ok (MHint (T.intercalate "|" fs))
  ("-message", fs@(_ : _))
    -- the Endless Battle Clause's berry-cycling lines (sim/battle.ts 1912, 1916): the loser is the player whose name the line starts with
    | [t] <- fs, t == berryBoth -> ok (MBerryCycling Nothing)
    | [t] <- fs, (p : _) <- [q | q <- [P1, P2], T.stripSuffix berryLoses t == Just (piName (srInfo (sideOf q (psRoster st))))] -> ok (MBerryCycling (Just p))
    | otherwise -> ok (MMessage (T.intercalate "|" fs))
  ("inactive", fs@(_ : _)) -> ok (MInactive (T.intercalate "|" fs))
  ("inactiveoff", fs@(_ : _)) -> ok (MInactiveOff (T.intercalate "|" fs))
  _
    | kind `elem` serverKinds -> ok (MServer kind args)
    | otherwise -> ok (MUnknown line)
  where
    fl = formatLines (rFormat (psRoster st))
    ok m = Right (m, st)
    ident = identOf dx st
    tags = parseTags dx st
    one c i = (\x -> (c x, st)) <$> ident i
    withTags c i tgs = do
      x <- ident i
      ts <- tags (Just (idPlayer x)) tgs
      ok (c x ts)
    withEffs c i rest = do
      x <- ident i
      let (pos, tgs) = splitTags rest
      es <- effects dx st pos
      ts <- tags (Just (idPlayer x)) tgs
      ok (c x es ts)
    switching c i d h tgs = do
      det <- parseDetails dx d
      (x, st') <- switchIdent dx st det i
      hp <- parseHealth st' (idPlayer x) h
      ts <- parseTags dx st' (Just (idPlayer x)) tgs
      Right (c x det hp ts, st')
    formeChange i s third tgs = do
      x <- ident i
      sp <- maybe (Left ("unknown species " ++ T.unpack s)) Right (speciesIx dx s)
      msg <- case third of
        "" -> Right False
        "[msg]" -> Right True
        _ -> Left "-formechange: bad third field"
      ts <- tags (Just (idPlayer x)) tgs
      ok (MFormeChange x sp msg ts)
    moveLine c i mv tg tgs = do
      x <- ident i
      m <- maybe (Left ("unknown move " ++ T.unpack mv)) Right (if mv == "recharge" then Just rechargeMoveIx else moveIx dx mv)
      target <- case tg of
        "" -> Right TgtNone
        "null" -> Right TgtNull
        _ -> TgtIdent <$> ident tg
      ts <- tags (Just (idPlayer x)) tgs
      ok (c x m target ts)
    healthLine c i h tgs = do
      x <- ident i
      hp <- parseHealth st (idPlayer x) h
      ts <- tags (Just (idPlayer x)) tgs
      ok (c x hp ts)
    boostLine c i s n tgs = do
      x <- ident i
      sv <- stat s
      nv <- int n
      ts <- tags (Just (idPlayer x)) tgs
      ok (c x sv nv ts)
    statusLine c i s tgs = do
      x <- ident i
      sv <- statusOf s
      ts <- tags (Just (idPlayer x)) tgs
      ok (c x sv ts)
    sideLine c s e tgs = do
      sd <- sideOfText s
      ef <- effect dx st e
      ts <- tags Nothing tgs
      ok (c sd ef ts)
    sideOfText s = case T.breakOn ": " s of
      (p, post) | not (T.null post) -> Side' <$> playerOf p
      _ -> Left ("not a side: " ++ T.unpack s)
    fieldLine c e tgs = do
      ef <- effect dx st e
      ts <- tags Nothing tgs
      ok (c ef ts)
    itemLine c i it tgs = do
      x <- ident i
      ix <- maybe (Left ("unknown item " ++ T.unpack it)) Right (itemIx dx it)
      ts <- tags (Just (idPlayer x)) tgs
      ok (c x ix ts)

-- | The server and room line kinds the simulator never writes: parsed to their fields, not typed further.
serverKinds :: [T.Text]
serverKinds =
  [ "c", "c:", "chat", "j", "J", "join", "l", "L", "leave", "n", "N", "name", "raw", "html", "uhtml", "uhtmlchange", "message"
  , "bigerror", "debug", "error", "showteam", "request", "b", "B", "battle", "pm", "popup", "title", "init", "deinit", "users"
  , "usercount", "tournament", "updatesearch", "updatechallenges", "queryresponse", "formats", "updateuser", "challstr", "expire"
  , "savereplay", "badge", "player"
  ]
