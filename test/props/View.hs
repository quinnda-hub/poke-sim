{-# LANGUAGE OverloadedStrings #-}
-- | Properties of the protocol vocabulary (view slice): generated messages over a generated roster render, parse back, and
-- project to each channel as Showdown's channels do. The agreement with Showdown's own lines is checked by the @view-lines@
-- suite; these check that the types, 'render', 'parse', 'canonMsg' and 'project' agree with each other on messages no recorded
-- battle happens to contain.
module View (viewProps) where

import Data.String (fromString)
import qualified Data.Text as T
import qualified Data.Vector as V
import Hedgehog
import qualified Hedgehog.Gen as Gen
import qualified Hedgehog.Range as Range

import Engine.Dex (Dex (..), DisplayNames (..), typeCount)
import Engine.Format (FormatLines (..), formatLines, gen9ou)
import Engine.Rule (BoostStat (..), StatusId (..))
import Engine.State (Gender (..), Player (..), other)
import Engine.View.Canon (canonMsg)
import Engine.View.Msg
import Engine.View.Names (lookupBare, refName)
import Engine.View.Parse
import Engine.View.Project (project, projectMsg)
import Engine.View.Render (render)
import Engine.View.Roster

viewProps :: Dex -> Int -> [(PropertyName, Property)]
viewProps dex n =
  [ ( fromString "parse after render gives back the canonical message, on every channel, over a generated roster"
    , withTests (fromIntegral n) (roundTrip dex)
    )
  , ( fromString "canonMsg is idempotent and keeps the text"
    , withTests (fromIntegral n) (canonProp dex)
    )
  , ( fromString "a bare name reads back as the first of condition, field condition, move, ability, item and type that has it"
    , withTests (fromIntegral n) (bareNames dex)
    )
  , ( fromString "a hint for one side reaches that side's channel and the omniscient one, as the plain hint, and no other"
    , withTests (fromIntegral n) privateHint
    )
  , ( fromString "project: the omniscient channel is the identity, a channel never shows the other side's exact HP, and every message keeps its kind and place"
    , withTests (fromIntegral n) (projection dex)
    )
  ]

-- ---------------------------------------------------------------------------
-- Generators

chars :: String -> Gen Char
chars = Gen.element

count :: V.Vector a -> Int
count = V.length

genIx :: V.Vector a -> Gen Int
genIx v = Gen.int (Range.constant 0 (max 0 (count v - 1)))

genPlayer :: Gen Player
genPlayer = Gen.element [P1, P2]

-- | A text with the characters of nicknames and player names: no bar, no line break, no leading or trailing space.
genName :: Gen T.Text
genName = do
  body <- Gen.text (Range.linear 1 14) (Gen.frequency [(8, Gen.alphaNum), (1, chars " :'.()!%/"), (1, chars "éÜポ")])
  pure (T.strip body <> "x")

genRoster :: Dex -> Gen Roster
genRoster dx = do
  size <- Gen.int (Range.constant 1 6)
  let side = do
        names <- Gen.list (Range.singleton size) genName
        let uniq = [nm <> T.pack (show i) | (i, nm) <- zip [0 :: Int ..] names]
        sps <- Gen.list (Range.singleton size) (genIx (dxSpecies dx))
        n1 <- genName
        av <- Gen.element ["lucas", "1", "266", ""]
        rt <- Gen.element ["", "1500", "1000"]
        pure (n1, SideRoster (PlayerInfo n1 av rt) (V.fromList [MonInfo (Just u) s | (u, s) <- zip uniq sps]) True)
  (a, s1) <- side
  (b, s2) <- side
  pure (Roster gen9ou s1 (s2 {srInfo = (srInfo s2) {piName = if a == b then b <> "2" else b}}))

genIdent :: Roster -> Gen Ident
genIdent r = do
  p <- genPlayer
  i <- Gen.int (Range.constant 0 (max 0 (V.length (srMons (sideOf p r)) - 1)))
  Ident p i <$> Gen.bool

genDetails :: Dex -> Gen Details
genDetails dx =
  Details <$> genIx (dxSpecies dx) <*> Gen.int (Range.constant 1 100) <*> Gen.element [GenderM, GenderF, GenderNone] <*> Gen.bool
    <*> Gen.maybe (Gen.int (Range.constant 0 (typeCount dx - 1)))

genHealth :: Gen Health
genHealth =
  Gen.frequency
    [ (8, do mx <- Gen.int (Range.constant 1 999); hp <- Gen.int (Range.constant 1 mx); Health (HpExact hp mx) <$> Gen.maybe genStatus)
    , (1, pure (Health HpFainted Nothing))
    ]

genStatus :: Gen StatusId
genStatus = Gen.element [Brn, Par, Psn, Tox, Frz, Slp]

genStat :: Gen BoostStat
genStat = Gen.element [BAtk, BDef, BSpa, BSpd, BSpe, BAccuracy, BEvasion]

genRef :: Dex -> Gen EffectRef
genRef dx =
  Gen.choice
    [ EMove <$> genIx (dnMoves nm)
    , EAbility <$> genIx (dnAbilities nm)
    , EItem <$> genIx (dnItems nm)
    , ECond <$> Gen.enumBounded
    , EField <$> genIx (dnFields nm)
    , EType <$> Gen.int (Range.constant 0 (typeCount dx - 1))
    , ESpecies <$> genIx (dnSpecies nm)
    ]
  where
    nm = dxNames dx

-- a species is written with a prefix, never bare
isSpecies :: EffectRef -> Bool
isSpecies r = case r of ESpecies _ -> True; _ -> False

genLit :: Dex -> Gen Lit
genLit dx =
  Gen.choice
    [ Gen.element [LRecoil, LRecoilCap, LDrain, LStealEat, LBoost, LUnboost, LHeal, LAsOne, LRecharge, LNoPp, LTypeChange, LTypeAdd, LTrapped, LTwoTurnMove, LPartiallyTrapped, LHealReplacement, LEmpty]
    , LStat <$> genStat
    , LFallen <$> Gen.int (Range.constant 0 9)
    , LPerish <$> Gen.int (Range.constant 0 9)
    , LStockpile <$> Gen.int (Range.constant 0 9)
    , LProtosynthesis <$> Gen.element [BAtk, BDef, BSpa, BSpd, BSpe]
    , LQuarkDrive <$> Gen.element [BAtk, BDef, BSpa, BSpd, BSpe]
    , LTypes <$> Gen.list (Range.linear 1 2) (Gen.maybe (Gen.int (Range.constant 0 (typeCount dx - 1))))
    , LNum <$> Gen.int (Range.constant 0 99)
    , LMoveId <$> genIx (dnMoves (dxNames dx))
    ]

genEffect :: Dex -> Gen EffectName
genEffect dx = Gen.frequency [(3, Full <$> genRef dx), (4, Bare <$> Gen.filter (not . isSpecies) (genRef dx)), (2, Literal <$> genLit dx)]

genEffects :: Dex -> Gen [EffectName]
genEffects dx = Gen.list (Range.linear 1 3) (genEffect dx)

genTag :: Dex -> Roster -> Gen Tag
genTag dx r =
  Gen.choice
    [ TFrom <$> genEffect dx
    , TOf <$> genIdent r
    , Gen.element [TSilent, TStill, TMiss, TNoTarget, TMsg, TUpkeep, TWeaken, TDamage, TConsumed, TEat, TPersistent, THeavy, TPartiallyTrapped, TFromItem, TFatigue, TSource, TPremajor, TWeak, TOhko, TBroken, TForme, TFail, TInterrupt]
    , TMove <$> genIx (dnMoves (dxNames dx))
    , TAbility <$> genIx (dnAbilities (dxNames dx))
    , TAnim <$> Gen.choice
        [ pure AnimFickleBeamAllOut
        , AnimIvyCudgel <$> ty
        , AnimShellSideArm <$> Gen.bool
        , AnimTeraBlast <$> ty
        ]
    ]
  where
    ty = Gen.int (Range.constant 0 (typeCount dx - 1))

genTags :: Dex -> Roster -> Gen [Tag]
genTags dx r = Gen.list (Range.linear 0 3) (genTag dx r)

-- | A text of the kind a free-text or server line carries: anything but a line break.
genText :: Gen T.Text
genText = Gen.text (Range.linear 0 20) (Gen.frequency [(6, Gen.alphaNum), (2, chars " |:[]/'"), (1, chars "éポ")])

-- | One field of a server line: no bar in it.
genField :: Gen T.Text
genField = T.filter (/= '|') <$> genText

genMsg :: Dex -> Roster -> Gen Msg
genMsg dx r =
  Gen.choice
    [ pure MBlank
    , MTime <$> Gen.int (Range.constant 0 2000000000)
    , pure MGameType
    , MPlayer <$> genPlayer
    , MTeamSize <$> genPlayer <*> Gen.int (Range.constant 1 6)
    , MGen <$> Gen.int (Range.constant 1 9)
    , pure MTier
    , MRated <$> Gen.element ["", "Tournament match"]
    , MRule <$> Gen.int (Range.constant 0 (length (flRules (formatLines gen9ou)) - 1))
    , pure MClearPoke
    , MPoke <$> genPlayer <*> genDetails dx <*> Gen.bool
    , MTeamPreview <$> Gen.maybe (Gen.int (Range.constant 1 6))
    , pure MStart
    , MTurn <$> Gen.int (Range.constant 1 1000)
    , pure MUpkeep
    , MWin <$> genPlayer
    , pure MTie
    , MSwitch <$> ident <*> genDetails dx <*> genHealth <*> tags
    , MDrag <$> ident <*> genDetails dx <*> genHealth <*> tags
    , MReplace <$> ident <*> genDetails dx
    , MDetailsChange <$> ident <*> genDetails dx <*> tags
    , MFormeChange <$> ident <*> genIx (dxSpecies dx) <*> Gen.bool <*> tags
    , MTransform <$> ident <*> ident <*> tags
    , MTerastallize <$> ident <*> Gen.int (Range.constant 0 (typeCount dx - 1))
    , MMove <$> ident <*> Gen.frequency [(9, mv), (1, pure rechargeMoveIx)] <*> target <*> tags -- (the recharge placeholder of a recharge turn a Dancer ended)
    , MAnim <$> ident <*> mv <*> target <*> tags
    , MCant <$> ident <*> effs <*> tags
    , MPrepare <$> ident <*> effs <*> tags
    , MMustRecharge <$> ident
    , MMiss <$> ident <*> Gen.maybe ident
    , MFail <$> ident <*> effs <*> tags
    , MImmune <$> ident <*> Gen.list (Range.linear 0 2) (genEffect dx) <*> tags
    , MBlock <$> ident <*> effs <*> tags
    , MCrit <$> ident
    , MSuperEffective <$> ident
    , MResisted <$> ident
    , MHitCount <$> ident <*> Gen.int (Range.constant 0 10)
    , pure MOhko
    , pure MNothing
    , MDamage <$> ident <*> genHealth <*> tags
    , do i <- ident; h <- genHealth; ts <- tags; w <- Gen.maybe (Gen.int (Range.constant 0 (V.length (srMons (sideOf (idPlayer i) r)) - 1))); pure (MHeal i h (ts ++ maybe [] (\x -> [TWisher x]) w))
    , MSetHp <$> ident <*> genHealth <*> tags
    , MFaint <$> ident
    , MBoost <$> ident <*> genStat <*> Gen.int (Range.constant 0 6) <*> tags
    , MUnboost <$> ident <*> genStat <*> Gen.int (Range.constant 0 6) <*> tags
    , MSetBoost <$> ident <*> genStat <*> Gen.int (Range.constant (-6) 6) <*> tags
    , MSwapBoost <$> ident <*> ident <*> Gen.list (Range.linear 0 3) genStat <*> tags
    , MCopyBoost <$> ident <*> ident <*> tags
    , MClearBoost <$> ident <*> tags
    , MClearAllBoost <$> tags
    , MClearPositiveBoost <$> ident <*> ident <*> genEffect dx
    , MClearNegativeBoost <$> ident <*> tags
    , MInvertBoost <$> ident <*> tags
    , MStatus <$> ident <*> genStatus <*> tags
    , MCureStatus <$> ident <*> genStatus <*> tags
    , MStart' <$> ident <*> effs <*> tags
    , MEnd <$> ident <*> effs <*> tags
    , MActivate <$> Gen.maybe ident <*> effs <*> tags
    , MSingleTurn <$> ident <*> effs <*> tags
    , MSingleMove <$> ident <*> effs <*> tags
    , MSideStart . Side' <$> genPlayer <*> genEffect dx <*> tags
    , MSideEnd . Side' <$> genPlayer <*> genEffect dx <*> tags
    , pure MSwapSideConditions
    , MFieldStart <$> genEffect dx <*> tags
    , MFieldEnd <$> genEffect dx <*> tags
    , MFieldActivate <$> genEffect dx <*> tags
    , MWeather <$> Gen.maybe (genEffect dx) <*> tags
    , MItem <$> ident <*> genIx (dnItems (dxNames dx)) <*> tags
    , MEndItem <$> ident <*> genIx (dnItems (dxNames dx)) <*> tags
    , MAbility <$> ident <*> effs <*> tags
    , MEndAbility <$> ident <*> tags
    , MHint <$> genText
    , MMessage <$> genText
    , MBerryCycling <$> Gen.maybe genPlayer
    , MInactive <$> genText
    , MInactiveOff <$> genText
    , MServer <$> Gen.element ["c", "j", "l", "raw", "html", "uhtml", "n", "message", "bigerror"] <*> Gen.list (Range.linear 0 3) genField
    , MUnknown . ("|" <>) <$> Gen.element ["zzz|1", "newkind", "-newline|a|b"]
    ]
  where
    ident = genIdent r
    tags = genTags dx r
    effs = genEffects dx
    mv = genIx (dnMoves (dxNames dx))
    target = Gen.choice [TgtIdent <$> ident, pure TgtNone, pure TgtNull]

genChannel :: Gen Channel
genChannel = Gen.element [Omniscient, Spectator, ForPlayer P1, ForPlayer P2]

-- ---------------------------------------------------------------------------
-- Properties

roundTrip :: Dex -> Property
roundTrip dx = property $ do
  r <- forAll (genRoster dx)
  ch <- forAll genChannel
  m <- forAll (genMsg dx r)
  let m' = canonMsg dx (projectMsg ch m)
      line = render r dx m'
  case parse dx (newParseState ch r) line of
    Left e -> annotate (T.unpack line) >> annotateShow e >> failure
    Right (back, _) -> do
      annotate (T.unpack line)
      back === m'

canonProp :: Dex -> Property
canonProp dx = property $ do
  r <- forAll (genRoster dx)
  m <- forAll (genMsg dx r)
  let c = canonMsg dx m
  canonMsg dx c === c
  render r dx c === render r dx m

bareNames :: Dex -> Property
bareNames dx = property $ do
  ref <- forAll (genRef dx)
  let nm = refName dx ref
  case lookupBare dx nm of
    Nothing -> case ref of
      -- a species has no bare form: it is written @pokemon: Name@
      ESpecies _ -> pure ()
      _ -> annotate (T.unpack nm) >> failure
    Just found -> do
      -- the name reads back as a reference with that name, and reading it again changes nothing
      refName dx found === nm
      lookupBare dx (refName dx found) === Just found

kindOf :: Msg -> String
kindOf = takeWhile (/= ' ') . show

projection :: Dex -> Property
projection dx = property $ do
  r <- forAll (genRoster dx)
  ms <- forAll (Gen.list (Range.linear 0 12) (genMsg dx r))
  let ms' = map (canonMsg dx) ms
  project Omniscient ms' === ms'
  mapM_
    ( \ch -> do
        let out = project ch ms'
        map kindOf out === map kindOf ms'
        assert (all (noForeignExact ch) out)
    )
    [Spectator, ForPlayer P1, ForPlayer P2]
  -- sharing is idempotent
  project Spectator (project Spectator ms') === project Spectator ms'

-- | A hint for one side ('MHintTo', sim/battle.ts 3132-3134) is a line of that side's channel and of the omniscient channel only, and there it is the plain hint, as parsed.
privateHint :: Property
privateHint = property $ do
  p <- forAll genPlayer
  t <- forAll genText
  let sees ch = project ch [MBlank, MHintTo p t, MUpkeep]
  sees Omniscient === [MBlank, MHint t, MUpkeep]
  sees (ForPlayer p) === [MBlank, MHint t, MUpkeep]
  sees (ForPlayer (other p)) === [MBlank, MUpkeep]
  sees Spectator === [MBlank, MUpkeep]

-- | No health in the message is exact unless the channel is the Pokemon's owner's.
noForeignExact :: Channel -> Msg -> Bool
noForeignExact ch m = case m of
  MSwitch i _ h _ -> ok i h
  MDrag i _ h _ -> ok i h
  MDamage i h _ -> ok i h
  MHeal i h _ -> ok i h
  MSetHp i h _ -> ok i h
  _ -> True
  where
    ok (Ident p _ _) (Health shown _) = case shown of
      HpExact _ _ -> ch == ForPlayer p
      _ -> True
