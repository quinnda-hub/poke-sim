{-# LANGUAGE OverloadedStrings #-}
-- | One form for each message (view slice). Showdown writes some things in more than one way, and a text does not say which a
-- message meant: a bare name that is a move and also the condition the move adds, a Greninja-Bond details string that reads
-- @Greninja@, a literal word that is also a name. 'canonMsg' rewrites a message to the form that 'Engine.View.Parse.parse' gives
-- back for its text, so that @parse . render@ is the identity on canonical messages and the engine's messages and the parsed ones
-- are the same values. It keeps the text: @render (canonMsg m) == render m@.
module Engine.View.Canon
  ( canonMsg
  , canonEffects
  , canonHealth
  , canonDetails
  ) where

import Engine.Dex (Dex)
import Engine.View.Msg
import Engine.View.Names

-- | The canonical form of a message.
canonMsg :: Dex -> Msg -> Msg
canonMsg dx m = case m of
  MPoke p d item -> MPoke p (previewDetails d) item
  MSwitch i d h ts -> MSwitch i (canonDetails dx d) (canonHealth h) (tags ts)
  MDrag i d h ts -> MDrag i (canonDetails dx d) (canonHealth h) (tags ts)
  MReplace i d -> MReplace i (canonDetails dx d)
  MDetailsChange i d ts -> MDetailsChange i (canonDetails dx d) (tags ts)
  MFormeChange i s msg ts -> MFormeChange i s msg (tags ts)
  MTransform a b ts -> MTransform a b (tags ts)
  MMove i mv tg ts -> MMove i mv tg (tags ts)
  MAnim i mv tg ts -> MAnim i mv tg (tags ts)
  MCant i es ts -> MCant i (effs es) (tags ts)
  MPrepare i es ts -> MPrepare i (effs es) (tags ts)
  MFail i es ts -> MFail i (effs es) (tags ts)
  MImmune i es ts -> MImmune i (effs es) (tags ts)
  MBlock i es ts -> MBlock i (effs es) (tags ts)
  MDamage i h ts -> MDamage i (canonHealth h) (tags ts)
  MHeal i h ts -> MHeal i (canonHealth h) (tags ts)
  MSetHp i h ts -> MSetHp i (canonHealth h) (tags ts)
  MBoost i s n ts -> MBoost i s n (tags ts)
  MUnboost i s n ts -> MUnboost i s n (tags ts)
  MSetBoost i s n ts -> MSetBoost i s n (tags ts)
  MSwapBoost a b ss ts -> MSwapBoost a b ss (tags ts)
  MCopyBoost a b ts -> MCopyBoost a b (tags ts)
  MClearBoost i ts -> MClearBoost i (tags ts)
  MClearAllBoost ts -> MClearAllBoost (tags ts)
  MClearPositiveBoost a b e -> MClearPositiveBoost a b (eff e)
  MClearNegativeBoost i ts -> MClearNegativeBoost i (tags ts)
  MInvertBoost i ts -> MInvertBoost i (tags ts)
  MStatus i s ts -> MStatus i s (tags ts)
  MCureStatus i s ts -> MCureStatus i s (tags ts)
  MStart' i es ts -> MStart' i (effs es) (tags ts)
  MEnd i es ts -> MEnd i (effs es) (tags ts)
  MActivate mi es ts -> MActivate mi (effs es) (tags ts)
  MSingleTurn i es ts -> MSingleTurn i (effs es) (tags ts)
  MSingleMove i es ts -> MSingleMove i (effs es) (tags ts)
  MSideStart s e ts -> MSideStart s (eff e) (tags ts)
  MSideEnd s e ts -> MSideEnd s (eff e) (tags ts)
  MFieldStart e ts -> MFieldStart (eff e) (tags ts)
  MFieldEnd e ts -> MFieldEnd (eff e) (tags ts)
  MFieldActivate e ts -> MFieldActivate (eff e) (tags ts)
  MWeather me ts -> MWeather (fmap eff me) (tags ts)
  MItem i it ts -> MItem i it (tags ts)
  MEndItem i it ts -> MEndItem i it (tags ts)
  MAbility i es ts -> MAbility i (effs es) (tags ts)
  MEndAbility i ts -> MEndAbility i (tags ts)
  _ -> m
  where
    eff = canonEffect dx
    effs = canonEffects dx
    tags = map (canonTag dx)
    previewDetails (Details s l g _ _) = Details (previewSpecies dx s) l g False Nothing

canonTag :: Dex -> Tag -> Tag
canonTag dx t = case t of
  TFrom e -> TFrom (canonEffect dx e)
  _ -> t

-- | A details string's species, with the formes it hides ('detailsSpecies').
canonDetails :: Dex -> Details -> Details
canonDetails dx d = d {dSpecies = detailsSpecies dx (dSpecies d)}

-- | A fainted Pokemon has no HP count and no status.
canonHealth :: Health -> Health
canonHealth h@(Health shown _) = case shown of
  HpExact hp _ | hp <= 0 -> Health HpFainted Nothing
  HpFainted -> Health HpFainted Nothing
  _ -> h

-- | An effect argument written the way its text reads back.
canonEffect :: Dex -> EffectName -> EffectName
canonEffect dx e = case e of
  Poke _ -> e
  _ -> case parseEffect dx (effectText dx e) of
    Just e' -> e'
    Nothing -> e

-- | The effect arguments of a line: after @typechange@ and @typeadd@ an argument is a type list, as 'Engine.View.Parse' reads it.
canonEffects :: Dex -> [EffectName] -> [EffectName]
canonEffects dx = go False
  where
    go _ [] = []
    go True (e : es) = case parseTypeList dx (effectText dx e) of
      Just ts | not (isMon e) -> Literal (LTypes ts) : go False es
      _ -> go False (e : es)
    go False (e : es) =
      let e' = canonEffect dx e
          next = case e' of
            Literal LTypeChange -> True
            Literal LTypeAdd -> True
            _ -> False
       in e' : go next es
    isMon e = case e of
      Poke _ -> True
      _ -> False
