-- | A channel's view of the omniscient stream (view slice), as Showdown's @extractChannelMessages@ (sim/battle.ts 33-58) cuts it:
-- the lines Showdown writes in two forms (@|split|@: a Pokemon's health on a switch-in, a drag, a damage, a heal and a set HP)
-- go in the secret form (exact @hp/maxhp@) to the Pokemon's owner and to the omniscient channel, and in the shared form to everyone
-- else; every other line goes to every channel as it is.
--
-- The shared form is the percentage of sim/pokemon.ts getHealth (2082-2110) for gen 7 and later: @ceil(100 * hp / maxhp)@, shown as 99
-- while the Pokemon is below max HP; a fainted Pokemon is @0 fnt@ in both forms. The status is in both.
module Engine.View.Project
  ( project
  , sentTo
  , projectMsg
  , sharedHealth
  ) where

import Engine.View.Msg

-- | The messages a channel is sent, in order, from the omniscient messages. A message for one side (a private hint) is no line on the channels of the others.
project :: Channel -> [Msg] -> [Msg]
project ch = concatMap (\m -> if sentTo ch m then [projectMsg ch m] else [])

-- | Whether a channel is sent the message at all ('MHintTo': the side's channel and the omniscient one).
sentTo :: Channel -> Msg -> Bool
sentTo ch m = case m of
  MHintTo p _ -> ch == Omniscient || ch == ForPlayer p
  _ -> True

-- | One message as a channel sees it (a private hint, to the channels it reaches, is the plain @-hint@ line they parse it as).
projectMsg :: Channel -> Msg -> Msg
projectMsg _ (MHintTo _ t) = MHint t
projectMsg Omniscient m = m
projectMsg ch m = case m of
  MSwitch i d h ts -> MSwitch i d (health i h) ts
  MDrag i d h ts -> MDrag i d (health i h) ts
  MDamage i h ts -> MDamage i (health i h) ts
  MHeal i h ts -> MHeal i (health i h) ts
  MSetHp i h ts -> MSetHp i (health i h) ts
  _ -> m
  where
    health (Ident p _ _) h
      | ch == ForPlayer p = h
      | otherwise = sharedHealth h

-- | The shared form of a health string.
sharedHealth :: Health -> Health
sharedHealth h@(Health shown st) = case shown of
  HpExact hp mx
    | hp <= 0 -> Health HpFainted Nothing
    | mx <= 0 -> h
    | otherwise -> Health (HpPercent (percent hp mx)) st
  _ -> h

-- | @Math.ceil(100 * hp / maxhp)@, with 100 shown as 99 below max HP.
percent :: Int -> Int -> Int
percent hp mx
  | c == 100 && hp < mx = 99
  | otherwise = c
  where
    c = (100 * hp + mx - 1) `div` mx
