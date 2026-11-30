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
  ) where

import qualified Data.Map.Strict as M
import qualified Data.Text as T
import qualified Data.Vector.Strict as SV

import Engine.Dex
import Engine.Event (CondId (..), EffectKey (..), EffectKind (..))
import Engine.Rule (StatusId (..))
import Engine.State
import Engine.View.Msg
import Engine.View.Names (detailsSpecies)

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
