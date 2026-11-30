{-# LANGUAGE FlexibleContexts, FlexibleInstances, ScopedTypeVariables, TypeOperators, UndecidableInstances, OverloadedStrings #-}
-- | The binary encoding of the typed log ('Msg') and the schema that describes it, both derived from the types' 'Generic'
-- instances, so that neither can drift from "Engine.View.Msg".
--
-- Encoding (little-endian throughout):
--
-- * a sum type is the constructor's index (u16, in declaration order) and then its fields in order; a type with a single
--   constructor is also written with its index (0), so a decoder needs no special case;
-- * 'Int' is an i64, 'Bool' a u8 (0 or 1), 'Data.Text.Text' a u32 byte length and its UTF-8;
-- * a list is a u32 count and its elements; 'Maybe' a u8 tag (0 for 'Nothing', 1 for 'Just') and the value;
-- * a message list ('encodeMsgs') is a list of 'Msg'.
--
-- The schema ('msgSchema') is a JSON value: @{"root": "Msg", "types": [{"name", "constructors": [{"name", "fields":
-- [{"name", "type"}]}]}]}@, where a field's @name@ is its record selector or @null@, and a type is @"int"@, @"bool"@,
-- @"text"@, @{"list": t}@, @{"maybe": t}@ or @{"named": "<type name>"}@ (a type of the list). The index of a constructor
-- is its position in its type's @constructors@. A generic decoder written from the schema reads every message the encoder
-- writes.
module PokeSim.FFI.Wire
  ( Wire
  , encodeMsgs
  , encodeWire
  , msgSchema
  , schemaOf
  ) where

import Data.Aeson (Value, object, (.=))
import qualified Data.Aeson as A
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as B
import qualified Data.ByteString.Lazy as BL
import Data.Proxy (Proxy (..))
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import GHC.Generics

import Engine (Msg)

-- | A field's type as the schema writes it.
data Ty = TyInt | TyBool | TyText | TyList Ty | TyMaybe Ty | TyNamed String
  deriving Eq

-- | A constructor: its name and its fields (selector name or empty, type).
data ConDesc = ConDesc String [(String, Ty)]
  deriving Eq

-- | The named types met so far, in the order met.
type Acc = [(String, [ConDesc])]

-- | A type that has an encoding and a schema entry.
class Wire a where
  wEnc :: a -> B.Builder
  wTy :: Proxy a -> Ty
  wCollect :: Proxy a -> Acc -> Acc

instance Wire Int where
  wEnc = B.int64LE . fromIntegral
  wTy _ = TyInt
  wCollect _ = id

instance Wire Bool where
  wEnc b = B.word8 (if b then 1 else 0)
  wTy _ = TyBool
  wCollect _ = id

instance Wire T.Text where
  wEnc t = let bs = TE.encodeUtf8 t in B.word32LE (fromIntegral (BS.length bs)) <> B.byteString bs
  wTy _ = TyText
  wCollect _ = id

instance Wire a => Wire [a] where
  wEnc xs = B.word32LE (fromIntegral (length xs)) <> foldMap wEnc xs
  wTy _ = TyList (wTy (Proxy :: Proxy a))
  wCollect _ = wCollect (Proxy :: Proxy a)

instance Wire a => Wire (Maybe a) where
  wEnc Nothing = B.word8 0
  wEnc (Just x) = B.word8 1 <> wEnc x
  wTy _ = TyMaybe (wTy (Proxy :: Proxy a))
  wCollect _ = wCollect (Proxy :: Proxy a)

-- | Every other type: its 'Generic' representation.
instance {-# OVERLAPPABLE #-} (Generic a, GData (Rep a)) => Wire a where
  wEnc = gEnc . from
  wTy _ = TyNamed (gName (Proxy :: Proxy (Rep a)))
  wCollect _ acc = case lookup name acc of
    -- the schema names types by 'datatypeName' alone: two different types with one name would be one entry, and a decoder would read one as the other
    Just cons
      | cons /= here -> error ("PokeSim.FFI.Wire: two reachable types are named " ++ name ++ " and have different constructors")
      | otherwise -> acc
    Nothing -> gCollect (Proxy :: Proxy (Rep a)) (acc ++ [(name, here)])
    where
      name = gName (Proxy :: Proxy (Rep a))
      here = gCons (Proxy :: Proxy (Rep a))

-- | The datatype level of a representation.
class GData f where
  gName :: Proxy f -> String
  gEnc :: f p -> B.Builder
  gCons :: Proxy f -> [ConDesc]
  gCollect :: Proxy f -> Acc -> Acc

instance (Datatype d, GSum f) => GData (D1 d f) where
  gName _ = datatypeName (undefined :: D1 d f ())
  gEnc (M1 x) = gsEnc 0 x
  gCons _ = gsCons (Proxy :: Proxy f)
  gCollect _ = gsCollect (Proxy :: Proxy f)

-- | The constructors of a type: the sum tree, with the index of the first one as the offset.
class GSum f where
  gsEnc :: Int -> f p -> B.Builder
  gsCount :: Proxy f -> Int
  gsCons :: Proxy f -> [ConDesc]
  gsCollect :: Proxy f -> Acc -> Acc

instance (GSum f, GSum g) => GSum (f :+: g) where
  gsEnc o (L1 x) = gsEnc o x
  gsEnc o (R1 y) = gsEnc (o + gsCount (Proxy :: Proxy f)) y
  gsCount _ = gsCount (Proxy :: Proxy f) + gsCount (Proxy :: Proxy g)
  gsCons _ = gsCons (Proxy :: Proxy f) ++ gsCons (Proxy :: Proxy g)
  gsCollect _ = gsCollect (Proxy :: Proxy g) . gsCollect (Proxy :: Proxy f)

instance (Constructor c, GFields f) => GSum (C1 c f) where
  gsEnc o (M1 x) = B.word16LE (fromIntegral o) <> gfEnc x
  gsCount _ = 1
  gsCons _ = [ConDesc (conName (undefined :: C1 c f ())) (gfFields (Proxy :: Proxy f))]
  gsCollect _ = gfCollect (Proxy :: Proxy f)

-- | The fields of a constructor.
class GFields f where
  gfEnc :: f p -> B.Builder
  gfFields :: Proxy f -> [(String, Ty)]
  gfCollect :: Proxy f -> Acc -> Acc

instance GFields U1 where
  gfEnc _ = mempty
  gfFields _ = []
  gfCollect _ = id

instance (GFields f, GFields g) => GFields (f :*: g) where
  gfEnc (x :*: y) = gfEnc x <> gfEnc y
  gfFields _ = gfFields (Proxy :: Proxy f) ++ gfFields (Proxy :: Proxy g)
  gfCollect _ = gfCollect (Proxy :: Proxy g) . gfCollect (Proxy :: Proxy f)

instance (Selector s, Wire c) => GFields (S1 s (K1 i c)) where
  gfEnc (M1 (K1 x)) = wEnc x
  gfFields _ = [(selName (undefined :: S1 s (K1 i c) ()), wTy (Proxy :: Proxy c))]
  gfCollect _ = wCollect (Proxy :: Proxy c)

-- | A value in the binary encoding.
encodeWire :: Wire a => a -> BL.ByteString
encodeWire = B.toLazyByteString . wEnc

-- | A message list: a u32 count and the messages.
encodeMsgs :: [Msg] -> BL.ByteString
encodeMsgs = encodeWire

-- | The schema of the message type and every type it reaches.
msgSchema :: Value
msgSchema = schemaOf (Proxy :: Proxy Msg)

-- | The schema rooted at a type.
schemaOf :: forall a. Wire a => Proxy a -> Value
schemaOf p = case wTy p of
  TyNamed root -> object ["root" .= root, "types" .= map typeJson (wCollect p [])]
  _ -> object ["root" .= A.Null, "types" .= ([] :: [Value])]
  where
    typeJson (name, cons) = object ["name" .= name, "constructors" .= map conJson cons]
    conJson (ConDesc n fs) = object ["name" .= n, "fields" .= [object ["name" .= (if null s then A.Null else A.String (T.pack s)), "type" .= tyJson t] | (s, t) <- fs]]
    tyJson t = case t of
      TyInt -> A.String "int"
      TyBool -> A.String "bool"
      TyText -> A.String "text"
      TyList u -> object ["list" .= tyJson u]
      TyMaybe u -> object ["maybe" .= tyJson u]
      TyNamed n -> object ["named" .= n]
