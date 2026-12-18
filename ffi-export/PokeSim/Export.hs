{-# LANGUAGE ForeignFunctionInterface #-}
-- | The exports of libpokesim.so, and nothing else: each is a call into "PokeSim.FFI". The signatures are the contract of
-- include/pokesim.h. (@ps_init@, @ps_exit@ and @ps_abi_version@ are C, in cbits/init.c: the runtime must be up before any Haskell runs, and the version can be asked before it is.)
module PokeSim.Export () where

import Data.Int (Int32, Int64)
import Data.Word (Word64, Word8)
import Foreign.C.String (CString)
import Foreign.C.Types (CSize (..))
import Foreign.Ptr (Ptr)
import Foreign.StablePtr (StablePtr)

import Engine (Dex, Team)
import PokeSim.FFI

foreign export ccall "ps_last_error" psLastError :: Ptr Word8 -> CSize -> IO Int32
foreign export ccall "ps_dex_load" psDexLoad :: CString -> Ptr (StablePtr Dex) -> IO Int32
foreign export ccall "ps_team_parse" psTeamParse :: StablePtr Dex -> CString -> CSize -> Ptr (StablePtr Team) -> IO Int32
foreign export ccall "ps_battle_new" psBattleNew :: StablePtr Dex -> StablePtr Team -> StablePtr Team -> Word64 -> CString -> CString -> Ptr (StablePtr BattleRef) -> IO Int32
foreign export ccall "ps_battle_from_view" psBattleFromView :: StablePtr Dex -> CString -> CSize -> Ptr (StablePtr BattleRef) -> IO Int32
foreign export ccall "ps_battle_from_view_seeded" psBattleFromViewSeeded :: StablePtr Dex -> CString -> CSize -> Word64 -> Ptr (StablePtr BattleRef) -> IO Int32
foreign export ccall "ps_battle_fork" psBattleFork :: StablePtr BattleRef -> Ptr (StablePtr BattleRef) -> IO Int32
foreign export ccall "ps_battle_reseed" psBattleReseed :: StablePtr BattleRef -> Word64 -> IO Int32
foreign export ccall "ps_battle_set_logging" psBattleSetLogging :: StablePtr BattleRef -> Int32 -> IO Int32
foreign export ccall "ps_battle_set_time" psBattleSetTime :: StablePtr BattleRef -> Int64 -> IO Int32
foreign export ccall "ps_request" psRequest :: StablePtr BattleRef -> Ptr Int32 -> IO Int32
foreign export ccall "ps_request_json" psRequestJson :: StablePtr BattleRef -> Int32 -> Ptr Word8 -> CSize -> Ptr CSize -> IO Int32
foreign export ccall "ps_offered_mask" psOfferedMask :: StablePtr BattleRef -> Int32 -> Ptr Word8 -> IO Int32
foreign export ccall "ps_legal_mask" psLegalMask :: StablePtr BattleRef -> Int32 -> Ptr Word8 -> IO Int32
foreign export ccall "ps_damage" psDamage :: StablePtr BattleRef -> Int32 -> Int32 -> Int32 -> Ptr Int32 -> IO Int32
foreign export ccall "ps_damage_batch" psDamageBatch :: StablePtr BattleRef -> StablePtr Team -> StablePtr Team -> Int32 -> Ptr Int32 -> Ptr Int32 -> IO Int32
foreign export ccall "ps_battle_snapshot" psBattleSnapshot :: StablePtr BattleRef -> Ptr Int32 -> Int32 -> IO Int32
foreign export ccall "ps_dex_table" psDexTable :: StablePtr Dex -> Int32 -> Ptr Int32 -> Int32 -> IO Int32
foreign export ccall "ps_dex_name" psDexName :: StablePtr Dex -> Int32 -> Int32 -> Ptr Word8 -> Int32 -> IO Int32
foreign export ccall "ps_step" psStep :: StablePtr Dex -> StablePtr BattleRef -> Int32 -> Int32 -> IO Int32
foreign export ccall "ps_step_team" psStepTeam :: StablePtr Dex -> StablePtr BattleRef -> Ptr Int32 -> CSize -> Ptr Int32 -> CSize -> IO Int32
foreign export ccall "ps_step_many" psStepMany :: StablePtr Dex -> Ptr (StablePtr BattleRef) -> Ptr Int32 -> Ptr Int32 -> Ptr Int32 -> CSize -> IO Int32
foreign export ccall "ps_request_many" psRequestMany :: Ptr (StablePtr BattleRef) -> Ptr Int32 -> CSize -> IO Int32
foreign export ccall "ps_offered_mask_many" psOfferedMaskMany :: Ptr (StablePtr BattleRef) -> Int32 -> Ptr Word8 -> CSize -> IO Int32
foreign export ccall "ps_legal_mask_many" psLegalMaskMany :: Ptr (StablePtr BattleRef) -> Int32 -> Ptr Word8 -> CSize -> IO Int32
foreign export ccall "ps_log_text" psLogText :: StablePtr BattleRef -> Int32 -> Ptr Word8 -> CSize -> Ptr CSize -> IO Int32
foreign export ccall "ps_log_binary" psLogBinary :: StablePtr BattleRef -> Int32 -> Ptr Word8 -> CSize -> Ptr CSize -> IO Int32
foreign export ccall "ps_log_clear" psLogClear :: StablePtr BattleRef -> IO Int32
foreign export ccall "ps_msg_schema" psMsgSchema :: Ptr Word8 -> CSize -> Ptr CSize -> IO Int32
foreign export ccall "ps_battle_debug" psBattleDebug :: StablePtr BattleRef -> Ptr Word8 -> CSize -> Ptr CSize -> IO Int32
foreign export ccall "ps_parser_new" psParserNew :: StablePtr Dex -> Int32 -> StablePtr Team -> StablePtr Team -> Ptr (StablePtr ParserRef) -> IO Int32
foreign export ccall "ps_parser_feed" psParserFeed :: StablePtr ParserRef -> Ptr Word8 -> CSize -> Ptr Word8 -> CSize -> Ptr CSize -> IO Int32
foreign export ccall "ps_parser_fork" psParserFork :: StablePtr ParserRef -> Ptr (StablePtr ParserRef) -> IO Int32
foreign export ccall "ps_parser_free" psParserFree :: StablePtr ParserRef -> IO ()
foreign export ccall "ps_dex_free" psDexFree :: StablePtr Dex -> IO ()
foreign export ccall "ps_team_free" psTeamFree :: StablePtr Team -> IO ()
foreign export ccall "ps_battle_free" psBattleFree :: StablePtr BattleRef -> IO ()
