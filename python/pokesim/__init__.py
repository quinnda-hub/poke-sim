"""Python bindings of the poke-sim battle engine (cffi, ABI mode). See docs/ffi.md and include/pokesim.h."""
from ._lib import CONSTS, library_path
from .core import (NO_ACTION, NUM_ACTIONS, SNAPSHOT_WORDS, Battle, BattleBatch, Damage, Dex, EngineError, Parser, Request, Team, init, last_error, schema)
from .messages import Schema

globals().update(CONSTS)

__all__ = ["Battle", "BattleBatch", "Damage", "Dex", "EngineError", "Parser", "Request", "Schema", "Team", "init", "last_error", "library_path", "schema",
           "NO_ACTION", "NUM_ACTIONS", "SNAPSHOT_WORDS"]
