# The C backend. `make dex` exports the dex with the Haskell oracle (needs a cabal build of exe:c-oracle); everything else is C only.
ifeq ($(origin CC),default)
CC = gcc
endif
# gcc's fat objects hold machine code beside the LTO form: the library then links without LTO too, and check-alloc sees the names
OPT ?= -O3 -march=native -flto $(if $(findstring clang,$(CC)),,-ffat-lto-objects)
# COVERAGE=1 (with a B of its own): a test build that counts which native handlers run
CFLAGS = -std=c11 $(OPT) $(if $(COVERAGE),-DPS_COVERAGE) $(EXTRA) -g -Wall -Wextra -Werror -Iinclude -Isrc -Ibuild
B ?= build
LIB = src/ps_dex.c src/ps_event.c src/ps_damage.c src/ps_state.c src/ps_queue.c src/ps_move.c src/ps_turn.c src/ps_query.c src/ps_canon.c
NATIVE = $(sort $(wildcard src/ps_native_*.c))
OBJ = $(patsubst src/%.c,$(B)/%.o,$(LIB) $(NATIVE)) $(B)/ps_natives.o
HDR = include/pokesim_c.h $(wildcard src/*.h) build/ps_ids.h

all: $(B)/ps_replay $(B)/ps_api

$(B)/ps_natives.c: $(NATIVE) build/ps_ids.h tools/natives.py
	@mkdir -p $(B)
	python3 tools/natives.py build/ps_ids.h $(NATIVE) > $@
$(B)/ps_natives.o: $(B)/ps_natives.c $(HDR)
	$(CC) $(CFLAGS) -c -o $@ $<
$(B)/%.o: src/%.c $(HDR)
	@mkdir -p $(B)
	$(CC) $(CFLAGS) -c -o $@ $<
$(B)/libpokesim_c.a: $(OBJ)
	rm -f $@
	ar rcs $@ $^
$(B)/ps_replay: test/ps_replay.c test/psco.h test/asks.h $(B)/libpokesim_c.a
	$(CC) $(CFLAGS) -o $@ $< $(B)/libpokesim_c.a

$(B)/bench_playouts: bench/bench_playouts.c test/psco.h $(B)/libpokesim_c.a
	$(CC) $(CFLAGS) -o $@ $< $(B)/libpokesim_c.a
$(B)/bench_damage: bench/bench_damage.c test/psco.h $(B)/libpokesim_c.a
	$(CC) $(CFLAGS) -o $@ $< $(B)/libpokesim_c.a
bench: $(B)/bench_playouts $(B)/bench_damage
$(B)/ps_api: test/ps_api.c test/psco.h $(B)/libpokesim_c.a
	$(CC) $(CFLAGS) -o $@ $< $(B)/libpokesim_c.a

ORACLE = $$(cabal list-bin exe:c-oracle)
dex:
	@mkdir -p build
	cd .. && $(ORACLE) dex c-backend/build/ps_dex.bin c-backend/build/ps_ids.h

clean:
	rm -f $(B)/*.o $(B)/*.a $(B)/ps_natives.c $(B)/ps_replay $(B)/ps_api $(B)/bench_playouts $(B)/bench_damage
.PHONY: all bench dex clean check-alloc check-api check-scenarios

# The public calls: refusals, error codes, clones, an exhausted tape. The teams come from the first battles of a small fuzz run.
check-api: $(B)/ps_api
	@cd .. && $(ORACLE) fuzz mixed 1 64 2>/dev/null > c-backend/$(B)/teams.psco
	$(B)/ps_api build/ps_dex.bin $(B)/teams.psco

# The damage query in named situations, one mechanic each (oracle/Scenarios.hs): the oracle refuses one that does not show its mechanic.
check-scenarios: $(B)/ps_replay
	@cd .. && $(ORACLE) scenarios > c-backend/$(B)/scenarios.psco
	$(B)/ps_replay build/ps_dex.bin $(B)/scenarios.psco

# Only the loader may allocate: no other object of the library names an allocator. readelf, because nm
# asks the LTO plugin, which leaves out calloc and the other built-ins. The loader must show one, or the check sees nothing.
check-alloc: $(B)/libpokesim_c.a
	@readelf -Ws $(B)/ps_dex.o | grep UND | grep -qw calloc || { echo "readelf finds no allocator in ps_dex.o, which has one: this check sees nothing"; exit 1; }
	@bad=$$(for o in $(filter-out %/ps_dex.o,$(OBJ)); do readelf -Ws $$o | grep UND | grep -wE 'malloc|calloc|realloc|free|aligned_alloc|posix_memalign|strdup|mmap' | sed "s|^|$$o: |"; done); \
	if [ -n "$$bad" ]; then echo "$$bad"; exit 1; else echo "no object but ps_dex.o names an allocator"; fi
