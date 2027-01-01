# The C backend. `make dex` builds the Haskell oracle (cabal, exe:c-oracle) and exports the dex with it, and the checks record battles with it; everything else is C only.
ifeq ($(origin CC),default)
CC = gcc
endif
# The library is portable by default. NATIVE=1 builds for this processor only, LTO=1 with link-time optimisation, on the command line or in the environment, and also
# beside an OPT of the caller's; the benchmarks of PROGRESS.md had both. gcc's fat objects hold machine code beside the LTO form: the library then links without LTO
# too, and check-alloc sees the names (clang's LTO objects show none)
OPT ?= -O3
TUNE = $(if $(filter 1,$(NATIVE)),-march=native) $(if $(filter 1,$(LTO)),-flto $(if $(findstring clang,$(CC)),,-ffat-lto-objects))
# COVERAGE=1 (with a B of its own): a test build that counts which native handlers run
CFLAGS = -std=c11 $(OPT) $(TUNE) $(if $(COVERAGE),-DPS_COVERAGE) $(EXTRA) -g -Wall -Wextra -Werror -Iinclude -Isrc -Ibuild
B ?= build
LIB = src/ps_dex.c src/ps_event.c src/ps_damage.c src/ps_state.c src/ps_queue.c src/ps_move.c src/ps_turn.c src/ps_query.c src/ps_canon.c
HANDLERS := $(sort $(wildcard src/ps_native_*.c))
# The files that hold the handlers, as a file that is newer when one comes or goes: what is built from the others alone would not notice. No target is made, or called
# up to date, when it cannot be written.
LISTED := $(shell mkdir -p $(B) && { echo '$(HANDLERS)' | cmp -s - $(B)/handlers || { echo '$(HANDLERS)' > $(B)/handlers.new && mv -f $(B)/handlers.new $(B)/handlers; }; } && echo written)
ifneq ($(LISTED),written)
$(error $(B)/handlers cannot be written)
endif
OBJ = $(patsubst src/%.c,$(B)/%.o,$(LIB) $(HANDLERS)) $(B)/ps_natives.o
HDR = include/pokesim_c.h $(wildcard src/*.h) build/ps_ids.h

all: $(B)/ps_replay $(B)/ps_api $(B)/ps_dex_test

$(B)/ps_natives.c: $(HANDLERS) $(B)/handlers build/ps_ids.h tools/natives.py
	@mkdir -p $(B)
	python3 tools/natives.py build/ps_ids.h $(HANDLERS) > $@
$(B)/ps_natives.o: $(B)/ps_natives.c $(HDR)
	$(CC) $(CFLAGS) -c -o $@ $<
$(B)/%.o: src/%.c $(HDR)
	@mkdir -p $(B)
	$(CC) $(CFLAGS) -c -o $@ $<
$(B)/libpokesim_c.a: $(OBJ) $(B)/handlers
	rm -f $@
	ar rcs $@ $(OBJ)
$(B)/ps_replay: test/ps_replay.c test/psco.h test/asks.h $(B)/libpokesim_c.a
	$(CC) $(CFLAGS) -o $@ $< $(B)/libpokesim_c.a

$(B)/bench_playouts: bench/bench_playouts.c test/psco.h $(B)/libpokesim_c.a
	$(CC) $(CFLAGS) -o $@ $< $(B)/libpokesim_c.a
$(B)/bench_damage: bench/bench_damage.c test/psco.h $(B)/libpokesim_c.a
	$(CC) $(CFLAGS) -o $@ $< $(B)/libpokesim_c.a
bench: $(B)/bench_playouts $(B)/bench_damage
$(B)/ps_api: test/ps_api.c test/psco.h $(B)/libpokesim_c.a
	$(CC) $(CFLAGS) -pthread -o $@ $< $(B)/libpokesim_c.a
$(B)/ps_dex_test: test/ps_dex_test.c test/psco.h $(B)/libpokesim_c.a
	$(CC) $(CFLAGS) -o $@ $< $(B)/libpokesim_c.a

ORACLE = $$(cabal list-bin exe:c-oracle)
# The data is this checkout's (POKESIM_DEX has no say). A file that would be the same stays as it is, with its time; each is whole or as it was, and two of different exports do not load
# together. One export at a time.
dex:
	@mkdir -p build
	flock build/dex.lock sh -ec '(cd .. && cabal build -v1 exe:c-oracle && $(ORACLE) dex c-backend/build/ps_dex.bin.new c-backend/build/ps_ids.h.new data/gen9); \
	  for f in build/ps_dex.bin build/ps_ids.h; do if cmp -s $$f.new $$f; then rm $$f.new; else mv $$f.new $$f; fi; done'

# The oracle that the checks record with, as the sources are now
oracle:
	@mkdir -p build
	@flock build/dex.lock sh -ec 'cd .. && cabal build -v1 exe:c-oracle'

clean:
	rm -f $(B)/*.o $(B)/*.a $(B)/handlers $(B)/handlers.new $(B)/ps_natives.c $(B)/ps_replay $(B)/ps_api $(B)/ps_dex_test $(B)/bench_playouts $(B)/bench_damage
.PHONY: all bench dex oracle clean check-alloc check-api check-dex check-scenarios

# The public calls: refusals, error codes, clones, tapes that run out or lie, integer arguments. The teams come from the first battles of a small fuzz run; the
# oracle fails when it does not write every one. (Each check has a file of its own: make -j may run them together.)
TEAMS = cd .. && $(ORACLE) fuzz mixed 1 64 > $(abspath $(B))/$@.psco
check-api: $(B)/ps_api oracle
	@$(TEAMS)
	$(B)/ps_api build/ps_dex.bin $(B)/$@.psco

# The loader against damaged and changed files (test/ps_dex_test.c); meant for a sanitizer build.
check-dex: $(B)/ps_dex_test oracle
	@$(TEAMS)
	$(B)/ps_dex_test build/ps_dex.bin $(B)/$@.psco $(B)/dex_case.bin

# The damage query in named situations, one mechanic each (oracle/Scenarios.hs): the oracle refuses one that does not show its mechanic.
check-scenarios: $(B)/ps_replay oracle
	@cd .. && $(ORACLE) scenarios > $(abspath $(B))/$@.psco
	$(B)/ps_replay build/ps_dex.bin $(B)/$@.psco

# Only the loader may allocate: no other object of the library names an allocator. readelf, because nm
# asks the LTO plugin, which leaves out calloc and the other built-ins. The loader must show one, or the check sees nothing.
check-alloc: $(B)/libpokesim_c.a
	@found=; for o in $(OBJ); do \
	  names=$$(readelf -Ws $$o) && [ -n "$$names" ] || { echo "readelf cannot read $$o"; exit 1; }; \
	  case $$names in *__gnu_lto_slim*) echo "$$o holds the LTO form alone, without the names: build with -ffat-lto-objects"; exit 1;; esac; \
	  if printf '%s\n' "$$names" | grep UND | grep -wE 'malloc|calloc|realloc|free|aligned_alloc|posix_memalign|strdup|mmap' | sed "s|^|$$o: |" | grep .; then found="$$found $$o"; fi; \
	done; \
	[ "$$found" = " $(B)/ps_dex.o" ] || { echo "objects that name an allocator:$$found (ps_dex.o must, or this check sees nothing, and no other may)"; exit 1; }; \
	echo "no object but ps_dex.o names an allocator"
