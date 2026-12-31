# The C backend. `make dex` exports the dex with the Haskell oracle (needs a cabal build of exe:c-oracle); everything else is C only.
ifeq ($(origin CC),default)
CC = gcc
endif
OPT ?= -O3 -march=native
# COVERAGE=1 (with a B of its own): a test build that counts which native handlers run
CFLAGS = -std=c11 $(OPT) $(if $(COVERAGE),-DPS_COVERAGE) $(EXTRA) -g -Wall -Wextra -Werror -Iinclude -Isrc -Ibuild
B ?= build
LIB = src/ps_dex.c src/ps_event.c src/ps_damage.c src/ps_state.c src/ps_queue.c src/ps_move.c src/ps_turn.c src/ps_canon.c
NATIVE = $(sort $(wildcard src/ps_native_*.c))
OBJ = $(patsubst src/%.c,$(B)/%.o,$(LIB) $(NATIVE)) $(B)/ps_natives.o
HDR = include/pokesim_c.h $(wildcard src/*.h) build/ps_ids.h

all: $(B)/ps_replay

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
$(B)/ps_replay: test/ps_replay.c test/psco.h $(B)/libpokesim_c.a
	$(CC) $(CFLAGS) -o $@ $< $(B)/libpokesim_c.a

$(B)/bench_playouts: bench/bench_playouts.c test/psco.h $(B)/libpokesim_c.a
	$(CC) $(CFLAGS) -o $@ $< $(B)/libpokesim_c.a
bench: $(B)/bench_playouts

ORACLE = $$(cabal list-bin exe:c-oracle)
dex:
	@mkdir -p build
	cd .. && $(ORACLE) dex c-backend/build/ps_dex.bin c-backend/build/ps_ids.h

clean:
	rm -f $(B)/*.o $(B)/*.a $(B)/ps_natives.c $(B)/ps_replay
.PHONY: all bench dex clean check-alloc

# Only the loader may allocate: no other object of the library names an allocator.
check-alloc: $(B)/libpokesim_c.a
	@bad=$$(for o in $(filter-out %/ps_dex.o,$(OBJ)); do nm -u $$o | grep -wE 'malloc|calloc|realloc|free|aligned_alloc|posix_memalign|strdup|mmap' | sed "s|^|$$o: |"; done); \
	if [ -n "$$bad" ]; then echo "$$bad"; exit 1; else echo "no object but ps_dex.o names an allocator"; fi
