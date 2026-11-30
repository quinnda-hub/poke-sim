#!/usr/bin/env node
'use strict';
// The set `viewa` (the per-player view slice, lane A4): 1,000 campaign-style battles (gen-campaign.js: random teams across the whole
// Gen 9 dex, Tera choices, a random policy) recorded with the battle log, the players' requests and a rejected choice with probability 0.2
// where the request offers one, like gen-view0.js, for the check of the battle frame's lines (record.js, trace format v3).
//
// Usage: node gen-viewa.js <outDir> <count> <poolFile> [firstSeed=1]
//   Build the pool with `cabal run -v0 engine-pool > local/traces/viewa-pool.json`. The set is recorded with firstSeed 1001, so that its
//   battles are not those of `view0` (seeds 1 to 300).
// Output: <outDir>/viewa-<seed>.json and viewa-{moves,species,abilities,items}.json.

const campaign = require('./gen-campaign.js');

campaign.config.set = 'viewa';
campaign.config.rejectRate = 0.2;
campaign.main();
