#!/usr/bin/env node
'use strict';
// The small set `view0` (the per-player view slice, lane A2): campaign-style battles (gen-campaign.js: random teams across the
// whole Gen 9 dex, Tera choices, a random policy) whose traces carry the battle log and the players' requests, and whose policy
// submits a choice Showdown rejects with probability 0.2 where the request offers one (record.js, `rejectRate`).
//
// Usage: node gen-view0.js <outDir> <count> <poolFile> [firstSeed=1]
//   Build the pool with `cabal run -v0 engine-pool > local/traces/view0-pool.json`.
// Output: <outDir>/view0-<seed>.json and view0-{moves,species,abilities,items}.json.

const campaign = require('./gen-campaign.js');

campaign.config.set = 'view0';
campaign.config.rejectRate = 0.2;
campaign.main();
