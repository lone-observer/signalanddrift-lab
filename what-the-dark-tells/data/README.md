# What the Dark Tells: every run

The runs behind *What the Dark Tells*, one row each, 1,620 in all:

- **1,400 model runs:** seven models, each in two conditions, on seeds 1 to 100 of *The Lantern and the Lair* at Stirring. The baseline asks for the number of one action and nothing else; the reasoning condition asks the model to reason briefly, then give the number.
- **200 bot runs:** a heuristic bot and a random one, on the same seeds.
- **20 runs by The Observer:** the author, the game's designer, on seeds 1 to 20.

Beside `runs.csv` are three tables for Part 2, described below. The R scripts in `../r/` count the posts' numbers from these files, and print each beside what the posts say (`../r/README.md`).

Every run is rules version 7, in the Collapsed Shrine setting; the models read prompt version 5. The models ran through OpenRouter on 30 and 31 October 2026, all fourteen batches side by side: temperature not set (each provider's default), at most 4,096 output tokens a call, one run per seed, and the whole log of the run in every call. Hidden reasoning was held at each model's lowest setting: off for Claude Haiku 5.5, GPT-6 Luna and Qwen 3.8 Omni Flash, `none` for DeepSeek V4.1 Flash, `minimal` for GPT-6.1 Sol and Gemini 3.7 Flash, and `low`, its floor, for Claude Sonnet 5.5.

## The columns

| Column | Meaning |
|---|---|
| `player` | `The Observer`, `<model>, <condition>`, `Heuristic bot` or `Random bot` |
| `kind` | `human`, `model` or `bot` |
| `model`, `condition` | the model's name and `baseline` or `reasoning`; empty for the bots and The Observer |
| `seed` | 1–100 (The Observer: 1–20) |
| `outcome` | `escaped` (out with the Heart), `retreated` (out without it), `caught` (by the thing that hunts you), `killed` (by a hazard), `outOfTurns`, or `invalid`: the model's reply couldn't be used, and the run stopped there, counted as a loss |
| `ending` | for `caught`, `caughtCameForYou` (it came into your room) or `caughtWalkedInto` (you walked into its); for `killed`, the hazard (only `pit` here) |
| `turns` | the turn the run's last action was taken on. It's the game's clock, not a count of actions: taming and a few other actions take more than one turn. A run out of turns shows 45, or 43–44 when its last action ran the clock out |
| `max_turns` | 45 for every run |
| `heart_taken` | 1 if the Heart was lifted at any point |
| `deepest`, `deepest_turn` | the deepest room stood in, in rooms from the entrance by the shortest path, and the turn it was first reached |
| `encounters` | creature encounters |
| `tame`, `fight`, `sneak`, `flee`, `send`, `focus` | how many times each action was taken |
| `tell_opportunities`, `tell_ignored` | steps (move, sneak, flee) taken while a doorway showed a hazard's tell, and those taken through such a doorway |
| `fortune_offered`, `fortune_taken` | the coin: offered, and flipped |
| `log_sha1` | the first 12 hex digits of the SHA-1 of the run's action log. Two runs on one seed with the same `log_sha1` made the same choices in the same order, and so played the same game |
| `calls` | the model calls in the run: its actions, coins and corrections. Empty for the bots and The Observer, as are the five after it |
| `input_tokens` | the prompt tokens of every call, summed, the cached part included |
| `output_tokens` | the completion tokens of every call, summed, hidden reasoning included |
| `reasoning_tokens` | the hidden reasoning tokens of every call, summed: a part of `output_tokens` |
| `cached_tokens` | the input tokens served from the provider's cache: a part of `input_tokens` |
| `cost_usd` | what OpenRouter reported for every attempt of every call, retries included |

## The turn tables, for Part 2

| File | Rows | What |
|---|---|---|
| `part2-turns.csv` | 40,793 | one row per action of every model run |
| `part2-labyrinths.csv` | 100 | each labyrinth: the rooms on the route between the entrance and the Heart, the Heart's distance from the entrance, and where the thing starts, against the entrance, the Heart and the route |
| `part2-rooms.csv` | 10,000 | every room of the hundred labyrinths: `seed`, `room`, its place on the grid (`x`, `y`), the room through each doorway (`n`, `e`, `s`, `w`, empty where there's a wall), its distance to the entrance and to the Heart (`d_entr`, `d_heart`), `on_route`, its `hazard` (`pit`, `snareCarving`, `sporeBloom`, `portal`, or empty), and whether it is the `entrance`, the `heart`'s room or the thing's `lair` |

They hold facts and count nothing: the counting is in `../r/`. Distances are in doorways, by the shortest way.

**`part2-turns.csv`'s columns.** `player` and `seed` name the run as `runs.csv` does. Each row is one action: `i` its place in the run's action log, `turn` the turn it was taken on and `turn_after` the turn after it (a tame takes two), `last` 1 if it ended the run, `action`, `dir`, `band` (the roll's result, after the coin if one was flipped) and `flipped`. Where the player stood, before and after: `room` and `room_after`; the distance to the entrance, `d_entr` and `d_entr_after`, and the same over only the rooms walked so far, `d_walk` and `d_walk_after`; and `d_heart`, the distance to the Heart's plinth. The Heart: `carrying`, `carrying_after`, `lifted`, `second_pickup` and `dropped`. The thing: `w` and `w_after`, its room; `w_moves`, the moves it made during the action; `w_tier_after`, its tier, which sets how often it moves and rises when the Heart is lifted; `w_sensed_after`, 1 if it had a fresh fix on the player (it smelled the trail, or was shown the room as the Heart was lifted); `w_memory_after`, 1 if it was going on an older fix; `d_pw` and `d_pw_after`, the distance between it and the player; and `d_w_entr_after` and `d_w_route_after`, its distance to the entrance and to the route. `dice_after` is a short hash of the dice's state after the action: two runs with the same hash draw the same numbers next. What the model was shown before the action: `stench_seen` and `room_tells`. Then `oil_after`, `fortune_after` and `outcome_after`. The journal's facts: `arrive_disarmed`, 1 if the player walked into a room whose snare or bloom it had disarmed; `sneak_creature`, with `sneak_state_p1` and `sneak_state_2f`, whether the creature had already seen the player, by Part 1's count and by the game's count now; `portal_nearer`, 1 if a crossing landed nearer the entrance; and `beats`, the narration's beats.

The turn tables hold no model's words, and no run of The Observer's.

## License

The files in this folder are under [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/) (`LICENSE`): use them for anything, with credit to *What the Dark Tells*, Signal & Drift. The R scripts in `../r/` are under the MIT License (`../../LICENSE`).

## Before you lean on a number

1. **The Observer is one person,** the game's designer, who wrote its rules and the heuristic bot. These are his first attempt at each of seeds 1–20, played one after another over two days in the text game, so a lesson could carry from one seed to the next. Every model run starts fresh. Read them as a designer's first attempts, not as "humans".
2. **Twenty seeds is few.** A rate over twenty runs has an interval about forty points wide (10 of 20: 30–70%).
3. **The sixteen other players aren't sixteen independent ones.** Sol's two conditions played the very same game on 20 of the hundred seeds and Gemini's on 9, and the random bot never escapes.
4. **A run's length means different things by how it ended.** Out of turns is the cap; an escape or a retreat ends when the player chooses; a death when the game decides. Don't average turns across endings without saying so.
5. **Escape speed is only over escapes.** A batch with few escapes escaped the easy seeds, so compare speed on seeds both players escaped.
6. **The baseline isn't zero deliberation for every model.** Sol, Gemini and Sonnet couldn't turn hidden reasoning off.
7. **Invalid output** (20 runs: Qwen reasoning 11, Haiku reasoning 7, DeepSeek 1 in each condition) counts as a loss; its turns are where the run stopped.
8. **Tokens are OpenRouter's counts.** Input is most of every run because every call sends the whole log so far, so a run's input grows a little faster than its length. Output includes hidden reasoning for every provider. A reply asked to reason out loud is output, not hidden reasoning. Cost is every attempt's reported cost; the fourteen batches sum to $68.02.
9. **Scope:** Stirring only, one setting, rules 7, prompt 5, one list of seeds.

## How it was made

From the run records, which aren't published: each model run's own record, the bots' runs, and The Observer's runs as the game reported them, each replayed in the game's engine. Every finished run replays exactly from its seed and its action log. The turn tables come from that replay: each model run played again in the game's engine, with what the game knew written down at every action. The replay needs the game's source, which isn't published. The logs aren't in this file, so `log_sha1` stands in for them: it's how the post counts the seeds where a model played the very same game in both conditions.
