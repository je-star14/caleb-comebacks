# Caleb Williams and comebacks: how far has he beaten the odds?

[![tests](https://github.com/je-star14/caleb-comebacks/actions/workflows/tests.yml/badge.svg)](https://github.com/je-star14/caleb-comebacks/actions/workflows/tests.yml)

**Question:** Does Caleb Williams win games after falling behind, and swing win probability late, more often than other QBs in 2025 and 2026, and how much of that is him?

**Who would use it:** the Bears' coaching and analytics staff and anyone pricing his next contract. The question is whether the comeback record is something to plan around as a QB trait, or a run of results the team should not expect to continue.

**Status:** analysis complete for data through 2026 week 12 (regular season and playoffs). The feature tests run on every push (GitHub Actions).

## Answer first

1. **Caleb has won from losing positions far more often than the model expects.** In 14 games where the Bears' win probability dropped below 20%, he won 6 (43%). The win-probability model expected 18% from those exact spots, and the league rate since 2016 is 16%. The pattern holds at every level: 4 of 12 won from below 10% (model 7%), and 8 of 16 from below 30% (model 28%).
2. **He beat long odds.** A QB who only matched the model in each of those 14 games would win 6 or more about **1 time in 40**. From below 10%, 4 or more wins happens about 1 time in 110. Across every QB two-season stretch since 2016, his record from below 20% is in the top 1%.
3. **Trailing late, he adds more win probability per dropback than any other QB.** In the 4th quarter or overtime when down by one or two scores (1 to 16 points), he ranks **1st of 48** in win probability added per dropback and **3rd** in QB EPA per dropback (sample-size adjusted, see below). He is 1st on win probability added wherever the deficit cap is set: 8, 14, 16 points or no cap at all.
4. **Count every season since 2016, and he is 5th, not 1st.** A full Bayesian model of every late, trailing dropback since 2016 finds that a QB's year-after-year level is most of the signal, so long track records count. On that view Caleb is 5th of 48 behind Mahomes, Nix, Allen and Burrow, with about a 1 in 3 chance (33%) of truly being top 5. The top five's ranges overlap heavily. Point 3 still describes 2025-26 accurately; this is the better guide to his true late-game level.
5. **History says this kind of run rarely continues.** For QBs since 2016, winning more comebacks than expected in one season tells you almost nothing about the next (correlation 0.04). That doesn't make his record less real. It means he has beaten the odds, and a fair projection is closer to the 18% model rate than to 43%.
6. **The whole team made these comebacks, not just Caleb.** From the Bears' lowest point to the final whistle, his own dropbacks produced 32% of the win probability gained, against 41% for a typical comeback QB. The run game (24% v 14%), defensive stops (20% v 14%) and special teams (15% v 12%) did more than usual. The blocked field goal at Las Vegas was mostly special teams. At Philadelphia his dropbacks lost win probability and the run game won it. The two Green Bay games and the New York Giants game were about half or more Caleb.

**Plain-language version:** the Bears under Caleb keep winning games they were expected to lose, and when they are behind late he passes as well as anyone. No QB has kept up this sort of comeback rate from one year to the next, and the defense, run game and kickers have done more of the work than usual. So celebrate it as beating the odds, but don't build next season's plan around it.

![Comeback rates](outputs/comeback_rates.png)

![Beat the odds](outputs/beat_the_odds.png)

### What "adjusted for sample size" means
Some QBs have only 30 to 70 late, trailing dropbacks, and a few big plays can make their average look spectacular. The adjustment pulls each QB's average towards the league average, more strongly the fewer plays he has. It is the same idea as not crowning a hitter after one hot week. Caleb has 183 of these dropbacks, the 5th most of anyone, so his average holds up well, while QBs with small samples are pulled back harder. That is why he is 1st on the adjusted figure but 4th on the raw average (Bo Nix, Matthew Stafford and Brock Purdy are higher raw, on 111, 140 and 73 dropbacks). For Caleb this is good news: his number is one of the most trustworthy in the group, not one that has been propped up.

### Why one or two scores (1 to 16 points)
The first version stopped at 8 points, which left out late drives when the Bears were down two scores. The cap is now 16, so those count. It stops there to keep out garbage time, where a defense protecting a big lead gives up easy yards. Win probability added already shrugs off most of that (a play barely moves the chance of winning when the game is gone), but EPA does not. The ranking barely depends on where the line sits (`outputs/late_deficit_cap_sensitivity.csv`):

| Deficit cap | Dropbacks | WPA rank (adjusted) | EPA rank (adjusted) |
|---|---|---|---|
| 8 points (old) | 116 | 1st of 37 | 4th |
| 14 points | 179 | 1st of 48 | 1st |
| **16 points (main)** | **183** | **1st of 48** | **3rd** |
| No cap | 190 | 1st of 53 | 2nd |

![Late, trailing scatter](outputs/late_scatter.png)

![Who made the comebacks](outputs/comeback_pie.png)

## Data

| Source | Grain | Used for | Notes |
|---|---|---|---|
| nflverse play-by-play (the same nflfastR data NFL Savant republishes as CSVs) | play | `wp`, `vegas_wp`, `home_wp`, `vegas_home_wp`, `wpa`, `qb_epa`, scores, clock, drives | 2016-2026 week 12, regular season and playoffs, 2,940 games. Loaded with `nflreadr::load_pbp()` |

Available: win probability for every snap from the nflfastR model, with and without the pre-game spread. So comeback chances, what the model expects from them and the swing on every play are measured directly. Not available: who was responsible within a play (line, receivers, play call), so "QB dropbacks" credits the whole play to the QB.

**Definitions**

| Feature | Definition | Why |
|---|---|---|
| Comeback chance | A game where the team's spread-adjusted win probability fell below 10%, 20% or 30% at any snap | Rates per chance, so teams that fall behind more often are not credited for it |
| Model expected | Win probability at the first snap below that level. If the model is well calibrated, that is the chance of winning from there | A baseline for each game, not just a league average |
| Beat-the-odds chance | Exact chance of winning at least as many games as he did, if each was won at the model's probability | Says how unlikely the record is in one number |
| Credited QB | Most dropbacks from the lowest point onwards | Credits whoever led the comeback |
| Late chance | Drive starting in Q4/OT, tied or down 1 to 16 | One- or two-score chances to take the lead |
| Late, trailing dropback | QB dropback (passes, sacks, scrambles) in Q4/OT when down 1 to 16 | QB win probability added when behind late, without garbage time |
| Swing source | Each snap's change in team win probability, credited to: QB dropbacks, runs and other offense, defense takeaways, other defense, special teams | Separates the QB from defense, kicking and opponent mistakes |

Spread-adjusted win probability is the main version because it builds team and opponent strength into the baseline. A strong team down 7 is not credited with a "comeback" it was expected to make. Plain win probability gives the same answer for Caleb.

## Approach at a glance

| Question | Method | Why this method | Checks |
|---|---|---|---|
| How often should he have come back? | nflfastR spread-adjusted win probability (an XGBoost model) at the first snap below each level | The spread builds team and opponent strength into each game's baseline | Plain win probability gives the same answer |
| How unlikely is his record? | Exact Poisson-binomial tail: each game an independent trial at its own model probability, computed by convolution | Exact, so no simulation noise | Compared with every QB two-season stretch since 2016 |
| Who is best when trailing late, 2025-26? | Empirical Bayes shrinkage (normal-normal; spread between QBs by method of moments) | Stops a QB with 30 lucky plays topping the table | Raw and shrunk ranks both reported; deficit cap tested at 8, 14, 16 and none |
| Who is best counting every season? | Bayesian hierarchical model in Stan (brms + cmdstanr) with QB, QB-season, team-season and season levels | Uses each QB's whole career, separates him from his team that year, and carries uncertainty into every estimate and rank | Max R-hat 1.012, 4 divergent transitions of 3,000; rank agreement with empirical Bayes 0.77 (Spearman) |
| Does it carry over? | Season-to-season and split-half (odd v even games) correlations | Tests whether a measure is a repeatable skill | Ordinary QB EPA (0.42) as the yardstick |
| Who made each comeback? | Additive decomposition of each snap's change in win probability, ending at the final result | Parts add up exactly to the comeback | Rebuilt because the published `vegas_wpa` summed to the swing only loosely (correlation 0.57) |

## Detail

### Comebacks and late drives (`R/02_comebacks.R`)

| Measure, 2025-26 | Caleb | Model expected | League | Adjusted | Rank |
|---|---|---|---|---|---|
| Won after falling below 10% | 4 of 12 (33%) | 7% | 6% | 8.6% | 1st of 40 |
| Won after falling below 20% | 6 of 14 (43%) | 18% | 16% | 18.2% | 2nd of 44 |
| Won after falling below 30% | 8 of 16 (50%) | 28% | 25% | 26.7% | 3rd of 44 |
| Games won with a late game-winning drive, per game with a late chance | 9 of 16 (56%) | | 26% | 38% | 4th of 41 |
| Go-ahead drives per late chance | 10 of 38 (26%) | | 17% | 21% | 7th of 56 |

Ranked QBs need 5+ chances in 2025-26. The adjusted comeback rates sit close to the league average for everyone because comeback wins are mostly luck: 14 games tell you only a little about a QB, so the adjustment trusts the league rate more than the small sample. Even so, Caleb ranks near the top.

| Late, trailing dropbacks (183, down 1 to 16) | Caleb raw | League | Adjusted rank | Raw rank |
|---|---|---|---|---|
| Win probability added per dropback | +1.6 points | +0.1 | 1st of 48 | 4th |
| QB EPA per dropback | 0.29 | 0.02 | 3rd of 48 | 6th |

Late, trailing QB EPA is 0.17 higher than his EPA on all dropbacks (8th largest gap of 48).

### Does it carry over? (`R/03_repeatability.R`)
Each QB's measure in one season is compared with the next season, 2016-2026. Ordinary QB EPA is included as a yardstick for a real, lasting skill.

| Measure | Season to next season correlation |
|---|---|
| Comeback wins over expected (below 20%) | 0.04 |
| Comeback wins over expected (below 30%) | 0.07 |
| Late go-ahead drive rate | 0.13 |
| Win probability added per dropback, trailing late | 0.22 |
| QB EPA per dropback, trailing late | 0.21 |
| QB EPA per dropback, all plays (yardstick) | 0.42 |

Comeback wins beyond expectation barely carry over for anyone. Late passing efficiency carries over a little, and mostly because good QBs are good all game: a QB's ordinary EPA predicts his late-game efficiency about as well as his own late-game history does. A split-half version (odd v even games) is in `outputs/repeatability.csv`.

![Repeatability](outputs/repeatability.png)

### Counting every season: full Bayesian model (`R/07_bayes_late.R`, `R/08_bayes_chart.R`)

The 2025-26 ranking above looks at two seasons only. This model uses every late, trailing dropback from 2016 to 2026 (32,709 plays, 209 QBs), so a long track record counts.

- **Model:** win probability added per dropback ~ intercept + QB + QB-season + team-season + season (all as random effects), Gaussian, fitted in Stan through brms with the cmdstanr backend: 4 chains of 1,500 iterations (750 warm-up), brms default priors. The same model is fitted to QB EPA per dropback.
- **What each level means:** the QB level is how good he is year after year across his career; QB-season is a hot or cold season; team-season is his line, receivers and play-calling that year; season is league-wide drift.
- **The ranked number:** each QB's 2025-26 level = intercept + his QB effect + his QB-season effects, with the team-season part taken out, so it is the QB's own contribution. Taking the team part out barely moves Caleb.
- **What it found:** the QB level is by far the largest source of differences between QBs (spread per dropback: QB 0.42 percentage points, QB-season 0.09, team-season 0.10, season 0.11). So the model leans on career records, and QBs with two seasons are estimated more cautiously.
- **Caleb:** 5th of 48 in win probability added per dropback (90% interval on rank 1st to 29th), with a 33% chance of being top 5, against 1st by empirical Bayes. On QB EPA he is 7th (2nd to 31st), 28% chance of top 5.
- **How to read the chart:** the dot is the best estimate, the line is the 90% credible interval (the model is 90% sure his true level is on it). The probability comes from 3,000 posterior draws: in about a third of the plausible rankings, Caleb is top 5.

![Every season counted](outputs/bayes_late_wpa.png)

### Who made each comeback (`R/04_attribution.R`, `R/05_bears_charts.R`)
Eight wins after win probability fell below 30% with Caleb at QB: at LV, at WAS, v NYG, v PIT, at PHI and v GB in 2025, the 2025 wild-card win v GB (from 3%), and at DET in 2026 week 12. One chart per game is in `outputs/bears_comebacks/`.

![Swing by game](outputs/bears_swing_attribution.png)

![Bears comebacks](outputs/bears_comebacks_wp.png)

## Debugging notes

- **Swing did not add up.** The published `vegas_wpa` summed to the actual swing only loosely (correlation 0.57). Fix: credit each snap with the change in the team's own win probability to the next snap, ending at the final result. Now exact.
- **Timeouts were taking credit.** In nflfastR the win-probability move from a snap often shows up only on the following timeout row, so a 15-yard run and a walk-off field goal were credited to "other". Fix: drop rows with no team in possession.
- **Blocked field goal booked as defense.** `special_teams_play` is not set on every kick. Fix: also use `play_type`.
- **Overtime ordering.** `game_seconds_remaining` restarts in OT, so plays are ordered by `play_id`.

## How to run

R 4.6.1. `renv.lock` records the exact version of every package (CRAN, plus `cmdstanr` from the Stan R-universe). The Bayesian scripts also need CmdStan itself (`cmdstanr::install_cmdstan()`; on Windows it needs Rtools). Data is not stored in the repo: `R/fetch_data.R` downloads it from nflverse.

```
Rscript -e "renv::restore()"            # once: installs the exact package versions
Rscript R/run_all.R                      # everything, then the tests
Rscript R/fetch_data.R                   # play-by-play 2016-2026 -> data/raw (skipped by run_all if present)
Rscript R/01_build.R                     # team-games, drives, dropbacks, swing -> data/processed
Rscript R/02_comebacks.R                 # comebacks, late drives, late dropbacks, sample-size adjustment
Rscript R/03_repeatability.R             # does it carry over
Rscript R/04_attribution.R               # win-probability swing by source
Rscript R/05_bears_charts.R              # chart per Bears comeback
Rscript R/06_headline_charts.R           # headline charts, beat-the-odds chances
Rscript R/07_bayes_late.R               # full Bayesian late-trailing QB model (brms + cmdstanr, ~1 hour)
Rscript R/08_bayes_chart.R              # chart: top 15 late QBs with 90% intervals
Rscript -e "testthat::test_dir('tests/testthat')"
```

Feature code is in `R/features.R` (pure functions, 70 tests in `tests/testthat/test-features.R`; 14 more in `test-config.R`). The pipeline takes about 3 minutes after the download. Outputs are in `outputs/`. The CSVs also hold game-level bootstrap intervals for anyone who wants them.

**Settings** live in `config.yml`: seasons, the 2025-26 window, the win-probability thresholds, the bootstrap replicates, the ranking minimums, the Stan settings and the data and output folders. `R/config.R` reads it and every script gets its settings from there. The bootstrap seeds stay in each script, one per analysis. `tests/testthat/test-config.R` checks the file loads and its values make sense.

## Limitations

- **Small samples.** 12 to 16 comeback chances and 183 late, trailing dropbacks. One or two games either way changes the rates a lot, which is exactly why the beat-the-odds chance and the sample-size adjustment are shown.
- **The model is the yardstick.** "Model expected" assumes nflfastR win probability is well calibrated in late, low-probability spots. If it is off there, it is off for every QB, so the comparison still holds.
- **"QB dropbacks" is not pure QB.** It includes the line, receivers and play calls. Caleb's designed runs count as other offense, which slightly understates his share.
- **Team context is only partly removed.** The spread accounts for team and opponent strength before kick-off, not injuries or in-game changes.
- **Playoffs are included** (one Bears comeback). 2026 is a partial season.

## With more time

- An opponent level in the Bayesian model, and a heavier-tailed outcome (Student-t), because win probability added per play has long tails.
- A calibration check of the win-probability model in late, low-probability spots.
- Charting data (FTN) to separate pressure, drops and play calls inside QB dropbacks.

## Licence

Code: MIT (see `LICENSE`). Data: nflverse and the nflfastR win probability model, credited above.
