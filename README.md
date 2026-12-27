# CARVE: do hard cuts at the Combine show up on NFL Sundays?

*NFL Big Data Bowl 2027, University Track. By Cullen Duff.*

**CARVE (Cuts At Rapid VElocity)** measures how hard a wide receiver can change direction while running fast. I built it from the NFL's Combine player-tracking data, then tested whether it lines up with what receivers do in real games.

**[Read the full writeup](writeup.md)** | **[See the R code](carve_notebook.R)** | **[Kaggle notebook](https://www.kaggle.com/code/cullenduff/carve-ful-what-you-draft-for)**

![Jalin Hyatt and Tre Tucker running the same Combine route](figures/fig1_carve_animation.gif)

*Jalin Hyatt and Tre Tucker both ran a 4.40 forty, but they cut very differently.*

## What I found

- **CARVE predicts yards after the catch.** One standard deviation more CARVE went with +0.24 yards per catch over expected (95% CI 0.09 to 0.39, p = 0.003; 4,489 catches, 99 receivers).
- **It is most useful as a warning sign.** The lowest third in CARVE averaged 0.33 yards per catch *below* expected. The middle and top thirds looked about the same as each other.
- **It does not help receivers get open.** Across 36,202 routes, I found no clear link to separation (p = 0.28).
- **Teams only slightly draft for it.** After adjusting for the 40, weight, athleticism and college production, one standard deviation went with being picked about 11% earlier (p = 0.041).

![Yards after the catch over expected, by CARVE group](figures/fig3_field.png)

## How it works

1. **Measure each cut.** For every tenth of a second in a Combine route drill, multiply speed by turn rate.
2. **Score each rep.** Average the 5 hardest-cut frames, ignoring any frame under 2 yards per second.
3. **Compare fairly.** Score each receiver only against others on the same drill, then average across drills. 0 is an average receiver, and +1 is one standard deviation above.
4. **Test it on NFL plays.** Use a mixed-effects regression that controls for draft pick, weight, route, coverage, down, distance and alignment, and accounts for each receiver having many catches.

## Limitations

- These are links, not proof that harder cutting *causes* more yards.
- The middle and high CARVE groups can't be told apart.
- The game data includes preseason and playoff games as well as the regular season. About 12% of the catches are from preseason, and I have not re-run the results on the regular season alone.

## Run it yourself

The competition data can't be shared here.

1. Get the CSV files from the [Kaggle competition page](https://www.kaggle.com/competitions/nfl-big-data-bowl-2027/data) and put them in `data/`.
2. Install the R packages:

   ```r
   install.packages(c("tidyverse", "lme4", "lmerTest", "cowplot", "ragg"))
   ```

3. From this folder, run `Rscript carve_notebook.R`. It prints the results and saves the figures in the main folder. The animation also needs [ffmpeg](https://ffmpeg.org/) and is skipped without it.

## Files

| File | What it is |
|---|---|
| `writeup.md` | The full report |
| `carve_notebook.R` | All of the analysis and figure code |
| `figures/` | The final figures |
| `data/` | Where the Kaggle files go (empty here) |

## Contact

Questions or thoughts? Email me at [cmduff07@gmail.com](mailto:cmduff07@gmail.com).
