# CARVE-ful What You Draft For
*A cutting metric that predicts YAC*

## Introduction

Jalin Hyatt and Tre Tucker came into the 2023 draft looking like very similar players on paper. They both ran a 4.40 40-yard dash, and both ended up picked in the third round.

However, the 40 doesn't tell teams how well a WR can cut. The tracking data from the Combine route drills tells two different stories. Tucker could cut hard while still running fast, while Hyatt either had to slow down or take his turns softer.

In real games, their difference in cutting made itself known after the catch. Once the ball is in his hands, Tucker gains about as many yards as expected. Hyatt falls short of what's expected by almost a yard and a half per catch. This doesn't make Jalin Hyatt a bad receiver, but he's simply not as strong after the catch.

This report is not meant to be a criticism of the 40-yard dash. Cutting at high speed is just a skill the Combine rarely puts a number on, largely because most receivers skip the agility drills. Nearly all of them run the position drills, though, so I used those drills to build a metric I call **CARVE** (Cuts At Rapid VElocity). I used it to answer the most relevant question I could think of: how does a WR's CARVE score matter on NFL Sundays?

The answer surprised me. CARVE doesn't help receivers get open at all. Instead, its value is evident after the catch is made. A low CARVE is a warning sign for yards after the catch (YAC), and importantly, teams don't pay much for CARVE on draft day.

![Figure 1](figures/fig1_carve_animation.gif)

*Figure 1*

## How CARVE is calculated

The Combine tracking data gives each player's speed and direction 10 times per second. In order to cut hard at high speed, a receiver has to be going fast and changing direction quickly in the same tenth of a second. So for every frame, I multiply the two:

> **CARVE frame value = speed × turn rate** (yd/s × radians/s, which comes out in yd/s²)

Frames under 2 yd/s are thrown out, since a receiver who has almost stopped can turn any way he wants. For each rep, I average the 5 highest frames. On the speed-out in Figure 1, those 5 frames sit at the break of the route for both players. Tucker averaged 7.3 on that rep and Hyatt averaged 6.1.

A gauntlet rep and a post-corner rep don't require the same kind of turn, so each receiver is only compared to other receivers on the same drill, using a z-score within each drill. His drill scores are averaged, and the result is rescaled so 0 is the average receiver and 1 is one standard deviation above. Tucker comes out at +1.18 and Hyatt at −1.81. Of the 106 receivers in the data, a name you may recognize is first, Puka Nacua at +2.92. He was the 177th pick, and across 346 catches he has averaged 1.3 more yards after the catch than expected.

CARVE only looks at how hard the cut is in that moment. It does not measure how much speed a receiver keeps coming out of the cut. Speed × turn rate has also been implemented before. It was mostly used for pass rushers bending the edge while going around a tackle, and hence I'm not claiming the formula. The part that is new is applying it to receivers and also checking it against YAC and whether it is priced into the draft.

Also, agility times can't do this job right now. Only 32 of the 106 receivers ran the 3-cone at the Combine and only 38 ran the short shuttle. Many of the rest ran them at pro days, where nothing is tracked and every venue is a little different.

## Do receivers cut the same way in games?

First, I wanted to check that a Combine drill actually matches what a receiver does in a game. I calculated CARVE again on 42,125 NFL routes, using every frame from the snap until the throw, and averaged it for each receiver.

![Figure 2](figures/fig2_combine_vs_game.png)

*Figure 2*

The two line up (r = 0.26 after adjusting for draft pick and weight, n = 101, p = 0.01). It isn't a super close relationship. However, receivers who cut hard at the Combine also tended to cut hard in their NFL routes. The 40 had no clear link to in-game cutting (r = 0.14, n = 92, p = 0.2). That data makes sense, since the 40 just tests straight-line speed.

## Does cutting harder get a receiver open?

Going into this project, I anticipated that separation from the defender would be the main result. In theory, a sharper break should leave the defender further behind. However, the data does not show this.

Using the NFL's separation number at the moment of the throw, I ran the same kind of model as the YAC model below, with the same controls, on 36,202 routes by 103 receivers. One standard deviation of CARVE changed separation by −0.02 yards (95% CI −0.07 to +0.02, p = 0.28). Even at the top of that range, CARVE adds less than a tenth of a yard of separation. With over 36,000 routes, this isn't a sample size issue. CARVE just doesn't help receivers get open.

My best guess is that separation depends on too many other factors, like the release at the line, the coverage, and how the route is timed with the quarterback's drop. After the catch it's just the receiver and the defender in front of him, so the cut matters more.

## Yards after the catch

YAC on its own is a misleading statistic because a screen with blockers in front is very different from a slant into traffic. The stat I used instead is YAC over expected (YACOE), which is the receiver's actual YAC minus the YAC the NFL's model expected on that catch.

The model is a mixed-effects regression with one row per catch. YACOE is the outcome and CARVE is the main input. It controls for draft pick (log scale, with undrafted receivers set to 260), weight, route, man or zone coverage, down, yards to go, and alignment. A random intercept for each receiver keeps players with hundreds of catches from controlling the result.

Over 4,489 catches by 99 receivers, one standard deviation of CARVE was worth +0.24 YACOE per catch (95% CI 0.09 to 0.39, p = 0.003). For a receiver with 50 catches, that's around 12 extra yards a season per standard deviation. That isn't huge on its own, but Tucker and Hyatt are three standard deviations apart.

![Figure 3](figures/fig3_field.png)

*Figure 3*

When I split the receivers into thirds, most of the difference comes from the bottom group. The lowest-CARVE third averaged −0.33 YACOE per catch. The middle third (+0.14) and top third (+0.02) were about even. So the most useful interpretation of CARVE is the warning at the low end. A high CARVE doesn't seem to add much past the middle, although the groups overlap a lot and I didn't run a formal test on this.

![Figure 4](figures/fig4_after_catch_vs_get_open.png)

*Figure 4*

## Do teams draft for it?

![Figure 5](figures/fig5_draft_value.png)

*Figure 5*

CARVE on its own barely aligns with draft position (r = −0.15, p = 0.12, n = 106). After adjusting for the 40, weight, and the NGS athleticism and college production scores, each standard deviation of CARVE is linked to being picked about 11% earlier (95% CI 0.5% to 21%, p = 0.041, n = 96). For a receiver projected at pick 100, that moves him to about pick 89. As expected, college production has a much bigger effect.

The YAC model above already includes draft pick. That means CARVE predicts YAC even when comparing receivers taken at the same spot, which teams would not see if they were fully pricing it in. Nacua is the most extreme example, with the top CARVE in the data, a 177th pick, and +1.3 YACOE over 346 catches. Ja'Lynn Polk is the counterexample. He has the second-highest CARVE, went 37th, and is at −1.22 on just 15 catches. Also, 12 of the 30 undrafted receivers had an above-average CARVE.

## How a team could use CARVE

![Figure 6](figures/fig6_leaderboard.png)

*Figure 6*

If a team wants a receiver for a YAC role, like a slot receiver or a screen target, a low CARVE is a reason to go back to the tape. However, it isn't a reason to take him off the board. Hyatt's job in the NFL is to be a deep threat, not a screen-catcher.

Also with rookies, coaches figure out who their YAC receivers are after a season of film. CARVE is available after the Combine, before a rookie has played a snap. Thus, a coach can start a high-CARVE rookie on screens, quick slants, and catch-and-run plays right away.

## Limitations

- The middle and high CARVE groups can't be told apart. Most of the information is at the low end.
- On the 89 receivers who had a 40, an NGS score, and a CARVE, there wasn't enough data to say which one predicts YAC best. CARVE's effect barely changed when the other two were added (+0.17 to +0.16), so it isn't just the 40 in disguise.
- Some players don't fit. Polk is the clearest case, though 15 catches is a small sample.
- I also tested a "bend envelope" that measured the sharpest turn at each speed range. It added nothing on top of CARVE, so I dropped it.
- Pro day agility times aren't in the data, so I couldn't compare CARVE to the 3-cone for most of these receivers.
- The game data also includes preseason (about 12% of catches) and playoff games.

## Conclusion

The 40-yard dash tells a team how fast a receiver is in a straight line. My metric, CARVE, tells a team how hard he can turn while running fast. It uses route drills that almost every receiver already runs at the Combine, which is important because most receivers skip the 3-cone and shuttle drills. It surprisingly had no effect on getting open, but it did predict YAC, especially for WRs with a low CARVE, and teams are not paying much for it yet in the draft.

*Code: [carve_notebook.R](carve_notebook.R), also on [Kaggle](https://www.kaggle.com/code/cullenduff/carve-ful-what-you-draft-for).*
