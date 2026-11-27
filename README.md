# Feedback loops: a short story in five small models

This was a project aimed at helping me understand how to model feedback loops and looking at some of the models that appear in the papers I am reading for my seminar paper. 

People depend on a resource that renews itself, and the story story is about how they respond and how their responses change when there is a delay in learning.

The models have been built to support my understanding of where my next seminar paper will focus: delayed costs and the limits of cultural learning in commons, and prestige-driven cattle accumulation and rangeland degradation. 

## The summarised story

| Scene | Model | Question |
|---|---|---|
| 1 | Logistic growth of a slow-breeding herd | What does a loop that limits itself look like? |
| 2 | Humans arrive and hunt, with no regard to how the herd reacts | What happens when pressure has no feedback? |
| 3 | A renewable water supply that people read before taking | What does a balancing loop do? |
| 4 | The same supply, read with a delay | How does lag turn a stabilising loop into swings and collapse? |
| 5 | A shared pasture with payoff-biased imitation | Does it matter that people watch each other and not the pasture? |

## Files and outputs

- `story.qmd`: the document. Each scene has its own code and figures.
- `README.md`: this file.

Related scripts:

- `delayed_learning_model.R`: the original delay-sweep model.
- `lake_animation.R`: animated water level against the level people are reading.

Two other models created but not included in the story: the spatial extinction front (humans, hunting, fire, megafauna on a grid) and the rangeland grazing model (cattle, sheep and goats, including the village piosphere map).
The output folder contains all outputs, along with some animations of the model runs.

## How to render

For viewing: You can simply read the story and look at the animations in the output folder

For exploring:

Install the packages:

```r
install.packages(c("tidyverse", "patchwork", "knitr", "rmarkdown"))
```

You also need Quarto (https://quarto.org). Then, from this folder:

```
quarto render story.qmd
```

This produces a single self-contained `story.html`. Rendering runs all the simulations, including the sweeps in scenes 2, 4 and 5, and may take a minute or two. The random seed is set at the top, so results are reproducible if the chunks are run in order.

## Things to know about the models

- Delay is counted in time steps. What a step means (season, year, generation) is set by the other parameters, and a delay is only long or short compared with how fast the loop would otherwise correct itself.
- In the supply model, harvest is a fixed amount per step, not a share of what is left. That makes zero an absorbing state and creates a point of no return. 
- All parameters are chosen to show mechanisms. 

## Sources

- Clark et al. (2026): the observed-payoff and visibility idea used in scene 5.
- Hoag (2018): pastoral-ecology framing referred to in the scene 5 script.
- Schill et al. (2016)
- Andrews et al. (2024)
- Maarleveld & Dabgbégnon, (1999)