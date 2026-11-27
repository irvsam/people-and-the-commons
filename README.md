# did-we-start-the-fire
Did we start the fire (??)

A simple R project exploring different ways of modeling land use linked to evolutionary theory.

# The format:

Each script is a different exploration. The main goal is to get familiar with the different methods used in the literature, and how I can add my own thinking to this space.


# Extra component, Mini CPR model: delayed cultural learning

## Purpose

Asking one narrow exploratory question:

> What happens when a population updates a conservation norm using an ecological signal that is delayed relative to the resource dynamics?

(This is a pedagogical prototype)

## Model

The state variables are:

- `R_t`: renewable-resource stock, scaled from 0 to 1.
- `p_t`: population-level frequency of the conservation norm, scaled from 0 to 1.

Current extraction is:

`H_t = p_t h_S + (1 - p_t) h_E`

where `h_S` is sustainable harvest and `h_E` is exploitative harvest.

The resource follows logistic regeneration with extraction:

`R_(t+1) = clip[R_t + r R_t(1 - R_t) - H_t]`

Learners update toward conservation when the delayed signal indicates a depleted resource:

`p*_(t) = logistic(10(0.50 - R_(t-delay)))`

`p_(t+1) = (1 - alpha)p_t + alpha p*_t`

The only focal experimental parameter is `delay`. The code sweeps delays from 0 to 30 periods and repeats each condition 100 times with varied initial states and small payoff noise.

## Run

Outputs:

- `example_timeseries.csv`: illustrative trajectories for delays 0, 5, 15, and 30.
- `delay_sweep_results.csv`: all 3,100 repeated simulations.
- `delay_sweep_summary.csv`: mean outcomes by delay.
- `delay_sweep.png`: summary figure.

## Exploratory result from the supplied parameterization

Delays 0–14 maintain a mean resource close to 0.65 with no low-resource periods in the final 200 periods. Around delay 15, the system becomes less stable; by delay 30, the mean resource is about 0.14 and approximately 78% of final periods are below the low-resource threshold of 0.20. These are properties of this toy model and parameterization, not empirical estimates.
