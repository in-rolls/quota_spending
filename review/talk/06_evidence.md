# Talk track: What the evidence supports (note Section 6, Tables 5–6, Figures 3–5)

**60 seconds.** We put every study on one scale. Each estimate becomes a partial correlation, r = t / √(t² + df), which needs only the estimate, its standard error, and the number of councils. We take one estimate per study and outcome family and pool them. In every family the pooled effect is close to zero:
- water 0.003 (10 studies)
- roads −0.015 (7)
- schools −0.076 (8)
- sanitation 0.005 (6)
- health 0.083 (6)
- irrigation 0.045 (4)

The studies disagree strongly with each other (I² of 80–93% for water, roads and schools).

**Two new tests of the claims (Section 6).**
- C1, across all goods: r = −0.014 [−0.062, 0.034] (41 estimates, 13 studies).
- C2, outside CD, with consensus coding: 53% of effects have the predicted sign; pooled aligned r = 0.005 [−0.033, 0.043].

**Three takeaways**
1. *No average effect, anywhere.* Every pooled confidence interval includes zero.
2. *Big effects come from small samples.* Every estimate above r ≈ 0.15 comes from a study with fewer than 200 councils. Studies with thousands of councils find effects near zero.
3. *Too many significant results for the sample sizes.* For roads, the pooled effect predicts 0.7 significant estimates; there are 3 (p = 0.02). Water and schools lean the same way (p ≈ 0.06–0.09).

**Questions a sharp audience will ask**
- *"Why partial correlations?"* The outcomes come in counts, shares, logs, indices and logit coefficients, and few studies report SDs. Partial correlations are the standard common metric in economics meta-analysis (Stanley & Doucouliagos 2012). The cost is a less intuitive scale: r = 0.1 means about 1% of variance explained.
- *"Isn't df doing a lot of work?"* Yes. We use the number of independently assigned councils where it is reported, and observations otherwise. Each estimate's df source is in `review/output/meta_provision_inputs.csv`.
- *"What got excluded?"* 17 estimates with no standard error, 3 with no sample size, and the out-of-scope studies (state legislators, a lab game, interaction-only estimates). All are listed with a reason.
- *"Preference gaps?"* They are plotted but not pooled. The shares are of different things (issues raised, top-three rankings, willingness to pay), and the size of the gap depends on the measure.

**Slide sentence.** Pooled, reservation has no detectable effect on any category of public goods, and the large effects come from the smallest studies.
