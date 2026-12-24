# YARF Roadmap

Parts of the forest that are still hard-coded and could be opened up to customization.

| Part | Now | What a hook would allow |
|---|---|---|
| **Leaf prediction** | One number per leaf, regardless of the new `x` | Linear models in leaves, local smoothing |
| **Leaf output** | A single double | Class probabilities, full distributions, survival curves, multiple outcomes |
| **Aggregation** | The script gets the tree predictions and the forest, but not the new `x` | Weighting trees or neighbors by `x`, as in generalized random forests |
| **Honest estimation** | Custom functions can read `other_indices` as `node.tree->other_indices`, but must find out themselves which of them fall into a node | Choosing splits on one sample and estimating leaves on another, which is useful for causal inference |
| **Split shape** | Only `x_j <= value`, with factors turned into dummies | Splits on combinations of features or groups of categories |
| **Accepting a split** | Always takes the lowest cost, if it beats the parent | Minimum gain, significance tests, penalties for new features, random choice among the best few |
| **Missing values** | Tries both directions and a missing/non-missing split. Without missing values in the node, the side is random: `no_missing_data_split_rule = "CONDITIONAL_ON_QUANTILE"` is accepted and documented, but ignored | Your own routing rule, and `CONDITIONAL_ON_QUANTILE` as documented |
| **Observation weights** | Only indirectly, by repeating bootstrap indices | Survey weights, class imbalance, causal weights |
| **Growth order** | Depth-first | Best-first growth with a limit on leaves |
| **When to stop adding trees** | Fixed confidence interval rule on OOB cost | Your own convergence rule |
| **Dependence between trees** | Each tree is built independently | Boosting or adaptive sampling, though this is a much bigger redesign |
