# References

The literature, data and software behind YARF, and where each is used. The help pages cite the same works under "References". The literature on methods that YARF does *not* have
yet is in [ROADMAP.md](ROADMAP.md#references). To cite YARF itself, see `citation("YARF")` in R or [CITATION.cff](CITATION.cff).

## Random forests, bagging and trees

- Breiman, L. (1996). Bagging predictors. *Machine Learning* 24(2), 123-140. [doi:10.1007/BF00058655](https://doi.org/10.1007/BF00058655)
  — `YARFBAG()`
- Breiman, L. (2001). Random forests. *Machine Learning* 45(1), 5-32. [doi:10.1023/A:1010933404324](https://doi.org/10.1023/A:1010933404324)
  — `YARF()`, `predict()`, out-of-bag results
- Breiman, L., Friedman, J. H., Olshen, R. A. and Stone, C. J. (1984). *Classification and Regression Trees*. Wadsworth.
  [doi:10.1201/9781315139470](https://doi.org/10.1201/9781315139470) (of the reprint)
  — the split criteria, `YARFCART()`, `prune_YARF_model()`

## Bias of regressions

- Chen, L., Withana Gamage, P. and Ryan, J. (2022). Debias random forest regression predictors. *Journal of Statistical Research* 56(2), 115-131.
  [doi:10.3329/jsr.v56i2.67466](https://doi.org/10.3329/jsr.v56i2.67466)
  — `YARF_calibrate(method = "line")`, compared with other corrections
- Zhang, G. and Lu, Y. (2012). Bias-corrected random forests in regression. *Journal of Applied Statistics* 39(1), 151-160.
  [doi:10.1080/02664763.2011.578621](https://doi.org/10.1080/02664763.2011.578621)
  — other corrections, by smooth curves and second forests

## Boosting

- Ghosal, I. and Hooker, G. (2020). Boosting random forests to reduce bias; one-step boosted forest and its variance estimate. *Journal of Computational and Graphical Statistics* 30(2), 493-502.
  [doi:10.1080/10618600.2020.1820345](https://doi.org/10.1080/10618600.2020.1820345), [arXiv:1803.08000](https://arxiv.org/abs/1803.08000)
  — `YARF_boost_once()`

## Rare classes

- Menon, A. K., Jayasumana, S., Rawat, A. S., Jain, H., Veit, A. and Kumar, S. (2021). Long-tail learning via logit adjustment. *ICLR*.
  [arXiv:2007.07314](https://arxiv.org/abs/2007.07314)
  — `YARF_threshold()` for more than two classes
- O'Brien, R. and Ishwaran, H. (2019). A random forests quantile classifier for class imbalanced data. *Pattern Recognition* 90, 232-249.
  [doi:10.1016/j.patcog.2019.01.036](https://doi.org/10.1016/j.patcog.2019.01.036)
  — `YARF_threshold()`

## Clusters

- Hajjem, A. (2010). Mixed effects trees and forests for clustered data. Thesis, HEC Montréal. [biblos.hec.ca](http://biblos.hec.ca/biblio/theses/003002.PDF)
  — its chapter 3 is the paper below: the formulas of `YARF_mixed()`
- Hajjem, A., Bellavance, F. and Larocque, D. (2014). Mixed-effects random forest for clustered data. *Journal of Statistical Computation and Simulation* 84, 1313-1328.
  [doi:10.1080/00949655.2012.741599](https://doi.org/10.1080/00949655.2012.741599)
  — `YARF_mixed()`

## Time series

- Goehry, B. (2020). Random forests for time-dependent processes. *ESAIM: Probability and Statistics* 24, 801-826. [doi:10.1051/ps/2020015](https://doi.org/10.1051/ps/2020015)
  — the theory for samples of time series, which is cited but was not accessible for YARF
- Goehry, B., Yan, H., Goude, Y., Massart, P. and Poggi, J.-M. (2023). Random forests for time series. *REVSTAT-Statistical Journal* 21(2), 283-302.
  [Preprint of the journal](https://www.ine.pt/revstat/pdf/Randomforestsfortimeseries.pdf)
  — `clusters` made of blocks with an `oob_gap` in `YARF()`, and why there is no argument for samples of blocks (section 2.1)

## Updates

- Alsabti, K., Ranka, S. and Singh, V. (1998). CLOUDS: a decision tree classifier for large datasets. *Proceedings of the 4th International Conference on Knowledge Discovery and Data Mining*, 2-8.
  — looking only at the blocks of splits that could have the best one, in `yarf_builder.cpp`
- Brophy, J. and Lowd, D. (2020). DART: data addition and removal trees. Preprint. [arXiv:2009.05567v1](https://arxiv.org/abs/2009.05567v1)
  — random forests with exact insertion and deletion, as in `YARF_update()`
- Gehrke, J., Ganti, V., Ramakrishnan, R. and Loh, W.-Y. (1999). BOAT: optimistic decision tree construction. *Proceedings of the 1999 ACM SIGMOD International Conference on Management of Data*, 169-180.
  [doi:10.1145/304182.304197](https://doi.org/10.1145/304182.304197)
  — growing only what has changed, and bounds for blocks of splits from their corners: `YARF_update()`, in `yarf_forest.h` and `yarf_builder.cpp`
- Jin, R. and Agrawal, G. (2003). Efficient decision tree construction on streaming data. *Proceedings of the 9th ACM SIGKDD International Conference on Knowledge Discovery and Data Mining*, 571-576.
  [doi:10.1145/956750.956821](https://doi.org/10.1145/956750.956821)
  — looking only at such blocks, as in Alsabti, Ranka and Singh (1998)
- Utgoff, P. E. (1994). An improved algorithm for incremental induction of decision trees. *Machine Learning Proceedings 1994*, 318-325.
  [doi:10.1016/B978-1-55860-335-6.50046-5](https://doi.org/10.1016/B978-1-55860-335-6.50046-5)
  — moving a cut by moving the observations, in `yarf_builder.cpp`
- Wang, S., Shen, Z., Qiao, X., Zhang, T. and Zhang, M. (2025). DynFrs: an efficient framework for machine unlearning in random forest. *ICLR*.
  [arXiv:2410.01588](https://arxiv.org/abs/2410.01588)
  — exact insertion and deletion in forests of extremely randomized trees, as `YARF_update()` does it for the usual ones

## Counts

- Mathlouthi, W., Larocque, D. and Fredette, M. (2019). Random forests for homogeneous and non-homogeneous Poisson processes with excess zeros. *Statistical Methods in Medical Research* 29(8), 2217-2237.
  [doi:10.1177/0962280219888741](https://doi.org/10.1177/0962280219888741)
  — `YARF_counts()`, from the working paper [G-2015-77](https://www.gerad.ca/papers/G-2015-77.pdf)

## Outliers without a response

- Liu, F. T., Ting, K. M. and Zhou, Z.-H. (2008). Isolation forest. *Eighth IEEE International Conference on Data Mining*, 413-422.
  [doi:10.1109/ICDM.2008.17](https://doi.org/10.1109/ICDM.2008.17)
  — `YARF_isolation()`
- Quinlan, J. R. (1993). *C4.5: Programs for machine learning*. Morgan Kaufmann.
  — an observation with a missing value goes on on both sides of a split, in `YARF_isolation()`

## Missing values

- Kapelner, A. and Bleich, J. (2015). Prediction with missing data via Bayesian additive regression trees. *Canadian Journal of Statistics* 43(2), 224-239.
  [doi:10.1002/cjs.11248](https://doi.org/10.1002/cjs.11248)
  — missingness incorporated in attributes: `use_missing_data`
- Twala, B. E. T. H., Jones, M. C. and Hand, D. J. (2008). Good methods for coping with missing data in decision trees. *Pattern Recognition Letters* 29(7), 950-956.
  [doi:10.1016/j.patrec.2008.01.010](https://doi.org/10.1016/j.patrec.2008.01.010)
  — the same

## The number of trees

- Lopes, M. E. (2019). Estimating the algorithmic variance of randomized ensembles via the bootstrap. *The Annals of Statistics* 47(2), 1088-1112.
  [doi:10.1214/18-AOS1707](https://doi.org/10.1214/18-AOS1707)
  — `fit_until_convergence`, `YARF_progress()`, `YARF_convergence()`, `YARF_tune()`

## Tuning

- Bergstra, J. and Bengio, Y. (2012). Random search for hyper-parameter optimization. *Journal of Machine Learning Research* 13(10), 281-305.
  [jmlr.org](https://jmlr.org/papers/v13/bergstra12a.html)
  — `num_combinations` of `YARF_tune()`: random combinations instead of a grid
- Jamieson, K. and Talwalkar, A. (2016). Non-stochastic best arm identification and hyperparameter optimization. *Proceedings of the 19th International Conference on Artificial Intelligence
  and Statistics*, PMLR 51, 240-248. [proceedings.mlr.press](https://proceedings.mlr.press/v51/jamieson16.html)
  — the race of `YARF_tune()`: successive halving
- Kaźmierczak, S. and Mańdziuk, J. (2024). Bootstrap sampling rate greater than 1.0 may improve random forest performance. Preprint.
  [arXiv:2410.04297](https://arxiv.org/abs/2410.04297)
  — `"sample_fraction"` of `YARF_tune()`: values above 1
- Martínez-Muñoz, G. and Suárez, A. (2010). Out-of-bag estimation of the optimal sample size in bagging. *Pattern Recognition* 43(1), 143-152.
  [doi:10.1016/j.patcog.2009.05.010](https://doi.org/10.1016/j.patcog.2009.05.010)
  — `"sample_fraction"` of `YARF_tune()`
- Probst, P., Wright, M. N. and Boulesteix, A.-L. (2019). Hyperparameters and tuning strategies for random forest. *WIREs Data Mining and Knowledge Discovery* 9(3), e1301.
  [doi:10.1002/widm.1301](https://doi.org/10.1002/widm.1301)
  — `YARF_tune()`: what to tune, and out-of-bag errors for it
- Zhou, S. and Mentch, L. (2023). Trees, forests, chickens, and eggs: when and why to prune trees in a random forest. *Statistical Analysis and Data Mining* 16(1), 45-64.
  [doi:10.1002/sam.11594](https://doi.org/10.1002/sam.11594)
  — `"max_leaves"` of `YARF_tune()`

## Custom functions

- Athey, S., Tibshirani, J. and Wager, S. (2019). Generalized random forests. *The Annals of Statistics* 47(2), 1148-1178.
  [doi:10.1214/18-AOS1709](https://doi.org/10.1214/18-AOS1709)
  — forest weights: `query.weights()` in an `aggregation_script`; how `honest = TRUE` divides the samples (algorithm 1)
- Friedman, J. H. (2001). Greedy function approximation: a gradient boosting machine. *The Annals of Statistics* 29(5), 1189-1232.
  [doi:10.1214/aos/1013203451](https://doi.org/10.1214/aos/1013203451)
  — the example of boosting with `prepare_tree_script`
- Gnecco, N., Terefe, E. M. and Engelke, S. (2024). Extremal random forests. *Journal of the American Statistical Association* 119(548), 3059-3072.
  [doi:10.1080/01621459.2023.2300522](https://doi.org/10.1080/01621459.2023.2300522), [arXiv:2201.12865](https://arxiv.org/abs/2201.12865)
  — `predict(type = "extreme")` (algorithm 1 with the penalty of equation 3.9)
- Meinshausen, N. (2006). Quantile regression forests. *Journal of Machine Learning Research* 7(35), 983-999.
  [jmlr.org](https://www.jmlr.org/papers/v7/meinshausen06a.html)
  — `predict(type = "quantiles")`, and the example of quantiles with an `aggregation_script`
- Wager, S. and Athey, S. (2018). Estimation and inference of heterogeneous treatment effects using random forests. *Journal of the American Statistical Association* 113(523), 1228-1242.
  [doi:10.1080/01621459.2017.1319839](https://doi.org/10.1080/01621459.2017.1319839)
  — honest trees, with `honest = TRUE` (procedure 1) or `other_indices`, and standard errors for samples without replacement

## Effects of treatments

- Chernozhukov, V., Demirer, M., Duflo, E. and Fernández-Val, I. (2017). Fisher-Schultz lecture: generic machine learning inference on heterogenous treatment effects in randomized experiments, with an application to immunization in India. [arXiv:1712.04802](https://arxiv.org/abs/1712.04802)
  — the best linear predictor of the effects, in the test of `YARF_heterogeneity()`
- Luedtke, A. R. and van der Laan, M. J. (2016). Statistical inference for the mean outcome under a possibly non-unique optimal treatment strategy. *The Annals of Statistics* 44(2), 713-742.
  [doi:10.1214/15-AOS1384](https://doi.org/10.1214/15-AOS1384)
  — adding up tests whose forests have only seen the data before them: `YARF_heterogeneity()`
- MacKinnon, J. G. and White, H. (1985). Some heteroskedasticity-consistent covariance matrix estimators with improved finite sample properties. *Journal of Econometrics* 29(3), 305-325.
  [doi:10.1016/0304-4076(85)90158-7](https://doi.org/10.1016/0304-4076(85)90158-7)
  — the standard errors HC3 of its regressions
- Nie, X. and Wager, S. (2021). Quasi-oracle estimation of heterogeneous treatment effects. *Biometrika* 108(2), 299-319. [doi:10.1093/biomet/asaa076](https://doi.org/10.1093/biomet/asaa076)
  — the R-learner: what the forest of `YARF_causal()` minimizes. The rest is from Athey, Tibshirani and Wager (2019), section 6, above
- Robins, J. M., Rotnitzky, A. and Zhao, L. P. (1994). Estimation of regression coefficients when some regressors are not always observed. *Journal of the American Statistical Association* 89(427), 846-866.
  [doi:10.1080/01621459.1994.10476818](https://doi.org/10.1080/01621459.1994.10476818)
  — the scores of `YARF_average_effect()`
- Semenova, V. and Chernozhukov, V. (2021). Debiased machine learning of conditional average treatment effects and other causal functions. *The Econometrics Journal* 24(2), 264-289.
  [doi:10.1093/ectj/utaa027](https://doi.org/10.1093/ectj/utaa027)
  — the linear description in `YARF_heterogeneity()`
- Wager, S. (2024). Sequential validation of treatment heterogeneity. [arXiv:2405.05534](https://arxiv.org/abs/2405.05534)
  — the test of `YARF_heterogeneity()`

## Standard errors of predictions

- Efron, B. (1992). Jackknife-after-bootstrap standard errors and influence functions. *Journal of the Royal Statistical Society: Series B* 54(1), 83-111.
  [doi:10.1111/j.2517-6161.1992.tb01866.x](https://doi.org/10.1111/j.2517-6161.1992.tb01866.x)
  — `predict(se = TRUE, se_method = "jack")`
- Efron, B. (2014). Estimation and accuracy after model selection. *Journal of the American Statistical Association* 109(507), 991-1007.
  [doi:10.1080/01621459.2013.823775](https://doi.org/10.1080/01621459.2013.823775)
  — the infinitesimal jackknife for bagged predictions: `predict(se = TRUE)`
- Efron, B. (2016). Empirical Bayes deconvolution estimates. *Biometrika* 103(1), 1-20. [doi:10.1093/biomet/asv068](https://doi.org/10.1093/biomet/asv068)
  — `predict(se = TRUE, se_calibrate = TRUE)`
- Wager, S., Hastie, T. and Efron, B. (2014). Confidence intervals for random forests: the jackknife and the infinitesimal jackknife. *Journal of Machine Learning Research* 15, 1625-1651.
  [arXiv:1311.4555](https://arxiv.org/abs/1311.4555)
  — both methods, and their corrections for a finite number of trees

## Prediction intervals and sets of classes

- Gupta, C., Kuchibhotla, A. K. and Ramdas, A. (2022). Nested conformal prediction and quantile out-of-bag ensemble methods. *Pattern Recognition* 127, 108496.
  [doi:10.1016/j.patcog.2021.108496](https://doi.org/10.1016/j.patcog.2021.108496)
  — sets of classes from the same comparisons as the intervals: `predict(interval = "conformal")`
- Kim, B., Xu, C. and Barber, R. F. (2020). Predictive inference is free with the jackknife+-after-bootstrap. *Advances in Neural Information Processing Systems* 33. [arXiv:2002.09025](https://arxiv.org/abs/2002.09025)
  — `predict(interval = "conformal")`
- Lee, Y., Barber, R. F. and Willett, R. (2025). Distribution-free inference with hierarchical data. [arXiv:2306.06342](https://arxiv.org/abs/2306.06342)
  — the same with `clusters`
- Lu, B. and Hardin, J. (2021). A unified framework for random forest prediction error estimation. *Journal of Machine Learning Research* 22(8), 1-41.
  [arXiv:1912.07435](https://arxiv.org/abs/1912.07435)
  — `predict(interval = "local")` and `predict(type = "local_error")` (section 4)
- Romano, Y., Sesia, M. and Candès, E. J. (2020). Classification with valid and adaptive coverage. *Advances in Neural Information Processing Systems* 33. [arXiv:2006.02544](https://arxiv.org/abs/2006.02544)
  — the score of a class in the sets, without its random part
- Wang, Y., Wu, H. and Nettleton, D. (2023). Stability of random forests and coverage of random-forest prediction intervals. *Advances in Neural Information Processing Systems* 36.
  [arXiv:2310.18814](https://arxiv.org/abs/2310.18814)
  — when intervals from the absolute out-of-bag errors have the right coverage, with weaker assumptions than Zhang et al.
- Zhang, H., Zimmerman, J., Nettleton, D. and Nordman, D. J. (2020). Random forest prediction intervals. *The American Statistician* 74(4), 392-406.
  [doi:10.1080/00031305.2019.1585288](https://doi.org/10.1080/00031305.2019.1585288)
  — `predict(interval = "oob")`

## Linear parts

- Friedberg, R., Tibshirani, J., Athey, S. and Wager, S. (2020). Local linear forests. *Journal of Computational and Graphical Statistics* 30(2), 503-517.
  [doi:10.1080/10618600.2020.1831930](https://doi.org/10.1080/10618600.2020.1831930), [arXiv:1807.11408](https://arxiv.org/abs/1807.11408)
  — `YARF_local_linear()`, without the splits on the residuals of regressions
- Zhang, H., Nettleton, D. and Zhu, Z. (2017). Regression-enhanced random forests. *JSM Proceedings*, Section on Statistical Learning and Data Science.
  [arXiv:1904.10416](https://arxiv.org/abs/1904.10416)
  — `YARF_offset()`, with a ridge regression instead of the lasso

## Ordered classes

- Cohen, J. (1968). Weighted kappa: nominal scale agreement with provision for scaled disagreement or partial credit. *Psychological Bulletin* 70(4), 213-220. [doi:10.1037/h0026256](https://doi.org/10.1037/h0026256)
  — a measure that `YARF_ordinal()` can choose cuts for
- Dinkelbach, W. (1967). On nonlinear fractional programming. *Management Science* 13(7), 492-498. [doi:10.1287/mnsc.13.7.492](https://doi.org/10.1287/mnsc.13.7.492)
  — how the cuts with the best kappa are found exactly
- Epstein, E. S. (1969). A scoring system for probability forecasts of ranked categories. *Journal of Applied Meteorology* 8(6), 985-987.
  [doi:10.1175/1520-0450(1969)008<0985:ASSFPF>2.0.CO;2](https://doi.org/10.1175/1520-0450%281969%29008%3C0985%3AASSFPF%3E2.0.CO%3B2)
  — the ranked probability score
- Hornung, R. (2020). Ordinal forests. *Journal of Classification* 37, 4-17. [doi:10.1007/s00357-018-9302-x](https://doi.org/10.1007/s00357-018-9302-x)
  — the forest for scores of the classes, and the mean of Youden's indices: `YARF_ordinal()`. Its search for scores was tried, after the [technical report](https://epub.ub.uni-muenchen.de/41183) of 2017, and left out
- Janitza, S., Tutz, G. and Boulesteix, A.-L. (2016). Random forest for ordinal responses: prediction and variable selection. *Computational Statistics & Data Analysis* 96, 57-73.
  [doi:10.1016/j.csda.2015.10.005](https://doi.org/10.1016/j.csda.2015.10.005)
  — regression trees for the scores 1, 2, 3, ..., and the measures

## Importance, tests, proximity and ROC curves

- Agarwal, A., Kenney, A. M., Tan, Y. S., Tang, T. M. and Yu, B. (2023). Integrating random forests and generalized linear models for improved accuracy and interpretability. [arXiv:2307.01932](https://arxiv.org/abs/2307.01932)
  — `YARF_importance(type = "mdi_plus")`
- Basu, S., Kumbier, K., Brown, J. B. and Yu, B. (2018). Iterative random forests to discover predictive and stable high-order interactions. *Proceedings of the National Academy of Sciences* 115(8), 1943-1948.
  [doi:10.1073/pnas.1711236115](https://doi.org/10.1073/pnas.1711236115)
  — `YARF_interactions()`
- Bénard, C., Biau, G., Da Veiga, S. and Scornet, E. (2021). Interpretable random forests via rule extraction. *Proceedings of the 24th International Conference on Artificial Intelligence and Statistics*, PMLR 130, 937-945.
  [arXiv:2004.14841](https://arxiv.org/abs/2004.14841)
  — `YARF_rules()`
- Bénard, C., Da Veiga, S. and Scornet, E. (2022). Mean decrease accuracy for random forests: inconsistency, and a practical solution via the Sobol-MDA. *Biometrika* 109(4), 881-900.
  [doi:10.1093/biomet/asac017](https://doi.org/10.1093/biomet/asac017)
  — `YARF_importance(type = "sobol")`
- Coleman, T., Peng, W. and Mentch, L. (2019). Scalable and efficient hypothesis testing with random forests. [arXiv:1904.07830](https://arxiv.org/abs/1904.07830)
  — `cov_importance_test(method = "exchange")`
- Fawcett, T. (2006). An introduction to ROC analysis. *Pattern Recognition Letters* 27(8), 861-874.
  [doi:10.1016/j.patrec.2005.10.010](https://doi.org/10.1016/j.patrec.2005.10.010)
  — `YARFROC()`, `calcAUC()`
- Janitza, S., Celik, E. and Boulesteix, A.-L. (2016). A computationally fast variable importance test for random forests for high-dimensional data. *Advances in Data Analysis and Classification* 12, 885-915.
  [doi:10.1007/s11634-016-0276-4](https://doi.org/10.1007/s11634-016-0276-4)
  — `cov_importance_test(method = "negative")`
- Kapelner, A. and Bleich, J. (2016). bartMachine: Machine learning with Bayesian additive regression trees. *Journal of Statistical Software* 70(4), 1-40.
  [doi:10.18637/jss.v070.i04](https://doi.org/10.18637/jss.v070.i04)
  — `cov_importance_test()`, `model_fit_test()`, `first_order_interaction_investigator()`
- Kursa, M. B. and Rudnicki, W. R. (2010). Feature selection with the Boruta package. *Journal of Statistical Software* 36(11), 1-13.
  [doi:10.18637/jss.v036.i11](https://doi.org/10.18637/jss.v036.i11)
  — `YARF_select()`
- Li, X., Wang, Y., Basu, S., Kumbier, K. and Yu, B. (2019). A debiased MDI feature importance measure for random forests. *Advances in Neural Information Processing Systems* 32.
  [arXiv:1906.10845](https://arxiv.org/abs/1906.10845)
  — `YARF_importance(type = "impurity_oob")`
- Liang, Z., Rewolinski, Z. T., Agarwal, A., Tang, T. M. and Yu, B. (2026). Local MDI+: local feature importances for tree-based models. *Transactions on Machine Learning Research*. [arXiv:2506.08928](https://arxiv.org/abs/2506.08928)
  — `predict(type = "mdi_plus")`
- Phipson, B. and Smyth, G. K. (2010). Permutation P-values should never be zero: calculating exact P-values when permutations are randomly drawn.
  *Statistical Applications in Genetics and Molecular Biology* 9(1), Article 39. [doi:10.2202/1544-6115.1585](https://doi.org/10.2202/1544-6115.1585)
  — the p-value of `cov_importance_test()`
- Shah, R. D. and Meinshausen, N. (2014). Random intersection trees. *Journal of Machine Learning Research* 15, 629-654. [jmlr.org](https://jmlr.org/papers/v15/shah14a.html)
  — `YARF_interactions()`
- Shi, T. and Horvath, S. (2006). Unsupervised learning with random forest predictors. *Journal of Computational and Graphical Statistics* 15(1), 118-138.
  [doi:10.1198/106186006X94072](https://doi.org/10.1198/106186006X94072)
  — `compute_raw_proximity_info()`, `tree_average_proximity_info()`
- Strobl, C., Boulesteix, A.-L., Kneib, T., Augustin, T. and Zeileis, A. (2008). Conditional variable importance for random forests. *BMC Bioinformatics* 9, 307.
  [doi:10.1186/1471-2105-9-307](https://doi.org/10.1186/1471-2105-9-307)
  — `YARF_importance(type = "conditional")`
- Strobl, C., Boulesteix, A.-L., Zeileis, A. and Hothorn, T. (2007). Bias in random forest variable importance measures: illustrations, sources and a solution. *BMC Bioinformatics* 8, 25.
  [doi:10.1186/1471-2105-8-25](https://doi.org/10.1186/1471-2105-8-25)
  — the limits of `query_variable_counts()` and of `YARF_importance(type = "impurity")`

- Golub, G. H. and Van Loan, C. F. (2013). *Matrix computations*, 4th edition. Johns Hopkins University Press.
  — the eigenvalues for `YARF_importance(type = "mdi_plus")` and `predict(type = "mdi_plus")`

## Data in the package

- Cortez, P., Cerdeira, A., Almeida, F., Matos, T. and Reis, J. (2009). Wine Quality. UCI Machine Learning Repository.
  [doi:10.24432/C56S3T](https://doi.org/10.24432/C56S3T) — `wine.red`, `wine.white`
- King, R. Qualitative Structure Activity Relationships. UCI Machine Learning Repository. [doi:10.24432/C5TP54](https://doi.org/10.24432/C5TP54) — `triazine`, whose authors ask for references to:
  - Hirst, J. D., King, R. D. and Sternberg, M. J. E. (1994). Quantitative structure-activity relationships by neural networks and inductive logic programming. II. The inhibition of dihydrofolate
    reductase by triazines. *Journal of Computer-Aided Molecular Design* 8(4), 421-432. [doi:10.1007/BF00125376](https://doi.org/10.1007/BF00125376)
  - King, R. D., Hirst, J. D. and Sternberg, M. J. E. (1995). Comparison of artificial intelligence methods for modeling pharmaceutical QSARs. *Applied Artificial Intelligence* 9(2), 213-233.
    [doi:10.1080/08839519508945474](https://doi.org/10.1080/08839519508945474)
- Schlimmer, J. (1985). Automobile. UCI Machine Learning Repository. [doi:10.24432/C5B01C](https://doi.org/10.24432/C5B01C) — `automobile`

The data sets that are only used for benchmarks have their sources and terms in [benchmarking/Data/README.md](benchmarking/Data/README.md).

## The engine

The comments of the C++ code also cite Breiman (2001), Breiman et al. (1984), Lopes (2019), Phipson and Smyth (2010) and Twala et al. (2008) from above.

- Blackman, D. and Vigna, S. (2021). Scrambled linear pseudorandom number generators. *ACM Transactions on Mathematical Software* 47(4), 1-32.
  [doi:10.1145/3460772](https://doi.org/10.1145/3460772)
  — the random numbers (xoshiro256++), in `YARF.h`
- Durstenfeld, R. (1964). Algorithm 235: Random permutation. *Communications of the ACM* 7(7), 420.
  [doi:10.1145/364520.364540](https://doi.org/10.1145/364520.364540)
  — shuffling, for example to draw the `mtry` features, in `YARF.h`
- Hanley, J. A. and MacGibbon, B. (2006). Creating non-parametric bootstrap samples using Poisson frequencies. *Computer Methods and Programs in Biomedicine* 83(1), 57-62.
  [doi:10.1016/j.cmpb.2006.04.006](https://doi.org/10.1016/j.cmpb.2006.04.006)
  — resampling the trees for `fit_until_convergence`, in `yarf_forest.cpp`
- Lemire, D. (2019). Fast random integer generation in an interval. *ACM Transactions on Modeling and Computer Simulation* 29(1), 1-12.
  [doi:10.1145/3230636](https://doi.org/10.1145/3230636)
  — random integers, in `YARF.h`
- Liaw, A. and Wiener, M. (2002). Classification and regression by randomForest. *R News* 2(3), 18-22.
  — the default settings, in `yarf_options.h`, and the line of `YARF_calibrate()`, in `yarf_line.h` (its `corr.bias = TRUE`)
- NIST (2015). Secure hash standard. FIPS 180-4.
  [doi:10.6028/NIST.FIPS.180-4](https://doi.org/10.6028/NIST.FIPS.180-4)
  — the hash under which compiled custom functions are kept, in `yarf_toolchain.h`
- Steele, G. L., Lea, D. and Flood, C. H. (2014). Fast splittable pseudorandom number generators. *ACM SIGPLAN Notices* 49(10), 453-472.
  [doi:10.1145/2714064.2660195](https://doi.org/10.1145/2714064.2660195)
  — seeding (SplitMix64), in `YARF.h`
- Welford, B. P. (1962). Note on a method for calculating corrected sums of squares and products. *Technometrics* 4(3), 419-420.
  [doi:10.1080/00401706.1962.10490022](https://doi.org/10.1080/00401706.1962.10490022)
  — running variances, in `yarf_forest.cpp`

## Software

- QuickJS-ng, <https://github.com/quickjs-ng/quickjs> — the JavaScript engine for `js()`; its licenses are in [R/inst/COPYRIGHTS](R/inst/COPYRIGHTS)
- Eigen, Rcpp and RcppEigen — linear algebra and the connection of R with C++; ggplot2 — plots. `citation("RcppEigen")` etc. in R give their references
- Catch2, <https://github.com/catchorg/Catch2> — the tests of the engine

The sources for the choice of algorithms in the engine are in [metadata/audits/engine_audit.md](metadata/audits/engine_audit.md#sources).
