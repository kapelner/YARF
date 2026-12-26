# The machine code of the engine's hot functions

Written by `scripts/compiled_code_audit.py` (see its description); do not edit. What to do about the candidates, and what was tried, is in `DECISIONS.md` next to this file.

Compiler: g++ (Ubuntu 15.2.0-16ubuntu1) 15.2.0. Fits: `cpp_tests/bench.cpp <case> <repetitions>` for reg5k 6, reg500 3, cls5k 6, miss 6, wide 2, predict 2, hook 2.


## Hot functions

Together they are 90% of the samples of every fit. New or changed since the last report: percentile, locate, sort_on_ranks, TreeBuilder::score, __gnu_cxx::__ops::_Iter_less_iter), __gnu_cxx::__ops::_Iter_less_iter), score_regression_avx2, TreeBuilder::find_split, main, __gnu_cxx::__ops::_Iter_less_iter), TreeBuilder::sort_on, Node::indices, FeatureRanks::compute, hook, score_classification_avx2, TreeBuilder::prepare, std::forward_iterator_tag), std::_Function_handler<>::_M_invoke, __gnu_cxx::__ops::_Iter_less_iter), __gnu_cxx::__normal_iterator<>), ForestModel::flatten, modes_of, TreeBuilder::assign_prediction, commons_mean.

| Function | Largest share | In | Code | Instructions |
|---|---|---|---|---|
| `percentile` | 78% | hook 2 | new | 214 |
| `locate` | 45% | predict 2 | new | 166 |
| `sort_on_ranks` | 19% | wide 2 | new | 160 |
| `TreeBuilder::score` | 18% | cls5k 6 | new | 1105 |
| `__gnu_cxx::__ops::_Iter_less_iter)` | 13% | wide 2 | new | 64 |
| `__gnu_cxx::__ops::_Iter_less_iter)` | 12% | wide 2 | new | 191 |
| `score_regression_avx2` | 11% | miss 6 | new | 110 |
| `TreeBuilder::find_split` | 11% | reg5k 6 | new | 3027 |
| `main` | 10% | cls5k 6 | new | 1380 |
| `__gnu_cxx::__ops::_Iter_less_iter)` | 10% | wide 2 | new | 139 |
| `TreeBuilder::sort_on` | 10% | wide 2 | new | 165 |
| `Node::indices` | 6% | reg5k 6 | new | 231 |
| `FeatureRanks::compute` | 5% | wide 2 | new | 295 |
| `hook` | 4% | hook 2 | new | 314 |
| `score_classification_avx2` | 3% | cls5k 6 | new | 100 |
| `TreeBuilder::prepare` | 3% | cls5k 6 | new | 328 |
| `std::forward_iterator_tag)` | 2% | reg500 3 | new | 221 |
| `std::_Function_handler<>::_M_invoke` | 2% | predict 2 | new | 414 |
| `__gnu_cxx::__ops::_Iter_less_iter)` | 2% | cls5k 6 | new | 139 |
| `__gnu_cxx::__normal_iterator<>)` | 2% | hook 2 | new | 35 |
| `ForestModel::flatten` | 1% | reg5k 6 | new | 439 |
| `0x00000000000ba6d5` | 1% | reg500 3 | not in the engine |  |
| `0x00000000000ba8f9` | 1% | reg5k 6 | not in the engine |  |
| `0x00000000000ba90c` | 1% | miss 6 | not in the engine |  |
| `modes_of` | 1% | cls5k 6 | new | 231 |
| `0x00000000000bc2a8` | 1% | reg500 3 | not in the engine |  |
| `TreeBuilder::assign_prediction` | 1% | reg500 3 | new | 441 |
| `malloc` | 1% | reg5k 6 | not in the engine |  |
| `0x00000000001bc384` | 1% | reg5k 6 | not in the engine |  |
| `0x00000000001bc3b7` | 1% | reg500 3 | not in the engine |  |
| `0x00000000000bb851` | 1% | reg500 3 | not in the engine |  |
| `0x00000000000bc28c` | 1% | reg500 3 | not in the engine |  |
| `commons_mean` | 1% | predict 2 | new | 42 |

## Innermost loops to look at

Only loops with something in them that may cost time. Not every one is a problem: a loop over nodes calls functions, and few records need no vectors.

### TreeBuilder::score (new)

- `yarf_builder.cpp:1372`, 5 instructions: scalar arithmetic on doubles (no vectype for stmt: _278 = *_277;)
- `yarf_builder.cpp:1375`, 5 instructions: scalar arithmetic on doubles (no vectype for stmt: _283 = sums[k_587];)
- `yarf_builder.cpp:1388`, 41 instructions: indirect call, scalar arithmetic on doubles (unsupported control flow in loop.)
- `yarf_builder.cpp:1344`, 48 instructions: indirect call, scalar arithmetic on doubles (unsupported control flow in loop.)
- `yarf_builder.cpp:1340`, 154 instructions: allocates x2, calls std::vector<>::_M_default_append, calls memcpy
- `yarf_builder.cpp:1358`, 15 instructions: scalar arithmetic on doubles (unsupported use in stmt.)
- `yarf_builder.cpp:1364`, 6 instructions: scalar arithmetic on doubles (unsupported use in stmt.)
- `yarf_builder.cpp:1294`, 42 instructions: allocates x2
- `yarf_builder.cpp:1294`, 43 instructions: allocates, calls memcpy
- `yarf_builder.cpp:1442`, 39 instructions: scalar arithmetic on doubles (loop nest containing two or more consecutive inner loops cannot be vectorized; no vectype for stmt: _58 = MEM[)
- `yarf_builder.cpp:1434`, 42 instructions: scalar arithmetic on doubles (loop nest containing two or more consecutive inner loops cannot be vectorized; no vectype for stmt: _58 = MEM[)
- `yarf_builder.cpp:1442`, 92 instructions: calls std::vector<>::_M_default_append, scalar arithmetic on doubles (more than one data ref in stmt: *prephitmp_117 = MEM[(const struct RocPoint &)SR.1624_80 + 40];; no vectype fo)

### __gnu_cxx::__ops::_Iter_less_iter) (new)

- `stl_iterator_base_funcs.h:108`, 18 instructions: calls memmove

### __gnu_cxx::__ops::_Iter_less_iter) (new)

- `stl_heap.h:358`, 10 instructions: calls __gnu_cxx::__ops::_Iter_less_iter)
- `stl_pair.h:958`, 16 instructions: calls __gnu_cxx::__ops::_Iter_less_iter)

### score_regression_avx2 (new)

- `yarf_kernels.cpp:45`, 23 instructions: divides x2
- `yarf_kernels.cpp:51`, 6 instructions: scalar arithmetic on doubles
- `yarf_kernels.cpp:57`, 27 instructions: divides x2, scalar arithmetic on doubles (unsupported control flow in loop.)

### TreeBuilder::find_split (new)

- `yarf_builder.cpp:624`, 34 instructions: indirect call, allocates
- `yarf_builder.cpp:581`, 26 instructions: calls TreeBuilder::score, calls TreeBuilder::sort_on
- `yarf_builder.cpp:581`, 29 instructions: calls TreeBuilder::sort_on
- `stl_tree.h:2588`, 22 instructions: allocates x3, calls std::_Rb_tree<>*)
- `stl_tree.h:2588`, 22 instructions: allocates x3, calls std::_Rb_tree<>*)
- `stl_tree.h:2588`, 22 instructions: allocates x3, calls std::_Rb_tree<>*)
- `yarf_builder.cpp:1246`, 13 instructions: calls std::vector<>
- `yarf_builder.cpp:1249`, 22 instructions: calls std::vector<>
- `yarf_builder.cpp:1253`, 16 instructions: calls std::vector<>
- `yarf_builder.cpp:641`, 17 instructions: calls std::vector<>
- `stl_tree.h:2588`, 22 instructions: allocates x3, calls std::_Rb_tree<>*)
- `stl_tree.h:2588`, 22 instructions: allocates x3, calls std::_Rb_tree<>*)
- `yarf_builder.cpp:98`, 5 instructions: scalar arithmetic on doubles (no vectype for stmt: value_99 = *SR.1297_556;)
- `yarf_builder.cpp:98`, 5 instructions: scalar arithmetic on doubles (no vectype for stmt: value_99 = *SR.1297_556;)
- `yarf_builder.cpp:1081`, 38 instructions: calls TreeBuilder::default_cost x2, divides, scalar arithmetic on doubles (statement can throw an exception: _407 = yarf::{anonymous}::TreeBuilder::default_cost (&D.309145, _406);)
- `yarf_builder.cpp:1246`, 19 instructions: calls std::vector<>
- `yarf_builder.cpp:1249`, 26 instructions: calls std::vector<>
- `yarf_builder.cpp:1253`, 18 instructions: calls std::vector<>
- `yarf_builder.cpp:641`, 23 instructions: calls std::vector<>
- `yarf_builder.cpp:98`, 5 instructions: scalar arithmetic on doubles (no vectype for stmt: value_99 = *SR.1297_556;)
- `yarf_builder.cpp:98`, 5 instructions: scalar arithmetic on doubles (no vectype for stmt: value_99 = *SR.1297_556;)
- `yarf_builder.cpp:1505`, 5 instructions: scalar arithmetic on doubles (no vectype for stmt: _1559 = *_1558;)
- `yarf_builder.cpp:1509`, 5 instructions: scalar arithmetic on doubles (no vectype for stmt: _1586 = *_1585;)
- `yarf_builder.cpp:1516`, 5 instructions: scalar arithmetic on doubles (no vectype for stmt: _1622 = *_1621;)
- `yarf_builder.cpp:1504`, 11 instructions: scalar arithmetic on doubles (no vectype for stmt: _1559 = *_1558;)
- `yarf_builder.cpp:1504`, 7 instructions: scalar arithmetic on doubles (no vectype for stmt: _1586 = *_1585;)
- `yarf_builder.cpp:1504`, 7 instructions: scalar arithmetic on doubles (no vectype for stmt: _1622 = *_1621;)
- `yarf_builder.cpp:1504`, 7 instructions: scalar arithmetic on doubles (no vectype for stmt: _1602 = *_1601;)
- `yarf_builder.cpp:1512`, 5 instructions: scalar arithmetic on doubles (no vectype for stmt: _1602 = *_1601;)
- `yarf_builder.cpp:1460`, 19 instructions: calls std::vector<>
- `yarf_builder.cpp:1463`, 19 instructions: calls std::vector<>
- `yarf_builder.cpp:1246`, 21 instructions: calls std::vector<>
- `yarf_builder.cpp:1249`, 26 instructions: calls std::vector<>
- `yarf_builder.cpp:1253`, 15 instructions: calls std::vector<>
- `yarf_builder.cpp:641`, 17 instructions: calls std::vector<>

### main (new)

- `YARF.h:68`, 43 instructions: scalar arithmetic on doubles (unsupported control flow in loop.; vectorization is not profitable.)
- `YARF.h:68`, 40 instructions: scalar arithmetic on doubles (unsupported control flow in loop.; vectorization is not profitable.)
- `new_allocator.h:151`, 28 instructions: allocates, calls memcpy
- `stl_vector.h:376`, 9 instructions: allocates
- `stl_vector.h:376`, 9 instructions: allocates
- `stl_vector.h:376`, 9 instructions: allocates
- `YARF.h:68`, 19 instructions: scalar arithmetic on doubles (statement can throw an exception: y = yarf::ForestModel::predict (&m, _1346, 40000, 1, &D.298121, 0B); [return)
- `char_traits.h:429`, 33 instructions: calls memcpy

### __gnu_cxx::__ops::_Iter_less_iter) (new)

- `stl_heap.h:360`, 8 instructions: calls __gnu_cxx::__ops::_Iter_less_iter)
- `stl_heap.h:263`, 13 instructions: calls __gnu_cxx::__ops::_Iter_less_iter)

### TreeBuilder::sort_on (new)

- `yarf_builder.cpp:1183`, 29 instructions: calls std::vector<>::_M_default_append

### Node::indices (new)

- `YARF.h:214`, 22 instructions: calls std::forward_iterator_tag)
- `YARF.h:204`, 69 instructions: allocates x2, calls std::vector<> x2
- `stl_vector.h:805`, 25 instructions: calls std::_Vector_base<>::~_Vector_base, calls _Unwind_Resume

### FeatureRanks::compute (new)

- `yarf_builder.cpp:178`, 55 instructions: calls __gnu_cxx::__ops::_Iter_less_iter), scalar arithmetic on doubles (more than one data ref in stmt: *prephitmp_117 = MEM[(const struct RocPoint &)SR.1624_80 + 40];; unsupported c)
- `yarf_builder.cpp:178`, 31 instructions: scalar arithmetic on doubles (more than one data ref in stmt: *prephitmp_117 = MEM[(const struct RocPoint &)SR.1624_80 + 40];; unsupported c)
- `yarf_builder.cpp:181`, 22 instructions: calls std::vector<>
- `stl_vector.h:376`, 15 instructions: allocates x2

### hook (new)

- `BinaryFunctors.h:373`, 7 instructions: scalar arithmetic on doubles (no vectype for stmt: _144 = *_143;; no vectype for stmt: _208 = *_207;)
- `YARF.h:125`, 47 instructions: allocates, calls percentile
- `YARF.h:125`, 46 instructions: allocates, calls percentile
- `YARF.h:125`, 73 instructions: calls percentile, calls Node::indices, scalar arithmetic on doubles (no vectype for stmt: _144 = *_143;; no vectype for stmt: _208 = *_207;; statement can throw an exception: D.34)

### score_classification_avx2 (new)

- `yarf_kernels.cpp:79`, 18 instructions: divides x2
- `yarf_kernels.cpp:85`, 6 instructions: scalar arithmetic on doubles
- `yarf_kernels.cpp:91`, 22 instructions: divides x2, scalar arithmetic on doubles (unsupported control flow in loop.)

### TreeBuilder::prepare (new)

- `yarf_builder.cpp:1216`, 14 instructions: scalar arithmetic on doubles (unsupported control flow in loop.)
- `yarf_builder.cpp:98`, 5 instructions: scalar arithmetic on doubles (no vectype for stmt: value_99 = *SR.1297_556;)
- `yarf_builder.cpp:1225`, 12 instructions: scalar arithmetic on doubles (unsupported control flow in loop.)
- `yarf_builder.cpp:1219`, 58 instructions: calls std::vector<>::_M_default_append x2, calls memset, scalar arithmetic on doubles (no vectype for stmt: *__first_276 = 1.0e+0;; statement can throw an exception: std::vector<double>::_M_default)

### std::_Function_handler<>::_M_invoke (new)

- `yarf_forest.cpp:1007`, 46 instructions: allocates x2, calls memcpy
- `yarf_forest.cpp:1024`, 18 instructions: calls commons_mean
- `yarf_forest.cpp:1020`, 25 instructions: calls modes_of
- `yarf_forest.cpp:1022`, 33 instructions: allocates x2, calls modes_of
- `stl_vector.h:376`, 9 instructions: allocates

### __gnu_cxx::__ops::_Iter_less_iter) (new)

- `stl_heap.h:360`, 8 instructions: calls __gnu_cxx::__ops::_Iter_less_iter)
- `stl_iterator.h:1340`, 13 instructions: calls __gnu_cxx::__ops::_Iter_less_iter)

### ForestModel::flatten (new)

- `yarf_forest.cpp:415`, 125 instructions: allocates x2, calls memcpy
- `yarf_forest.cpp:415`, 157 instructions: allocates x2, calls memcpy, calls std::vector<>
- `yarf_forest.cpp:415`, 210 instructions: allocates x4, calls memcpy x2, calls std::vector<>
- `yarf_forest.cpp:417`, 176 instructions: allocates x4, calls memcpy x2, calls std::vector<>
- `yarf_forest.cpp:417`, 194 instructions: allocates x4, calls memcpy x2, calls std::vector<> x2
- `yarf_forest.cpp:437`, 88 instructions: allocates x4

### modes_of (new)

- `yarf_builder.cpp:71`, 19 instructions: calls std::vector<>

### TreeBuilder::assign_prediction (new)

- `yarf_builder.cpp:109`, 6 instructions: scalar arithmetic on doubles
- `yarf_builder.cpp:98`, 5 instructions: scalar arithmetic on doubles (no vectype for stmt: value_99 = *SR.1297_556;)
- `yarf_builder.cpp:504`, 5 instructions: scalar arithmetic on doubles (no vectype for stmt: y_26 = *SR.3677_287;)

### commons_mean (new)

- `yarf_forest.cpp:59`, 5 instructions: scalar arithmetic on doubles (no vectype for stmt: _4 = *_3;)
- `yarf_forest.cpp:65`, 6 instructions: scalar arithmetic on doubles (no vectype for stmt: _9 = *_8;)

<!-- code: {"_ZL4hookRN4yarf4NodeERdRNSt7__cxx1112basic_stringIcSt11char_traitsIcESaIcEEE": "9950b986a4e0", "_ZN4yarf10percentileEN5Eigen6MatrixIdLin1ELi1ELi0ELin1ELi1EEEd": "d2296c17421e", "_ZN4yarf11ForestModel7flattenEi": "1f2aa2e66d3f", "_ZN4yarf12FeatureRanks7computeERKNS_12TrainingDataE": "189cf0f89f31", "_ZN4yarf12_GLOBAL__N_111TreeBuilder10find_splitERNS_4NodeERNS0_10FoundSplitE": "f90a580e0b6e", "_ZN4yarf12_GLOBAL__N_111TreeBuilder17assign_predictionERNS_4NodeE.constprop.0": "e51aaddeac4b", "_ZN4yarf12_GLOBAL__N_111TreeBuilder5scoreEib": "ebcbd385dbbc", "_ZN4yarf12_GLOBAL__N_111TreeBuilder7prepareERKNS_4NodeE": "be916f69328f", "_ZN4yarf12_GLOBAL__N_111TreeBuilder7sort_onERKNS_4NodeEi": "7dc88772df6f", "_ZN4yarf12_GLOBAL__N_1L13sort_on_ranksERSt6vectorImSaImEES4_i": "677e8f37f989", "_ZN4yarf12_GLOBAL__N_1L21score_regression_avx2EPKmPKdiRKNS_14RegressionSumsEPd": "162b04613135", "_ZN4yarf12_GLOBAL__N_1L25score_classification_avx2EPKmPKdS4_iddPd": "54240ab8e55c", "_ZN4yarf12_GLOBAL__N_1L6locateEPKNS_8FlatNodeEPKdmiPj": "29c1eda50a1b", "_ZN4yarf12commons_meanEPKdi": "e76d03f2dcaf", "_ZN4yarf8modes_ofERKSt6vectorIdSaIdEE": "b533be2f5529", "_ZNK4yarf4Node7indicesEv": "e5cee34afc7a", "_ZNSt17_Function_handlerIFviEZN4yarf11ForestModel12predict_rowsEPKdibiRKSt8functionIFvvEEPiPKSt6vectorISB_IcSaIcEESaISD_EEEUliE_E9_M_invokeERKSt9_Any_dataOi": "83ca3324aef6", "_ZNSt6vectorIiSaIiEE15_M_range_insertIN9__gnu_cxx17__normal_iteratorIPKiS1_EEEEvNS4_IPiS1_EET_SA_St20forward_iterator_tag.isra.0": "aeb887fb15e9", "_ZSt13__upper_boundIN9__gnu_cxx17__normal_iteratorIPKmSt6vectorImSaImEEEEdNS0_5__ops14_Val_comp_iterIZNK4yarf12_GLOBAL__N_111TreeBuilder15num_at_or_belowEidEUldmE_EEET_SF_SF_RKT0_T1_.isra.0": "561ff6d9d6e8", "_ZSt16__insertion_sortIN9__gnu_cxx17__normal_iteratorIPmSt6vectorImSaImEEEENS0_5__ops15_Iter_less_iterEEvT_S9_T0_.isra.0": "fdbb5f93618e", "_ZSt16__introsort_loopIN9__gnu_cxx17__normal_iteratorIPSt4pairIdiESt6vectorIS3_SaIS3_EEEElNS0_5__ops15_Iter_less_iterEEvT_SB_T0_T1_.isra.0": "677c8f286c9d", "_ZSt16__introsort_loopIN9__gnu_cxx17__normal_iteratorIPdSt6vectorIdSaIdEEEElNS0_5__ops15_Iter_less_iterEEvT_S9_T0_T1_.isra.0": "a3a66828af06", "_ZSt16__introsort_loopIN9__gnu_cxx17__normal_iteratorIPmSt6vectorImSaImEEEElNS0_5__ops15_Iter_less_iterEEvT_S9_T0_T1_.isra.0": "e57ed4651a7d", "main": "bf0247833ff4"} -->
