# The machine code of the engine's hot functions

Written by `scripts/compiled_code_audit.py` (see its description); do not edit. What to do about the candidates, and what was tried, is in `DECISIONS.md` next to this file.

Compiler: g++ (Ubuntu 15.2.0-16ubuntu1) 15.2.0. Fits: `cpp_tests/bench.cpp <case> <repetitions>` for reg5k 6, reg500 3, cls5k 6, miss 6, wide 2, predict 2, hook 2, converge 4.


## Hot functions

Together they are 90% of the samples of every fit. New or changed since the last report: sort_on_ranks, TreeBuilder::score, TreeBuilder::find_split, main, TreeBuilder::sort_on, FeatureRanks::compute, Node::indices, TreeBuilder::prepare, __gnu_cxx::__normal_iterator<>), std::_Function_handler<>::_M_invoke, ForestModel::make_nodes, ForestModel::tree_completed, ForestModel::flatten, ForestModel::drop_nodes, ForestModel::current_oob_cost, build_tree, ForestModel::ForestModel, std::vector<>::~vector, TreeBuilder::carry_out, ForestModel::~ForestModel, std::vector<>::reserve, ForestModel::gap_of_average, TreeBuilder::default_cost. No longer hot: __gnu_cxx::__normal_iterator<>).

| Function | Largest share | In | Code | Instructions |
|---|---|---|---|---|
| `percentile` | 69% | hook 2 | same | 214 |
| `locate` | 41% | predict 2 | same | 166 |
| `sort_on_ranks` | 29% | cls5k 6 | changed | 157 |
| `TreeBuilder::score` | 17% | cls5k 6 | changed | 1016 |
| `TreeBuilder::find_split` | 12% | hook 2 | changed | 3192 |
| `main` | 11% | converge 4 | changed | 1451 |
| `score_regression_avx2` | 11% | wide 2 | same | 110 |
| `__gnu_cxx::__ops::_Iter_less_iter)` | 11% | wide 2 | same | 64 |
| `__gnu_cxx::__ops::_Iter_less_iter)` | 9% | wide 2 | same | 191 |
| `__gnu_cxx::__ops::_Iter_less_iter)` | 9% | wide 2 | same | 139 |
| `TreeBuilder::sort_on` | 9% | wide 2 | changed | 160 |
| `FeatureRanks::compute` | 6% | wide 2 | changed | 332 |
| `hook` | 6% | hook 2 | same | 314 |
| `Node::indices` | 5% | reg5k 6 | changed | 202 |
| `score_classification_avx2` | 4% | cls5k 6 | same | 100 |
| `TreeBuilder::prepare` | 3% | miss 6 | changed | 439 |
| `cfree` | 3% | converge 4 | not in the engine |  |
| `malloc` | 2% | converge 4 | not in the engine |  |
| `__gnu_cxx::__normal_iterator<>)` | 2% | hook 2 | new | 33 |
| `std::_Function_handler<>::_M_invoke` | 2% | predict 2 | changed | 420 |
| `__gnu_cxx::__ops::_Iter_less_iter)` | 2% | cls5k 6 | same | 139 |
| `ForestModel::make_nodes` | 2% | reg500 3 | new | 460 |
| `std::forward_iterator_tag)` | 2% | converge 4 | same | 221 |
| `commons_mean` | 1% | predict 2 | same | 42 |
| `ForestModel::tree_completed` | 1% | converge 4 | new | 1166 |
| `modes_of` | 1% | cls5k 6 | same | 231 |
| `ForestModel::flatten` | 1% | reg500 3 | changed | 346 |
| `ForestModel::drop_nodes` | 1% | reg5k 6 | new | 419 |
| `TreeBuilder::assign_prediction` | 1% | reg500 3 | same | 441 |
| `ForestModel::current_oob_cost` | 1% | converge 4 | new | 235 |
| `new` | 1% | converge 4 | not in the engine |  |
| `delete` | 1% | miss 6 | not in the engine |  |
| `build_tree` | 1% | miss 6 | new | 1136 |
| `0x00000000000ba8f9` | 1% | converge 4 | not in the engine |  |
| `0x00000000000bc28c` | 1% | converge 4 | not in the engine |  |
| `0x00000000001a3385` | 1% | miss 6 | not in the engine |  |
| `0x00000000001a3338` | 0% | miss 6 | not in the engine |  |
| `0x00000000001a3366` | 0% | converge 4 | not in the engine |  |
| `0x00000000000ba90c` | 0% | converge 4 | not in the engine |  |
| `0x00000000000ba6f5` | 0% | reg500 3 | not in the engine |  |
| `0x00000000000bb524` | 0% | reg500 3 | not in the engine |  |
| `ForestModel::ForestModel` | 0% | converge 4 | new | 807 |
| `std::vector<>::~vector` | 0% | converge 4 | new | 108 |
| `TreeBuilder::carry_out` | 0% | reg5k 6 | new | 162 |
| `ForestModel::~ForestModel` | 0% | converge 4 | new | 436 |
| `std::vector<>::reserve` | 0% | reg500 3 | new | 58 |
| `0x00000000000bc2a8` | 0% | reg500 3 | not in the engine |  |
| `ForestModel::gap_of_average` | 0% | converge 4 | new | 53 |
| `TreeBuilder::default_cost` | 0% | converge 4 | new | 425 |
| `0x00000000000b93c3` | 0% | converge 4 | not in the engine |  |
| `0x00000000000ba6d5` | 0% | converge 4 | not in the engine |  |

## Innermost loops to look at

Only loops with something in them that may cost time. Not every one is a problem: a loop over nodes calls functions, and few records need no vectors.

### TreeBuilder::score (changed)

- `yarf_builder.cpp:1451`, 5 instructions: scalar arithmetic on doubles (no vectype for stmt: _240 = *_239;)
- `yarf_builder.cpp:1454`, 5 instructions: scalar arithmetic on doubles (no vectype for stmt: _245 = sums[k_551];)
- `yarf_builder.cpp:1467`, 41 instructions: indirect call, scalar arithmetic on doubles (unsupported control flow in loop.)
- `yarf_builder.cpp:1467`, 47 instructions: indirect call, scalar arithmetic on doubles (unsupported control flow in loop.)
- `yarf_builder.cpp:1417`, 151 instructions: allocates x2, calls std::vector<>::_M_default_append, calls memcpy
- `yarf_builder.cpp:1437`, 15 instructions: scalar arithmetic on doubles (unsupported use in stmt.)
- `yarf_builder.cpp:1443`, 6 instructions: scalar arithmetic on doubles (unsupported use in stmt.)
- `yarf_builder.cpp:1802`, 15 instructions: scalar arithmetic on doubles (no vectype for stmt: _58 = MEM[(struct vector *)tree_15(D) + 64B].D.232868._M_impl.D.232209._M_start;)
- `yarf_builder.cpp:1807`, 78 instructions: calls std::vector<>::_M_default_append, calls std::vector<>, scalar arithmetic on doubles (more than one data ref in stmt: *prephitmp_117 = MEM[(const struct RocPoint &)SR.1629_80 + 40];; no vectype fo)
- `yarf_builder.cpp:1408`, 24 instructions: allocates, calls memcpy

### TreeBuilder::find_split (changed)

- `yarf_builder.cpp:675`, 32 instructions: indirect call, allocates
- `yarf_builder.cpp:630`, 28 instructions: calls TreeBuilder::score, calls TreeBuilder::sort_on
- `yarf_builder.cpp:630`, 33 instructions: calls TreeBuilder::sort_on
- `stl_tree.h:2588`, 22 instructions: allocates x3, calls std::_Rb_tree<>*)
- `stl_tree.h:2588`, 22 instructions: allocates x3, calls std::_Rb_tree<>*)
- `stl_tree.h:2588`, 22 instructions: allocates x3, calls std::_Rb_tree<>*)
- `yarf_builder.cpp:1318`, 14 instructions: calls std::vector<>
- `yarf_builder.cpp:1321`, 21 instructions: calls std::vector<>
- `yarf_builder.cpp:1325`, 14 instructions: calls std::vector<>
- `yarf_builder.cpp:692`, 17 instructions: calls std::vector<>
- `stl_tree.h:2588`, 22 instructions: allocates x3, calls std::_Rb_tree<>*)
- `stl_tree.h:2588`, 22 instructions: allocates x3, calls std::_Rb_tree<>*)
- `yarf_builder.cpp:113`, 5 instructions: scalar arithmetic on doubles (no vectype for stmt: value_99 = *SR.1484_556;)
- `yarf_builder.cpp:113`, 5 instructions: scalar arithmetic on doubles (no vectype for stmt: value_99 = *SR.1484_556;)
- `yarf_builder.cpp:1136`, 43 instructions: calls TreeBuilder::default_cost x2, divides, scalar arithmetic on doubles (no vectype for stmt: _86 = MEM[(struct Node * const &)__first$_M_current_271];; statement can throw an excepti)
- `yarf_builder.cpp:1318`, 18 instructions: calls std::vector<>
- `yarf_builder.cpp:1321`, 25 instructions: calls std::vector<>
- `yarf_builder.cpp:1325`, 16 instructions: calls std::vector<>
- `yarf_builder.cpp:692`, 21 instructions: calls std::vector<>
- `yarf_builder.cpp:113`, 5 instructions: scalar arithmetic on doubles (no vectype for stmt: value_99 = *SR.1484_556;)
- `yarf_builder.cpp:113`, 5 instructions: scalar arithmetic on doubles (no vectype for stmt: value_99 = *SR.1484_556;)
- `yarf_builder.cpp:1318`, 18 instructions: calls std::vector<>
- `yarf_builder.cpp:1870`, 5 instructions: scalar arithmetic on doubles (no vectype for stmt: _1619 = *_1618;)
- `yarf_builder.cpp:1874`, 5 instructions: scalar arithmetic on doubles (no vectype for stmt: _1646 = *_1645;)
- `yarf_builder.cpp:1881`, 5 instructions: scalar arithmetic on doubles (no vectype for stmt: _1682 = *_1681;)
- `yarf_builder.cpp:1869`, 11 instructions: scalar arithmetic on doubles (no vectype for stmt: _1619 = *_1618;)
- `yarf_builder.cpp:1869`, 7 instructions: scalar arithmetic on doubles (no vectype for stmt: _1646 = *_1645;)
- `yarf_builder.cpp:1869`, 7 instructions: scalar arithmetic on doubles (no vectype for stmt: _1682 = *_1681;)
- `yarf_builder.cpp:1869`, 7 instructions: scalar arithmetic on doubles (no vectype for stmt: _1662 = *_1661;)
- `yarf_builder.cpp:1877`, 5 instructions: scalar arithmetic on doubles (no vectype for stmt: _1662 = *_1661;)
- `yarf_builder.cpp:1825`, 20 instructions: calls std::vector<>
- `yarf_builder.cpp:1828`, 20 instructions: calls std::vector<>
- `yarf_builder.cpp:1321`, 24 instructions: calls std::vector<>
- `yarf_builder.cpp:1325`, 15 instructions: calls std::vector<>
- `yarf_builder.cpp:692`, 17 instructions: calls std::vector<>

### main (changed)

- `YARF.h:74`, 43 instructions: scalar arithmetic on doubles (unsupported control flow in loop.; vectorization is not profitable.)
- `YARF.h:74`, 40 instructions: scalar arithmetic on doubles (unsupported control flow in loop.; vectorization is not profitable.)
- `new_allocator.h:151`, 28 instructions: allocates, calls memcpy
- `stl_vector.h:376`, 9 instructions: allocates
- `stl_vector.h:376`, 9 instructions: allocates
- `stl_vector.h:395`, 35 instructions: allocates x2, calls std::vector<>
- `stl_vector.h:376`, 9 instructions: allocates
- `stl_vector.h:376`, 9 instructions: allocates
- `YARF.h:74`, 19 instructions: scalar arithmetic on doubles (statement can throw an exception: y = yarf::ForestModel::predict (&m, _1371, 40000, 1, &D.304212, 0B); [return)
- `char_traits.h:429`, 71 instructions: calls Eigen::internal::throw_std_bad_alloc x3, calls __stack_chk_fail x2, calls memcpy

### score_regression_avx2 (same)

- `yarf_kernels.cpp:48`, 23 instructions: divides x2
- `yarf_kernels.cpp:54`, 6 instructions: scalar arithmetic on doubles
- `yarf_kernels.cpp:60`, 27 instructions: divides x2, scalar arithmetic on doubles (unsupported control flow in loop.)

### __gnu_cxx::__ops::_Iter_less_iter) (same)

- `stl_iterator_base_funcs.h:108`, 18 instructions: calls memmove

### __gnu_cxx::__ops::_Iter_less_iter) (same)

- `stl_heap.h:358`, 10 instructions: calls __gnu_cxx::__ops::_Iter_less_iter)
- `stl_pair.h:958`, 16 instructions: calls __gnu_cxx::__ops::_Iter_less_iter)

### __gnu_cxx::__ops::_Iter_less_iter) (same)

- `stl_heap.h:360`, 8 instructions: calls __gnu_cxx::__ops::_Iter_less_iter)
- `stl_heap.h:263`, 13 instructions: calls __gnu_cxx::__ops::_Iter_less_iter)

### TreeBuilder::sort_on (changed)

- `yarf_builder.cpp:1242`, 26 instructions: calls std::vector<>::_M_default_append

### FeatureRanks::compute (changed)

- `yarf_builder.cpp:192`, 37 instructions: scalar arithmetic on doubles (more than one data ref in stmt: *prephitmp_117 = MEM[(const struct RocPoint &)SR.1629_80 + 40];; unsupported c)
- `yarf_builder.cpp:196`, 30 instructions: calls std::vector<>
- `yarf_builder.cpp:200`, 32 instructions: allocates
- `stl_vector.h:376`, 9 instructions: allocates

### hook (same)

- `BinaryFunctors.h:373`, 7 instructions: scalar arithmetic on doubles (no vectype for stmt: _144 = *_143;; no vectype for stmt: _208 = *_207;)
- `YARF.h:135`, 47 instructions: allocates, calls percentile
- `YARF.h:135`, 46 instructions: allocates, calls percentile
- `YARF.h:135`, 73 instructions: calls percentile, calls Node::indices, scalar arithmetic on doubles (no vectype for stmt: _144 = *_143;; no vectype for stmt: _208 = *_207;; statement can throw an exception: D.34)

### Node::indices (changed)

- `YARF.h:232`, 19 instructions: calls std::forward_iterator_tag)
- `YARF.h:226`, 34 instructions: allocates, calls std::vector<>

### score_classification_avx2 (same)

- `yarf_kernels.cpp:82`, 18 instructions: divides x2
- `yarf_kernels.cpp:88`, 6 instructions: scalar arithmetic on doubles
- `yarf_kernels.cpp:94`, 22 instructions: divides x2, scalar arithmetic on doubles (unsupported control flow in loop.)

### TreeBuilder::prepare (changed)

- `yarf_builder.cpp:1281`, 14 instructions: scalar arithmetic on doubles (unsupported control flow in loop.)
- `yarf_builder.cpp:113`, 5 instructions: scalar arithmetic on doubles (no vectype for stmt: value_99 = *SR.1484_556;)
- `yarf_builder.cpp:1290`, 12 instructions: scalar arithmetic on doubles (unsupported control flow in loop.)
- `yarf_builder.cpp:1300`, 6 instructions: scalar arithmetic on doubles (no vectype for stmt: _48 = *_184;)
- `yarf_builder.cpp:113`, 5 instructions: scalar arithmetic on doubles (no vectype for stmt: value_99 = *SR.1484_556;)

### std::_Function_handler<>::_M_invoke (changed)

- `yarf_forest.cpp:1302`, 56 instructions: allocates x2, calls memcpy
- `yarf_forest.cpp:1319`, 18 instructions: calls commons_mean
- `yarf_forest.cpp:1315`, 25 instructions: calls modes_of
- `yarf_forest.cpp:1317`, 33 instructions: allocates x2, calls modes_of
- `stl_vector.h:376`, 9 instructions: allocates

### __gnu_cxx::__ops::_Iter_less_iter) (same)

- `stl_heap.h:360`, 8 instructions: calls __gnu_cxx::__ops::_Iter_less_iter)
- `stl_iterator.h:1340`, 13 instructions: calls __gnu_cxx::__ops::_Iter_less_iter)

### ForestModel::make_nodes (new)

- `stl_tree.h:2588`, 22 instructions: allocates x3, calls std::_Rb_tree<>*)
- `yarf_forest.cpp:556`, 119 instructions: allocates x2, calls memcpy
- `yarf_forest.cpp:556`, 167 instructions: allocates x4, calls memcpy x2
- `stl_iterator.h:1148`, 22 instructions: calls memmove
- `yarf_forest.cpp:533`, 40 instructions: calls memmove, calls memcpy
- `stl_iterator.h:1142`, 27 instructions: calls memcpy

### commons_mean (same)

- `yarf_forest.cpp:64`, 5 instructions: scalar arithmetic on doubles (no vectype for stmt: _4 = *_3;)
- `yarf_forest.cpp:70`, 6 instructions: scalar arithmetic on doubles (no vectype for stmt: _9 = *_8;)

### ForestModel::tree_completed (new)

- `yarf_forest.cpp:22`, 15 instructions: scalar arithmetic on doubles (unsupported control flow in loop.)
- `yarf_forest.cpp:783`, 7 instructions: scalar arithmetic on doubles (no vectype for stmt: _334 = *_451;)
- `yarf_forest.cpp:780`, 79 instructions: allocates x2, calls ForestModel::add_to_replicates, calls ForestModel::outputs_of, scalar arithmetic on doubles (loop nest containing two or more consecutive inner loops cannot be vectorized; statement can throw an exceptio)
- `yarf_forest.cpp:780`, 194 instructions: allocates x7, calls std::vector<> x2, calls ForestModel::add_to_replicates, calls ForestModel::outputs_of, calls ForestModel::current_oob_cost, indirect call, calls memset, scalar arithmetic on doubles (loop nest containing two or more consecutive inner loops cannot be vectorized; more than one data ref in stmt:)
- `yarf_forest.cpp:717`, 14 instructions: scalar arithmetic on doubles (unsupported control flow in loop.)
- `yarf_forest.cpp:695`, 81 instructions: calls std::vector<>::_M_fill_assign x2, calls pthread_mutex_lock, calls pthread_mutex_unlock, calls std::condition_variable::notify_all, calls ForestModel::update_convergence, calls memset, calls std::vector<>

### modes_of (same)

- `yarf_builder.cpp:86`, 19 instructions: calls std::vector<>

### ForestModel::flatten (changed)

- `yarf_forest.cpp:481`, 102 instructions: allocates x5
- `yarf_forest.cpp:481`, 96 instructions: allocates x5

### ForestModel::drop_nodes (new)

- `yarf_forest.cpp:33`, 64 instructions: allocates, calls std::vector<>::~vector, calls memcpy

### TreeBuilder::assign_prediction (same)

- `yarf_builder.cpp:124`, 6 instructions: scalar arithmetic on doubles
- `yarf_builder.cpp:113`, 5 instructions: scalar arithmetic on doubles (no vectype for stmt: value_99 = *SR.1484_556;)
- `yarf_builder.cpp:548`, 5 instructions: scalar arithmetic on doubles (no vectype for stmt: y_26 = *SR.3958_287;)

### ForestModel::current_oob_cost (new)

- `yarf_forest.cpp:22`, 26 instructions: scalar arithmetic on doubles (could not determine main exit from loop with multiple exits.)
- `yarf_forest.cpp:929`, 29 instructions: allocates, scalar arithmetic on doubles
- `yarf_forest.cpp:921`, 20 instructions: allocates, divides, scalar arithmetic on doubles
- `yarf_forest.cpp:921`, 28 instructions: allocates, divides, scalar arithmetic on doubles
- `yarf_forest.cpp:928`, 25 instructions: divides, scalar arithmetic on doubles

### build_tree (new)

- `yarf_builder.cpp:289`, 16 instructions: calls __cxa_allocate_exception, calls std::__cxx11::to_string, calls std::__cxx11::basic_string<>&&)
- `yarf_builder.cpp:356`, 11 instructions: calls TreeBuilder::assign_prediction
- `stl_tree.h:2588`, 22 instructions: allocates x3, calls std::_Rb_tree<>*)
- `yarf_builder.cpp:324`, 64 instructions: allocates x3, calls std::default_delete<>::operator x2
- `yarf_builder.cpp:324`, 73 instructions: allocates x3, calls std::default_delete<>::operator x2
- `yarf_builder.cpp:324`, 57 instructions: allocates x2, calls std::default_delete<>::operator x2
- `YARF.h:403`, 75 instructions: allocates x3, calls std::default_delete<>::operator x2, calls TreeBuilder::find_split, calls TreeBuilder::carry_out
- `YARF.h:403`, 71 instructions: allocates x3, calls std::default_delete<>::operator x2, calls TreeBuilder::find_split, calls TreeBuilder::carry_out
- `yarf_builder.cpp:595`, 148 instructions: allocates x3, calls std::default_delete<>::operator x3, calls TreeBuilder::default_cost, calls std::vector<>::_M_default_append, calls std::vector<>&&), calls TreeBuilder::assign_prediction
- `yarf_builder.cpp:313`, 12 instructions: allocates

### ForestModel::ForestModel (new)

- `basic_string.h:239`, 10 instructions: allocates
- `basic_string.h:239`, 10 instructions: allocates
- `stl_vector.h:376`, 9 instructions: allocates
- `basic_string.h:239`, 10 instructions: allocates
- `unique_ptr.h:397`, 21 instructions: allocates x3
- `stl_vector.h:376`, 33 instructions: allocates x5

### std::vector<>::~vector (new)

- `stl_tree.h:2588`, 22 instructions: allocates x3, calls std::_Rb_tree<>*)

### TreeBuilder::carry_out (new)

- `yarf_builder.cpp:743`, 67 instructions: allocates x2, calls Node&), calls std::vector<>&&)

### ForestModel::~ForestModel (new)

- `yarf_forest.cpp:440`, 7 instructions: calls std::thread::join
- `stl_vector.h:376`, 9 instructions: allocates
- `stl_vector.h:376`, 21 instructions: allocates x3
- `unique_ptr.h:397`, 21 instructions: allocates x3
- `stl_vector.h:376`, 33 instructions: allocates x5
- `stl_vector.h:376`, 9 instructions: allocates
- `stl_tree.h:2588`, 22 instructions: allocates x3, calls std::_Rb_tree<>*)

### std::vector<>::reserve (new)

- `new_allocator.h:172`, 25 instructions: allocates, calls memcpy
- `vector.tcc:97`, 21 instructions: calls memcpy

### TreeBuilder::default_cost (new)

- `yarf_builder.cpp:124`, 6 instructions: scalar arithmetic on doubles
- `yarf_builder.cpp:113`, 5 instructions: scalar arithmetic on doubles (no vectype for stmt: value_99 = *SR.1484_556;)
- `yarf_builder.cpp:133`, 8 instructions: scalar arithmetic on doubles
- `yarf_builder.cpp:21`, 5 instructions: scalar arithmetic on doubles (no vectype for stmt: y_174 = *SR.1462_196;)
- `yarf_builder.cpp:27`, 7 instructions: scalar arithmetic on doubles
- `yarf_builder.cpp:504`, 40 instructions: calls gini
- `yarf_builder.cpp:502`, 33 instructions: allocates, calls gini, calls weighted_gini

<!-- code: {"_ZL4hookRN4yarf4NodeERdRNSt7__cxx1112basic_stringIcSt11char_traitsIcESaIcEEE": "9950b986a4e0", "_ZN4yarf10build_treeERNS_4TreeERKNS_12FeatureRanksERKNS_8SettingsERKNS_5HooksERKSt6atomicIbE": "3a570a1d0e98", "_ZN4yarf10percentileEN5Eigen6MatrixIdLin1ELi1ELi0ELin1ELi1EEEd": "d2296c17421e", "_ZN4yarf11ForestModel10drop_nodesEi": "add298daf5d4", "_ZN4yarf11ForestModel14tree_completedEi": "69d5f650f8f8", "_ZN4yarf11ForestModel16current_oob_costERKNS_5HooksE": "20a1483017b9", "_ZN4yarf11ForestModel7flattenEi": "a4c666a20caf", "_ZN4yarf11ForestModelC1ENS_12TrainingDataERKNS_8SettingsESt6vectorIS5_IiSaIiEESaIS7_EES9_RKS5_IlSaIlEEl": "8cad12e1cb12", "_ZN4yarf11ForestModelD1Ev": "443950629f06", "_ZN4yarf12FeatureRanks7computeERKNS_12TrainingDataE": "c11151252317", "_ZN4yarf12_GLOBAL__N_111TreeBuilder10find_splitERNS_4NodeERNS0_10FoundSplitE": "feb92cb284ac", "_ZN4yarf12_GLOBAL__N_111TreeBuilder17assign_predictionERNS_4NodeE.constprop.0": "e51aaddeac4b", "_ZN4yarf12_GLOBAL__N_111TreeBuilder5scoreEib": "d53a4b7c5c14", "_ZN4yarf12_GLOBAL__N_111TreeBuilder7prepareERKNS_4NodeE": "263d0b4e958e", "_ZN4yarf12_GLOBAL__N_111TreeBuilder7sort_onERKNS_4NodeEi": "0d2b65cd429b", "_ZN4yarf12_GLOBAL__N_111TreeBuilder9carry_outERNS_4NodeERNS0_10FoundSplitE": "56eb17209db2", "_ZN4yarf12_GLOBAL__N_1L13sort_on_ranksERSt6vectorImSaImEES4_i": "428c37f5105a", "_ZN4yarf12_GLOBAL__N_1L21score_regression_avx2EPKmPKdiRKNS_14RegressionSumsEPd": "162b04613135", "_ZN4yarf12_GLOBAL__N_1L25score_classification_avx2EPKmPKdS4_iddPd": "54240ab8e55c", "_ZN4yarf12_GLOBAL__N_1L6locateEPKNS_8FlatNodeEPKdmiPj": "29c1eda50a1b", "_ZN4yarf12commons_meanEPKdi": "e76d03f2dcaf", "_ZN4yarf8modes_ofERKSt6vectorIdSaIdEE": "b533be2f5529", "_ZNK4yarf11ForestModel10make_nodesEi": "ded6f666ca24", "_ZNK4yarf11ForestModel14gap_of_averageEi": "16cb5c4c2f4c", "_ZNK4yarf12_GLOBAL__N_111TreeBuilder12default_costERKSt6vectorIiSaIiEE": "23e451b7b16c", "_ZNK4yarf4Node7indicesEv": "34875a4dc812", "_ZNSt17_Function_handlerIFviEZN4yarf11ForestModel12predict_rowsEPKdibiRKSt8functionIFvvEEPiPKSt6vectorISB_IcSaIcEESaISD_EEEUliE_E9_M_invokeERKSt9_Any_dataOi": "94095207fb88", "_ZNSt6vectorISt10unique_ptrIN4yarf4NodeESt14default_deleteIS2_EESaIS5_EED1Ev": "1b2dbe0f9066", "_ZNSt6vectorIiSaIiEE15_M_range_insertIN9__gnu_cxx17__normal_iteratorIPKiS1_EEEEvNS4_IPiS1_EET_SA_St20forward_iterator_tag.isra.0": "aeb887fb15e9", "_ZNSt6vectorIiSaIiEE7reserveEm": "f3cd7d87dc95", "_ZSt13__upper_boundIN9__gnu_cxx17__normal_iteratorIPKmSt6vectorImSaImEEEEdNS0_5__ops14_Val_comp_iterIZNK4yarf12_GLOBAL__N_111TreeBuilder15num_at_or_belowEidEUldmE_EEET_SF_SF_RKT0_T1_": "44f29d4de1e3", "_ZSt16__insertion_sortIN9__gnu_cxx17__normal_iteratorIPmSt6vectorImSaImEEEENS0_5__ops15_Iter_less_iterEEvT_S9_T0_.isra.0": "fdbb5f93618e", "_ZSt16__introsort_loopIN9__gnu_cxx17__normal_iteratorIPSt4pairIdiESt6vectorIS3_SaIS3_EEEElNS0_5__ops15_Iter_less_iterEEvT_SB_T0_T1_.isra.0": "677c8f286c9d", "_ZSt16__introsort_loopIN9__gnu_cxx17__normal_iteratorIPdSt6vectorIdSaIdEEEElNS0_5__ops15_Iter_less_iterEEvT_S9_T0_T1_.isra.0": "a3a66828af06", "_ZSt16__introsort_loopIN9__gnu_cxx17__normal_iteratorIPmSt6vectorImSaImEEEElNS0_5__ops15_Iter_less_iterEEvT_S9_T0_T1_.isra.0": "e57ed4651a7d", "main": "1f05b2459b4e"} -->
