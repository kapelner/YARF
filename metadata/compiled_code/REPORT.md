# The machine code of the engine's hot functions

Written by `scripts/compiled_code_audit.py` (see its description); do not edit. What to do about the candidates, and what was tried, is in `DECISIONS.md` next to this file.

Compiler: g++ (Ubuntu 15.2.0-16ubuntu1) 15.2.0. Fits: `cpp_tests/bench.cpp <case> <repetitions>` for reg5k 6, reg500 3, cls5k 6, miss 6, wide 2, predict 2, hook 2, converge 4.


## Hot functions

Together they are 90% of the samples of the engine in every case. The benchmark's own work and the custom function of `hook` are not counted. New or changed since the last report: TreeBuilder::find_split, sort_on_ranks, TreeBuilder::score, TreeBuilder::sort_on, std::__insertion_sort<>, std::_Function_handler<>::_M_invoke, std::vector<>, TreeBuilder::split_values, TreeBuilder::make_node, ForestModel::drop_nodes, ForestModel::tree_completed. No longer hot: FeatureRanks::compute, ForestModel::ForestModel, ForestModel::current_oob_cost, ForestModel::drop_nodes, ForestModel::flatten, ForestModel::gap_of_average, ForestModel::make_nodes, ForestModel::~ForestModel, Node::indices, TreeBuilder::assign_prediction, TreeBuilder::carry_out, TreeBuilder::default_cost, build_tree, commons_mean, hook, main, modes_of, percentile, std::forward_iterator_tag), std::vector<>::reserve, std::vector<>::~vector.

| Function | Largest share | In | Code | Instructions |
|---|---|---|---|---|
| `locate` | 51% | predict 2 | same | 166 |
| `TreeBuilder::find_split` | 41% | hook 2 | changed | 3086 |
| `sort_on_ranks` | 24% | cls5k 6 | changed | 158 |
| `TreeBuilder::score` | 24% | cls5k 6 | changed | 1017 |
| `libc.so.6 (no names)` | 14% | hook 2 | not in the engine |  |
| `score_regression_avx2` | 13% | converge 4 | same | 110 |
| `__gnu_cxx::__ops::_Iter_less_iter)` | 12% | wide 2 | same | 64 |
| `__gnu_cxx::__ops::_Iter_less_iter)` | 12% | wide 2 | same | 191 |
| `__gnu_cxx::__ops::_Iter_less_iter)` | 11% | wide 2 | same | 139 |
| `__gnu_cxx::__normal_iterator<>)` | 10% | hook 2 | same | 33 |
| `TreeBuilder::sort_on` | 9% | miss 6 | changed | 164 |
| `std::__insertion_sort<>` | 8% | hook 2 | new | 65 |
| `std::_Function_handler<>::_M_invoke` | 6% | wide 2 | new | 308 |
| `malloc` | 6% | hook 2 | not in the engine |  |
| `score_classification_avx2` | 6% | cls5k 6 | same | 100 |
| `TreeBuilder::prepare` | 4% | miss 6 | same | 439 |
| `std::vector<>` | 4% | hook 2 | new | 60 |
| `std::_Function_handler<>::_M_invoke` | 3% | predict 2 | same | 420 |
| `cfree` | 3% | hook 2 | not in the engine |  |
| `TreeBuilder::split_values` | 2% | hook 2 | new | 204 |
| `__gnu_cxx::__ops::_Iter_less_iter)` | 2% | cls5k 6 | same | 139 |
| `TreeBuilder::make_node` | 2% | hook 2 | new | 286 |
| `ForestModel::drop_nodes` | 2% | converge 4 | new | 607 |
| `ForestModel::tree_completed` | 1% | converge 4 | changed | 1022 |

## Innermost loops to look at

Only loops with something in them that may cost time. Not every one is a problem: a loop over nodes calls functions, and few records need no vectors.

### TreeBuilder::find_split (changed)

- `yarf_builder.cpp:683`, 32 instructions: indirect call, allocates
- `yarf_builder.cpp:638`, 27 instructions: calls TreeBuilder::score, calls TreeBuilder::sort_on
- `yarf_builder.cpp:638`, 30 instructions: calls TreeBuilder::sort_on
- `stl_tree.h:2588`, 22 instructions: allocates x3, calls std::_Rb_tree<>*)
- `stl_tree.h:2588`, 22 instructions: allocates x3, calls std::_Rb_tree<>*)
- `stl_tree.h:2588`, 22 instructions: allocates x3, calls std::_Rb_tree<>*)
- `yarf_builder.cpp:1340`, 13 instructions: calls std::vector<>
- `yarf_builder.cpp:1343`, 20 instructions: calls std::vector<>
- `yarf_builder.cpp:1347`, 14 instructions: calls std::vector<>
- `yarf_builder.cpp:700`, 19 instructions: calls std::vector<>
- `stl_tree.h:2588`, 22 instructions: allocates x3, calls std::_Rb_tree<>*)
- `stl_tree.h:2588`, 22 instructions: allocates x3, calls std::_Rb_tree<>*)
- `yarf_builder.cpp:113`, 5 instructions: scalar arithmetic on doubles (no vectype for stmt: value_99 = *SR.1526_556;)
- `yarf_builder.cpp:113`, 5 instructions: scalar arithmetic on doubles (no vectype for stmt: value_99 = *SR.1526_556;)
- `yarf_builder.cpp:1144`, 41 instructions: calls TreeBuilder::default_cost x2, divides, scalar arithmetic on doubles (no vectype for stmt: _102 = MEM[(struct Node * const &)__first$_M_current_1122];; statement can throw an excep)
- `yarf_builder.cpp:1340`, 17 instructions: calls std::vector<>
- `yarf_builder.cpp:1343`, 24 instructions: calls std::vector<>
- `yarf_builder.cpp:1347`, 16 instructions: calls std::vector<>
- `yarf_builder.cpp:700`, 21 instructions: calls std::vector<>
- `yarf_builder.cpp:113`, 5 instructions: scalar arithmetic on doubles (no vectype for stmt: value_99 = *SR.1526_556;)
- `yarf_builder.cpp:113`, 5 instructions: scalar arithmetic on doubles (no vectype for stmt: value_99 = *SR.1526_556;)
- `yarf_builder.cpp:1340`, 21 instructions: calls std::vector<>
- `yarf_builder.cpp:1892`, 5 instructions: scalar arithmetic on doubles (no vectype for stmt: _1618 = *_1617;)
- `yarf_builder.cpp:1896`, 5 instructions: scalar arithmetic on doubles (no vectype for stmt: _1645 = *_1644;)
- `yarf_builder.cpp:1903`, 5 instructions: scalar arithmetic on doubles (no vectype for stmt: _1681 = *_1680;)
- `yarf_builder.cpp:1891`, 11 instructions: scalar arithmetic on doubles (no vectype for stmt: _1618 = *_1617;)
- `yarf_builder.cpp:1891`, 7 instructions: scalar arithmetic on doubles (no vectype for stmt: _1645 = *_1644;)
- `yarf_builder.cpp:1891`, 7 instructions: scalar arithmetic on doubles (no vectype for stmt: _1681 = *_1680;)
- `yarf_builder.cpp:1891`, 7 instructions: scalar arithmetic on doubles (no vectype for stmt: _1661 = *_1660;)
- `yarf_builder.cpp:1899`, 5 instructions: scalar arithmetic on doubles (no vectype for stmt: _1661 = *_1660;)
- `yarf_builder.cpp:1847`, 19 instructions: calls std::vector<>
- `yarf_builder.cpp:1850`, 19 instructions: calls std::vector<>
- `yarf_builder.cpp:1343`, 26 instructions: calls std::vector<>
- `yarf_builder.cpp:1347`, 15 instructions: calls std::vector<>
- `yarf_builder.cpp:700`, 15 instructions: calls std::vector<>

### TreeBuilder::score (changed)

- `yarf_builder.cpp:1473`, 5 instructions: scalar arithmetic on doubles (no vectype for stmt: _240 = *_239;)
- `yarf_builder.cpp:1476`, 5 instructions: scalar arithmetic on doubles (no vectype for stmt: _245 = sums[k_551];)
- `yarf_builder.cpp:1489`, 41 instructions: indirect call, scalar arithmetic on doubles (unsupported control flow in loop.)
- `yarf_builder.cpp:1489`, 47 instructions: indirect call, scalar arithmetic on doubles (unsupported control flow in loop.)
- `yarf_builder.cpp:1439`, 151 instructions: allocates x2, calls std::vector<>::_M_default_append, calls memcpy
- `yarf_builder.cpp:1459`, 15 instructions: scalar arithmetic on doubles (unsupported use in stmt.)
- `yarf_builder.cpp:1465`, 6 instructions: scalar arithmetic on doubles (unsupported use in stmt.)
- `yarf_builder.cpp:1824`, 15 instructions: scalar arithmetic on doubles (no vectype for stmt: _58 = MEM[(struct vector *)tree_15(D) + 64B].D.232868._M_impl.D.232209._M_start;)
- `yarf_builder.cpp:1829`, 78 instructions: calls std::vector<>::_M_default_append, calls std::vector<>, scalar arithmetic on doubles (more than one data ref in stmt: *prephitmp_117 = MEM[(const struct RocPoint &)SR.1643_80 + 40];; no vectype fo)
- `yarf_builder.cpp:1430`, 24 instructions: allocates, calls memcpy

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

- `yarf_builder.cpp:1250`, 27 instructions: calls std::vector<>::_M_default_append

### std::__insertion_sort<> (new)

- `stl_iterator_base_funcs.h:108`, 20 instructions: calls memmove

### std::_Function_handler<>::_M_invoke (new)

- `yarf_builder.cpp:198`, 37 instructions: scalar arithmetic on doubles (more than one data ref in stmt: *prephitmp_117 = MEM[(const struct RocPoint &)SR.1643_80 + 40];; unsupported c)
- `yarf_builder.cpp:202`, 31 instructions: calls std::vector<>
- `yarf_builder.cpp:185`, 37 instructions: allocates

### score_classification_avx2 (same)

- `yarf_kernels.cpp:82`, 18 instructions: divides x2
- `yarf_kernels.cpp:88`, 6 instructions: scalar arithmetic on doubles
- `yarf_kernels.cpp:94`, 22 instructions: divides x2, scalar arithmetic on doubles (unsupported control flow in loop.)

### TreeBuilder::prepare (same)

- `yarf_builder.cpp:1289`, 14 instructions: scalar arithmetic on doubles (unsupported control flow in loop.)
- `yarf_builder.cpp:113`, 5 instructions: scalar arithmetic on doubles (no vectype for stmt: value_99 = *SR.1526_556;)
- `yarf_builder.cpp:1298`, 12 instructions: scalar arithmetic on doubles (unsupported control flow in loop.)
- `yarf_builder.cpp:1308`, 6 instructions: scalar arithmetic on doubles (no vectype for stmt: _48 = *_184;)
- `yarf_builder.cpp:113`, 5 instructions: scalar arithmetic on doubles (no vectype for stmt: value_99 = *SR.1526_556;)

### std::_Function_handler<>::_M_invoke (same)

- `yarf_forest.cpp:1317`, 56 instructions: allocates x2, calls memcpy
- `yarf_forest.cpp:1334`, 18 instructions: calls commons_mean
- `yarf_forest.cpp:1330`, 25 instructions: calls modes_of
- `yarf_forest.cpp:1332`, 33 instructions: allocates x2, calls modes_of
- `stl_vector.h:376`, 9 instructions: allocates

### TreeBuilder::split_values (new)

- `yarf_builder.cpp:1157`, 50 instructions: scalar arithmetic on doubles (could not determine main exit from loop with multiple exits.; more than one data ref in stmt: *prephitmp_117 =)
- `yarf_builder.cpp:217`, 42 instructions: scalar arithmetic on doubles (could not determine main exit from loop with multiple exits.; more than one data ref in stmt: *prephitmp_117 =)
- `yarf_builder.cpp:1166`, 37 instructions: calls std::vector<> x2

### __gnu_cxx::__ops::_Iter_less_iter) (same)

- `stl_heap.h:360`, 8 instructions: calls __gnu_cxx::__ops::_Iter_less_iter)
- `stl_iterator.h:1340`, 13 instructions: calls __gnu_cxx::__ops::_Iter_less_iter)

### TreeBuilder::make_node (new)

- `stl_tree.h:2588`, 22 instructions: allocates x3, calls std::_Rb_tree<>*)
- `stl_tree.h:2588`, 22 instructions: allocates x3, calls std::_Rb_tree<>*)
- `yarf_builder.cpp:1325`, 40 instructions: allocates

### ForestModel::drop_nodes (new)

- `stl_tree.h:2588`, 22 instructions: allocates x3, calls std::_Rb_tree<>*)

### ForestModel::tree_completed (changed)

- `yarf_forest.cpp:792`, 7 instructions: scalar arithmetic on doubles (no vectype for stmt: _309 = *_431;)
- `yarf_forest.cpp:22`, 15 instructions: scalar arithmetic on doubles (unsupported control flow in loop.)

<!-- code: {"_ZN4yarf11ForestModel10drop_nodesEiPSt6vectorISt10unique_ptrINS_4NodeESt14default_deleteIS3_EESaIS6_EE": "df96c190c49b", "_ZN4yarf11ForestModel14tree_completedEi": "ffb99c45eb5f", "_ZN4yarf12_GLOBAL__N_111TreeBuilder10find_splitERNS_4NodeERNS0_10FoundSplitE": "b71bdbd655c0", "_ZN4yarf12_GLOBAL__N_111TreeBuilder12split_valuesERNS_4NodeEi": "1c3b4b9713fc", "_ZN4yarf12_GLOBAL__N_111TreeBuilder5scoreEib": "9f8af2318080", "_ZN4yarf12_GLOBAL__N_111TreeBuilder7prepareERKNS_4NodeE": "263d0b4e958e", "_ZN4yarf12_GLOBAL__N_111TreeBuilder7sort_onERKNS_4NodeEi": "0612ef08ed9b", "_ZN4yarf12_GLOBAL__N_111TreeBuilder9make_nodeEv.isra.0": "6b139daea6c7", "_ZN4yarf12_GLOBAL__N_1L13sort_on_ranksERSt6vectorImSaImEES4_i": "1551ec2299c9", "_ZN4yarf12_GLOBAL__N_1L21score_regression_avx2EPKmPKdiRKNS_14RegressionSumsEPd": "162b04613135", "_ZN4yarf12_GLOBAL__N_1L25score_classification_avx2EPKmPKdS4_iddPd": "54240ab8e55c", "_ZN4yarf12_GLOBAL__N_1L6locateEPKNS_8FlatNodeEPKdmiPj": "29c1eda50a1b", "_ZNSt17_Function_handlerIFviEZN4yarf11ForestModel12predict_rowsEPKdibiRKSt8functionIFvvEEPiPKSt6vectorISB_IcSaIcEESaISD_EEEUliE_E9_M_invokeERKSt9_Any_dataOi": "94095207fb88", "_ZNSt17_Function_handlerIFviEZN4yarf12FeatureRanks7computeERKNS1_12TrainingDataEiEUliE_E9_M_invokeERKSt9_Any_dataOi": "ca18d403c2f6", "_ZNSt6vectorIiSaIiEE17_M_realloc_appendIJRKiEEEvDpOT_": "8902a9c8387c", "_ZSt13__upper_boundIN9__gnu_cxx17__normal_iteratorIPKmSt6vectorImSaImEEEEdNS0_5__ops14_Val_comp_iterIZNK4yarf12_GLOBAL__N_111TreeBuilder15num_at_or_belowEidEUldmE_EEET_SF_SF_RKT0_T1_": "44f29d4de1e3", "_ZSt16__insertion_sortIN9__gnu_cxx17__normal_iteratorIPmSt6vectorImSaImEEEENS0_5__ops15_Iter_less_iterEEvT_S9_T0_.isra.0": "fdbb5f93618e", "_ZSt16__insertion_sortIPdN9__gnu_cxx5__ops15_Iter_less_iterEEvT_S4_T0_.isra.0": "5e5d76d004ca", "_ZSt16__introsort_loopIN9__gnu_cxx17__normal_iteratorIPSt4pairIdiESt6vectorIS3_SaIS3_EEEElNS0_5__ops15_Iter_less_iterEEvT_SB_T0_T1_.isra.0": "677c8f286c9d", "_ZSt16__introsort_loopIN9__gnu_cxx17__normal_iteratorIPdSt6vectorIdSaIdEEEElNS0_5__ops15_Iter_less_iterEEvT_S9_T0_T1_.isra.0": "a3a66828af06", "_ZSt16__introsort_loopIN9__gnu_cxx17__normal_iteratorIPmSt6vectorImSaImEEEElNS0_5__ops15_Iter_less_iterEEvT_S9_T0_T1_.isra.0": "e57ed4651a7d"} -->
