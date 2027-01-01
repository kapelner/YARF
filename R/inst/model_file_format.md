# The YARF model file

`YARF_export()` writes it and `YARF_import()` reads it. The engine does both (`src/yarf_model_file.cpp`), so other languages can use the same files.

All numbers have their lowest byte first. `text` is a `u32` with the number of bytes, then UTF-8. `list of T` is a `u32` with the number of elements, then the
elements. Rows, features and trees are counted from 0; levels and classes from 1. A missing number is a NaN.

| Part | Type |
|---|---|
| `YARFMOD3` | 8 bytes |
| response: a number, or the number of the class | list of `f64`; its length is n |
| names of the classes; none for a regression | list of text |
| columns of `X` | list of column, at least one |
| columns of `Xother` | list of column |
| mtry, nodesize | `i32`, `i32` |
| stop at convergence?, tolerance | `u8`, `f64` |
| does the side for missing values, where a node has none, depend on the share of the observations on each side? | `u8` |
| the most leaves of a tree; 0: no limit | `i32` |
| trees of a round, if a custom function `prepare_tree` prepares them; otherwise 1 | `i32` |
| observations in the sample of a tree; 0: the samples were given, not drawn | `i32` |
| drawn with replacement? are the classes the strata? | `u8`, `u8` |
| observations drawn from each stratum; none if there are no strata, or if they get their shares | list of `i32` |
| strata; clusters: a factor without missing values each, or none | list of column, list of column |
| the most seconds for building it; 0: no limit | `f64` |
| alpha with which the trees were trimmed, lambda with which they were shrunk; 0: not | `f64`, `f64` |
| the largest depth of a tree, whose root has the depth 1; 0: no limit | `i32` |
| the fewest observations in a leaf that a split makes | `i32` |
| weight of each feature of the matrix when features are drawn; none if not used | list of `f64` |
| features of the matrix that are tried in every node | list of `i32` |
| weight of each class; none if not used | list of `f64` |
| split rule: 0 the usual one, 1 extremely randomized trees, 2 Poisson deviance, 3 absolute errors, 4 ranks, 5 entropy; random splits of each feature in each node | `i32`, `i32` |
| for each feature of the matrix, 1 if predictions may only rise in it, -1 if they may only fall, 0 if both; none if not used | list of `i32` |
| groups of features of the matrix that may be split below one another; none if not used | list of list of `i32` |
| for each feature of the matrix, by which share the gain of its splits counts less if it is not used yet; none if not used | list of `f64` |
| how the probabilities of the classes are corrected: 0 not, 1 logistic, 2 monotone; a curve for the second of two classes, or for each of more: intercept and slope, or the places of its points and then their heights | `i32`, list of list of `f64` |
| weights of the observations; none if not used | list of `f64` |
| seed of the model | `i64` |
| seeds of the trees | list of `i64`; its length is the number of trees |
| sample of each tree | list of list of `i32` |
| other indices of each tree; none if not used | list of list of `i32` |
| custom functions: the hook and its code, in C++ or, if its first line is `// language: JavaScript`, in JavaScript | list of (text, text) |
| shared code of the custom functions | text |
| names of the numbers of a prediction, if there are several and they have names | list of text |
| options that only the R package needs: name and value | list of (text, text) |
| trees | `u64` with the number of bytes, then the bytes of `ForestModel::serialize()`, which begin with `YARF0002` |
| 1 if one half of the sample of each tree chose its splits and the other one estimated its leaves; otherwise this row is not there | `u8` or nothing |
| 2 if the samples are blocks of rows that follow each other or there is a gap around them, then the length of the blocks (0: none), whether the first row follows the last one, and the gap; otherwise this row is not there | `u8`, `i32`, `u8`, `i32`, or nothing |
| checksum of all bytes before it (FNV-1a, 64 bits) | `u64` |

Files that begin with `YARFMOD2` do not have the rows from the largest depth to the correction of the probabilities: there were no such settings. They can still be read.

A column is its name (text), whether it is a factor (`u8`: 0 no, 1 yes, 2 yes, and its levels are split in groups), its levels (list of text) and its n values (list of `f64`). The values of a factor are the numbers of
its levels. A column that is no factor but has levels is ordered: the trees split on the numbers.

How the samples were drawn is only needed to draw others: the samples themselves are in the file. Only the clusters and the gap matter without that, as they say what is out of bag.
The format `YARFMOD2` of YARF 2.0 is the same without the six rows from "observations in the sample of a tree" to "alpha with which". YARF still reads it.

Of honest trees, the samples in the file are divided into halves by the seeds of the trees, unless there are other indices, which are the half that estimates then. Versions of YARF without honest trees refuse such a file, as they do not know its last row. The same holds for blocks and gaps.

The matrix that the trees split on is not in the file. `model_matrix()` makes it: the columns that are no factors and the numbers of the levels of those that are split in groups, then for each other factor a dummy for each level.

The values of the options are a type of R, a colon and values with commas, such as `integer:3,1,2`. Other languages may write none and ignore them. One of them says how the classes are predicted: `threshold` is
`character:prevalence` or a share for each class, as in `double:0.8,0.2`, for a model of `YARF_threshold()`. Without it, the trees vote.

**Custom functions are code.** A reader must not compile them unless the user says that the file can be trusted. The checksum finds damage, not changes made on purpose.
