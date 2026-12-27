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
| the largest depth of a tree, whose root has the depth 1; 0: no limit | `i32` |
| the fewest observations in a leaf that a split makes | `i32` |
| weight of each feature of the matrix when features are drawn; none if not used | list of `f64` |
| features of the matrix that are tried in every node | list of `i32` |
| weight of each class; none if not used | list of `f64` |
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
| checksum of all bytes before it (FNV-1a, 64 bits) | `u64` |

Files that begin with `YARFMOD2` do not have the five rows from the largest depth to the weight of each class: there were no such settings. They can still be read.

A column is its name (text), whether it is a factor (`u8`), its levels (list of text) and its n values (list of `f64`). The values of a factor are the numbers of
its levels. A column that is no factor but has levels is ordered: the trees split on the numbers.

The matrix that the trees split on is not in the file. `model_matrix()` makes it: the columns that are no factors, then for each factor a dummy for each level.

The values of the options are a type of R, a colon and values with commas, such as `integer:3,1,2`. Other languages may write none and ignore them.

**Custom functions are code.** A reader must not compile them unless the user says that the file can be trusted. The checksum finds damage, not changes made on purpose.
