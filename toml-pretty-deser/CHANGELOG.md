# 0.4.0
   - Introduce compile time alias collection  

# 0.3.8
    - Support for NonZero<T> from std::num

# 0.3.7
    Vec<String> + tdp(with=returns Err) no longer panics

# 0.3.6
    - Debug trait on Validation Error added

# 0.3.5
    - Corrected an edge case with default on Option<Vec<T>> and VecMode::SingleOk

# 0.3.4
    - fixed error crosstalk

# 0.3.3
    Fixed Vec<MustAdapt<...<>

# 0.3.2
    - add as_ref_pre on MustAdapt

# 0.3.1
    - CI compile test failure fixes only.

# 0.3.1 
    - readme changes
    - compiliation failure tests adapted for rust version used in tests

# 0.3

Complete rewrite, all new API surface and internals.

Finally close to my vision of verify-with-(partial)-parent-access.
