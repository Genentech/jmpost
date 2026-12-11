# General instructions for agents when working with `jmpost`

- Please always run Air after editing or saving new files.
- Please always document each new or modified function, including internal
  functions and S3 methods, with roxygen2 chunks. Before finishing, audit the
  branch diff for function definitions, run `devtools::document()`, and verify
  generated `man/` and `NAMESPACE` changes.
- Make sure to add unit tests for each new function (instead of just checking for code coverage).
