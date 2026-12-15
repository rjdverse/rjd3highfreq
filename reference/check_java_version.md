# Check whether the installed Java version is supported

Checks whether the Java executable found through `JAVA_HOME` or `PATH`
satisfies the minimum Java version required by the package.

## Usage

``` r
check_java_version(silent = TRUE, startup = TRUE)
```

## Arguments

- silent:

  Logical scalar indicating whether a message should be suppressed when
  Java is missing or the installed Java version is too old. Defaults to
  `TRUE`.

- startup:

  Logical scalar indicating whether a diagnostic message should be
  emitted as a package startup message when `silent = FALSE`. If
  `FALSE`, a regular message is emitted instead. This argument has no
  effect when `silent = TRUE`.

## Value

A logical scalar. `TRUE` indicates that Java 21 or newer was found.
`FALSE` indicates that Java was not found, its version could not be
determined, or its version is older than Java 21.

## Details

If the installed Java version is equal to or greater than the required
version, the function returns `TRUE`. Otherwise, it returns `FALSE` and,
unless suppressed, displays a diagnostic message.
