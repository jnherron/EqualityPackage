
# EqualityPackage

<!-- badges: start -->
<!-- badges: end -->

The goal of EqualityPackage is to provide a tolerance-based alternative
to R's built-in equality operator (`==`). It allows users to compare
values using a specified floating-point tolerance rather than requiring
exact numerical equality.

The `set.tolerance()` function returns an equality comparison function
using the specified tolerance. The function supports several basic R
data types and data structures, including character, complex, double,
integer, logical, raw, and factor variables, as well as vectors,
matrices, arrays, lists, and data frames.

## Installation

You can install the development version of EqualityPackage like so:

``` r
# Install remotes if you don't already have it
install.packages("remotes")

# Install EqualityPackage from GitHub
remotes::install_github("jnherron/EqualityPackage")
```

## Example

```r
library(EqualityPackage)

# Create an equality function using the default tolerance
'==' <- set.tolerance()

# Compare floating-point values
0.1 + 0.2 == 0.3     # TRUE

# Create an equality function with a custom tolerance
equal <- set.tolerance(0.01)

# Compare values using the custom tolerance
equal(3, 3.001)      # TRUE
equal(3, 3.1)        # FALSE
```

## Supported Inputs and Behavior

`set.tolerance()` supports the following basic R data types:

- Character
- Complex
- Double
- Integer
- Logical
- Raw
- Factor

It also supports the following data structures:

- Vectors
- Lists
- Matrices
- Arrays
- Data frames

### Assumptions and Behavior

- The default tolerance is `sqrt(.Machine$double.eps)`.
- Users may specify a custom numeric tolerance.
- Comparisons involving `NA` or `NaN` return `NA`.
- Comparisons involving empty vectors return `logical(0)`.
- When inputs have different lengths or dimensions, the smaller input is replicated to match the larger input.
- Numeric values are considered equal when their difference falls within the specified tolerance.

