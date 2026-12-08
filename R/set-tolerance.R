#' Performs Tolerance-Based Equality Comparisons
#'
#' set.tolerance() returns a function that can be used as a
#' tolerance-based replacement for the base R == operator. It
#' returns a function that compares two input variables and returns
#' a logical value signifying if they are equal or not. With
#' sqrt(.Machine$double.eps) as a default, the user may set any
#' tolerance level to the returned function. The function accounts for
#' the basic variable types (character, complex, double, integer,
#' logical, raw, and factor); basic data structures (list, vector,
#' matrix, array, and data frame); and NA's. In the case of variables
#' with multiple elements, the function returns a vector, matrix, or
#' array of logicals. If an empty vector is provided, the function
#' returns logical(0). If NA's or NaN's are provided, the function
#' returns NA. If data structures are of differing sizes, the smaller
#' is replicated until they are the same size.
#'
#' @param tolerance
#' Numeric value specifying the maximum acceptable difference between two
#' numeric values for them to be considered equal. Defaults to
#' sqrt(.Machine$double.eps).
#' @return Function that compares two values with the provided tolerance
#' @export
#' @examples
#' '==' <- set.tolerance()
#' 0.1 + 0.2 == 0.3
#' 
#' equal_01 <- set.tolerance(0.01)
#' equal_01(3, 3.005)
#' 
#' equal_001 <- set.tolerance(0.001)
#' equal_001(3, 3.005)


# User may input a tolerance value

set.tolerance <- function(tolerance=sqrt(.Machine$double.eps)) {

  # Check for valid tolerance input
  if (!is.numeric(tolerance)) {
    return("Error: 'tolerance' should be numeric")
  }

  # Define equality function with provided tolerance value

  `==` <- function(x, y) {

    # 1. Check if the arguments are data frames, lists, or factors
    # (Mutate these data structures into vectors or matrices for easier comparison)

    # 1.1 Create booleans to record if arguments are data frames
    bool_df_x <- FALSE
    bool_df_y <- FALSE
    # 1.2 Case where x is a data frame
    if (is.data.frame(x)) {
      bool_df_x <- TRUE
      df_ncol_x <- ncol(x)
      df_names_x <- names(x)
      x <- as.matrix(x)
    }
    # 1.3 Case where x is a list
    else if (isTRUE(all.equal(typeof(x), "list"))) {
      x <- unlist(x)
    }
    # 1.4 Case where x is a factor
    else if (is.factor(x)) {
      x <- as.character(x)
    }
    # 1.5 Case where y is a data frame
    if (is.data.frame(y)) {
      bool_df_y <- TRUE
      df_ncol_y <- ncol(y)
      df_names_y <- names(y)
      y <- as.matrix(y)
    }
    # 1.6 Case where y is a list
    else if (isTRUE(all.equal(typeof(y), "list"))) {
      y <- unlist(y)
    }
    # 1.7 Case where y is a factor
    else if (is.factor(y)) {
      y <- as.character(y)
    }

    # 2. Replace all NaN's with NA's

    x[is.nan(x)] <- NA
    y[is.nan(y)] <- NA

    # 3. Check if arguments are matricies or arrays
    # (This is important for vecterization and size functions like dim().)

    # 3.1 Record is arguments are matricies or arrays
    bool_mat_x <- is.matrix(x)
    bool_mat_y <- is.matrix(y)
    bool_arr_x <- is.array(x) && !bool_mat_x
    bool_arr_y <- is.array(y) && !bool_mat_y
    # 3.2 If x is an array, save dimensions
    if (bool_arr_x) {
      a_dims_x <- dim(x)
      if (length(a_dims_x) < 3) {
        a_dims_x <- c(a_dims_x, 0, 0, 0)[1:3]
      }
    }
    # 3.3 If x is not an array, save dimensions as 0x0x0
    else {
      a_dims_x <- c(0, 0, 0)
    }
    # 3.4 If y is an array, save dimensions
    if (bool_arr_y) {
      a_dims_y <- dim(y)
      if (length(a_dims_y) < 3) {
        a_dims_y <- c(a_dims_y, 0, 0, 0)[1:3]
      }
    }
    # 3.5 If y is not an array, save dimenstions as 0x0x0
    else {
      a_dims_y <- c(0, 0, 0)
    }

    # 4. Case with empty vectors
    # (Empty matricies and arrays doesn't need to be tested because their dimensions are still 1x1.)

    # 4.1 Case where neither x nor y are matrices or arrays
    if(!bool_mat_x && !bool_mat_y) {
      if (isTRUE(all.equal(length(x), 0)) || isTRUE(all.equal(length(y), 0))) {
        return(logical(0))
      }
    }
    # 4.2 Case where y is a matrix and x is not
    else if (!bool_mat_x && bool_mat_y) {
      if (isTRUE(all.equal(length(x), 0))) {
        return(logical(0))
      }
    }
    # 4.3 Case where x is a matrix and y is not
    else if (!bool_mat_y && bool_mat_x) {
      if (isTRUE(all.equal(length(y), 0))) {
        return(logical(0))
      }
    }

    # 5. Coerce to compatible variable types

    # 5.1 Create dictionary defining the variable type heirarchy
    type_order <- list("list"=7, "character"=1, "complex"=2, "double"=3, "integer"=4, "logical"=5, "raw"=6)
    # 5.2 Record argument types
    x_type <- type_order[[typeof(x)]]
    y_type <- type_order[[typeof(y)]]
    # 5.3 Case where x is of a "higher" type in the heirarchy
    if (x_type > y_type) {
      mode(x) <- typeof(y)
    }
    # 5.4 Case where x is of the same or "lower" type in the heirarchy
    else {
      mode(y) <- typeof(x)
    }

    # 6. Coerce to combatible data formats
    # (AKA: We can only compare matricies with other matricies and non-matrices with other non-matricies.)

    # 6.1 Determine if exactly one of the arguments is a matrix
    if ((bool_mat_x && !bool_mat_y) || (bool_mat_y && !bool_mat_x)) {
      # 6.1.1 Case where x is a matrix and y is not
      if (bool_mat_x) {
        y <- matrix(y, nrow=nrow(x))
      }
      # 6.1.2 Case where y is a matrix and x is not
      else {
        x <- matrix(x, nrow=nrow(y))
      }
    }

    # 7. Make argument dimensions compatible as needed through replication

    # 7.1 Case where arguments are matrices
    if (bool_mat_x) {
      # 7.1.1 Get argument dimensions
      dim_x <- dim(x)
      dim_y <- dim(y)
      # 7.1.2 Case where x has less columns than y
      if (dim_x[2] < dim_y[2]) {
        x <- matrix(rep(x, ceiling(dim_y[2]/dim_x[2])), nrow=dim_x[1])[,1:dim_y[2]]
      }
      # 7.1.3 Case where x has more columns than y
      if (dim_x[2] > dim_y[2]) {
        y <- matrix(rep(y, ceiling(dim_x[2]/dim_y[2])), nrow=dim_y[1])[,1:dim_x[2]]
      }
      # 7.1.4 Case where x has less rows than y
      if (dim_x[1] < dim_y[1]) {
        t_x <- t(x)
        t_x <- matrix(rep(t_x, ceiling(dim_y[1]/dim_x[1])), nrow=nrow(t_x))[,1:dim_y[1]]
        x <- t(t_x)
      }
      # 7.1.5 Case where x has more rows than y
      if (dim_x[1] > dim_y[1]) {
        t_y <- t(y)
        t_y <- matrix(rep(t_y, ceiling(dim_x[1]/dim_y[1])), nrow=nrow(t_y))[,1:dim_x[1]]
        y <- t(t_y)
      }
    }
    # 7.2 Case where arguments are not matrices
    else {
      # 7.1.1 Get argument lengths
      len_x <- length(x)
      len_y <- length(y)
      # 7.1.2 Case where x is shorther than y
      if (len_x < len_y) {
        x <- replicate(ceiling(len_y/len_x), x)[1:len_y]
      }
      # 7.1.3 Case where x is longer than y
      if (len_x > len_y) {
        y <- replicate(ceiling(len_x/len_y), y)[1:len_x]
      }
    }

    # 8. Compare elements

    # 8.1 Create function that compares individual elements in the x and y arguments
    compare <- function(i) {
      # 8.1.1 Check for NA's
      if (is.na(x[i]) || is.na(y[i])) {
        return(NA)
      }
      # 8.1.2 Compare the elements at given tolerance level
      isTRUE(all.equal(x[i], y[i], tolerance=tolerance, scale=1))
    }
    # 8.2 Case where the arguments are matrices
    if (bool_mat_x) {
      logistic_mat <- matrix(sapply(seq_along(x), FUN=compare), nrow=nrow(x))
    }
    # 8.3 Case where the arguments are not matrices
    else {
      logistic_mat <- sapply(seq_along(x), FUN=compare)
    }

    # 9. If either argument was an array, return to array form

    if (bool_arr_x || bool_arr_y) {
      a_dims_max <- c(max(a_dims_x[1], a_dims_y[1]), max(a_dims_x[2], a_dims_y[2]), max(a_dims_x[3], a_dims_y[3]))
      logistic_mat <- array(logistic_mat, dim=a_dims_max)
    }
    
    # 10. If either argument was a data frame, put into matrix form

    # 10.1 Case where both arguments were data frames
    if (bool_df_x && bool_df_y) {
      if (df_ncol_x > df_ncol_y) {
        colnames(logistic_mat) <- df_names_x
      }
      else {
        colnames(logistic_mat) <- df_names_y
      }
    }
    # 10.2 Case where only x was a data frame
    else if (bool_df_x) {
      colnames(logistic_mat) <- df_names_x
    }
    # 10.3 Case where only y was a data frame
    else if (bool_df_y) {
      colnames(logistic_mat) <- df_names_y
    }

    # 11. Return logistic results

    return(logistic_mat)
  }

  # Return equality function

  return(`==`)

}

