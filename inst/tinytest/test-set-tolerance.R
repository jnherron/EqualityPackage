
'==' <- set.tolerance()

# Test NA's and Inf's
expect_equal(NA==NA, NA)
expect_equal(NA==3, NA)
expect_equal("hi"==NaN, NA)
expect_equal(Inf==Inf, TRUE)
expect_equal(Inf==-Inf, FALSE)

# Test ints and doubles
expect_equal(3==3, TRUE)
expect_equal(3L==3.01, FALSE)

# Test strings
expect_equal("hi"=="hi", TRUE)
expect_equal("hi"=="ola", FALSE)
expect_equal("hi"=="Hi", FALSE)
expect_equal("3"==3, TRUE)
expect_equal(3=="hi", FALSE)
expect_equal(""=="", TRUE)

# Test logicals and complex numbers
expect_equal(FALSE==FALSE, TRUE)
expect_equal(FALSE==TRUE, FALSE)
expect_equal((3+4i)==(3+4i), TRUE)
expect_equal(3==(3+4i), FALSE)

# Test empty vectors
expect_equal(numeric(1)==numeric(1), TRUE)
expect_equal(numeric(0)==numeric(0), logical(0))
expect_equal(numeric(0)==1, logical(0))
expect_equal(numeric(0)==matrix(), logical(0))

# Test vectors
expect_equal(c(1, 2, NA)==c(1, 2, 3), c(TRUE, TRUE, NA))
expect_equal(c(1, 2, 3)==1, c(TRUE, FALSE, FALSE))
expect_equal(c(1,2,3)==c(1,2), c(TRUE, TRUE, FALSE))
expect_equal(c(1,2,1,2)==c(1,2), c(TRUE, TRUE, TRUE, TRUE))

# Test matrices
expect_equal(matrix(c(1,2,3), nrow=1)==c(1,2,3), matrix(c(TRUE, TRUE, TRUE), nrow=1))
expect_equal(matrix(c(1,2,3,4), nrow=2)==matrix(c(1,2,3,4), nrow=2), matrix(rep(TRUE,4), nrow=2))
expect_equal(matrix(c(1,2,3,4), nrow=2)==matrix(c(1,2,1,3,4,3,1,2,1), nrow=3), matrix(rep(TRUE,9), nrow=3))
expect_equal(matrix(c(1,2,3,4), nrow=2)==matrix(c(1,2,3,4,5,6,7,8,9), nrow=3), matrix(c(TRUE, TRUE, rep(FALSE, 7)), nrow=3))
expect_equal(matrix(c(1,2,3,4,5,6,7,8), nrow=2)==matrix(c(1,2,3,4,5,6,7,8), nrow=4),  matrix(c(TRUE, TRUE, rep(FALSE, 12), TRUE, TRUE), nrow=4))
expect_equal(matrix(c(1,2,3,4,1,2,3,4), nrow=2)==matrix(c(1,2,1,2,3,4,3,4), nrow=4), matrix(rep(TRUE, 16), nrow=4))

# Test lists
expect_equal(list(1)==list(1), TRUE)
expect_equal(list(c(1,2,3))==list(c(1,2,2)), c(TRUE, TRUE, FALSE))
expect_equal(list(c(1,2,3))==c(1,2,2), c(TRUE, TRUE, FALSE))

# Test factors
expect_equal(factor(1)==factor(1), TRUE)
expect_equal(factor(c("Medium", "Small"), levels = c("Small", "Medium", "Large"))=="Small", c(FALSE, TRUE))

# Test arrays
expect_equal(array(1:12, dim=c(2, 3, 2))==array(1:12, dim=c(2, 3, 2)), array(rep(TRUE, 12), dim=c(2,3,2)))
expect_equal(array(1:12, dim=c(2, 3, 2))==array(c(1:11,11), dim=c(2, 3, 2)), array(c(rep(TRUE, 11), FALSE), dim=c(2,3,2)))
expect_equal(array(1:12, dim=c(2, 3, 2))==matrix(c(1,2,3,4), nrow=2), array(c(rep(TRUE, 4), rep(FALSE, 8)), dim=c(2,3,2)))

# Test data frames
expect_equal(data.frame(a=c(1, 2), b=c(3,4))==data.frame(a=c(1, 2), b=c(3,4)), as.matrix(data.frame(a=c(TRUE, TRUE), b=c(TRUE, TRUE))))
expect_equal(data.frame(a=c(1, 3), b=c(3,4))==data.frame(a=c(1, 2), b=c(3,4)), as.matrix(data.frame(a=c(TRUE, FALSE), b=c(TRUE, TRUE))))
expect_equal(data.frame(a=c(1, 3), b=c(3,4))==3, as.matrix(data.frame(a=c(FALSE, TRUE), b=c(TRUE, FALSE))))

# Test tolerance
'==' <- set.tolerance(.001)
expect_equal(3L==3.0001, TRUE)
expect_equal(3L==3.01, FALSE)
expect_equal(3L==3.001, TRUE)
expect_equal(c(1,2.00001)==c(1,2), c(TRUE, TRUE))
'==' <- set.tolerance(.00001)
expect_equal(3.0001==3, FALSE)
expect_equal(3.000001==3, TRUE)
expect_equal(set.tolerance("hi"), "Error: 'tolerance' should be numeric")
