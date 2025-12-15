## Put comments here that give an overall description of what your
## functions do

## Write a short comment describing this function

makeCacheMatrix <- function(x = matrix()) {
  inv <- NULL
  
  # first I set the matrix
  set <- function(y) {
    x <<- y
    inv <<- NULL
  }
  
  # then i get the matrix
  get <- function() x
  
  # Then I set the inverse
  setInverse <- function(inverse) inv <<- inverse
  
  # Get the inverse
  getInverse <- function() inv
  
  # Return a list of functions
  list(set = set,
       get = get,
       setInverse = setInverse,
       getInverse = getInverse)
}



## The function creates a special matrix object of four functions. The <<- operator does lexical scoping, allowing functions to access and modify variables.

cacheSolve <- function(x, ...) {
  # firstly, I tried to get cached inverse
  inv <- x$getInverse()
  
  # If cached, return it
  if(!is.null(inv)) {
    message("getting cached data")
    return(inv)
  }
  
  # Otherwise, I calculated the inverse
  mat <- x$get()
  inv <- solve(mat, ...)
  x$setInverse(inv)
  inv
}
