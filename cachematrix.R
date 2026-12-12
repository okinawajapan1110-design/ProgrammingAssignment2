# Store a matrix and cache its inverse for repeated use.

# Create an object with functions to manage the matrix and its inverse.
makeCacheMatrix <- function(x = matrix()) {
  inverse <- NULL
  
  set <- function(y) {
    x <<- y
    inverse <<- NULL
  }
  
  get <- function() x
  
  setinverse <- function(value) {
    inverse <<- value
  }
  
  getinverse <- function() inverse
  
  list(set = set,
       get = get,
       setinverse = setinverse,
       getinverse = getinverse)
}

# Return the cached inverse, or calculate and cache it if needed.
cacheSolve <- function(x, ...) {
  inverse <- x$getinverse()
  
  if (!is.null(inverse)) {
    message("getting cached data")
    return(inverse)
  }
  
  inverse <- solve(x$get(), ...)
  x$setinverse(inverse)
  inverse
}