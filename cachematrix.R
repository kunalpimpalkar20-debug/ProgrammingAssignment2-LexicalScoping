# This function creates a special matrix object that can cache its inverse.
makeCacheMatrix <- function(x = matrix()) {
  inv <- NULL
  
  # Set a new matrix value and clear the cached inverse
  set <- function(y) {
    x <<- y
    inv <<- NULL
  }
  
  # Get the current matrix
  get <- function() x
  
  # Store the inverse of the matrix in cache
  setinv <- function(inverse) {
    inv <<- inverse
  }
  
  # Retrieve the cached inverse
  getinv <- function() inv
  
  list(set = set,
       get = get,
       setinv = setinv,
       getinv = getinv)
}

# This function computes the inverse of the matrix.
# If the inverse has already been calculated, it retrieves it from the cache.
cacheSolve <- function(x, ...) {
  inv <- x$getinv()
  
  if (!is.null(inv)) {
    message("getting cached inverse")
    return(inv)
  }
  
  data <- x$get()
  inv <- solve(data, ...)
  x$setinv(inv)
  inv
}

