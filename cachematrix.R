## Put comments here that give an overall description of what your
## functions do

## Write a short comment describing this function

makeCacheMatrix <- function(x = matrix()) {
	inv <- NULL 
	# Assign inv to NULL
	set <- function(y) {
		x <<- y
		inv <<- NULL
	}
	# Set the matrix and reset inv to NULL if the matrix is changed
	get <- function() x
	# Get the matrix
	setInverse <- function(inverse) inv <<- inverse
	getInverse <- function() inv
	# Set and get the inv of the matrix
list(set = set, get = get,
	setInverse = setInverse,
	getInverse = getInverse)
	# Return a list of the methods
}

## Write a short comment describing this function

cacheSolve <- function(x, ...) {
	inv <- x$getInverse()
	if(!is.null(inv)) {
        message("getting cached data")
        return(inv)
	}
	# Check if the inv is already cached
	data <- x$get()
	# If not cached, get the matrix data
	inv <- solve(data, ...)
	# Calculate the inv
	x$setInverse(inv)
	# Cache the inverse for future use
	inv
}
## Return a matrix that is the inverse of 'x'

