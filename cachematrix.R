## Pendo server-side Track Event helper
## Sends track events to Pendo via HTTP POST
pendo_track <- function(event_name, properties = list(), visitor_id = "system", account_id = "system") {
  tryCatch({
    if (requireNamespace("httr", quietly = TRUE) && requireNamespace("jsonlite", quietly = TRUE)) {
      body <- list(
        type = "track",
        event = event_name,
        visitorId = visitor_id,
        accountId = account_id,
        timestamp = as.numeric(Sys.time()) * 1000,
        properties = properties
      )
      httr::POST(
        url = "https://data.pendo.io/data/track",
        httr::add_headers(
          "Content-Type" = "application/json",
          "x-pendo-integration-key" = "9afad0dc-14f2-48b5-bf20-68c261375bb3"
        ),
        body = jsonlite::toJSON(body, auto_unbox = TRUE),
        encode = "raw"
      )
    }
  }, error = function(e) {
    message(paste("Pendo tracking error:", e$message))
  })
}


## makeCacheMatrix is a function that takes a numeric matrix and creates a special matrix object which contains
## functions to cache the matrix's inverse


makeCacheMatrix <- function(x = matrix()) {

  m <- NULL

  # Track cache matrix creation
  pendo_track("cache_matrix_created", list(
    matrix_dimensions = paste(nrow(x), ncol(x), sep = "x"),
    matrix_size = length(x),
    is_square = nrow(x) == ncol(x)
  ))

  # set the matrix function
  set <- function(y) {

    # Track cache matrix update
    pendo_track("cache_matrix_updated", list(
      matrix_dimensions = paste(nrow(y), ncol(y), sep = "x"),
      matrix_size = length(y),
      had_cached_inverse = !is.null(m)
    ))

    x <<- y
    m <<- NULL

  }
  
  # get the matrix function
  get <- function() x
  
  # set the inverse function
  setinv <- function(inv) m <<- inv
  
  # get the inverse function
  getinv <- function() m
  
  # store the functions in a list object
  list(set = set, get = get,
       setinv = setinv,
       getinv = getinv)

}


## cacheSolve is a function that takes the special matrix from makeCacheMatrix and checks to see if the inverse
## has already been calculated, if it has already been calculated it returns the inverse, otherwise it solves
## the matrix and stores it's inverse in the list.


cacheSolve <- function(x, ...) {
  
  m <- x$getinv()
  
  # check to see if the inverse has already been calculated
  if(!is.null(m)) {

    # Track cache hit
    pendo_track("cached_inverse_retrieved", list(
      matrix_dimensions = paste(nrow(m), ncol(m), sep = "x")
    ))

    message("getting cached data")
    return(m)

  }

  # if the inverse has not already been calculated and stored in the cache then calculate the inverse
  data <- x$get()

  start_time <- proc.time()["elapsed"]
  m <- solve(data, ...)
  duration_ms <- round((proc.time()["elapsed"] - start_time) * 1000)

  # Track cache miss - new inverse computed
  pendo_track("matrix_inverse_computed", list(
    matrix_dimensions = paste(nrow(data), ncol(data), sep = "x"),
    computation_duration_ms = duration_ms,
    matrix_size = length(data)
  ))

  x$setinv(m)

  m

}
