#start with seed, password length, and start in the environment

reverse_string <- function(str) {
  str <- strsplit(str, "")[[1]]
  str <- rev(str)
  paste(str, collapse="")
}

get_pw <- function(seed, start, length){
  N <- 1
  seed <- strsplit(seed, "")[[1]]
  nchar <- length(seed)
  # Figure out how many turns it'll take to generate the sequence
  # Go until the sequence is that long 
  # Take the last <length> digits and reverse them.
  while(nchar < start+length){
    nchar <- nchar+N 
    N <- N+1
  }
  #The string exists when nchar = N+length
  #And decrements every time we go through a cycle because we're deleting the first character
  browser()
  start_index <- nchar-start-length #This is where it'll be when we're at N cycles
  #And therefore this is where it will be at the beginning:
  start_index <- start_index+N
  end_index <- start_index+length-1 
  #Reset iterators
  nchar <- length(seed)
  N_i <- 1
  while(nchar < start_index) {
    str <- seed[1:N_i] #1-indexing is an occasional inconvenience.
    str <- rev(str)
    seed <- c(seed, str)
    seed <- seed[-1]
    end_index <- end_index-1
    start_index <- start_index-1
    nchar <- length(seed)
    #end_index <- end_index - 1
    N_i <- N_i+1
  }
  print(paste("Number of rounds:", N_i))
  print(paste("Password: ", paste(rev(seed[start_index:end_index]), collapse="")))
}

get_pw(seed, start, length)
