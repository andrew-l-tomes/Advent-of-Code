strs <- readLines("day4.txt")

#strs <- c("?rv",
#          "o??v???y",
#          "??bg?v??",
#           "??b?????",
#            "???")
barcode_lengths <- function(strs) {
  sapply(strs, function(str){
  str2 <- strsplit(str, "")[[1]]
  colors <- unique(str2[str2!="?"])
  num_qs <- length(str2[str2=="?"])
  #Define a trivial case as one or less unique colors,
  #more colors than empty spots, 
  #or only one empty spot.
  if(length(colors)<=1) return(1)
  
  length <- length(colors)
  df <- data.frame(pos=1:length(str2), string=str2) |> filter(string!="?")
  match_found <- F

  while(!match_found){
    df2 <- df |> mutate(pos = (pos %% length)+1)
    pos2 <- unique(df2$pos)
    check_seq <- T
    pointer <- 1
    while(check_seq && pointer <= length(pos2)){
      df3 <- df2 |> filter(pos==pos2[[pointer]])
      check_seq <- all(df3$string==df3$string[[1]])
      pointer <- pointer+1
    }
    if(check_seq){
      match_found <- T
    } else {
      length <- length+1
      if(length > length(str2)){
        stop(paste0("Something went wrong at: ", str))
      }
    }
  }
  return(length)
})
}

part1 <- barcode_lengths(strs)
part2 <- barcode_lengths(paste(strs, collapse=""))