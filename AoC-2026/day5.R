library(rlang)
buttons <- readLines("day5.txt") |> strsplit(" ") |> unlist()
buttons <- gsub("[\\[]", "", buttons)
buttons <- gsub("\\]", "", buttons)


btnfuns <- function(btn, str){
  if(nchar(btn)==1){
    if(str=="0") return(btn) else return(paste0(str,btn))
  }
  if(nchar(btn)==2){
    return(floor(paste0(str, btn) |> parse_expr() |> eval()))
  }
  if(nchar(btn)==3) {
    return(base8_conv(str))
  }
  if(btn=="bksp"){
    if(nchar(str)==1) return("0") else return(strtrim(str, nchar(str)-1))
  }
  if(grepl("->", btn)){
    conv <- strsplit(btn, "->") |> unlist()
    return(gsub(conv[[1]], conv[[2]], str))
  }
  stop(paste0("Error: bad input: ", btn))
}

base8_conv <- function(str){
  mod <- ""
  conv <- ""
  div <- as.numeric(str)
  if(div==0) return(0)
  while(div > 0){
    mod <- div %% 8
    div <- floor(div/8)
    conv <- paste0(conv, mod)
  }
  return(strsplit(conv, "") |> unlist() |> rev() |> paste(collapse="") |> as.numeric())
}

#For my input, only three of the buttons will do anything if they are the first one pressed, so we'll narrow the search space a little bit
buttons <- buttons[c(1, 7, 9, 2, 3, 4, 5, 6, 8)]


for(i in 1:3) {
  buttons_to_press <- expand.grid(buttons[[i]], buttons, buttons, stringsAsFactors=F)
  if(!exists("btndf")){
    btndf <- buttons_to_press
  } else {
    btndf <- rbind(btndf, buttons_to_press) 
  }
}

btndf$res <- sapply(1:nrow(btndf), \(x){
       start <- "0"
       for(i in 1:3){
         start <- btnfuns(btndf[x, i], start)
       }
       return(start)
})

  

part1 <- btndf$res |> unique() |> as.numeric() |> sum()

#Part 2
  done <- F
  res <- sapply(1:3, \(i) btnfuns(buttons[[i]], "0"))
  while(!done){
    old_length <- length(res)
    new_res <- sapply(res, \(x){
      sapply(buttons, \(y) btnfuns(y, x), USE.NAMES=F)
    }, USE.NAMES=F) |> as.vector()
    new_res <- new_res[new_res!="0" & nchar(new_res)<=4]
    res <- c(res, new_res)
    res <- unique(res)
    if(old_length==length(res)) done <- T
  }
