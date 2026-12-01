day1 <- read.table("day1.txt")

tab <- table(day1$V1)
vals <- order(tab, decreasing=T)
#Convoluted?
res <- as.numeric(names(tab[vals[1:3]]))
prod(res)

## Part 2
vals <- order(tab)
res <- as.numeric(names(tab[vals[1:3]]))
prod(res)