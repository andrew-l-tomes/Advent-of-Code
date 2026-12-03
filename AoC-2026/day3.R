day3 <- readLines("day3.txt")

day3_mat <- sapply(day3, \(x) gsub("#", 1, x))
day3_mat <- sapply(day3_mat, \(x) gsub("\\.", 0, x))
day3_mat <- paste(day3_mat, collapse="") |> strsplit("") |> unlist() |> as.numeric()
day3_mat <- matrix(day3_mat, nrow=length(day3), byrow=T)
ones <- which(day3_mat==1, arr.ind=T)
ones <- data.frame(ones)
ones <- ones[order(ones$row),]

## Part 1
squares <- 0
for(i in 1:nrow(ones)){
  x <- ones$col[[i]]
  y <- ones$row[[i]]
  
  df_rows <- ones |> filter(row==y & col > x) |> 
    mutate(dist=col-x) |> 
    rename(row.x=row, col.x=col)
  df_cols <- ones |> 
    filter(col==x & row > y) |> 
    mutate(dist=row-y) |> 
    rename(row.y=row, col.y=col)
  if(nrow(df_rows)>0 && nrow(df_cols)>0) {
  df_comb <- inner_join(df_rows, df_cols, by="dist")
  if(nrow(df_comb)!=0){
    for(j in 1:nrow(df_comb)) {
      df_chk <- ones |> filter(col==df_comb$col.x[[j]], row==df_comb$row.y[[j]])
      if(nrow(df_chk) > 0) squares <- squares + 1
    }
  }
  }
}
squares

##Part 2
system.time({
squares2 <- 0
for(i in 1:nrow(ones)){
  x <- ones$col[[i]]
  y <- ones$row[[i]]
  
  df_rows <- ones |> 
    filter(row > y & col > x) |> 
    mutate(dist=(col-x)^2+(row-y)^2) |> 
    rename(row.x=row, col.x=col)
  df_cols <- ones |> 
    filter(col < x & row > y) |> 
    mutate(dist=(col-x)^2+(row-y)^2) |> 
    rename(row.y=row, col.y=col)
  if(nrow(df_rows)>0 && nrow(df_cols)>0) {
    df_comb <- inner_join(df_rows, df_cols, by="dist", relationship="many-to-many")
    df_comb <- df_comb |> 
      mutate(dist2=(row.x-row.y)^2+(col.x-col.y)^2) |> 
      filter(dist==(0.5*dist2))
    if(nrow(df_comb)!=0){
      for(j in 1:nrow(df_comb)) {
        df_chk <- ones |> 
          filter(row > y) |>
          mutate(dist1=(df_comb$col.x[[j]] - col)^2 + (row-df_comb$row.x[[j]])^2,
                 dist2=(col - df_comb$col.y[[j]])^2 + (df_comb$row.y[[j]]-row)^2) |> 
          filter(dist1==dist2 & dist1==df_comb$dist[[j]])
        if(nrow(df_chk) > 0) squares <- squares + 1
      }
    }
  }
}
})
#Elapsed: 46.956 seconds. Oof.
squares+squares2

