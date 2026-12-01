#add dummy rows - only minimum the max scores are largely available



if(min(rowSums(DataSet[, variables], na.rm = TRUE)) > 0){
  
  DataSet = rbind(DataSet, rep(NA, ncol(DataSet)) )
  DataSet[nrow(DataSet), "id_insci"] = "all_min"
  DataSet[nrow(DataSet), variables] = 0
  
}               

if(max(rowSums(DataSet[, variables], na.rm = TRUE)) < 4*length(vars)){
  
  
  DataSet = rbind(DataSet, rep(NA, ncol(DataSet)) )
  DataSet[nrow(DataSet), "id_insci"] = "all_max"
  DataSet[nrow(DataSet), variables] = 4
  
  
}  

print(apply(DataSet[, variables],2 , max, na.rm = TRUE))

if(all(apply(DataSet[, variables],2 , max, na.rm = TRUE) != 4)){
warning("NOT ALL MAX = 4")
}else{
message("OK")
}