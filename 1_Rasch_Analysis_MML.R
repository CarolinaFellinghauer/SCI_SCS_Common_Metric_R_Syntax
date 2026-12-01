###1.#############################################
set.seed(1052017)


#normal analysis

if(is.null(Anchor) == TRUE){ 
if(IRTmodel == "Rasch"){

  model0 = mirt(DataSet[, variables],1, itemtype = "Rasch")
  DataSet2 = extract.mirt(model0, "tabdata")  #the data that was effectively used for the model
  model = mirt(DataSet2, 1, itemtype = "Rasch")

}else{
  
  model0 = mirt(DataSet[, variables],1, itemtype = "gpcm")
  DataSet2 = extract.mirt(model0, "tabdata")  #the data that was effectively used for the model
  model = mirt(DataSet2, 1, itemtype = "gpcm")
}
  
}

#anchored analysis
if( is.null(Anchor) == FALSE ){
  
  if(IRTmodel == "Rasch"){
    

  coeffs = read.csv(paste0(path_output_gen, Anchor, "/Anchor_Coefficients.csv"), header = TRUE)
 #put the coefficients in the order of the variable
  model0 = mirt(DataSet[, variables], 1, itemtype = "Rasch", pars = "values", verbose = FALSE)
  

 for(i in 1:nrow(coeffs)){
   for(j in 2:length(coeffs)){
       model0[which(model0[, "item"]%in%coeffs[i,"X"] & model0[, "name"]%in% names(coeffs)[j]), "value"] = coeffs[i,j]
    }}
   
  
  model0$est = FALSE
  
  model_anchored = mirt(DataSet[, variables], 1, itemtype = "Rasch", pars = model0)
  DataSet2 = extract.mirt(model_anchored, "tabdata")  #the data that was effectively used for the model
  model = mirt(DataSet2, 1, itemtype = "Rasch", pars = model0)
  
  model0 = model_anchored
  
  }else{
    # if using 2-PL
    # coef = read.csv(paste0(path_output_gen, Anchor, "/Location_Threshold.csv"), header = TRUE)  
    # 
    # model0 = mirt(DataSet[, variables],1, itemtype = "gpcm")
    # DataSet2 = extract.mirt(model0, "tabdata")  #the data that was effectively used for the model
    # model = mirt(DataSet2, 1, itemtype = "gpcm")  
  }
}
  

#----------------------------1---------------------------------------------------  
###2. Item Difficulty thresholds
Thr_PCM <- coef(model, simplify = TRUE)$items
write.csv(Thr_PCM, paste(path_output_spec,"/Anchor_Coefficients.csv",sep=""))

Thr_PCM <- coef(model, simplify = TRUE, IRTpars=TRUE)$items
write.csv(Thr_PCM, paste(path_output_spec,"/Location_Threshold.csv",sep=""))


#-------------------------------------------------------------------------------  
#3. person parameters
set.seed(952017)
person_parameters0 <- fscores(model0, method = "WLE", full.scores = TRUE, full.scores.SE = TRUE)
person_parameters <- fscores(model, method = "WLE", full.scores = TRUE, full.scores.SE = TRUE)

summary_parameters0 <- fscores(model0, method = "WLE", full.scores = FALSE, full.scores.SE = TRUE)
summary_parameters <- fscores(model, method = "WLE", full.scores = FALSE, full.scores.SE = TRUE)

  
#------------------------------------------------------------------------------- 
#4. Person separation index & Cronbach alpha


if(Algo == "CML"){
PSIreport <- empirical_rxx(person_parameters)
Alpha <- psych::alpha(DataSet[, variables])$total$raw_alpha
}else{
PSIreport <- empirical_rxx(person_parameters) 
Alpha = NA
}

#-------------------------------------------------------------------------------




#with the option notext = TRUE
if(Algo == "MML" & Testlet == FALSE){
  source(paste(path_syntax, "PersonItem_Map_MML.r", sep = "")) 
  
  jpeg(paste(path_output_spec, "/PersonItem_Map.jpeg", sep=""), units = "cm", width = 15, height = 21, res = 300)
  PI_map(Thr_PCM, person_parameters, IRTmodel) 
  graphics.off()  
}

if(Algo == "MML" & Testlet == TRUE){
  source(paste(path_syntax, "PersonItem_Map_MML_testlet.r", sep = ""))
  
  jpeg(paste(path_output_spec, "/PersonItem_Map.jpeg", sep=""), units = "cm", width = 15, height = 21, res = 300)
  PI_map(Thr_PCM, person_parameters, notext = TRUE)
  graphics.off()
  
}



#
#-------------------------------------------------------------------------------  
#6. item.fit


Itemfit <- mirt::itemfit(model, fit_stats = c("infit"))

##additional cut-off for the fit based on Smith (see litterature)
Sample_Size <- nrow(DataSet)
Cut_Infit <- 1+(2/sqrt(Sample_Size))
Cut_Outfit <- 1+(6/sqrt(Sample_Size))

Additional_Row <- as.data.frame(rbind(Itemfit,rep(NA, ncol(Itemfit)), rep(NA,ncol(Itemfit))))
Additional_Row[,-1] <- apply(Additional_Row[,-1],2,as.numeric)

Additional_Row[nrow(Additional_Row)-1,3] <- Cut_Outfit
Additional_Row[nrow(Additional_Row)-1,4] <- Cut_Infit
Additional_Row[nrow(Additional_Row),1] <- PSIreport
Additional_Row[nrow(Additional_Row),2] <- Alpha
rownames(Additional_Row) <- c(variables,"Smith's Critical Cut-Offs", "PSI/Alpha") 


write.csv(Additional_Row, file=paste0(path_output_spec,"Item_MSQs.csv"))
write.csv(Itemfit, file=paste0(path_output_spec, "item_fit.csv"))

#------------------------------------------------------------------------------- 
#7. Standardized Residuals - not for Algo = MML

#-------------------------------------------------------------------------------  
#7. Person Fit

 Pfit = mirt::personfit(model0)
 Pfit_table = cbind(unlist(Pfit[1]), unlist(Pfit[3]))
 colnames(Pfit_table) = c("infit", "outfit")

#------------------------------------------------------------------------------- 
#8. Person Abilities
#, Pfit_table

write.csv(person_parameters, paste(path_output_spec, "Abilities.csv", sep=""),row.names = FALSE)
write.csv(cbind(DataSet, Score = rowSums(DataSet[,variables]), person_parameters0), paste(path_output_spec, "DatawAbilities.csv", sep=""),row.names = FALSE)


#------------------------------------------------------------------------------- 
###9. Local Dependency

#Residual Correlations
LID <- mirt::residuals(model, type = "Q3")
write.csv(LID, file=paste(path_output_spec,"Residual_Correlations.csv",sep=""))

# colnames(LID) = substr(colnames(LID), 8, nchar(colnames(LID)))
# rownames(LID) = substr(rownames(LID), 8, nchar(rownames(LID)))

###calls a file which makes a visualisation of the LID (using LIDforgraph)
source(paste(path_syntax, "LID_Graph.r", sep = ""))


#talking to my likely future me: if you check again because you do not remember ;-) ... 
#I checked for Q3 and reported as Q3 (and not cut-off 0.2 - also start analysis is updated... )
#pdf(paste(path_output_spec, "LIDgraph_0.2.pdf", sep = ""), paper = "a4")
jpeg(paste(path_output_spec, "LIDgraph_Q3.jpeg", sep = ""), units = "cm", width = 20, height = 17, res = 200)
LID_Graph(LID, cut = "Q3star")
graphics.off()

write.csv(
  LID_Graph(LID, print.out = TRUE)$LID, 
  paste0(path_output_spec, "LID_figure_values.csv"))

#------------------------------------------------------------------------------- 
###10. Principal component analyis: PCA

if(length(Survey) == 1 | is.null(Anchor)){

PCA <- prcomp(LID,center=TRUE, retx=TRUE)
Eigen_Value <- eigen(LID)$values
Percentage_Eigen_Value <- eigen(LID)$value/sum(eigen(LID)$value)*100 
Cumulative_Percentage_Eigen_Value <- cumsum(Percentage_Eigen_Value)
Eigen_Value_Table <- cbind(Eigen_Value,Percentage_Eigen_Value,Cumulative_Percentage_Eigen_Value)

write.csv(Eigen_Value_Table, file=paste(path_output_spec, "Original_Data_Eigenvalues.csv", sep="") )
write.csv(PCA$rotation, file=paste(path_output_spec,"Original_Data_PCA.csv", sep="") )



#pdf(paste(path_output_spec,"Original_Data_Screeplot.pdf", sep=""))
jpeg(paste(path_output_spec,"Original_Data_Screeplot.jpeg", sep=""), units = "cm", width = 10, height = 10, res = 300)
barplot(Eigen_Value, main="Screeplot : variables 2.0")
graphics.off()

jpeg(paste(path_output_spec,"Original_Data_Screeplot2.jpeg", sep=""), units = "cm", width = 10, height = 10, res = 300)
screeplot(PCA, type="lines", main="Screeplot: variables 2.0")
graphics.off()


jpeg(paste(path_output_spec,"PCA_Loadings.jpeg", sep=""), units = "cm", width = 15, height = 15, res = 300)
plot(PCA$x[,"PC1"], PCA$x[,"PC2"],
     xlab = "1st component", ylab = "2nd component",
     main = "Item PCA-Loading", col = "white",
     xlim = c( min(PCA$x[,"PC1"])-0.1,
               max(PCA$x[,"PC1"])+0.1),
     ylim = c( min(PCA$x[,"PC2"])-0.1,
               max(PCA$x[,"PC2"])+0.1))

text(PCA$x[,"PC1"], PCA$x[,"PC2"], variables, cex = 0.8)
segments(0, -1, 0, 1, col = "red", lty = "dotted", lwd = 1)
segments(-1, 0, 1, 0, col = "orange", lty = "dotted", lwd = 1)

graphics.off()

}

#------------------------------------------------------------------------------- 
###11. Targeting

#Item Difficulties
Mean_Difficulty <- mean(apply(Thr_PCM[,-1],1, mean, na.rm = TRUE))
SD_Difficulty <- sd(as.vector(Thr_PCM[,-1]), na.rm = TRUE)
Target_Difficulty <- cbind(Mean_Difficulty, SD_Difficulty)

#Person Abilities  
Mean_Ability <- mean(person_parameters[,1], na.rm = TRUE)
SD_Ability <- sd(person_parameters[,1], na.rm = TRUE)
Target_Ability <- cbind(Mean_Ability, SD_Ability)


Targeting <- cbind(rbind(Target_Difficulty, Target_Ability), c(PSIreport, Alpha))
rownames(Targeting) <- c("Difficulty", "Ability")
colnames(Targeting) <- c("Mean", "SD", "PSI")

write.csv(Targeting, file=paste(path_output_spec,"Targeting.csv", sep=""))


graphics.off()




