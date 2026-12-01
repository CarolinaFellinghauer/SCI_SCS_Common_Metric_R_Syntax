# 
library(iarm)


#removing gender other for the DIF analysis because of small case numbers which block the analysis.

DataSet[which(DataSet[, "sex"] == "Other"), "sex"] = NA
 
  DIF_Gender_Gamma = partgam_DIF(DataSet[, variables], DataSet[, "sex"], p.adj = "BH")
  write.csv(DIF_Gender_Gamma, paste0(path_output_spec, "DIF_Gamma_Gender.csv"))
   
  #Age_grp   
  DIF_AgeGrp_Gamma = partgam_DIF(DataSet[, variables], DataSet[, "Age_grp"], p.adj = "BH")
  write.csv(DIF_AgeGrp_Gamma, paste0(path_output_spec, "DIF_Gamma_Age_grp.csv"))
 
  #SCI_type
  DIF_SCI_level_Gamma = partgam_DIF(DataSet[, variables], DataSet[, "sci_type"], p.adj = "BH")
  write.csv(DIF_SCI_level_Gamma, paste0(path_output_spec, "DIF_Gamma_sci_type.csv"))
  
  #SCI_degree 
  DIF_SCI_degree_Gamma = partgam_DIF(DataSet[, variables], DataSet[, "sci_degree"], p.adj = "BH")
  write.csv(DIF_SCI_degree_Gamma, paste0(path_output_spec, "DIF_Gamma_sci_degree.csv"))
  
 
  # wave
  if( length(table(DataSet[, "int"])) == 2){
    DIF_wave_Gamma = partgam_DIF(DataSet[, variables], DataSet[, "int"], p.adj = "BH")
    write.csv(DIF_wave_Gamma, paste0(path_output_spec, "DIF_Gamma_wave.csv"))
    }
  

 
