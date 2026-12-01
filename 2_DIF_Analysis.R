
#removing gender other for the DIF analysis by gender because of very small case numbers which block the analysis.
DataSet[which(DataSet[, "sex"] == "Other"), "sex"] = NA
 

#DIF analysis partgam

   DIF_Gender_Gamma = partgam_DIF(DataSet[, variables], DataSet[, "sex"], p.adj = "BH")
   write.csv(DIF_Gender_Gamma, paste0(path_output_spec, "DIF_Gamma_Gender.csv"))
   
   DIF_AgeGrp_Gamma = partgam_DIF(DataSet[, variables], DataSet[, "Age_grp"], p.adj = "BH")
   write.csv(DIF_AgeGrp_Gamma, paste0(path_output_spec, "DIF_Gamma_Age_grp.csv"))  

      
if(survey == "all"){   

  DIF_country_Gamma = partgam_DIF(DataSet[, variables], DataSet[, "country"], p.adj = "BH")
  write.csv(DIF_country_Gamma, paste0(path_output_spec, "DIF_Gamma_country.csv"))
   
}
  
  
# SCI_level  
  DIF_SCI_level_Gamma = partgam_DIF(DataSet[, variables], DataSet[, "sci_type"], p.adj = "BH")
  write.csv(DIF_SCI_level_Gamma, paste0(path_output_spec, "DIF_Gamma_sci_type.csv"))
  
  # SCI_degree 
  DIF_SCI_degree_Gamma = partgam_DIF(DataSet[, variables], DataSet[, "sci_degree"], p.adj = "BH")
  write.csv(DIF_SCI_degree_Gamma, paste0(path_output_spec, "DIF_Gamma_sci_degree.csv"))
  
  # # SCI_cause
  DIF_sci_cause_degree_Gamma = partgam_DIF(DataSet[, variables], DataSet[, "sci_cause_type"], p.adj = "BH")
  write.csv(DIF_sci_cause_degree_Gamma, paste0(path_output_spec, "DIF_Gamma_sci_cause.csv"))
 
  # wave
  DIF_wave_degree_Gamma = partgam_DIF(DataSet[, variables], DataSet[, "int"], p.adj = "BH")
  write.csv(DIF_wave_degree_Gamma, paste0(path_output_spec, "DIF_Gamma_wave.csv"))
  

  
#DIF analysis lordif  
 country_ord = lordif(resp.data = DataSet[,variables],  
                           as.factor(DataSet[,"country"]), minCell = 2,
                         pseudo.R2 = "McFadden", alpha = 0.01, criterion = "Beta")
 write.csv(cbind(variables, flag = country_ord$flag, country_ord$stats), paste0(path_output_spec, "Lordif_country.csv"))
 
  
  


