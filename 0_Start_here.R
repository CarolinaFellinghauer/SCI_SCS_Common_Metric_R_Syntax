rm(list = ls())



#*******************************************************************************
###library----------------------

library(missForest)
library(dplyr)
library(purrr)
library(mirt)
library(psych)
library(iarm)
library(missForest)
library(eRm)
library(lordif)
library(missRanger)
library(tidyr)
library(stringr)

#*******************************************************************************
###paths------------------

   
path_data = ""
path_syntax = ""
path_output = ""

#note the function for the single scales should also be able to run the analysis with the coefficients anchored from the equating - to be able to have all the
#fit statistics...

dir.create(paste0(path_data, "Formatted_data/"), showWarnings = FALSE)
path_formated_data = paste0(path_data, "Formatted_data/")

#Data start----------------------

SCI_SCS_dta_all = read.csv(paste0(path_data,  "data.csv"), header = TRUE, sep = ",")
dim(SCI_SCS_dta_all)
colnames(SCI_SCS_dta_all)


SCI_SCS_dta_all = SCI_SCS_dta_all[-which(SCI_SCS_dta_all[, "country"] == "Andorra"), ]

#*******************************************************************************
vars = c("problem_sleep",  "problem_bowel", "problem_urinary", "problem_bladder",  "problem_sexual",  
         "problem_contractures", "problem_spasticity", "problem_pressure", "problem_respiratory",  
         "problem_injury", "problem_circulatory", "problem_dysreflexia", "problem_hypotension", 
         "problem_pain")

#set data to zero

SCI_SCS_dta_all[, vars] = SCI_SCS_dta_all[, vars] - 1


#*******************************************************************************
#!Chose the analysis specifications------------------
#survey is the assessment setting - mainly which country
survey_codes =  unique(SCI_SCS_dta_all[, "country"])


#for(f in 1:length(survey_codes)){

#survey = survey_codes[f] #
survey = "all"
 
#print(f)
  vars = c("problem_sleep",  "problem_bowel", "problem_urinary", "problem_bladder",  "problem_sexual",  
           "problem_contractures", "problem_spasticity", "problem_pressure", "problem_respiratory",  
           "problem_injury", "problem_circulatory", "problem_dysreflexia", "problem_hypotension", 
           "problem_pain")

# Set up
    NameData = "Start" #e.g. paste0("Start_country_", survey) #paste0("Final_anchored_", survey) #"Final", #Start_anchored
    variables =  vars
    IRTmodel = "Rasch"
    Algo = "MML" 
    Survey =  survey # "all" #
    Remove = "plus30"
    Testlet = FALSE
    Anchor = NULL #e.g. "Final" (name of folder of anchor coefficients)
    Andersen = TRUE
    Imputation = TRUE
    UnikID = TRUE
  
    
 if(survey == "all"){

DataSet = SCI_SCS_dta_all

 }else{
  DataSet = SCI_SCS_dta_all[which(SCI_SCS_dta_all[, "country"] == survey), ]
 }

    
Note = "First run, no testlets" #text note to save information regarding analysis.
       

#*******************************************************************************
#check

apply(DataSet[, variables], 2, table, useNA = "always")


#*******************************************************************************
#exclude  cases-----------------------------------------------------------------
##take out cases with too many missing values (> 30%), but by wave... to not count the cases with
#structural missing values

if(Remove == "CC"){
  
 DataSet = DataSet[complete.cases(DataSet[, variables]), ]
 
  }
  
if(Remove == "plus30"){
  

  Out_NA = which(rowSums(apply(DataSet[, variables],2,is.na))>round(length(variables)*0.3))
    if(length(Out_NA)>0){
      DataSet = DataSet[-Out_NA, ]
    }}

    
 if(is.null(Remove)){
   DataSet = DataSet
 }
 

#save the data with the persons excluded for sensitivity analysis?


#*******************************************************************************
#unique ID------------------------------

if(UnikID == TRUE){

  Data_Imp_tibble <- DataSet %>%
    group_by(id_insci) %>%
    slice_sample(n = 1) %>%
    ungroup()
  
  Data_Imp0 = as.data.frame(Data_Imp_tibble)
  
  
}else{
  
  Data_Imp0 = DataSet
 
}


#*******************************************************************************
apply(Data_Imp0[,variables], 2, table, useNA = "always")

DataSet = Data_Imp0


#*******************************************************************************
#add the dummy rows--------------

ID = "id_insci"

PF = c("sex", "age_quest", "age_sci", "country", "sci_type", "sci_degree", "sci_cause_type", "WHO", "Regions", "Nbr_TTT", "int")

#add extreme dummies to anchor analysis if not already in the data
source(paste0(path_syntax, "Add_Dummy_Rows.r"))

#*******************************************************************************
#data check
apply(Data_Imp0[,variables], 2, table, useNA = "always")


#*******************************************************************************

DataSet[, variables] = apply(DataSet[, variables], 2, as.integer)

if(survey == "all"){
write.csv(DataSet, paste0(path_data, "Data_before_imputation.csv"))
}

#imputation-------------

if(Imputation == TRUE){
  
   DataSet[,variables] = apply(DataSet[, variables], 2, as.integer)
   DataSet[,"age_quest"] = as.numeric(DataSet[, "age_quest"])
   DataSet[,"sex"] = as.factor(DataSet[,"sex"])
   DataSet[,"country"] = as.factor(DataSet[,"country"])
   DataSet[,"WHO"] = as.factor(DataSet[,"WHO"])
   DataSet[,"Regions"] = as.factor(DataSet[,"Regions"])
   DataSet[,"age_sci"] = as.numeric(DataSet[,"age_sci"])
   DataSet[,"sci_type"] = as.factor(DataSet[,"sci_type"])
   DataSet[,"sci_degree"] = as.factor(DataSet[,"sci_degree"])
   DataSet[,"sci_cause_type"] = as.factor(DataSet[,"sci_cause_type"])
   DataSet[,"marital_status"] = as.factor(DataSet[,"marital_status"])
   DataSet[,"Nbr_TTT"] = as.ordered(DataSet[,"Nbr_TTT"])
   DataSet[,"int"] = as.factor(DataSet[,"int"])   
  
   
  set.seed(091075)
  Data_Imp = as.data.frame(missRanger(
  DataSet[,c(variables, PF)]))
  
  #check ranges and cut out extremes
  Data_Imp[, variables] = apply(Data_Imp[, variables],2,round)
  
  if(max(Data_Imp[, variables]) > 4 | min(Data_Imp[, variables]) < 0){
  warning("Item ratings are out of range - Adjust!")  
  }
  
  #redo the age age groups
  
  # 
  # 0-29, 30-59, and 60 INsci international datasets
  #https://www.thelancet.com/journals/lanhl/article/PIIS2666-7568(21)00115-X/fulltext
  Data_Imp[, "Age_grp"] = cut(as.numeric(Data_Imp[,"age_quest"]), breaks = c(15, 30, 45, 60, 120), 
                              include.lowest = TRUE, right = FALSE)
  table(Data_Imp$Age_grp)
  
  Data_Imp = cbind(id_insci = DataSet[, "id_insci"], Data_Imp)
  
}else{
  
  Data_Imp =  DataSet[,c(ID, variables, PF)]
  
    Data_Imp[, "Age_grp"] = cut(as.numeric(Data_Imp[,"age_quest"]), breaks = c(15, 30, 45, 60,120), 
                              include.lowest = TRUE, right = FALSE)

  }


apply(Data_Imp[, variables], 2, table, useNA = "always")

#*******************************************************************************
#start Rasch--------------------------


  dir.create(paste0(path_output, IRTmodel, "/"), showWarning = FALSE)
  path_output_gen = paste0(path_output, IRTmodel, "/")

  dir.create(paste(path_output_gen, 
                 NameData, 
                 sep=""), showWarning = FALSE)

  path_output_spec = paste(path_output_gen, NameData, "/", sep="")

# Dta Paper---------------

  write.table(Note, paste(path_output_spec,"/Note.txt",sep=""))
  write.csv(Data_Imp, paste(path_output_spec, "Data_for_analysis.csv", sep = ""))


##create one dataset and filter out the patient situation if needed.
  data.All = as.data.frame( Data_Imp)



if(Testlet == TRUE){
  source(paste(path_syntax, "MakeTestlets.r", sep = ""))
}
  



#little start check
  apply(data.All[, variables], 2, table)


#
  DataSet = data.All

if(Algo == "MML"){
  source(paste(path_syntax, "1_Rasch_Analysis_MML.r", sep = ""))
}

  


#print(f)  

  if(survey != "all"){
    
    source(paste(path_syntax, "2_DIF_Analysis_countries.r", sep = ""))
    
    
  }else{
 
    source(paste(path_syntax, "2_DIF_Analysis.r", sep = ""))
   
  }


#} #closing the by-country loop

 




