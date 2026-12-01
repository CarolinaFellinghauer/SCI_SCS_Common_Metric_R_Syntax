

#CML-------------------------------------------------------------

if(Algo == "CML"){
  
#CML is not available for anchored analyses


}  


#MML ----------------------------  
  
if(Algo == "MML"){
 
  
# #Testlet 1 Urinary Tract Infection, Bladder, Bowel
data.All[, "Testlet_1"] = rowSums(data.All[, c("problem_bowel", "problem_bladder", "problem_urinary")], na.rm= TRUE)

# #

# #Testlet 2 Pain and Sleep
data.All[, "Testlet_2"] = rowSums(data.All[, c("problem_pain", "problem_sleep")], na.rm= TRUE)

#  #

# #Testlet 3 Spasticity and contractures
data.All[, "Testlet_3"] = rowSums(data.All[, c("problem_spasticity", "problem_contractures")], na.rm = TRUE)
  

# # Testlet 4 dysreflex and hypotension 
data.All[, "Testlet_4"] = rowSums(data.All[, c("problem_dysreflexia", "problem_hypotension", "problem_respiratory")], na.rm = TRUE)


# # Testlet 5 pressure, circulation, injury 
data.All[, "Testlet_5"] = rowSums(data.All[, c("problem_injury", "problem_circulatory", "problem_pressure")], na.rm = TRUE)


variables =  c("problem_sexual",
"Testlet_1", "Testlet_2", "Testlet_3", "Testlet_4", "Testlet_5")   
  
  
  
}  


