

#install.packages("ForCausality")
#install.packages("causaldata")


library(ForCausality)
library(causaldata)

data(package = "ForCausality")
#---------------------------------------------------------------------------------------Data set of "ForCausality"

Benzene_df      #Benzene Exposure and Chromosome Damage Data
#Cloth_df        #Clothianidin Concentration in Maize Plants
Colon_df        #Chemotherapy Data for Stage B/C Colon Cancer
Gbsg_df         #Breast Cancer Prognostic Data (German Breast Cancer Study Group)
#Lead_df         #Lead Exposure Data
#Mouse_df        #Mouse Cancer Trial Data
#Pain_df         #Chronic Pain Clinical Trial Data
Periodontal_df  #Periodontal Disease Data
Pph_df          #External Control Trial Data for Post-partum Hemorrhage
#Resp_df         #Respiratory Disorder Clinical Trial Data
Rotterdam_df    #Breast Cancer Prognostic Data (Rotterdam Study)
Sebor_df        #Seborrheic Dermatitis Clinical Trial Data
#Skin_df         #Skin Condition Clinical Trial Data
SmokeH_df       #Smoking and Homocysteine Data
Stroke_df       #Ischemic Stroke Case-Control Data
#Thiam_df        #Thiamethoxam Application and Crop Yield Data
#Udca_df         #Ursodeoxycholic Acid Trial Data

df <- Stroke_df
data(df)


#-----------------------------------------------------------------------------------------Data set of causaldata
data(package = "causaldata")
#data("nhefs")
nhefs
View(nhefs_codebook)

# qsmk: QUIT SMOKING BETWEEN 1ST QUESTIONNAIRE AND 1982
# wt82_71: Weight change
