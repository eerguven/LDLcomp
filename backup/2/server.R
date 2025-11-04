library(caret)
library(dplyr)
library(shinyBS)
library(data.table)
library(jsonlite)
library(shinyWidgets)
library(shinyjs)
library(rsconnect)
library(earth)
library(randomForest)
library(xgboost)
library(kernlab)

# For calculation risk point
load("low_risk.RData")
load("high_risk.RData")
load("intervention.RData")
load("datas/rdata.Rdata")

# usernames and passwords
credentials <- data.frame(
  user = c("1", "shinymanager"), # mandatory
  password = c("1", "1"), # mandatory
  start = c("2019-04-15"), # optinal (all others)
  expire = c(NA, "2023-12-31"),
  admin = c(FALSE, TRUE),
  comment = "Simple and secure authentification mechanism 
  for single ‘Shiny’ applications.",
  stringsAsFactors = FALSE
)

options = 
  list(
    dom = 'Blfrtip',
    buttons = c('copy', 'csv', 'excel', 'pdf', 'print'),
    lengthMenu = list(c(10, 30, 50, -1),
                      c('10', '30', '50', 'All')),
    paging = T,columnDefs =  list(list(className = 'dt-center',targets="_all")))

getDelimeter <- function(fileSep){ 
  delimiter <- " "
  if(fileSep == 1){
    delimiter <- ","
  }else if(fileSep == 2){
    delimiter <- "\t"
  }else if(fileSep == 3){
    delimiter <- ";"
  }else if(fileSep == 4){
    delimiter <- " "
  }
  return(delimiter)
}



# Function to find a specific person in the matrix based on multiple criteria
find_person <- function(matrix, smoker, age, gender, BloodPressure, TotalCholestrol) {
  found_person <- NULL
  
  for (person in matrix) {
    if (
      person$smoker == smoker &&
      person$age == age &&
      person$gender == gender &&
      person$BloodPressure == BloodPressure &&
      person$TotalCholestrol == TotalCholestrol
    ) {
      found_person <- person
      break
    }
  }
  
  return(found_person)
}


check_country_risk <- function(country) {
  # a function that takes country name as a parameter
  # it returns high risk matrix or low risk matrix according to country name
  
  low_risk_countries <- c(
    "Austria", "Belgium", "Cyprus", "Denmark", "Finland", "France", "Germany",
    "Greece", "Iceland", "Ireland", "Israel", "Italy", "Luxembourg", "Netherlands",
    "Norway", "Malta", "Portugal", "Slovenia", "Spain", "Sweden", "Switzerland", "UK"
  )
  
  high_risk_countries <- c(
    "Albania", "Algeria", "Armenia", "Bosnia and Herzegovina", "Croatia", "Czech Republic",
    "Estonia", "Hungary", "Latvia", "Lebanon", "Libya", "Lithuania", "Montenegro",
    "Morocco", "Poland", "Romania", "Serbia", "Slovakia", "Tunisia", "Turkey"
  )
  
  
  # check country whether it is in the low risk countries or high risk
  if (country %in% low_risk_countries) {
    result <- "low_risk"
    return(result)
  }else {
    result <- "high_risk"
  }
  return(result)
}

#### UNIT RELATED
convert_unit_mgd_to_mmol <- function(ldl_mgdl){
  # It converts total serum cholesterol, HDL, and LDL from mg/dl to mmol/L
  return(ldl_mgdl * 0.0259)
}
convert_unit_trig <- function(trig_mgdl){
  # It converts triglyceride from mg/dl to mmol/L
  return(trig_mgdl * 0.0113)
}
convert_unit_mmol_to_mgdl <- function(mmol){
  # It converts total serum cholesterol, HDL, and LDL from mmol/L to mg/dl for HDL, TC, and LDL
  return(mmol * 38.67)
}
convert_unit_trig_mmol_to_mgdl <- function(mmol){
  # It converts  from mmol/L to mg/dl for TG
  return(mmol * 88.57)
}


custom_round <- function(number) {
  # round a number 
  # if its decimal part is equal or bigger than 0.5, then number rounded its ceiling
  if(number > 7){
    return(7)
  }
  if(number < 4){
    return(4)
  }
  
  
  decimal_part <- number - floor(number)  # Extract the decimal part of the number
  
  if (decimal_part >= 0.5) {
    rounded_number <- ceiling(number)
  } else {
    rounded_number <- floor(number)
  }
  
  return(rounded_number)
}


convert_cholesterol <- function(cho_unit){
  # It converts total cholesterol unit from mg/dL to mmol/L
  converted_unit <- cho_unit / 38.67
  # round the number
  converted_unit <- custom_round(converted_unit)
  
  return(converted_unit)
  
}

convert_smoking_boolean <- function(smoke){
  if(smoke == "Yes"){
    return(TRUE)
  }else{
    return(FALSE)
  }
}




convert_blood_pressure <- function (bp) {
  # make blood pressure simpler 
  # "180+", "160-179","140-159","120-139" 
  #  180     160       140       120
  if(bp == "180+"){
    converted_bp <- 180
  }
  else if(bp == "160-179"){
    converted_bp <- 160
  }
  else if(bp == "140-159"){
    converted_bp <- 140
  }
  else {
    converted_bp <- 120
  }
  
}
convert_age <- function(age){
  # 40-49", "50-54","55-59","60-64","65-69","70+
  # 40       50      55      60      65
  
  if(age == "40-49"){
    converted_age <- 40
  }
  else if(age == "50-54"){
    converted_age <- 50
  }
  else if(age == "55-59"){
    converted_age <- 55
  }
  else if(age == "60-64"){
    converted_age <- 60
  }
  else if(age == "65-69"){
    converted_age <- 65
  }
  else {
    converted_age <- 70
  }
  
}


show_error <- function(errorType) {
  # Shows an error dialog window
  
  # default error message
  titleErr <- "Error"
  descriptionErr <-  "Unknown Error Occurred!"
  
  
  # Type of error
  if(errorType == "estValue") {
    titleErr <- "ERROR!"
    descriptionErr <- "Provided est value cannot be negative!"
    
    
  }
  else if(errorType == "noMethodProvided") {
    
    titleErr <- "ERROR!"
    descriptionErr <- "No methods provided!"
    
    
  }
  
  
  
  

  
  
  # Dialog window 
  # shinyWidgets library is used
  show_alert(
    title = titleErr,
    text = descriptionErr,
    type = "error",
    btn_labels = "OK",
    btn_colors = "#3085d6",
    html = FALSE,
    closeOnClickOutside = FALSE,
    showCloseButton = FALSE,
    width = NULL,
    session = shiny::getDefaultReactiveDomain()
  )
}

show_interpretation_dialog_window <- function(numberColour, headerLeft, headerRight, description) {
  
  
  
  # list of colours 
  # 1. red -> ff0000
  # 2. orange -> f68511 
  # 3. light_green -> aad816
  # 4. medium_green -> 27bb36
  # 5. dark_green -> 008f5d
  # 6. bluish_green -> 00b894
  # 7. blue -> 33c5e8
  # 8. dark_red -> 8B0000
  # 9. colours[9] = yellow -> FFBF00
  
  colourList <- c("ff0000", "f68511", "aad816", "27bb36" , "008f5d", "00b894", "33c5e8", "8B0000","FFBF00")
  # A function that takes colour and est value as a parameter
  # returns interpretation pages html code with respect to given color and est value
  
  numberColour <- as.numeric(numberColour)

  htmlCode <- sprintf('<!DOCTYPE html>
<html>
<head>
  <link href="https://fonts.googleapis.com/css2?family=Roboto:wght@300&display=swap" rel="stylesheet">
  <style>
    /* Define styles for the section */
    .results-section {
      background-color: #%s; /* Set the desired background color to green */
      padding: 20px; /* Add some padding for spacing */
      color: white; /* Set the text color to white */
      font-family: "Roboto", sans-serif; /* Use the "Roboto" font from Google Fonts */
      display: flex; /* Use flexbox to align elements horizontally */
      justify-content: space-between; /* Place elements at each end of the flex container */
      align-items: center; /* Center elements vertically */
    }

    /* Define styles for the Est Value */
    .est-value {
      font-size: 36px; /* Set the desired font size for Est Value */
      font-weight: bold; /* Make the Est Value bold */
      text-align: right; /* Right-align Est Value */
      text-shadow: 2px 2px 4px rgba(0, 0, 0, 0.4); /* Add the shadow effect behind the text */
    }

    /* Define styles for the title (Result:) */
    .results-title {
      font-size: 36px; /* Set the same font size as Est Value */
      font-weight: bold; /* Make the title bold */
      text-align: left; /* Left-align Result: */
      text-shadow: 2px 2px 4px rgba(0, 0, 0, 0.4); /* Add the shadow effect behind the text */
    }

    /* Define styles for the description text */
    .results-description {
      font-size: 16px; /* Set a relatively smaller font size for the description */
      background-color: #%s; /* Set the same green background color */
      padding: 10px; /* Add some padding for spacing within the description */
      color: white; /* Set the text color to white */
      text-shadow: 2px 2px 4px rgba(0, 0, 0, 0.4); /* Add the shadow effect behind the text */
      box-shadow: 0px 5px 10px 0px rgba(0, 0, 0, 0.5)
      
    }
  </style>
</head>
<body>
  <div class="results-section">
    <div class="results-title">%s</div>
    <div class="est-value">%s</div>
  </div>
  
  <div class="results-description">%s</div>
</body>
</html>

',  colourList[numberColour], colourList[numberColour],headerLeft, headerRight, description)
  
  return(htmlCode)
  
}





estimations <- function(TC,
                        TG,
                        HDL,
                        method =  c("Friedewald","Sampson","Martin",
                                    "Vujovic","Anandraja",
                                    "Ahmadi","Puavillai","Teerakanchana",
                                    "Delong","Rao","MFE","Hattori","Cordova","Chen",
                                    "Caspian_Formula","Hata","Tsai","Calibrated_Tsai","TMR" ,"Balal","Gowda")){
  
  TOTAL <- data.frame(row.names = paste(1:length(TC)))
  non_HDL <- TC - HDL
  ## Non-HDL Categorization -------------------
  nonHDL_catergory <- data.frame(cut(non_HDL,breaks = c(0,99.99,129.99,159.99,189.99,219.99,9000), labels = paste(1:6)))
  TG_Cat_Adj_Factor <- data.frame(cut(TG, breaks = c(7,49.99,56.99,61.99,66.99,71.99,75.99,79.99,83.99,87.99,92.99,96.99,
                                                     100.99,105.99,110.99,115.99,120.99,126.99,132.99,138.99,146.99,154.99,
                                                     163.99,173.99,185.99,201.99,220.99,247.99,292.99,399.99,13975 ),
                                      include.highest=FALSE,labels = paste(1:30)))
  
  ## Friedewald ------------------------------------------------------
  
  if ("Friedewald" %in% method ){
    Friedewald   <- TC - HDL  - TG/5 
    if("Balal" %in% method){
      Balal <- 8.018 + 0.99 * Friedewald
      TOTAL$Balal <- Balal
      
    }
    TOTAL["Friedewald"] <- Friedewald
    
  }
  
  
  ## Sampson-------------------------------------------------------------
  
  if ("Sampson" %in% method){
    non_HDL <- TC - HDL
    Sampson  <- TC/0.948  - HDL/0.971 - (TG/8.56 + TG * non_HDL/2140 - TG^2 /16100) - 9.44
    TOTAL$Sampson <- Sampson
    
  }
  
  
  if("Martin_Hopkins" %in% method){
    load("data/martin_table.rda")
    Martin_USA<- c()
    for (i in 1:length(TC)){
      Martin = TC[i] - HDL[i] - TG[i] / martin_table[TG_Cat_Adj_Factor[i,1],nonHDL_catergory[i,1]]
      Martin_USA <- c(Martin_USA, Martin)
    }
    TOTAL$Martin_Hopkins <- Martin_USA
    
  }
  
  ## Tsai --------------------------------------------------------
  
  if ( "Tsai" %in% method){
    Tsai <- TC - HDL - TG/8
    TOTAL$Tsai <- Tsai
    
    if ("Calibrated_Tsai" %in% method){
      Cal_TF <- 0.276 + 0.997 * (Tsai)
      TOTAL$Calibrated_Tsai <- Cal_TF
      
    }
  }
  
  if ( "TMR" %in% method ){
    TMR <- 0.988 * TC - 0.853 *(HDL) - 0.107 * TG - 8.703 
    TOTAL$Tsai_mul_Reg <- TMR
    
  }
  
  if ("Gowda" %in% method){
    Gowda <- (TC * 0.88) - (TG * 0.02) - (HDL * 0.3) - 37.48
    TOTAL$Gowda <- Gowda
    
  }
  
  if ("Vujovic" %in% method){
    Vujovic  <- TC - HDL  - (TG/6.85)
    TOTAL$Vujovic <- Vujovic
  }
  
  if ("Anandraja" %in% method){
    Anandraja   <- (TC * 0.9)  - (0.9 * TG/5) - 28
    TOTAL$Anandraja <- Anandraja
  }  
  
  if("Ahmadi" %in% method){
    Ahmadi  <- TC/1.19 + TG/1.9 - HDL/1.1 - 38
    TOTAL$Ahmadi <- Ahmadi
  }
  
  if("Puavillai" %in% method){
    Puavillai  <- (TC- HDL)   - (TG/6)
    TOTAL$Puavillai <- Puavillai
  }
  
  if("Teerakanchana" %in% method){
    Teerakanchana   <- (TC * 0.91) - (0.634 * HDL) - (0.111 * TG) - 6.755
    TOTAL$Teerakanchana <- Teerakanchana
  }
  
  if("Delong" %in% method){
    Delong       <- (TC - HDL)  - (0.16 * TG)
    TOTAL$Delong <- Delong
  }
  
  
  if("Rao" %in% method){
    Rao  <- ((4.7 * TC) - (4.364 * HDL) - TG)/4.487
    TOTAL$Rao <- Rao
  }
  
  ## MFE : Modified-Friedwald Equation.-----------------------------------------
  
  if("MFE" %in% method){
    MFE  <- -2.421 + (0.752 * TC ) - (0.047 * TG ) - (0.350 * HDL)
    TOTAL$MFE <- MFE
  }
  
  if ("Hattori" %in% method){
    Hattori <- (TC * 0.94) - (HDL * 0.94) - (TG * 0.19)
    TOTAL$Hattori <- Hattori
  }
  
  if ("Cordova" %in% method){
    Cordova  <- (TC - HDL) * 0.7516
    TOTAL$Cordova <- Cordova
  }
  
  if ("Chen" %in% method){
    Chen  <- (TC*0.9)  - (HDL*0.9) - (TG * 0.1)
    TOTAL$Chen <- Chen
  }
  
  if ("Caspian_Formula" %in% method){
    Caspian_Formula <- (TC * 0.97)- (HDL * 0.93)- (0.19 * TG)
    TOTAL$Caspian_Formula  <- Caspian_Formula
  }
  
  if("Hata" %in% method){
    Hata4 <- TC - HDL - TG/4
    TOTAL$Hata4 <- Hata4
    
  }
  TOTAL[TOTAL < 0 ] <- NA
  return(TOTAL)
}

ml_estimated <- function(data, method = c("gbm", "knn", "svr", "cart", "enet",
                                          "lasso", "lm", "mars", "nnr",
                                          "rf", "xgb"),session){
  trainModel<- session$userData$loadData
  
  total <- data.frame(row.names = paste(1:length(data$TC)))
  if("gbm" %in% method){
    total["Stochastic_Gradient_Boosting"] <- predict(trainModel$gbm_tune_fit, newdata = data)
  } 
  
  if("knn" %in% method){
    total["k_Nearest_Neighbors"] <- predict(trainModel$knn_tune, newdata = data)
  }
  
  if("svr" %in% method){
    total["Support_Vector_Machines_with_Radial_Basis_Function_Kernel"] <- predict(trainModel$svm_tune, newdata = as.matrix(data))
  }
  
  if("cart" %in% method){
    total["CART"] <- predict(trainModel$cart_tune, newdata = data)
  }
  
  if("enet" %in% method){
    total["Elastic_Net"] <- predict(trainModel$enet_tune, newdata = data)
  }
  
  if("lasso" %in% method){
    
    total["Lasso_Regression"] <- predict(trainModel$lasso_tune, newdata = data)
  }
  
  if("lm" %in% method){
    
    total["Linear_Regression"] <- predict(trainModel$lm_val_fit, newdata = data)
  }
  
  if("mars" %in% method){
    
    total["Multivariate_Adaptive_Regression_Spline"] <- predict(trainModel$mars_tune_fit, newdata = data)
    # total$Model2
  }
  
  if("nnr" %in% method){
    
    total["Bayesian_Regularized_Neural_Networks"] <- predict(trainModel$nnr_tune, newdata = data)
  }
  
  if("rf" %in% method){
    
    total["Random_Forest"] <- predict(trainModel$rf_tune, newdata = data)
  }
  
  if("xgb" %in% method){
    total["eXtreme_Gradient_Boosting"] <- predict(trainModel$xgb_tune_fit, as.matrix(data))
  }
  return(total)
}
getGuid <- function(){
  baseuuid <- paste(sample(c(letters[1:6],0:9),30,replace=TRUE),collapse="")
  
  paste(
    substr(baseuuid,1,8),
    
    substr(baseuuid,9,12),
    
    "4",
    substr(baseuuid,13,15),
    
    sample(c("8","9","a","b"),1),
    substr(baseuuid,16,18),
    "-",
    substr(baseuuid,19,30),
    sep="",
    collapse=""
  )
}
getModal <- function(method)
{
  modal <- data.frame(title = "", body = "")
  if (method == "Friedewald"){
    modal$title = "Friedewald Equation"
    modal$body = "friedewald.png"
    modal$color = "blue"
    modal$image = TRUE
  } 
  
  if (method == "Sampson"){
    modal$title = "Sampson Equation"
    modal$body =  '\\begin{array}{cc} a & b \\\\ c & d \\end{array}'
    modal$color = "blue"
    modal$image = TRUE
  } 
  if (method == "Martin_Hopkins"){
    modal$title = "Martin/Hopkins Equation"
    
    modal$body = "sampson.png"
    modal$color = "blue"
    modal$image = TRUE
  } 
  if (method == "Vujovic"){
    modal$title = "Vujovic Equation"
    modal$body = "TC- HDL - TG/5"
    modal$color = "blue"
  }
  if (method == "Anandraja"){
    modal$title = "Anandraja Equation"
    modal$body = "TC- HDL - TG/5"
    modal$color = "blue"
  }
  if (method == "Ahmadi"){
    modal$title = "Ahmadi Equation"
    modal$body = "TC- HDL - TG/5"
    modal$color = "blue"
  }
  if (method == "Puavillai"){
    modal$title = "Puavillai Equation"
    modal$body = "TC- HDL - TG/5"
    modal$color = "blue"
  } 
  if (method == "Teerakanchana"){
    modal$title = "Teerakanchana Equation"
    modal$body = "TC- HDL - TG/5"
    modal$color = "blue"
  }
  if (method == "Delong"){
    modal$title = "Delong Equation"
    modal$body = "TC- HDL - TG/5"
    modal$color = "blue"
  }
  if (method == "Rao"){
    modal$title = "Rao Equation"
    modal$body = "TC- HDL - TG/5"
    modal$color = "blue"
    modal$image = TRUE
  }
  if (method == "MFE"){
    modal$title = "MFE Equation"
    modal$body = "TC- HDL - TG/5"
    modal$color = "blue"
  } 
  
  return(modal)
}

description_based_on_est <- function(est){

  if(est < 100){
    # Optimal
    range <- "<100"
    Classification <- "optimal" 
  }else if(100 <= est && est <= 129){
    # Near optimal/above optimal
    range <- "100-129"
    Classification <- "near optimal/above optimal"
  }else if(130 <= est && est <= 159){
    #	Borderline high
    range <- "130-159"
    Classification <- "borderline high"
  }else if(160 <= est && est <= 189){
    # High
    range <- "160-189"
    Classification <- "high"
  }else {
    # >=190 
    range <- ">=190" 
    Classification <- " very-high"
  }
  description <- sprintf("Your estimated LDL value is %s. <br> Since your LDL is in %s, ATP III Classification of LDL: %s
                         <br>For detailed calculation, please use the detailed interpretation button below.
                         ", est, range, Classification)
  return(description)
}




evaluate_estimated_value <- function(est){
  #     ## 1. colours[1] = red 
  #     ## 2. colours[2] = orange 
  #     ## 3. colours[3] = light_green 
  #     ## 4. colours[4] = medium_green 
  #     ## 5. colours[5] = dark_green 
  #     ## 6. colours[6] = bluish_green 
  #     ## 7. colours[7] = blue
  #     ## 8. colours[8] = dark red 
  #     ## 9. colours[9] = yellow
  
  if(est < 100){
    # Optimal
    numberColour <- 6 # bluish_green
  }else if(100 <= est && est <= 129){
    # Near optimal/above optimal
    numberColour <- 9  # yellow
  }else if(130 <= est && est <= 159){
    #	Borderline high
    numberColour <- 2 # orange
  }else if(160 <= est && est <= 189){
    # High
    numberColour <- 1 # red
  }else {
    # >=190 
    numberColour <- 8 # dark red
  }
  return(numberColour)
}




getModalBody <- function(method,est, input){
  est <- as.numeric(est)
 
  numberColour <- evaluate_estimated_value(est) 
  description <- description_based_on_est(est)
  
  # numberColour, headerLeft, headerRight, description
  headerLeft <- "Result:"
  htmlCode <- show_interpretation_dialog_window(numberColour,headerLeft,est,description )
  
  uiOutputs <- list(
    HTML(htmlCode)
  )

  
  return(uiOutputs)

}

# Function to find a specific intervention point in the matrix based on multiple criteria
find_intervention_point <- function(matrix, ldlc, cvRisk) {
  found_intervention <- NULL
  
  for (intervention in matrix) {
    if (
      intervention$ldlc == ldlc &&
      intervention$cvRisk == cvRisk
    ) {
      found_intervention <- intervention
      break
    }
  }
  
  return(found_intervention)
}

format_ldlc <- function(ldlc){
  formatted_ldlc <- NULL
  if(ldlc < 55){
    formatted_ldlc <- "<55"
  }else if(55 <= ldlc && ldlc < 70){
    formatted_ldlc <- "55<70"
  }else if(70 <= ldlc && ldlc < 100){
    formatted_ldlc <- "70<100"
  }else if(100 <= ldlc && ldlc < 116){
    formatted_ldlc <- "100<116"
  }else if(116 <= ldlc && ldlc < 190){
    formatted_ldlc <- "116<190"
  }else if(190 <= ldlc){
    formatted_ldlc <- "190<"
  }else {}
}

format_cv_risk <- function(cvrisk){
  formatted_cv_risk <- NULL
  
  if(cvrisk < 1){
    formatted_cv_risk <- "<1"
  }else if(1 <= cvrisk && cvrisk < 5){
    formatted_cv_risk <- "1-5"
  }else if(5 <= cvrisk && cvrisk < 10){
    formatted_cv_risk <- "5-10"
  }else if(10 <= cvrisk){
    formatted_cv_risk <- "10<"
  }else{} 
}

# a function for evaluating risk point
# it returns a interpretation text
interpret_risk_point <- function(riskPoint){
  interpretation <- ""
  if(riskPoint < 3){
    interpretation <- "Since your interpretation score is below 3. Your cardiovascular risk category: Low-risk"
  }else if(riskPoint >= 3 && riskPoint <= 4){
    interpretation <- "Since your interpretation score is between 3-4. Your cardiovascular risk category: Moderate-risk"
  }else if(riskPoint >= 5 && riskPoint <= 9){
    interpretation <- "Since your interpretation score is between 5-9. Your cardiovascular risk category: High-risk"
  }else{
    interpretation <- "Since your interpretation score is higher than 10. Your cardiovascular risk category: Very-high-risk"
  }
  return(interpretation)
}
# description text of detailed interpretation
description_of_detailed_interpretation <- function(point, interpreted_risk_point, class){
  description <- sprintf(' 
                          Your cardiovascular risk score is %s%%. <br>
                          %s <br>
                          Lifestyle intervention: Consider adding drug if uncontrolled <br>
                         <br> <p>From&nbsp;<a href="https://academic.oup.com/eurheartj/article/41/1/111/5556353" target="_blank" rel="noopener">2019 ESC/EAS Guideline</a></p>', point, interpreted_risk_point)
  return(description)
}

# interpret advice point 
interpret_advice_point <- function(advicePoint,point,interpreted_risk_point, class ){
  if (advicePoint == 1){
    numberColour <- 6 # bluish_green
    # description text
    description <- description_of_detailed_interpretation(point, interpreted_risk_point, class)
    
  }else if(advicePoint == 2){
    numberColour <- 9  # yellow 
    # description text
    description <- description_of_detailed_interpretation(point, interpreted_risk_point, class)
  }else if(advicePoint == 3){
    numberColour <- 8 # dark red
    # description text
    description <- description_of_detailed_interpretation(point, interpreted_risk_point, class)
  }
  
  result <- list(numberColour,description)
  return(result)
}

get_modal_body_detailed <- function(est, input){
  est <- as.numeric(est)
  
  # Get input data
  smokingStatus <- convert_smoking_boolean(input$SelectSmoking)
  ageStatus <- input$SelectAge
  ageStatus <- as.numeric(convert_age(ageStatus)) # convert age from string to numeric
  gender <- input$SelectGender
  bp <- input$SelectBloodPressure
  bp <- as.numeric(convert_blood_pressure(bp)) # convert blood pressure from string to numeric
  tc <-  convert_cholesterol(input$numericTC)  # make conversion to fit table
  country <- input$SelectCountry
  # check country's risk
  country_type <- check_country_risk(country)
  
  # find person according to country type
  if(country_type == "low_risk"){
    target_person <- find_person(combined_matrix_low_risk, smokingStatus, ageStatus,gender, bp,tc)
  }else{
    target_person <- find_person(combined_matrix_high_risk, smokingStatus, ageStatus,gender, bp,tc)
  }
  
  
  # find person's risk point
  # assign 
  point <- target_person$point
  interpreted_risk_point <- interpret_risk_point(point)
  
  formatted_ldlc <- format_ldlc(est)
  formatted_cv_risk <- format_cv_risk(point)
  
  
  # evaluate intervention point based on CV Risk and LDL-C level
  find_intervention_values <- find_intervention_point(intervention_matrix, ldlc = formatted_ldlc, cvRisk = formatted_cv_risk)
  
  
  interpreted_advice_point <- interpret_advice_point(find_intervention_values$advicePoint,point,interpreted_risk_point, find_intervention_values$classLevel)
  numberColour <- interpreted_advice_point[1]
  description <- interpreted_advice_point[2]
  
  
  

  
  headerLeft <- "Primary Prevention" # header left side text
  headerRight <- ""       # header right side text
  
  htmlCode <- show_interpretation_dialog_window(numberColour,headerLeft, headerRight,description)
  uiOutputs <- list(
    HTML(htmlCode)
    
  )
  
  
 
  
  return(uiOutputs)

}














createShowPlot <- function(data){
  # Sliding dialog window and close button
  jsCode <- "
  shinyjs.showSlidingModal = function() {
    $('#modalDialog')
      .slideDown('fast')
      .css('display', 'flex');
  }
  
  shinyjs.hideSlidingModal = function() {
    $('#modalDialog').slideUp('fast', function() {
      shinyjs.hideModal();
    });
  }
  "
  # Run the JavaScript code
  shinyjs::runjs(jsCode)
  
  
  name <- row.names(data)
  data <- data.frame(name = as.factor(name), est = as.numeric(data))
  
  ggplot2::ggplot(data, aes(x=name, y=est, group = 1, color = "tomato")) + 
    ggplot2::geom_line(size = 2)+ ggplot2::ggtitle("Graph")+
    ggplot2::geom_point(size =3)+
    ggplot2::theme_classic()+
    ggplot2::theme(plot.title = ggplot2::element_text(size = 10)) +
    ggplot2::theme(text = ggplot2::element_text(size = 10)) +
    ggplot2::theme(axis.text.x = ggplot2::element_text(size = 10))+
    ggplot2::theme(axis.text.y = ggplot2::element_text(size = 10))

}
# This function will create the buttons for the datatable, they will be unique
shinyInput <- function(FUN, len, id, ...) {inputs <- character(len)
for (i in seq_len(len)) {
  inputs[i] <- as.character(FUN(paste0(id, i), ...))}
inputs
}





check_guideline <- function(input){
  # check which guideline is selected
  # 1 <- 2019 ESC/EAS
  # 2 <- 2019 ACC/AHA
  # 3 <- 2021 TEMD
  if(input$select_guideline == "2019 ESC/EAS"){
    return(1)
  }
  if(input$select_guideline ==  "2019 ACC/AHA"){
    return(2)
  }
  
  if(input$select_guideline ==  "2021 TEMD"){
    return(3)
  }
}



generate_div_content_for_interpretation <- function(inputId, label, choices, selected){
  # This function for creating div and get input from the user
  div <- tags$div(
    style = 'display: flex; justify-content: center;',
    selectInput(inputId, label, choices = choices, selected = selected)
  )
  return(div)
}

generate_2019_ESC_EAS_guideline_questions <- function(){
 
  # Country
  div1 <- generate_div_content_for_interpretation("SelectCountry", "Country", choices = c(
    "Austria", "Belgium", "Cyprus", "Denmark", "Finland", "France", "Germany",
    "Greece", "Iceland", "Ireland", "Israel", "Italy", "Luxembourg", "Netherlands",
    "Norway", "Malta", "Portugal", "Slovenia", "Spain", "Sweden", "Switzerland", "UK",
    "Albania", "Algeria", "Armenia", "Bosnia and Herzegovina", "Croatia", "Czech Republic",
    "Estonia", "Hungary", "Latvia", "Lebanon", "Libya", "Lithuania", "Montenegro",
    "Morocco", "Poland", "Romania", "Serbia", "Slovakia", "Tunisia", "Turkey"), selected = "Austria")
  # Age
  div2 <- generate_div_content_for_interpretation("SelectAge", "Age", c("40-49", "50-54","55-59","60-64","65-69","70+"), "50")
  # Gender
  div3 <- generate_div_content_for_interpretation("SelectGender", "Gender", choices = c("Female", "Male"), selected = "Male")
  # Smoking
  div4<- generate_div_content_for_interpretation("SelectSmoking", "Smoking", choices = c("Yes", "No"), selected = "No")
  # Blood Pressure
  div5<- generate_div_content_for_interpretation("SelectBloodPressure", "Blood Pressure", choices = c("180+", "160-179","140-159","120-139"), selected = "160")
  
  divlist <- list(div1, div2, div3, div4, div5)
  
  }

get_input_based_on_guideline_window <- function(uiOutputs,guidelineNumber){
  print(guidelineNumber)
  if(guidelineNumber == 1){
    # UI for 2019 ESC/EAS guideline
    taglist <- tagList(
      # Modal dialog content
      uiOutputs,
      HTML('<!DOCTYPE html>
                <html>
                <head>
                <style>
                  /* Add margin to create space between elements */
                  .space-between {
                    margin-top: 20px;
                  }
                </style>
                </head>
                <body>
            
                <div><div class="space-between">Facts &amp; Figures </div><div><p><strong>Interpretation:</strong></p>
                <p></p>
                <table width="265" height="61">
                <tbody>
                <tr>
                <td><strong>LDL level, mg/dL</strong></td>
                <td><strong>Interpretation</strong></td>
                </tr>
                <tr>
                <td>&lt;100&nbsp;</td>
                <td>Optimal</td>
                </tr>
                <tr>
                <td>100-129</td>
                <td>Near optimal/above optimal</td>
                </tr>
                <tr>
                <td>130-159&nbsp;</td>
                <td>Borderline high</td>
                </tr>
                <tr>
                <td>160-189</td>
                <td>High</td>
                </tr>
                <tr>
                <td>≥190</td>
                <td>Very high</td>
                </tr>
                </tbody>
                </table>
                <p>From&nbsp;<a href="https://www.nhlbi.nih.gov/files/docs/guidelines/atglance.pdf" target="_blank" rel="noopener">ATP III Guidelines</a>.</p>
                <p>&nbsp;</p>
                <p><strong>LDL targets:</strong></p>
                <ul>
                <li><strong>“Very” high risk:</strong> guidelines suggest &lt;70mg/dL may be a reasonable option, but data may suggest there is little incremental benefit to this extreme but with high associated cost.</li>
                <li><strong>High risk</strong> (known CAD, known other atherosclerotic disease, diabetes, etc): &lt;100 mg/dL.</li>
                <li><strong>Moderate risk</strong> (&gt;1 risk factor*): &lt;130 mg/dL.</li>
                <li><strong>Lower risk</strong> (0-1 risk factors): &lt;160 mg/dL.</li>
                </ul>
                <p>From <a href="https://www.nhlbi.nih.gov/health-pro/guidelines/current/cholesterol-guidelines/quick-desk-reference-html" target="_blank" rel="noopener">NCEP 2004 Guidelines</a>.</p>
                <p>&nbsp;</p>
                <p>*Risk factors include diabetes, cigarette smoking, HTN (BP 140/90 mm Hg or on antihypertensive medication), low HDL cholesterol (&lt;40 mg/dL),&nbsp;and family history of premature CAD (CAD in male first-degree relative, or father &lt;55 years, or female first-degree relative or mother &lt;65 years).</p></div></div>
                </body>
                </html>
             '),
      # Got detailed inputs
      # according to 2019 ESC/EAS guideline
      
      generate_2019_ESC_EAS_guideline_questions(),
      # detailed calculation button 
      HTML('<!DOCTYPE html>
                          <html>
                          <head>
                            // <title>Table with Text and Button</title>
                          </head>
                          <body>
                            <br>
                            <p></p>
                            <button class="btn action-button" type="button" id="detailed_calculation_btn">Calculate Risk</button>
                          </body>
                          </html>

               '),
      
    )
    return(taglist)
  }
  if(guidelineNumber == 2){
    # UI for 2019 ACC/AHA
    tagList(
      # Modal dialog content
      uiOutputs,
      HTML('<!DOCTYPE html>
                <html>
                <head>
                <style>
                  /* Add margin to create space between elements */
                  .space-between {
                    margin-top: 20px;
                  }
                </style>
                </head>
                <body>
            
                <div><div class="space-between">Facts &amp; Figures </div><div><p><strong>Interpretation:</strong></p>
                <p></p>
                <table width="265" height="61">
                <tbody>
                <tr>
                <td><strong>LDL level, mg/dL</strong></td>
                <td><strong>Interpretation</strong></td>
                </tr>
                <tr>
                <td>&lt;100&nbsp;</td>
                <td>Optimal</td>
                </tr>
                <tr>
                <td>100-129</td>
                <td>Near optimal/above optimal</td>
                </tr>
                <tr>
                <td>130-159&nbsp;</td>
                <td>Borderline high</td>
                </tr>
                <tr>
                <td>160-189</td>
                <td>High</td>
                </tr>
                <tr>
                <td>≥190</td>
                <td>Very high</td>
                </tr>
                </tbody>
                </table>
                <p>From&nbsp;<a href="https://www.nhlbi.nih.gov/files/docs/guidelines/atglance.pdf" target="_blank" rel="noopener">ATP III Guidelines</a>.</p>
                <p>&nbsp;</p>
                <p><strong>LDL targets:</strong></p>
                <ul>
                <li><strong>“Very” high risk:</strong> guidelines suggest &lt;70mg/dL may be a reasonable option, but data may suggest there is little incremental benefit to this extreme but with high associated cost.</li>
                <li><strong>High risk</strong> (known CAD, known other atherosclerotic disease, diabetes, etc): &lt;100 mg/dL.</li>
                <li><strong>Moderate risk</strong> (&gt;1 risk factor*): &lt;130 mg/dL.</li>
                <li><strong>Lower risk</strong> (0-1 risk factors): &lt;160 mg/dL.</li>
                </ul>
                <p>From <a href="https://www.nhlbi.nih.gov/health-pro/guidelines/current/cholesterol-guidelines/quick-desk-reference-html" target="_blank" rel="noopener">NCEP 2004 Guidelines</a>.</p>
                <p>&nbsp;</p>
                <p>*Risk factors include diabetes, cigarette smoking, HTN (BP 140/90 mm Hg or on antihypertensive medication), low HDL cholesterol (&lt;40 mg/dL),&nbsp;and family history of premature CAD (CAD in male first-degree relative, or father &lt;55 years, or female first-degree relative or mother &lt;65 years).</p></div></div>
                </body>
                </html>
             '),
      # Got detailed inputs
      # according to 
      

      # detailed calculation button 
      HTML('<!DOCTYPE html>
                          <html>
                          <head>
                            // <title>Table with Text and Button</title>
                          </head>
                          <body>
                            <br>
                            <p></p>
                            <button class="btn action-button" type="button" id="detailed_calculation_btn">Calculate Risk</button>
                          </body>
                          </html>

               '),
      
    )
  }
  
}

server <- function(input, output, session){
  # call the server part
  # check_credentials returns a function to authenticate users
  res_auth <- secure_server(
    check_credentials = check_credentials(credentials)
  )
  # output$auth_output <- renderPrint({
  #   reactiveValuesToList(res_auth)
  # })
  
  
  
  # IP <- reactive({ input$getIP })
  # 
  # observe({
  #   cat(capture.output(str(IP()), split=TRUE))
  # })
  
  conversion_function <- function(){
    # conversion of units from mmol/dL to mg/dL
    converted_TC <- convert_unit_mmol_to_mgdl(input$numericTC)
    converted_TG <- convert_unit_trig_mmol_to_mgdl(input$numericTG)
    converted_HDL <- convert_unit_mmol_to_mgdl(input$numericHDL)
    
    unit_list <- list(converted_TC, converted_TG, converted_HDL)
    
    return(unit_list)
  }
  
  getData <- function(data,methods,mlMethods,decimal, session){
    print(currentUnit())
    # check the returned reactive unit value from the switch button 
    if( currentUnit() == "mmol/dL"){
      unit_list <- conversion_function() # convert the units to mg/dL
      data$TC <- unit_list[[1]]
      data$TG <- unit_list[[2]]
      data$HDL <- unit_list[[3]]
    }
    
    if(!is.null(methods)){
      result <- estimations(TC = data$TC,TG =data$TG,HDL = data$HDL,method = methods)
    }
    
    # if no method provided
    if(is.null(methods) && is.null(mlMethods)){
      show_error("noMethodProvided")
      return()
      
    }
    
    if(!is.null(mlMethods)){
      mlResult <- ml_estimated(data = data, method = mlMethods,session)
      
    }
    if(!is.null(methods) && !is.null(mlMethods)){
      if(nrow(mlResult) == 1){
        resultData <- data.frame(result,mlResult)
        resultData <- t(resultData)
        colnames(resultData) <- c("est")
      }else{
        resultData <- data.frame(result,mlResult)
      }
    }else if(!is.null(methods)){
      if(nrow(result) == 1){
        resultData <- t(result)
        colnames(resultData) <- c("est")
      }else{
        resultData <- result
      }
    }else{
      if(nrow(mlResult) == 1){
        resultData <- mlResult
        resultData <- t(resultData)
        colnames(resultData) <- c("est")
      }else{
        resultData <-mlResut
      }
      resultData <- mlResult
    }
    resultData <- format(round(resultData,decimal),decimal)
    session$userData$resultData <- resultData
    return(resultData)
  }

  observeEvent(input$typeML, {
    if(input$typeML == "Beckman"){
      load("datas/bdata.Rdata", envir=(temp_env <- new.env()))
      session$userData$loadData <- as.list(temp_env)$bdata
      updateSelectInput(session,"selectMethod2",
                        "Machine Learning Method", selected = "svr", choices = list("Stochastic Gradient Boosting" = "gbm",
                                                                                    "k-Nearest Neighbors" = "knn",
                                                                                    "Support Vector Machines with Radial Basis Function Kernel" = "svr",
                                                                                    "CART" = "cart",
                                                                                    "Elastic-Net" = "enet",
                                                                                    "Lasso Regression" = "lasso",
                                                                                    "Linear Regression" = "lm",
                                                                                    "Multivariate Adaptive Regression Spline" = "mars",
                                                                                    "Bayesian Regularized Neural Networks" = "nnr",
                                                                                    "Random Forest" = "rf",
                                                                                    "eXtreme Gradient Boosting" = "xgb"))
    }else{
      load("datas/rdata.Rdata", envir=(temp_env <- new.env()))
      session$userData$loadData <- as.list(temp_env)$rdata
      updateSelectInput(session,"selectMethod2",
                        "Machine Learning Method", selected = "svr", choices = list("Stochastic Gradient Boosting" = "gbm",
                                                                                    "k-Nearest Neighbors" = "knn",
                                                                                    "Support Vector Machines with Radial Basis Function Kernel" = "svr",
                                                                                    "CART" = "cart",
                                                                                    "Elastic-Net" = "enet",
                                                                                    "Lasso Regression" = "lasso",
                                                                                    "Linear Regression" = "lm",
                                                                                    "Multivariate Adaptive Regression Spline" = "mars",
                                                                                    "Bayesian Regularized Neural Networks" = "nnr",
                                                                                    "Random Forest" = "rf",
                                                                                    "eXtreme Gradient Boosting" = "xgb"))
    }

  })


  
  
  #### UNIT RELATED
  unitOptions <- c("mmol/dL", "mg/dL")
  currentUnit <- reactiveVal("mg/dL")
  
  ####### Unit Switch button 
  # update current Unit using button 
  observeEvent(input$unitSwitchBtn, {
    currentUnitIdx <- match(currentUnit(), unitOptions)
    nextIdx <- ifelse(currentUnitIdx == length(unitOptions), 1, currentUnitIdx + 1)
    currentUnit(unitOptions[nextIdx])
    currentUnit()

    if(currentUnit() == "mmol/dL"){
      updateNumericInput(session, "numericTC", "Total Cholesterol", value = convert_unit_mgd_to_mmol(input$numericTC))
      updateNumericInput(session, "numericTG", "Triglycerides", value = convert_unit_trig(input$numericTG))
      updateNumericInput(session, "numericHDL", "High-Density Lipoprotein", value = convert_unit_mgd_to_mmol(input$numericHDL))
    }else{
      updateNumericInput(session, "numericTC", "Total Cholesterol", value = convert_unit_mmol_to_mgdl(input$numericTC))
      updateNumericInput(session, "numericTG", "Triglycerides", value = convert_unit_trig_mmol_to_mgdl(input$numericTG))
      updateNumericInput(session, "numericHDL", "High-Density Lipoprotein", value = convert_unit_mmol_to_mgdl(input$numericHDL))
    }
    
  })
  
  # for printing value in the UI
  output$inputUnit <- renderText({
    paste("Unit: ", currentUnit())
    
  })
  

  
  
  observeEvent(input$detailed_calculation_btn, {
    print("burdayım")
    # detailed calculation with extra parameters
    rowNumber <-  as.numeric(strsplit(input$select_interpretation, "_")[[1]][2])
    data <- session$userData$resultData[rowNumber,]
    
    rowData <- data.frame(row.names = row.names(data),est = data[,4] )
    
    # get modal body detailed 
    uiOutputs <- get_modal_body_detailed(est = data[,4], input)

    
    
    showModal(
      # This is for interpretation dialog screen
      modalDialog(
        
        # close dialog screen button
        title = HTML('<span style="color:#00000; font-size: 20px; font-weight:bold; font-family:sans-serif "><span>
                           <button type = "button" class="close" data-dismiss="modal" ">
                           <span style="color:#00000; ">x <span>
                           </button> '), 
        
        
        footer = NULL,
        easyClose = T,
        
        size = "l",
        style = 'height :200px display: none;  // text-align: center;',
        
        
        
        
        
        tagList(
          # Modal dialog content
          uiOutputs,
        )
      )
    )
    shinyjs::runjs("shinyjs.showSlidingModal();")
    
    
  })
  
  
  
  observeEvent(input$detailed_interpret_btn, {
    # check which guideline is selected
    # 1 <- 2019 ESC/EAS
    # 2 <- 2019 ACC/AHA
    # 3 <- 2021 TEMD
    guidelineNumber <- check_guideline(input)
    print("hayır buradayım")
    
    
    # Detailed interpretation asking extra parameters
    
    rowNumber <-  as.numeric(strsplit(input$select_interpretation, "_")[[1]][2])
    data <- session$userData$resultData[rowNumber,]
    rowData <- data.frame(row.names = row.names(data),est = data[,4] )
    uiOutputs <- getModalBody(row.names(rowData)[1],est = data[,4], input)
    

    showModal(
      # This is for interpretation dialog screen
      modalDialog(
        
        # close dialog screen button
        title = HTML('<span style="color:#00000; font-size: 20px; font-weight:bold; font-family:sans-serif "><span>
                           <button type = "button" class="close" data-dismiss="modal" ">
                           <span style="color:#00000; ">x <span>
                           </button> '), 
        
        
        footer = NULL,
        easyClose = T,
        
        size = "l",
        style = 'height :200px display: none;  // text-align: center;',
        
        taglist <- get_input_based_on_guideline_window(uiOutputs,guidelineNumber), # this code is for creating ui and based on guideline it takes inputs.
      )
    )
    shinyjs::runjs("shinyjs.showSlidingModal();")
  })
  
  
  observeEvent(input$dataInput,{
    if(input$dataInput == 2){
      showTab(inputId = "results", target = "Plot")
      
    }else{
      hideTab(inputId = "results", target = "Plot")
      
    }
  })
  output$RawData <- DT::renderDataTable({
    req(input$upload)
    
    data <- read.table(input$upload$datapath,header = TRUE,
                       sep = getDelimeter(input$fileSepDF))
    dataHeaders <- colnames(data)
    
    updateSelectInput(session, "selectTC",
                      choices = c("",dataHeaders)
    )
    updateSelectInput(session, "selectTG",
                      choices = c("",dataHeaders)
    )
    updateSelectInput(session, "selectHDL",
                      choices = c("",dataHeaders)
    )
    
    return(data)
    
  } ,extensions = 'Buttons',options = options)
  observeEvent(input$nextTab, {
    
    
    updateTabsetPanel(session, "generalTabSetPanel",
                      selected = "Calculate"
    )
  })
  
  
  

  
  # Interpretation button
  observeEvent(input$select_interpretation, {
    print("aslında buradayım")
    rowNumber <-  as.numeric(strsplit(input$select_interpretation, "_")[[1]][2])
    data <- session$userData$resultData[rowNumber,]
    
    rowData <- data.frame(row.names = row.names(data),est = data[,4] )
    uiOutputs <- getModalBody(row.names(rowData)[1],est = data[,4], input)

    showModal(
      # This is for interpretation dialog screen
      modalDialog(
        # close dialog screen button
        title = HTML('<span style="color:#00000; font-size: 20px; font-weight:bold; font-family:sans-serif "><span>
                           <button type = "button" class="close" data-dismiss="modal" ">
                           <span style="color:#00000; ">x <span>
                           </button> '), 
        
        
        # actionButton("update_btn", "Update Content"),
        footer = NULL,
        #    footer = tags$div(
        #   style = "display: flex; justify-content: space-between; align-items: center;",
        #   tags$p("Left footer content"),
        #   tags$button(
        #     "Close",
        #     type = "button",
        #     class = "btn btn-primary",
        #     onclick = "shinyjs.hideSlidingModal();",
        #   )
        # ),
        easyClose = T,
        
        size = "l",
        style = 'height :370px display: none;',
        
        tagList(
          # Modal dialog content
          uiOutputs,
          # column(12,                   
          #        DT::renderDataTable(rowData,escape=F,options = list(paging=F,
          #                                                            lengthChange = F,
          #                                                            searching = F))
          #                                   
          # ),
          HTML('<!DOCTYPE html>
                <html>
                <head>
                <style>
                  /* Add margin to create space between elements */
                  .space-between {
                    margin-top: 20px;
                  }
                </style>
                </head>
                <body>
            
                <div><div class="space-between"> Facts &amp; Figures </div><div><p><strong>Interpretation:</strong></p>
                <p></p>
                <table width="265" height="61">
                <tbody>
                <tr>
                <td><strong>LDL level, mg/dL</strong></td>
                <td><strong>Interpretation</strong></td>
                </tr>
                <tr>
                <td>&lt;100&nbsp;</td>
                <td>Optimal</td>
                </tr>
                <tr>
                <td>100-129</td>
                <td>Near optimal/above optimal</td>
                </tr>
                <tr>
                <td>130-159&nbsp;</td>
                <td>Borderline high</td>
                </tr>
                <tr>
                <td>160-189</td>
                <td>High</td>
                </tr>
                <tr>
                <td>≥190</td>
                <td>Very high</td>
                </tr>
                </tbody>
                </table>
                <p>From&nbsp;<a href="https://www.nhlbi.nih.gov/files/docs/guidelines/atglance.pdf" target="_blank" rel="noopener">ATP III Guidelines</a>.</p>
                <p>&nbsp;</p>
                <p><strong>LDL targets:</strong></p>
                <ul>
                <li><strong>“Very” high risk:</strong> guidelines suggest &lt;70mg/dL may be a reasonable option, but data may suggest there is little incremental benefit to this extreme but with high associated cost.</li>
                <li><strong>High risk</strong> (known CAD, known other atherosclerotic disease, diabetes, etc): &lt;100 mg/dL.</li>
                <li><strong>Moderate risk</strong> (&gt;1 risk factor*): &lt;130 mg/dL.</li>
                <li><strong>Lower risk</strong> (0-1 risk factors): &lt;160 mg/dL.</li>
                </ul>
                <p>From <a href="https://www.nhlbi.nih.gov/health-pro/guidelines/current/cholesterol-guidelines/quick-desk-reference-html" target="_blank" rel="noopener">NCEP 2004 Guidelines</a>.</p>
                <p>&nbsp;</p>
                <p>*Risk factors include diabetes, cigarette smoking, HTN (BP 140/90 mm Hg or on antihypertensive medication), low HDL cholesterol (&lt;40 mg/dL),&nbsp;and family history of premature CAD (CAD in male first-degree relative, or father &lt;55 years, or female first-degree relative or mother &lt;65 years).</p></div></div>
            
                </body>
                </html>'),
                HTML("<br>"),
                # Select guideline
                radioGroupButtons(
                  inputId = "select_guideline",
                  justified = T,
                  individual = F, 
                  size = "normal",
                  selected = "2019 ESC/EAS",
                  label = "Select Guidelines", 
                  choices = c("2019 ESC/EAS", "2019 ACC/AHA","2021 TEMD"),
                  status = "warning"
                ),
              # detailed interpretation button
              HTML('   <button class="btn action-button" type="button" id="detailed_interpret_btn">Detailed Interpretation</button>')
          
        )
      )
    )
    shinyjs::runjs("shinyjs.showSlidingModal();")
  })
  
  
  
  
  observeEvent(input$go, {
    # Clicked Go Button
    test <- input$numbericTC
    
    output$ResultData <- DT::renderDataTable({
      if(input$dataInput == 2){
        dataModel <- data.frame(HDL = input$numericHDL, TC=input$numericTC,TG= input$numericTG)
      }else{
        data <- read.table(input$upload$datapath,header = TRUE,
                           sep = getDelimeter(input$fileSepDF))
        
        dataModel <- data.frame( HDL=  data[[input$selectHDL]], TC =data[[input$selectTC]], TG = data[[input$selectTG]])
        
      }
      
      # check if any method provided,
      # if no method provided then do not print anything to screen
      if(!is.null(getData(dataModel,input$selectMethod,input$selectMethod2,input$decimal,session))) {
        # check if data is null
        resultData <- getData(dataModel,input$selectMethod,input$selectMethod2,input$decimal,session)
        
        
        if(input$dataInput == 2){
          names <- row.names(resultData)
          methodTypes <- matrix(nrow =  nrow(resultData))
          for (i in 1:nrow(resultData)) {
            name <- names[i]
            methodTypes[i] <- label_data(name)
          }
          
          my_uuid <- getGuid()
          resultData <- as.data.frame(
            cbind(
              methodName = "",
              type = methodTypes,
              Interpretation = shinyInput(
                actionButton, 
                nrow(resultData),
                'button_',
                label = "Interpretation",  
                onclick = 'Shiny.onInputChange(\"select_interpretation\",  this.id)' ),
              resultData
            )
          )
          
          # determines the column names 
          colnames(resultData) <- cbind("Method Name","Method Types","Interpretation","EST" )
          
          # finds row names and puts into a matrix
          rowNamesOfResultData <- as.matrix(rownames(resultData))
          
          # Fixes the names of methods
          rowNamesOfResultData <- fix_method_names_in_the_table(rowNamesOfResultData)
          
          # Assigns the methods' names
          resultData["Method Name"] <- rowNamesOfResultData
          # Finds if negative value is provided
          if(negative_est_value_check(resultData)) {
            # if negative est value is provided
            show_error("estValue")
            # it shows an error dialog window that states an error occurred
          }
          
          
          
          session$userData$resultData <- resultData
          # session$userData
          
        }
        
        if(input$dataInput == 1){
          if(any(colnames(resultData) == "y")){
            colnames(resultData)[colnames(resultData) == "y"] <- "Multivariate Adaptive Regression Spline"

            
          } 
          # finds row names and puts into a matrix
          colNamesOfResultData <- as.matrix(colnames(resultData))
          
          # Fixes the names of methods
          colNamesOfResultData <- fix_method_names_in_the_table(colNamesOfResultData)
          
          # Assigns the methods' names
          colnames(resultData) <- colNamesOfResultData
          
        }
        
        DT::datatable(resultData, rownames = F,
                      escape=F,extensions = "Buttons",options,selection = "none" )
      }
      
      
      
    })
    
    output$ShowPlot <- renderPlot({
      
      createShowPlot(data = session$userData$resultData)
      
    }, height = 400, width = 500)
    
  }) 
  
  mapping_list <- c(
    "Friedewald"="Friedewald",
    "Martin_Hopkins" = "Martin/Hopkins",
    "Sampson"="Sampson",
    "Vujovic"="Vujovic",
    "Anandraja"="Anandraja",
    "Ahmadi"="Ahmadi",
    "Puavillai"="Puavillai",
    "Teerakanchana"="Teerakanchana",
    "Delong"="Delong",
    "Rao"="Rao",
    "MFE"="MFE",
    "Hattori"="Hattori",
    "Cordova"="Cordova",
    "Chen"="Chen",
    "Caspian_Formula"="Caspian Formula",
    "Hata4"="Hata",
    "Tsai"="Tsai",
    "Calibrated_Tsai"="Calibrated Tsai",
    "Tsai_mul_Reg"="Tsai mul Reg",
    "Balal"="Balal",
    "Gowda"="Gowda",
    "Stochastic_Gradient_Boosting" = "Stochastic Gradient Boosting", 
    "k_Nearest_Neighbors" = "K  Nearest Neighbors",
    "Support_Vector_Machines_with_Radial_Basis_Function_Kernel" = "Support Vector Machines with Radial Basis Function Kernel", 
    "CART" = "CART", 
    "Elastic_Net" = "Elastic Net",
    "Lasso_Regression" = "Lasso Regression", 
    "Linear_Regression" = "Linear Regression", 
    "Multivariate_Adaptive_Regression_Spline" = "Multivariate Adaptive Regression Spline", 
    "Bayesian_Regularized_Neural_Networks" = "Bayesian Regularized Neural Networks",
    "Random_Forest" = "Random Forest", 
    "eXtreme_Gradient_Boosting" = "eXtreme Gradient Boosting"
  )
  
  
  fix_method_names_in_the_table <- function(nameMatrix) {
    
    # Loop over the columns of the matrix
    for (col in 1:nrow(nameMatrix)) {
      # Get the column name
      colName <- nameMatrix[col]
      # Check if the column name is in the mapping list
      if (colName %in% names(mapping_list)) {
        # Replace the column name with the corresponding mapped value
        nameMatrix[col] <- mapping_list[colName]
      }
    }
    # Return the updated matrix
    return(nameMatrix)
    
    
    
  }
  
  
  
  # First group - EQ labels
  eq_list <- c("Friedewald"="Friedewald",
               "Martin_Hopkins" = "Martin/Hopkins",
               "Sampson"="Sampson",
               "Vujovic"="Vujovic",
               "Anandraja"="Anandraja",
               "Ahmadi"="Ahmadi",
               "Puavillai"="Puavillai",
               "Teerakanchana"="Teerakanchana",
               "Delong"="Delong",
               "Rao"="Rao",
               "MFE"="MFE",
               "Hattori"="Hattori",
               "Cordova"="Cordova",
               "Chen"="Chen",
               "Caspian_Formula"="Caspian_Formula",
               "Hata4"="Hata",
               "Tsai"="Tsai",
               "Calibrated_Tsai"="Calibrated_Tsai",
               "Tsai_mul_Reg"="TMR",
               "Balal"="Balal",
               "Gowda"="Gowda")
  
  # Second group - ML labels
  # NOTE: The lists are modified
  ml_list <- c("Stochastic_Gradient_Boosting" = "gbm", 
               "k_Nearest_Neighbors" = "knn",
               "Support_Vector_Machines_with_Radial_Basis_Function_Kernel" = "svr", 
               "CART" = "cart", 
               "Elastic_Net" = "enet",
               "Lasso_Regression" = "lasso", 
               "Linear_Regression" = "lm", 
               "Multivariate_Adaptive_Regression_Spline" = "mars", 
               "Bayesian_Regularized_Neural_Networks" = "nnr",
               "Random_Forest" = "rf", 
               "eXtreme_Gradient_Boosting" = "xgb")
  
  # function that 
  # decides the method type according to method's name
  label_data <- function(data) {
    result <- ""
    if(data %in% names(eq_list)){
      result <- "EQ"
    } 
    else if (data %in% names(ml_list)){
      result <- "ML"
    }
    else{
      result <- "UNKNOWN"
    }
    result
  }
  
  negative_est_value_check <- function(data){
    # Checks if the data has negative est value
    # if data has negative est value then it returns true otherwise false
    
    for (j in seq_along(data[,"EST"])) {
      # checks all the elements in the data 
      flag <- FALSE # default value of flag is false
      if (data[j, "EST"] < 0) { 
        # if negative est value is found in the data 
        flag <- TRUE # turn flag into true
      }
      
      
    }
    # return flag
    return(flag)
    
  }
  
}

