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
library(shi18ny)
library(DT)
library(tippy)
library(brnn)

# For calculation risk point
load("low_risk.RData")
load("high_risk.RData")
load("intervention.RData")
load("data/youngPeopleRisk.RData")
load("new_formula_table.rda")
load("datas/rocheData.Rdata")


# usernames and passwords
credentials <- data.frame(
  user = c("1", "admin"), # mandatory
  password = c("1", "1"), # mandatory
  start = c("2019-04-15"), # optinal (all others)
  expire = c(NA, NA),
  admin = c(FALSE, TRUE),
  comment = "Simple and secure authentification mechanism
  for single ???Shiny??? applications.",
  stringsAsFactors = FALSE
)


# create_db(
#   credentials_data = credentials,
#   sqlite_path = "db/shiny_test.sqlite",
# )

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

# Function to find a specific young people risk point in the matrix based on multiple criteria
find_young_person <- function(matrix, smokeStatus, bloodPressure, cholesterol) {
  found_young_person <- NULL
  for (youngPerson in matrix) {
    if (
      youngPerson$smokeStatus == smokeStatus &&
      youngPerson$bloodPressure == bloodPressure &&
      youngPerson$cholesterol == cholesterol
    ) {
      found_young_person <- youngPerson
      break
    }
  }
  
  return(found_young_person)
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
  return(ldl_mgdl * 0.02586)
}
convert_unit_trig <- function(trig_mgdl){
  # It converts triglyceride from mg/dl to mmol/L
  return(trig_mgdl * 0.01129)
}
convert_unit_mmol_to_mgdl <- function(mmol){
  # It converts total serum cholesterol, HDL, and LDL from mmol/L to mg/dl for HDL, TC, and LDL
  return(mmol * 38.66976)
}
convert_unit_trig_mmol_to_mgdl <- function(mmol){
  # It converts  from mmol/L to mg/dl for TG
  return(mmol * 88.57396)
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
  # Young Person 40-49", "50-54","55-59","60-64","65-69","70+
  # -1             40       50      55      60      65      70
  if(age == "Young Person"){
    converted_age <- -1
  }
  else if(age == "40-49"){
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


show_error <- function(errorType,type) {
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
    descriptionErr <- "No methods provided! Please select at least one method."
  }
  else if(errorType == "checkUnit"){
    titleErr <- "ATTENTION"
    descriptionErr <- "Please make sure that you've selected correct unit!"
  }
  else if(errorType == "invalidTriglyceride") {
    titleErr <- "ERROR"
    descriptionErr <- "Please check your triglyceride value! It cannot be zero or negative"
  }
  else if (errorType == "invalidCholesterol") {
    titleErr <- "ERROR"
    descriptionErr <- "Please check your cholesterol value! It cannot be zero or negative"
  }
  else if (errorType == "invalidLipoprotein") {
    titleErr <- "ERROR"
    descriptionErr <- "Please check your lipoproteion value! It cannot be zero or negative"
  }
  
  
  # Dialog window
  # shinyWidgets library is used
  show_alert(
    title = titleErr,
    text = descriptionErr,
    type = type,
    btn_labels = "OK",
    btn_colors = "#3085d6",
    html = FALSE,
    closeOnClickOutside = FALSE,
    showCloseButton = FALSE,
    width = NULL,
    session = shiny::getDefaultReactiveDomain()
  )
}

acc <- function(data, table, catTG, catnonHDL,catCount){
  category_params <- data.frame(TG_Cat = "TG_Cat_2",nonHDL_catergory = "nonHDL_catergory_2")
  
  
  breaksTG <- catTG
  TG_Cat <- cut(data$TG, breaks = breaksTG, labels = paste(1:(length(catTG)-1)))
  data[[category_params$TG_Cat]] = append(data[[category_params$TG_Cat]], TG_Cat)
  data$nonHDL <- data$TC-data$HDL
  breaksnonHDL <- catnonHDL
  nonHDL_catergory <- cut(data$nonHDL,breaks =  breaksnonHDL, labels = paste(1:(length(catnonHDL)-1)))
  data[[category_params$nonHDL_catergory]] = append(data[[category_params$nonHDL_catergory]], nonHDL_catergory)
  
  
  data$lognonHDL <- log10(data$nonHDL)
  data$logTG <- log10(data$TG)
  
  response1 <- c()
  calculatedRemnant_array <- c()
  for (i in 1:length(data$TC)) {
    rowNumber = data$TG_Cat[i]
    colNumber = data$nonHDL_catergory[i]
    # load("/Users/serrailaydayerlitas/Desktop/ldl_tez/Tez_Figure/table.rda")
    selected.coef <- table[rowNumber,colNumber]
    coef_array <- as.numeric(strsplit(selected.coef,";")[[1]])
    # print(rowNumber)
    if(rowNumber == 5 | rowNumber == 6| rowNumber == 7){
      # print("400>")
      calculatedRemnant <- (data$logTG[i]* data$lognonHDL[i] * coef_array[1])
    }else{
      # print("normal")
      
      calculatedRemnant <- (data$logTG[i]* coef_array[1] + data$lognonHDL[i] * coef_array[2])
    }
    # calculatedRemnant <- (data$logTG[i]* data$lognonHDL[i] * coef_array[1])
    calculatedRemnant <- 10 **calculatedRemnant
    calculatedRemnant_array <- c(calculatedRemnant_array,calculatedRemnant)
    calculatedData <- data$TC[i] - data$HDL[i] - calculatedRemnant
    response1 = c(response1, calculatedData)
  }
  data$e_remnant <- calculatedRemnant_array
  data$e_ldl <- response1
  
  
  return(response1)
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
                        method =  c("New Formula", "Friedewald","Sampson","Martin",
                                    "Vujovic","Anandraja",
                                    "Ahmadi","Puavillai","Teerakanchana",
                                    "Delong","Rao","MFE","Hattori","Cordova","Chen",
                                    "Caspian_Formula","Hata","Tsai","Calibrated_Tsai","TMR" ,"Balal","Gowda",
                                    "Saiedullah", "Dansethakul", "Lee_Hu", "Rasouli", "ORH", "Bauer", "Choi")){
  
  TOTAL <- data.frame(row.names = paste(1:length(TC)))

  ## New Formula -----------------------------------------------------
  
  if("newFormula" %in% method){
    TG_Cat <- c( 0, 99.99, 149.99, 199.99, 399.99, 499.99, 599.99, 40000)
    nonHDL_Cat <- c(0, 99.99, 129.99, 159.99, 189.99, 219.99, 90000)
    
    
    category_params <- data.frame(TG_Cat = "TG_Cat_2",nonHDL_catergory = "nonHDL_catergory_2")
    data <- data.frame( HDL = HDL, TC = TC,TG = TG)
    
    model <- acc(data, new_formula_table, TG_Cat, nonHDL_Cat, 6)
    
    TOTAL$newFormula <- model
    
  }
  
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
    tryCatch({
      load("data/martin_table.rda")
      
      # TG and nonHDL values should use the unit of mg/dL from original data
      non_HDL <- TC - HDL
      nonHDL_catergory <- cut(non_HDL, breaks = c(0, 99.99, 129.99, 159.99, 189.99, 219.99, 9000), labels = paste(1:6))
      TG_Cat_Adj_Factor <- cut(TG, breaks = c(7, 49.99, 56.99, 61.99, 66.99, 71.99, 75.99, 79.99, 83.99, 87.99, 92.99, 96.99, 100.99, 105.99, 110.99, 115.99, 120.99, 126.99, 132.99, 138.99, 146.99, 154.99, 163.99, 173.99, 185.99, 201.99, 220.99, 247.99, 292.99, 399.99, 13975), include.highest = FALSE, labels = paste(1:30))
      
      Martin_USA <- c()
      for (i in 1:length(TC)){
        if (is.na(TG_Cat_Adj_Factor[i]) || is.na(nonHDL_catergory[i])) {
          Martin = NA
        } else {
          Martin = TC[i] - HDL[i] - TG[i] / martin_table[TG_Cat_Adj_Factor[i], nonHDL_catergory[i]]
        }
        Martin_USA <- c(Martin_USA, Martin)
      }
      TOTAL$Martin_Hopkins <- Martin_USA
    },
    error = function(e) {
      TOTAL$Martin_Hopkins <- rep(NA, length(TC))
      warning(paste("Martin/Hopkins calculation failed:", e$message))
      show_error("Error", "Error during the Martin/Hopkins. Please check the data")
    })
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
    
    Cordova <- ifelse(is.na(TC) | is.na(HDL) | is.na(TG), NA, (TC - HDL) * 0.7516)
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
  if("Saiedullah" %in% method){
    Saiedullah <- TC - (TG/5) - HDL + (15.3 *(TG/TC))-2.4
    TOTAL$Saiedullah <- Saiedullah
  }
  
  if("Dansethakul" %in% method){
    Dansethakul <- (0.9955*TC) - (HDL*0.9853) - (TG*0.1998)+7.1449
    TOTAL$Dansethakul <- Dansethakul
  }
  
  if("Lee_Hu" %in% method){
    Lee_Hu <- ifelse(is.na(TC) | is.na(HDL) | is.na(TG), NA, (TC * 0.75) - 25)
    TOTAL$Lee_Hu <- Lee_Hu
  }
  
  if("Rasouli" %in% method){
    Rasouli <- (TC * 0.75)-(0.5*HDL)-(0.1*TG)
    TOTAL$Rasouli <- Rasouli
  }
  
  if("ORH" %in% method){
    ORH <- (TC * 0.974)-(0.160*TG)-(0.968*HDL)+ 5.361
    TOTAL$ORH <- ORH
  }
  
  if("Bauer" %in% method){
    Bauer <- TC - HDL - (TG/7.98)
    TOTAL$Bauer <- Bauer
  }
  
  if("Choi" %in% method){
    Choi <- TC - (0.87*HDL) - (0.13*TG)
    TOTAL$Choi <- Choi
  }
  TOTAL[TOTAL < 0 ] <- NA
  return(TOTAL)
}

ml_estimated <- function(data, method = c("gbm", "knn", "svr", "enet", 
                                          "lasso", "lm", "mars", "nnr", "rf", "xgb")) {
  
  total <- data.frame(row.names = seq_len(nrow(data)))
  
  safe_predict <- function(model, newdata) {
    tryCatch({
      predict(model, newdata = newdata)
    }, error = function(e) {
      NA
    })
  }
  
  # for loop for each row prediction
  for (i in seq_len(nrow(data))) {
    row_data <- data[i, , drop = FALSE]
    
    if (any(is.na(row_data)) || any(row_data <= 0)) {
      # if we have invalid input, it returns NA
      for (m in method) {
        total[i, label_data_name(m)] <- NA
      }
    } else {
      #if we have valid input, then predict 
      if("gbm" %in% method){
        total[i, "Stochastic_Gradient_Boosting"] <- safe_predict(rocheData$gbm_tune_fit, row_data)
      }
      if("knn" %in% method){
        total[i, "k_Nearest_Neighbors"] <- safe_predict(rocheData$knn_tune, row_data)
      }
      if("svr" %in% method){
        total[i, "Support_Vector_Machines_with_Radial_Basis_Function_Kernel"] <- safe_predict(rocheData$svm_tune, row_data)
      }
      if("enet" %in% method){
        total[i, "Elastic_Net"] <- safe_predict(rocheData$enet_tune, row_data)
      }
      if("lasso" %in% method){
        total[i, "Lasso_Regression"] <- safe_predict(rocheData$lasso_tune, row_data)
      }
      if("lm" %in% method){
        total[i, "Linear_Regression"] <- safe_predict(rocheData$lm_val_fit, row_data)
      }
      if("mars" %in% method){
        total[i, "Multivariate_Adaptive_Regression_Spline"] <- safe_predict(rocheData$mars_tune_fit, row_data)
      }
      if("nnr" %in% method){
        total[i, "Bayesian_Regularized_Neural_Networks"] <- safe_predict(rocheData$nnr_tune, row_data)
      }
      if("rf" %in% method){
        total[i, "Random_Forest"] <- safe_predict(rocheData$rf_tune, row_data)
      }
      if("xgb" %in% method){
        total[i, "eXtreme_Gradient_Boosting"] <- safe_predict(rocheData$xgb_tune_fit, as.matrix(row_data))
      }
    }
  }
  
  return(total)
}

# Helper function for the same name with the table
label_data_name <- function(method) {
  mapping <- list(
    gbm   = "Stochastic_Gradient_Boosting",
    knn   = "k_Nearest_Neighbors",
    svr   = "Support_Vector_Machines_with_Radial_Basis_Function_Kernel",
    enet  = "Elastic_Net",
    lasso = "Lasso_Regression",
    lm    = "Linear_Regression",
    mars  = "Multivariate_Adaptive_Regression_Spline",
    nnr   = "Bayesian_Regularized_Neural_Networks",
    rf    = "Random_Forest",
    xgb   = "eXtreme_Gradient_Boosting"
  )
  return(mapping[[method]])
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
  if (method == "New Formula"){
    modal$title = "New Formula Equation"
    modal$body = "sampson.png"
    modal$color = "blue"
    modal$image = TRUE
  }
  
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

description_based_on_est <- function(est,currUnit){
  original_est <- est
  if(currUnit == "mmol/L"){
    est <- est * 38.66976
  }
  if(est < 100){
    # Optimal
    range <- "<100 mg/dL (<2.5 mmol/L)"
    Classification <- "optimal"
  }else if(100 <= est && est <= 129.99){
    # Near optimal/above optimal
    range <- "100-129 mg/dL (2.5-3.3 mmol/L)"
    Classification <- "near optimal/above optimal"
  }else if(130 <= est && est <= 159.99){
    #   Borderline high
    range <- "130-159 mg/dL (3.4-4.1 mmol/L)"
    Classification <- "borderline high"
  }else if(160 <= est && est <= 189.99){
    # High
    range <- "160-189 mg/dL (4.1-4.9 mmol/L)"
    Classification <- "high"
  }else {
    # >=190
    range <- ">=190 mg/dL (>= 4.9 mmol/L)"
    Classification <- " very-high"
  }
  description <- sprintf("Your estimated LDL-C value is %s. <br> Since your LDL-C is in %s, ATP III Classification of LDL-C: %s
                         <br>For detailed calculation, please use the detailed interpretation button below.
                         ", original_est, range, Classification)
  return(description)
}




evaluate_estimated_value <- function(est, currUnit){
  #     ## 1. colours[1] = red
  #     ## 2. colours[2] = orange
  #     ## 3. colours[3] = light_green
  #     ## 4. colours[4] = medium_green
  #     ## 5. colours[5] = dark_green
  #     ## 6. colours[6] = bluish_green
  #     ## 7. colours[7] = blue
  #     ## 8. colours[8] = dark red
  #     ## 9. colours[9] = yellow
  if(currUnit == "mmol/L"){
    est <- est * 38.66976
  }
  if(est < 100){
    # Optimal
    numberColour <- 6 # bluish_green
  }else if(100 <= est && est <= 129.99){
    # Near optimal/above optimal
    numberColour <- 9  # yellow
  }else if(130 <= est && est <= 159.99){
    #   Borderline high
    numberColour <- 2 # orange
  }else if(160 <= est && est <= 189.99){
    # High
    numberColour <- 1 # red
  }else {
    # >=190
    numberColour <- 8 # dark red
  }
  return(numberColour)
}

getModalBody <- function(method,est, input, currUnit){
  est <- as.numeric(est)
  
  numberColour <- evaluate_estimated_value(est, currUnit)
  description <- description_based_on_est(est,currUnit)
  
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
# it returns a risk category
interpret_risk_point <- function(riskPoint){
  interpretation <- ""
  if(riskPoint < 3){
    # Low-risk
    interpretation <- "Since your interpretation score is below 3. Your cardiovascular risk category: Low-risk"
  }else if(riskPoint >= 3 && riskPoint <= 4){
    # moderate-risk
    interpretation <- "Since your interpretation score is between 3-4. Your cardiovascular risk category: Moderate-risk"
  }else if(riskPoint >= 5 && riskPoint <= 9){
    # high-risk
    interpretation <- "Since your interpretation score is between 5-9. Your cardiovascular risk category: High-risk"
  }else{
    # very-high-risk
    interpretation <- "Since your interpretation score is higher than 10. Your cardiovascular risk category: Very-high-risk"
  }
  return(interpretation)
}


recommendation_of_reduction_of_LDL_based_on_CVRisk <- function(riskPoint){
  recommended_LDL <- ""
  if(riskPoint < 3){
    # Low-risk
    recommended_LDL <- "Since your cardiovascular risk category: Low-risk, an LDL-C goal of <3.0 mmol/L (<116 mg/dL) may be considered."
  }else if(riskPoint >= 3 && riskPoint <= 4){
    # moderate-risk
    recommended_LDL <- "Since your cardiovascular risk category: Moderate-risk, an LDL-C goal of <2.6 mmol/L (<100 mg/dL) should be considered."
  }else if(riskPoint >= 5 && riskPoint <= 9){
    # high-risk
    recommended_LDL <- "Since your cardiovascular risk category: High-risk, an LDL-C reduction of >_50% from baseline and an LDL-C goal of <1.8 mmol/L (<70 mg/dL) are recommended."
  }else{
    # very-high-risk
    recommended_LDL <- "Since your cardiovascular risk category: Very-high-risk, for individuals at very-high risk but without FH, an LDL-C reduction of >_50% from baseline and an LDL-C goal of <1.4 mmol/L
(<55 mg/dL) are recommended"
  }
  return(recommended_LDL)
}


# interpreted risk point considered and returns primary prevention accordingly
find_lifestyle_intervention <- function(advicePoint){
  if(advicePoint == 1){
    lifestyleIntervention <- "Lifestyle advice "
  }else if(advicePoint == 2){
    lifestyleIntervention <- "Lifestyle intervention, consider adding drug if uncontrolled "
  }else if(advicePoint == 3){
    lifestyleIntervention <- "Lifestyle intervention and concomitant drug intervention"
  }else{
    lifestyleIntervention <- "An error has occurred as calculating the lifestyle intervention strategy! Please contact with developer team."
  }
  return(lifestyleIntervention)
}


# description text of detailed interpretation
description_of_detailed_interpretation <- function(point, interpreted_risk_point, class, advicePoint){
  lifestyleIntervention <- find_lifestyle_intervention(advicePoint)
  recommended_LDL <- recommendation_of_reduction_of_LDL_based_on_CVRisk(point)
  description <- sprintf('
    Your cardiovascular risk score is %s%%. <br><br>
    %s <br><br>
    %s <br><br>
    %s <br><br>
    <p>
      From&nbsp;
      <a href="https://academic.oup.com/eurheartj/article/41/1/111/5556353" 
         target="_blank" rel="noopener" style="color: white; text-decoration: underline;">
        2019 ESC/EAS Guideline
      </a>
    </p>', 
                         point, lifestyleIntervention, interpreted_risk_point, recommended_LDL
  )
  
  return(HTML(description)) 
}

# interpret advice point
interpret_advice_point <- function(advicePoint,point,interpreted_risk_point, class ){
  if (advicePoint == 1){
    numberColour <- 6 # bluish_green
    # description text
    description <- description_of_detailed_interpretation(point, interpreted_risk_point, class, advicePoint)
    
  }else if(advicePoint == 2){
    numberColour <- 2  # orange
    # description text
    description <- description_of_detailed_interpretation(point, interpreted_risk_point, class, advicePoint)
  }else if(advicePoint == 3){
    numberColour <- 8 # dark red
    # description text
    description <- description_of_detailed_interpretation(point, interpreted_risk_point, class, advicePoint)
  }
  
  result <- list(numberColour,description)
  return(result)
}



find_adult_or_young_people <- function(combined_matrix_high_risk,combined_matrix_low_risk, youngPeopleRisk_matrix, smokingStatus, ageStatus,gender, bp,tc,country_type){
  # finds adults/young people based on him/her country
  if(ageStatus == -1){
    # if age status is -1, it means that person is young
    target_person <-find_young_person(youngPeopleRisk_matrix, smokingStatus, bp, tc)
  }else{
    # if age status is NOT -1, it means that person is adult
    # find person according to country type for ADULTS
    if(country_type == "low_risk"){
      target_person <- find_person(combined_matrix_low_risk, smokingStatus, ageStatus,gender, bp,tc)
    }else{
      target_person <- find_person(combined_matrix_high_risk, smokingStatus, ageStatus,gender, bp,tc)
    }
  }
  return(target_person)
  
}


get_persons_risk_point <- function(target_person, ageStatus){
  # if person is young than cv Risk score can be found with person$cvRisk
  # if person is adult risk score can be found with target_person$point
  if(ageStatus == -1){
    point <- target_person$riskPoint
  }else{
    point <- target_person$point
  }
  return(point)
}

get_modal_body_detailed <- function(est, input,currUnit){
  est <- as.numeric(est)
  if(currUnit == "mmol/L"){
    est <- est * 38.66976
  }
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
  
  
  target_person <- find_adult_or_young_people(combined_matrix_high_risk,combined_matrix_low_risk, youngPeopleRisk_matrix, smokingStatus, ageStatus,gender, bp,tc,country_type)
  
  
  
  # find person's risk point
  # assign
  point <- get_persons_risk_point(target_person, ageStatus)
  
  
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
  
  # if(input$select_guideline ==  "2021 TEMD"){
  #   return(3)
  # }
}

generate_div_content_for_interpretation <- function(inputId, label, choices, selected){
  # This function for creating div and get input from the user
  div <- tags$div(
    style = 'display: flex; justify-content: center;',
    selectInput(inputId, label, choices = choices, selected = selected)
  )
  return(div)
}

generate_2019_ACC_AHA_guideline_questions <- function(){
  # Select age
  div1 <- generate_div_content_for_interpretation("SelectAgeACC","Age",c("Young Person","40-49", "50-54","55-59","60-64","65-69","70+"),selected="40-49")
  divlist <- list(div1)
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
  div2 <- generate_div_content_for_interpretation("SelectAge", "Age", c("Young Person","40-49", "50-54","55-59","60-64","65-69","70+"), selected = "40-49")
  # Gender
  div3 <- generate_div_content_for_interpretation("SelectGender", "Gender", choices = c("Female", "Male"), selected = "Male")
  # Smoking
  div4<- generate_div_content_for_interpretation("SelectSmoking", "Smoking", choices = c("Yes", "No"), selected = "No")
  # Blood Pressure
  div5<- generate_div_content_for_interpretation("SelectBloodPressure", "Blood Pressure", choices = c("180+", "160-179","140-159","120-139"), selected = "160-179")
  
  divlist <- list(div1, div2, div3, div4, div5)
  
}

get_tables <- function(age, ldl){
  age <- convert_age(age)
  if(age >= 40 && age <= 65){
    # acc table for 40-75
    table <- sprintf('<!DOCTYPE html>
    <html>
    <head>
    <style type="text/css">
.tg  {border-collapse:collapse;border-spacing:0;}
.tg td{border-color:black;border-style:solid;border-width:1px;font-family:Arial, sans-serif;font-size:14px;
  overflow:hidden;padding:10px 5px;word-break:normal;}
.tg th{border-color:black;border-style:solid;border-width:1px;font-family:Arial, sans-serif;font-size:14px;
  font-weight:normal;overflow:hidden;padding:10px 5px;word-break:normal;}
.tg .tg-6cky{background-color:#fed54e;border-color:inherit;text-align:left;vertical-align:top}
.tg .tg-1ham{background-color:#faa64a;border-color:inherit;text-align:left;vertical-align:top}
.tg .tg-9ubg{background-color:#6DC285;border-color:inherit;font-weight:bold;text-align:left;vertical-align:top}
.tg .tg-828o{background-color:#3D6FB7;border-color:inherit;font-weight:bold;text-align:left;vertical-align:top}
.tg .tg-ltuf{background-color:#ec2128;border-color:inherit;color:#ffffff;font-weight:bold;text-align:left;vertical-align:top}
.tg .tg-p8na{background-color:#acafb3;border-color:inherit;font-weight:bold;text-align:left;vertical-align:top}
.tg .tg-0pky{border-color:inherit;text-align:left;vertical-align:top}
.tg .tg-445i{background-color:#639DD4;border-color:inherit;font-weight:bold;text-align:left;vertical-align:top}
.tg .tg-4g1w{background-color:#6dc285;border-color:inherit;font-weight:bold;text-align:left;vertical-align:top}
.tg .tg-o5iv{background-color:#639dd4;border-color:inherit;text-align:left;vertical-align:top}
</style>
</head>
<body>
<table class="tg">
<thead>
  <tr>
    <th class="tg-ltuf" colspan="3">Primary Prevention Recommendations for Adults 40 to 75 Years of Age With LDL-C Levels 70 to 189 mg/dL (1.7 to 4.8 mmol/L)<br><br>Referenced studies that support recommendations are summarized in Online Data Supplement 16.</th>
  </tr>
</thead>
<tbody>
  <tr>
    <td class="tg-p8na">COR</td>
    <td class="tg-p8na">LOR</td>
    <td class="tg-p8na">Recommendations</td>
  </tr>
  <tr>
    <td class="tg-9ubg">I</td>
    <td class="tg-828o"><span style="font-weight:bold">A</span></td>
    <td class="tg-0pky">1. In adults at intermediate-risk, statin therapy reduces risk of ASCVD, and in the context <br>of a risk discussion, if a decision is made for  statin therapy, a moderate-intensity statin should be recommended.<sup>S4.4.2-1-S4.4.2-8</sup></td>
  </tr>
  <tr>
    <td class="tg-9ubg"><span style="font-weight:bold">I</span></td>
    <td class="tg-828o"><span style="font-weight:bold">A</span></td>
    <td class="tg-0pky">2. In intermediate-risk patients, LDL-C levels should be reduced by 30%% or more, and for optimal ASCVD risk reduction, especially in high-risk patients, levels should be reduced by 50%% or more.<sup>S4.4.2-1,S4.4.2-4-S4.4.2-9</sup></td>
  </tr>
  <tr>
    <td class="tg-9ubg"><span style="font-weight:bold">I</span></td>
    <td class="tg-445i"><span style="font-weight:bold">B-NR</span></td>
    <td class="tg-0pky">3. For the primary prevention of clinical ASCVD* in adults 40 to 75 years of age without diabetes mellitus and with an LDL-C level of 70 to 189 mg/dL (1.7 to 4.8 mmol/L), the 10-year ASCVD risk of a first "hard" ASCVD event (fatal and nonfatal MI or stroke) should be estimated by using the race- and sex-specific PCE, and adults should be categorized as being at low risk (&lt;5%%), borderline risk (5%% to &lt;7.5%%), intermediate-risk (???7.5%% to &lt;20%%), and high-risk (???20%%).<sup>S4.4.2-10,S4.4.2-11</sup></td>
  </tr>
  <tr>
    <td class="tg-4g1w">I</td>
    <td class="tg-o5iv"><span style="font-weight:bold">B-NR</span></td>
    <td class="tg-0pky">4. Clinicians and patients should engage in a risk discussion that considers risk factors, adherence to healthy lifestyle, the potential for ASCVD risk-reduction benefits, and the potential for adverse effects and drug-drug interactions, as well as patient preferences, for an individualized treatment decision.<sup>S4.4.2-12-S4.4.2-14</sup></td>
  </tr>
  <tr>
    <td class="tg-6cky"><span style="font-weight:bold">I</span></td>
    <td class="tg-o5iv"><span style="font-weight:bold">B-NR</span></td>
    <td class="tg-0pky">5. In intermediate-risk adults, risk-enhancing factors favor initiation or intensification of statin therapy.<sup>S4.4.2-6,S4.4.2-15-S4.4.2-22</sup></td>
  </tr>
  <tr>
    <td class="tg-6cky"><span style="font-weight:bold">IIa</span></td>
    <td class="tg-o5iv"><span style="font-weight:bold">B-NR</span></td>
    <td class="tg-0pky">6. In intermediate-risk or selected borderline-risk adults, if the decision about statin use remains uncertain, it is reasonable to use a CAC score in the decision to withhold, postpone or initiate statin therapy.<sup>S4.4.2-15,S4.4.2-17,S4.4.2-23</sup></td>
  </tr>
  <tr>
    <td class="tg-6cky"><span style="font-weight:bold">IIa</span></td>
    <td class="tg-o5iv"><span style="font-weight:bold">B-NR</span></td>
    <td class="tg-0pky">7. In intermediate-risk adults or selected borderline-risk adults in whom a CAC score is measured for the purpose of making a treatment decision, AND <br>??? If the coronary calcium score is zero, it is reasonable to withhold statin therapy and reassess in 5 to 10 years, as long as higher risk conditions are absent (diabetes mellitus, family history of premature CHD, cigarette smoking);<br>??? If CAC score is 1 to 99, it is reasonable to initiate statin therapy for patients ???55 years of age;<br>??? If CAC score is 100 or higher or in the 75th percentile or higher, it is reasonable to initiate statin therapy.<sup>S4.4.2-17,S4.4.2-23</sup></td>
  </tr>
  <tr>
    <td class="tg-1ham"><span style="font-weight:bold">IIb</span></td>
    <td class="tg-o5iv"><span style="font-weight:bold">B-R</span></td>
    <td class="tg-0pky">8. In intermediate-risk adults who would benefit from more aggressive LDL-C lowering and in whom high-intensity statins are advisable but not acceptable or tolerated, it may be reasonable to add a nonstatin drug (ezetimibe or bile acid sequestrant) to a moderate-intensity statin.<sup>S4.4.2-9</sup></td>
  </tr>
  <tr>
    <td class="tg-1ham"><span style="font-weight:bold">IIb</span></td>
    <td class="tg-o5iv"><span style="font-weight:bold">B-R</span></td>
    <td class="tg-0pky">9. In patients at borderline risk, in risk discussion, the presence of risk-enhancing factors may justify initiation of moderate-intensity statin therapy.<sup>S4.4.2-17,S4.4.2-24</sup></td>
  </tr>
  <tr>
    <td class="tg-0pky" colspan="3">* Definition of clinical ASCVD includes acute coronary syndrome (ACS), those with history of myocardial infarction (MI), stable or unstable angina or coronary or other arterial revascularization, stroke, transient ischemic attack (TIA), or peripheral artery disease (PAD) including aortic aneurysm, all of atherosclerotic origin. <a href="https://www.ahajournals.org/doi/pdf/10.1161/CIR.0000000000000677">More Detail</a></td>
  </tr>
</tbody>
</table>
</body>
</html>
                     %s',"")
  }
  
  else if(age == -1){
    # children table
    table <- sprintf('<!DOCTYPE html>
<html>
<head>
<style type="text/css">
.tg  {border-collapse:collapse;border-spacing:0;}
.tg td{border-color:black;border-style:solid;border-width:1px;font-family:Arial, sans-serif;font-size:14px;
  overflow:hidden;padding:10px 5px;word-break:normal;}
.tg th{border-color:black;border-style:solid;border-width:1px;font-family:Arial, sans-serif;font-size:14px;
  font-weight:normal;overflow:hidden;padding:10px 5px;word-break:normal;}
.tg .tg-6cky{background-color:#fed54e;border-color:inherit;text-align:left;vertical-align:top}
.tg .tg-1ham{background-color:#faa64a;border-color:inherit;text-align:left;vertical-align:top}
.tg .tg-p5mo{background-color:#a1c1e6;border-color:inherit;text-align:left;vertical-align:top}
.tg .tg-94eh{background-color:#629dd5;border-color:inherit;text-align:left;vertical-align:top}
.tg .tg-828o{background-color:#3D6FB7;border-color:inherit;font-weight:bold;text-align:left;vertical-align:top}
.tg .tg-ltuf{background-color:#ec2128;border-color:inherit;color:#ffffff;font-weight:bold;text-align:left;vertical-align:top}
.tg .tg-p8na{background-color:#acafb3;border-color:inherit;font-weight:bold;text-align:left;vertical-align:top}
.tg .tg-2cdx{background-color:#6abf82;border-color:inherit;font-weight:bold;text-align:left;vertical-align:top}
.tg .tg-0pky{border-color:inherit;text-align:left;vertical-align:top}
.tg .tg-ivt2{background-color:#629dd5;border-color:inherit;font-weight:bold;text-align:left;vertical-align:top}
.tg .tg-lnml{background-color:#fed54e;border-color:inherit;font-weight:bold;text-align:left;vertical-align:top}
</style>
</head>
<body>
<table class="tg">
<thead>
  <tr>
    <th class="tg-ltuf" colspan="3">Recommendations for Children and Adolescents<br><br>Referenced studies that support recommendations are summarized in Online Data Supplements 18 to 21.<br></th>
  </tr>
</thead>
<tbody>
  <tr>
    <td class="tg-p8na">COR</td>
    <td class="tg-p8na">LOR</td>
    <td class="tg-p8na">Recommendations</td>
  </tr>
  <tr>
    <td class="tg-2cdx">I</td>
    <td class="tg-828o"><span style="font-weight:bold">A</span></td>
    <td class="tg-0pky">1. In children and adolescents with lipid disorders related to obesity, it is recommended to intensify lifestyle therapy, including moderate caloric restriction and regular aerobic physical activity.S4.4.4.3-1-54.4.4.3-4<br></td>
  </tr>
  <tr>
    <td class="tg-2cdx"><span style="font-weight:bold">I</span></td>
    <td class="tg-ivt2">B-NR</td>
    <td class="tg-0pky">2. In children and adolescents with lipid abnormalities, lifestyle counseling is beneficial for lowering LDL-C.S4.4.4.3-1-5.4.4.4.3-3,54.4.4.3-5-54.4.4.3-12</td>
  </tr>
  <tr>
    <td class="tg-lnml"><span style="font-weight:bold">IIa</span></td>
    <td class="tg-ivt2"><span style="font-weight:bold">B-R</span></td>
    <td class="tg-0pky">3. In children and adolescents 10 years of age or older with an LDL-C level persistently 190 mg/dL or higher (???4.9 mmol/L) or 160 mg/dL or higher (4.1 mmol/L) with a clinical presentation consistent with FH (see Section 4.2.) and who do not respond adequately with 3 to 6 months of lifestyle therapy, it is reasonable to initiate statin therapy.S4.4.4.3-13-54.4.4.3-16</td>
  </tr>
  <tr>
    <td class="tg-lnml">I</td>
    <td class="tg-94eh"><span style="font-weight:bold">B-NR</span></td>
    <td class="tg-0pky">4. In children and adolescents with a family history of either early CVD* or significant hypercholesterolemia,t it is reasonable to measure a fasting or nonfasting lipoprotein profile as early as age 2 years to detect FH or rare forms of hypercholesterolemia $4.4.4.3-17-54.4.4.3-21</td>
  </tr>
  <tr>
    <td class="tg-6cky"><span style="font-weight:bold">IIa</span></td>
    <td class="tg-94eh"><span style="font-weight:bold">B-NR</span></td>
    <td class="tg-0pky">5. In children and adolescents found to have moderate or severe hypercholesterolemia, it is reasonable to carry out reverse-cascade screening of family members, which includes cholesterol testing for first-, second-, and when possible, third-degree biological relatives, for detection of familial forms of hy percholesterolemia $4.4.4.3-22-54.4.4.3-24</td>
  </tr>
  <tr>
    <td class="tg-6cky"><span style="font-weight:bold">IIa</span></td>
    <td class="tg-p5mo"><span style="font-weight:bold">C-LD</span></td>
    <td class="tg-0pky">6. In children and adolescents with obesity or other metabolic risk factors, it is reasonable to measure a fasting lipid profile to detect lipid disorders as components of the metabolic syndrome. $4.4.4.3-25-54.4.4.3-27</td>
  </tr>
  <tr>
    <td class="tg-1ham"><span style="font-weight:bold">IIb</span></td>
    <td class="tg-94eh"><span style="font-weight:bold">B-NR</span></td>
    <td class="tg-0pky">7. In children and adolescents without cardiovascular risk factors or family history of early CVD, it may be reasonable to measure a fasting lipid profile or nonfasting non HDL-C once between the ages of 9 and 11 years, and again between the ages of 17 and 21 years, to detect moderate to severe lipid abnormalities. $4.4.4.3-19,54.4.4.3-21,54.4.4.3-27-54.4.4.3-29<br></td>
  </tr>
  <tr>
    <td class="tg-0pky" colspan="3">*Family history of early CVD is defined here as MI, documented angina, or atherosclerosis by angiography in parents, siblings, grandparents, aunts, or uncles (&lt;55 years of age for men, &lt;65 years of age for women). ???TC ???240 mg/dL (???6.2 mmol/L), LDL-C ???190 mg/dL (???4.9 mmol/L), non-HDL-C ???220 mg/dL (???5.7 mmol/L), or known primary hypercholesterolemia.</td>
  </tr>
</tbody>
</table>
  </body>
  </html>
                     %s',"")
  }
  
  if(ldl >= 190){
    # greater than 190
    table <- paste('<!DOCTYPE html>
<html>
<head>
<style type="text/css">
.tg  {border-collapse:collapse;border-spacing:0;}
.tg td{border-color:black;border-style:solid;border-width:1px;font-family:Arial, sans-serif;font-size:14px;
  overflow:hidden;padding:10px 5px;word-break:normal;}
.tg th{border-color:black;border-style:solid;border-width:1px;font-family:Arial, sans-serif;font-size:14px;
  font-weight:normal;overflow:hidden;padding:10px 5px;word-break:normal;}
.tg .tg-1ham{background-color:#faa64a;border-color:inherit;text-align:left;vertical-align:top}
.tg .tg-p5mo{background-color:#a1c1e6;border-color:inherit;text-align:left;vertical-align:top}
.tg .tg-94eh{background-color:#629dd5;border-color:inherit;text-align:left;vertical-align:top}
.tg .tg-o5v9{background-color:#ffffff;border-color:inherit;color:#333333;text-align:left;vertical-align:top}
.tg .tg-ltuf{background-color:#ec2128;border-color:inherit;color:#ffffff;font-weight:bold;text-align:left;vertical-align:top}
.tg .tg-p8na{background-color:#acafb3;border-color:inherit;font-weight:bold;text-align:left;vertical-align:top}
.tg .tg-2cdx{background-color:#6abf82;border-color:inherit;font-weight:bold;text-align:left;vertical-align:top}
.tg .tg-ivt2{background-color:#629dd5;border-color:inherit;font-weight:bold;text-align:left;vertical-align:top}
.tg .tg-0pky{border-color:inherit;text-align:left;vertical-align:top}
.tg .tg-ocyl{background-color:#fed44f;border-color:inherit;font-weight:bold;text-align:left;vertical-align:top}
.tg .tg-qiwx{background-color:#faa64a;border-color:inherit;font-weight:bold;text-align:left;vertical-align:top}
</style>
</head>
<body>
<table class="tg">
<thead>
  <tr>
    <th class="tg-ltuf" colspan="3">Recommendations for Primary Severe Hypercholesterolemia (LDL-C ???190 mg/dL [???4.9 mmol/L])<br><br>Referenced studies that support recommendations are summarized in Online Data Supplements 9 and 10.<br></th>
  </tr>
</thead>
<tbody>
  <tr>
    <td class="tg-p8na">COR</td>
    <td class="tg-p8na">LOR</td>
    <td class="tg-p8na">Recommendations</td>
  </tr>
  <tr>
    <td class="tg-2cdx">I</td>
    <td class="tg-ivt2"><span style="font-weight:bold">B-R</span></td>
    <td class="tg-0pky">1. In patients 20 to 75 years of age with an LDL-C level of 190 mg/dL or higher (???4.9 mmol/L), maximally tolerated statin therapy is recommended, $4.2-1-54.2-7</td>
  </tr>
  <tr>
    <td class="tg-ocyl"><span style="font-weight:bold">IIa</span></td>
    <td class="tg-ivt2">B-R</td>
    <td class="tg-0pky">2. In patients 20 to 75 years of age with an LDL-C level of 190 mg/dL or higher (24.9 mmol/L) who achieve less than a 50%% reduction in LDL-C while receiving maximally tolerated statin therapy and/ or have an LDL-C level of 100 mg/dL or higher (22.6 mmol/L), ezetimibe therapy is reasonable 54.2-8-54.2-10</td>
  </tr>
  <tr>
    <td class="tg-qiwx"><span style="font-weight:bold">IIb</span></td>
    <td class="tg-ivt2"><span style="font-weight:bold">B-R</span></td>
    <td class="tg-0pky">3. In patients 20 to 75 years of age with a baseline LDL-C level of 190 mg/dL or higher (???4.9 mmol/L), who achieve less than a 50%% reduction in LDL-C levels and have fasting triglycerides 300 mg/dL or lower (???3.4 mmol/L), while taking maximally tolerated statin and ezetimibe therapy, the addition of a bile acid sequestrant may be considered $4.2-11,54.2-12</td>
  </tr>
  <tr>
    <td class="tg-qiwx">IIb</td>
    <td class="tg-94eh"><span style="font-weight:bold">B-R</span></td>
    <td class="tg-0pky">4. In patients 30 to 75 years of age with heterozygous FH and with an LDL-C level of 100 mg/dL or higher (22.6 mmol/L) while taking maximally tolerated statin and ezetimibe therapy, the addition of a PCSK9 inhibitor may be considered $4.2-9,54.2-13-542-15</td>
  </tr>
  <tr>
    <td class="tg-1ham"><span style="font-weight:bold">IIb</span></td>
    <td class="tg-p5mo"><span style="font-weight:bold">C-LD</span></td>
    <td class="tg-0pky">5. In patients 40 to 75 years of age with a baseline LDL-C level of 220 mg/dL or higher (25.7 mmol/L) and who achieve an on-treatment LDL-C level of 130 mg/ dL or higher (23.4 mmol/L) while receiving maximally tolerated statin and ezetimibe therapy, the addition of a PCSK9 inhibitor may be considered $4.2-13-54.2-17</td>
  </tr>
  <tr>
    <td class="tg-o5v9" colspan="2"><span style="font-weight:bold">Value Statement:</span><br><span style="font-weight:bold">Uncertain Value</span><br><span style="font-weight:bold">(B-NR)</span></td>
    <td class="tg-0pky">6. Among patients with FH without evidence of clinical ASCVD taking maximally tolerated statin and ezetimibe therapy, PCSK9 inhibitors provide uncertain value at mid- 2018 US list prices.</td>
  </tr>
</tbody>
</table>
</body>
</html>
                  %s',"")
    
    
  }
  return(table)
}


get_input_based_on_guideline_window <- function(uiOutputs,guidelineNumber){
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
                <td><strong>LDL-C level, mg/dL</strong></td>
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
                <td>190<</td>
                <td>Very high</td>
                </tr>
                </tbody>
                </table>
                <p>From&nbsp;<a href="https://www.nhlbi.nih.gov/files/docs/guidelines/atglance.pdf" target="_blank" rel="noopener">ATP III Guidelines</a>.</p>
                <p>&nbsp;</p>
                <p><strong>LDL-C targets:</strong></p>
                <ul>
                <li><strong>Very high risk:</strong> guidelines suggest &lt;70mg/dL may be a reasonable option, but data may suggest there is little incremental benefit to this extreme but with high associated cost.</li>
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
      br(),
      
      HTML('For more detailed calculation based on 2019 ACC/AHA guideline please choose age group.'),
      br(),br(),
      generate_2019_ACC_AHA_guideline_questions(),
      
      
      
      # detailed calculation button
      HTML('<!DOCTYPE html>
                          <html>
                          <head>
                            // <title>Table with Text and Button</title>
                          </head>
                          <body>
                            <br>
                            <p></p>
                            <button class="btn action-button" type="button" id="detailed_calculation_btn_acc">Calculate Risk</button>
                          </body>
                          </html>

               '),
      
    )
  }
  
}

server <- function(input, output, session){
  
  
  # check_credentials directly on sqlite db
  res_auth <- secure_server(
    check_credentials = check_credentials(
      "db/shiny_test.sqlite",
    )
  )
  
  output$auth_output <- renderPrint({
    reactiveValuesToList(res_auth)
  })
  
  show_error_and_change_tab <- function(session = session,
                                        title = "Error",
                                        text = NULL,
                                        tab_id = NULL) {
    show_alert(title = title, text = text, type = "error", session = session)
    updateTabsetPanel(session, "generalTabSetPanel", selected = tab_id)
    
    # This did not work
    # observeEvent(input$swal2Container, {
    #   closeSweetAlert(session)
    #   if (!is.null(tab_id)) {
    #     updateTabsetPanel(session, "generalTabSetPanel", selected = tab_id)
    #   }
    # }, once = TRUE)
  }
  
  conversion_function <- function(){
    # conversion of units from mmol/L to mg/dL
    converted_TC <- convert_unit_mmol_to_mgdl(input$numericTC)
    converted_TG <- convert_unit_trig_mmol_to_mgdl(input$numericTG)
    converted_HDL <- convert_unit_mmol_to_mgdl(input$numericHDL)
    
    unit_list <- list(converted_TC, converted_TG, converted_HDL)
    
    return(unit_list)
  }
  
  #### GetData ------
  getData <- function(data,methods,mlMethods,decimal, session,input){
    
    
    # check the returned reactive unit value from the switch button
    if( currentUnit() == "mmol/L"){
      
      if(input$dataInput == 2){
        unit_list <- conversion_function() # convert the units to mg/dL
        data$TC <- unit_list[[1]]
        data$TG <- unit_list[[2]]
        data$HDL <- unit_list[[3]]
      }
      
      if(!is.null(methods)){
        result <- estimations(TC = data$TC,
                              TG =data$TG,
                              HDL = data$HDL,
                              method = methods)
      }
      
      # if no method provided
      if(is.null(methods) && is.null(mlMethods)){
        show_error("noMethodProvided","error")
        return()
        
      }
      
      if(!is.null(mlMethods)){
        mlResult <- ml_estimated(data = data, method = mlMethods)
        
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
          resultData <-mlResult
        }
        resultData <- mlResult
      }
      resultData <- format(round(resultData,decimal),decimal)
      
      if(input$dataInput == 2){
        # if data entry is selected and mmol/L is selected as a unit
        # then we change result unit mg/dL to mmol/L
        resultData[,"est"] <-as.numeric(resultData[,"est"]) * 0.02586 #mg/dL to mmol/L
        resultData[,"est"] <- as.character(resultData[,"est"])
      }else{
        # if data upload is selected and mmol/L is selected as a unit
        # then we change result unit mg/dL to mmol/L
        
        # Convert all elements in the data frame to numeric and multiply by 0.02586
        resultData <- apply(resultData, 2, function(x) as.numeric(x) * 0.02586)
        # Convert all elements in the data frame to as.character
        resultData <- apply(resultData, 2, function(x) as.character(x))
      }
      
      session$userData$resultData <- resultData
      
    }else{
      # if the unit is mg/dL
      if(!is.null(methods)){
        result <- tryCatch({
          estimations_result <- estimations(TC = data$TC,
                                            TG = data$TG, 
                                            HDL = data$HDL,
                                            method = methods)
        },
        error = function(e) {
          # Call show_error() function if an error occurs
          show_error_and_change_tab(session = session, title = "Error", text = "Please check selected variables.", tab_id = "Data Upload")
          
        })
        
      }
      
      # if no method provided
      if(is.null(methods) && is.null(mlMethods)){
        show_error("noMethodProvided","error")
        return()
        
      }
      
      if(!is.null(mlMethods)){
        mlResult <- ml_estimated(data = data, method = mlMethods)
        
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
          resultData <-mlResult
        }
        resultData <- mlResult
      }
      resultData <- format(round(resultData,decimal),decimal)
      session$userData$resultData <- resultData
    }
    
    
    return(resultData)
  }
  
  # observeEvent(input$typeML, {
  #   if(input$typeML == "Beckman"){
  #     load("datas/bdata.Rdata", envir=(temp_env <- new.env()))
  #     session$userData$loadData <- as.list(temp_env)$bdata
  #     updateSelectInput(session,"selectMethod2",
  #                       "Machine Learning Method", selected = "svr", choices = list("Stochastic Gradient Boosting" = "gbm",
  #                                                                                   "k-Nearest Neighbors" = "knn",
  #                                                                                   "Support Vector Machines with Radial Basis Function Kernel" = "svr",
  #                                                                                   "CART" = "cart",
  #                                                                                   "Elastic-Net" = "enet",
  #                                                                                   "Lasso Regression" = "lasso",
  #                                                                                   "Linear Regression" = "lm",
  #                                                                                   "Multivariate Adaptive Regression Spline" = "mars",
  #                                                                                   "Bayesian Regularized Neural Networks" = "nnr",
  #                                                                                   "Random Forest" = "rf",
  #                                                                                   "eXtreme Gradient Boosting" = "xgb"))
  #   }else{
  #     load("datas/rdata.Rdata", envir=(temp_env <- new.env()))
  #     session$userData$loadData <- as.list(temp_env)$rdata
  #     updateSelectInput(session,"selectMethod2",
  #                       "Machine Learning Method", selected = "svr", choices = list("Stochastic Gradient Boosting" = "gbm",
  #                                                                                   "k-Nearest Neighbors" = "knn",
  #                                                                                   "Support Vector Machines with Radial Basis Function Kernel" = "svr",
  #                                                                                   "CART" = "cart",
  #                                                                                   "Elastic-Net" = "enet",
  #                                                                                   "Lasso Regression" = "lasso",
  #                                                                                   "Linear Regression" = "lm",
  #                                                                                   "Multivariate Adaptive Regression Spline" = "mars",
  #                                                                                   "Bayesian Regularized Neural Networks" = "nnr",
  #                                                                                   "Random Forest" = "rf",
  #                                                                                   "eXtreme Gradient Boosting" = "xgb"))
  #   }
  #
  # })
  
  #### UNIT RELATED
  unitOptions <- c("mmol/L", "mg/dL")
  currentUnit <- reactiveVal("mg/dL")
  
  ####### Unit Switch button
  # update current Unit using button
  observeEvent(input$unitSwitchBtn, {
    currentUnitIdx <- match(currentUnit(), unitOptions)
    nextIdx <- ifelse(currentUnitIdx == length(unitOptions), 1, currentUnitIdx + 1)
    currentUnit(unitOptions[nextIdx])
    currentUnit()
    
    if(currentUnit() == "mmol/L"){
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
  
  
  observeEvent(input$detailed_calculation_btn_acc, {
    # detailed calculation with extra parameters
    rowNumber <-  as.numeric(strsplit(input$select_interpretation, "_")[[1]][2])
    data <- session$userData$resultData[rowNumber,]
    currUnit <- currentUnit()
    uiOutputs <- c(get_tables(age = input$SelectAgeACC, ldl = data[,3]))
    uiOutputs <- list(HTML(uiOutputs))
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
        
        tagList(uiOutputs,)
      )
    )
    shinyjs::runjs("shinyjs.showSlidingModal();")
  })
  
  observeEvent(input$detailed_calculation_btn, {
    # detailed calculation with extra parameters
    rowNumber <-  as.numeric(strsplit(input$select_interpretation, "_")[[1]][2])
    data <- session$userData$resultData[rowNumber,]
    
    rowData <- data.frame(row.names = row.names(data),est = data[,3] )
    
    # get modal body detailed
    currUnit <- currentUnit()
    uiOutputs <- get_modal_body_detailed(est = data[,3], input,currUnit)
    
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
    
    
    # Detailed interpretation asking extra parameters
    
    rowNumber <-  as.numeric(strsplit(input$select_interpretation, "_")[[1]][2])
    data <- session$userData$resultData[rowNumber,]
    rowData <- data.frame(row.names = row.names(data),est = data[,3] )
    currUnit <- currentUnit()
    uiOutputs <- getModalBody(row.names(rowData)[1],est = data[,3], input,currUnit)
    
    
    showModal(
      # This is for interpretation dialog screen
      modalDialog(
        
        # close dialog screen button
        title = HTML('<span style="color:#00000; font-size: 20px; font-weight:bold; font-family:sans-serif "><span>
                           <button type = "button" class="close" data-dismiss="modal" ">
                           <span style="color:#00000; ">x <span>
                           </button> '),
        
        
        footer = NULL,
        easyClose = TRUE,
        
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
    message("File is provided:", input$upload$datapath)
    
    data <- read.table(input$upload$datapath,header = TRUE,
                       sep = getDelimeter(input$fileSepDF))
    dataHeaders <- colnames(data)
    message("Column names:" ,paste(dataHeaders, collapse =","))
    
    updateSelectInput(session, "selectTC",
                      choices = c("",dataHeaders)
    )
    updateSelectInput(session, "selectTG",
                      choices = c("",dataHeaders)
    )
    updateSelectInput(session, "selectHDL",
                      choices = c("",dataHeaders)
    )
    
    data[] <- lapply(data, function(x) {
      if(is.numeric(x)) x[x <= 0] <- NA
      return(x)
    })
    
    return(data)
    
  } ,extensions = 'Buttons',options = options)
  
  observeEvent(input$nextTab, {
    
    message("Next button is pressed")
    # Creating a variable for error check
    has_error <- FALSE
    
    if(input$dataInput == 2) {
      message("Data entry tab is selected")
      TG <- input$numericTG
      TC <- input$numericTC
      HDL <- input$numericHDL
      message("TG=", TG, "TC=", TC, "HDL=", HDL)
      
      # TC check
      if (is.null(TC) || is.na(TC) || TC <= 0) {
        show_error("invalidCholesterol", "error")
        message("Error: TC value is invalid")
        has_error <- TRUE
      } 
      # TG check (if TC is valid)
      else if (is.null(TG) || is.na(TG) || TG <= 0) {
        show_error("invalidTriglyceride", "error")
        message("Error: TG value is invalid")
        has_error <- TRUE
      } 
      # HDL check (if TC and TG are both valid)
      else if (is.null(HDL) || is.na(HDL) || HDL <= 0) {
        show_error("invalidLipoprotein", "error")
        message("Error: HDL value is invalid")
        has_error <- TRUE
      } 
    }
    # if data input is file upload
    else if (input$dataInput == 1) {
      message("Upload file tab is selected")
      # check if any file is uploaded
      if (is.null(input$upload)) {
        show_error_and_change_tab(
          session = session,
          title = "ERROR",
          text = "Please provide a file!",
          tab_id = "Data Upload"
        )
        message("Error: no file provided")
        has_error <- TRUE
      }
    }
    
    # if any error not found, pass through the calculate page
    if (!has_error) {
      message("No error, passing through the Estimation page")
      updateTabsetPanel(session, "generalTabSetPanel", selected = "Estimate")
    }
  })
  
  # Interpretation button
  observeEvent(input$select_interpretation, {
    rowNumber <-  as.numeric(strsplit(input$select_interpretation, "_")[[1]][2])
    data <- session$userData$resultData[rowNumber,]
    
    rowData <- data.frame(row.names = row.names(data),est = data[,3] )
    currUnit <- currentUnit()
    uiOutputs <- getModalBody(row.names(rowData)[1],est = data[,3], input,currUnit)
    
    showModal(
      # This is for interpretation dialog screen
      modalDialog(
        # close dialog screen button
        title = HTML('<span style="color:#00000; font-size: 20px; font-weight:bold; font-family:sans-serif "><span>
                           <button type = "button" class="close" data-dismiss="modal" ">
                           <span style="color:#00000; ">x <span>
                           </button> ') ,
        
        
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
        easyClose = TRUE,
        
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
                <td><strong>LDL-C level, mg/dL</strong></td>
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
                <td>190<</td>
                <td>Very high</td>
                </tr>
                </tbody>
                </table>
                <p>From&nbsp;<a href="https://www.nhlbi.nih.gov/files/docs/guidelines/atglance.pdf" target="_blank" rel="noopener">ATP III Guidelines</a>.</p>
                <p>&nbsp;</p>
                <p><strong>LDL-C targets:</strong></p>
                <ul>
                <li><strong>Very high risk:</strong> guidelines suggest &lt;70mg/dL(1.81 mmol/L) may be a reasonable option, but data may suggest there is little incremental benefit to this extreme but with high associated cost.</li>
                <li><strong>High risk</strong> (known CAD, known other atherosclerotic disease, diabetes, etc): &lt;100 mg/dL(2.59 mmol/L).</li>
                <li><strong>Moderate risk</strong> (&gt;1 risk factor*): &lt;130 mg/dL(3.36 mmol/L).</li>
                <li><strong>Lower risk</strong> (0-1 risk factors): &lt;160 mg/dL(4.14 mmol/L).</li>
                </ul>
                <p>From <a href="https://www.nhlbi.nih.gov/health-pro/guidelines/current/cholesterol-guidelines/quick-desk-reference-html" target="_blank" rel="noopener">NCEP 2004 Guidelines</a>.</p>
                <p>&nbsp;</p>
                <p>*Risk factors include diabetes, cigarette smoking, HTN (BP 140/90 mm Hg or on antihypertensive medication), low HDL cholesterol (&lt;40 mg/dL(1.03 mmol/L)),&nbsp;and family history of premature CAD (CAD in male first-degree relative, or father &lt;55 years, or female first-degree relative or mother &lt;65 years).</p></div></div>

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
            choices = c("2019 ESC/EAS", "2019 ACC/AHA"),
            status = "warning"
          ),
          # detailed interpretation button
          actionButton("detailed_interpret_btn", "Detailed Interpretation", class = "btn btn-warning")
          
        )
      )
    )
    shinyjs::runjs("shinyjs.showSlidingModal();")
  })
  
  
  ### input$go -----
  observeEvent(input$go, {
    message("Clicked Go button")
    # Clicked Go Button
    test <- input$numericTC
    message("numericTC value:", test)
    
    output$ResultData <- DT::renderDataTable({
      if (input$dataInput == 2) {
        message("dataModel is creating with manuel data entry")
        dataModel <- data.frame(HDL = input$numericHDL, TC = input$numericTC, TG = input$numericTG)
      } else {
        message("dataModel is creating with data entry")
        data <- read.table(
          input$upload$datapath,
          header = TRUE,
          sep = getDelimeter(input$fileSepDF),
          na.strings = c("", "NA", "NaN", "N/A", " ")
        )
        
        
        selected_cols <- c(input$selectHDL, input$selectTC, input$selectTG)
        data[data == "" | trimws(data) == ""] <- NA
        
        
        for (col in selected_cols) {
          data[[col]] <- suppressWarnings(as.numeric(data[[col]]))
          data[[col]][data[[col]] <= 0] <- NA 
        }
        
        
        message("Changed the values of NA, empty and negative")
        
        
        dataModel <- data.frame(HDL = data[[input$selectHDL]], TC = data[[input$selectTC]], TG = data[[input$selectTG]])
      }
      message("dataModel dimension:", paste(dim(dataModel), collapse = "x"))
      
      # if method was not chosen, do not continue
      res <- getData(dataModel, input$selectMethod, input$selectMethod2, input$decimal, session, input)
      if (is.null(res)) {
        show_error("noMethodProvided", "error")
        message("getData() returns NULL. Stopped the process.")
        return(NULL)
      }
      resultData <- res
      message("getData() has a result. Number of rows:", nrow(resultData))
      
      if (input$dataInput == 2) {
        message("Manuel data entry tab, add ekstra columns")
        names <- row.names(resultData)
        methodTypes <- matrix(nrow = nrow(resultData))
        for (i in seq_len(nrow(resultData))) {
          name <- names[i]
          methodTypes[i] <- label_data(name)
        }
        
        # prepare row names and tooltips 
        rowNamesOfResultData <- as.matrix(rownames(resultData))
        rowNamesOfResultData <- fix_method_names_in_the_table(rowNamesOfResultData, tooltip_descriptions)
        
        resultData <- as.data.frame(
          cbind(
            methodName = rowNamesOfResultData,
            type = methodTypes,
            Interpretation = shinyInput(
              actionButton,
              nrow(resultData),
              'button_',
              label = "Interpretation",
              onclick = 'Shiny.onInputChange(\"select_interpretation\", this.id)'
            ),
            resultData
          )
        )
        
        # prepare the column names
        colnames(resultData) <- c("Method Name", "Method Types", "Interpretation", "EST")
        


        if (negative_est_value_check(resultData)) {
          show_error("estValue", "error")
          message("Negative EST value was found")
        }
        
        resultData[["Method Types"]] <- NULL
      }
      
      # if data input is file upload, prepare the column names
      if (input$dataInput == 1) {
        message("In data entry tab, preparing column names")
        if (any(colnames(resultData) == "y")) {
          colnames(resultData)[colnames(resultData) == "y"] <- "Multivariate Adaptive Regression Spline"
        }
        # prepare the column names and tooltips 
        colNamesOfResultData <- as.matrix(colnames(resultData))
        colNamesOfResultData <- fix_method_names_in_the_table(colNamesOfResultData, tooltip_descriptions)
        colnames(resultData) <- colNamesOfResultData
        
        # First column should be "ID" column
        resultData <- cbind(ID = 1:nrow(resultData), resultData)
        
      }

      
      # pass LDL-C AI to the first line
      ldl_index <- which(resultData[, 1] == "SVR (RBF kernel)")
      if (length(ldl_index) > 0) {
        resultData <- rbind(resultData[ldl_index, ], resultData[-ldl_index, ])
        message("SVR (RBF kernel) is moved to first raw")
      }
      
      session$userData$resultData <- resultData
      message("resultData is set to session$userData")
      
      resultData[resultData == "" | trimws(resultData) == ""] <- NA
      dt_options <- list(
        dom = 'Blfrtip',
        buttons = c('copy', 'csv', 'excel', 'pdf', 'print'),
        lengthMenu = list(c(10, 30, 50, -1), c('10', '30', '50', 'All')),
        paging = TRUE,
        columnDefs = list(list(className = 'dt-center', targets = "_all")),
        scrollX = TRUE 
      )
      DT::datatable(
        resultData,
        rownames = FALSE,
        escape = FALSE, 
        extensions = "Buttons",
        options = dt_options ,
        selection = "none"
      )
    })
    output$ShowPlot <- renderPlot({
      req(session$userData$resultData)
      message("[ShowPlot] Graph is creating")
      createShowPlot(data = session$userData$resultData)
    }, height = 400, width = 500)
  })
  
  mapping_list <- c(
    "newFormula" = "New Formula",
    "Friedewald" = "Friedewald",
    "Martin_Hopkins" = "Martin/Hopkins",
    "Sampson" = "Sampson",
    "Vujovic" = "Vujovic",
    "Anandraja" = "Anandraja",
    "Ahmadi" = "Ahmadi",
    "Puavillai" = "Puavillai",
    "Teerakanchana" = "Teerakanchana",
    "Delong" = "Delong",
    "Rao" = "Rao",
    "MFE" = "MFE",
    "Hattori" = "Hattori",
    "Cordova" = "Cordova",
    "Chen" = "Chen",
    "Caspian_Formula" = "Caspian Formula",
    "Hata4" = "Hata",
    "Tsai" = "Tsai",
    "Calibrated_Tsai" = "Calibrated Tsai",
    "Tsai_mul_Reg" = "Tsai mul Reg",
    "Balal" = "Balal",
    "Gowda" = "Gowda",
    "Saiedullah" = "Saiedullah",
    "Dansethakul" = "Dansethakul",
    "Lee_Hu" = "Lee Hu",
    "Rasouli" = "Rasouli",
    "ORH" = "ORH",
    "Bauer" = "Bauer",
    "Choi" = "Choi",
    "Stochastic_Gradient_Boosting" = "Gradient Boosting (GBM)",
    "k_Nearest_Neighbors" = "kNN",
    "Support_Vector_Machines_with_Radial_Basis_Function_Kernel" = "SVR (RBF kernel)",
    "Elastic_Net" = "Elastic-net Regression",
    "Lasso_Regression" = "Lasso Regression",
    "Linear_Regression" = "Linear Regression",
    "Multivariate_Adaptive_Regression_Spline" = "MARS",
    "Bayesian_Regularized_Neural_Networks" = "BRNN",
    "Random_Forest" = "Random Forest",
    "eXtreme_Gradient_Boosting" = "XGBoost"
  )
  
  # A list for ttoltip descriptions - it should integrate to manual tab
  tooltip_descriptions <- list(
  #  "New Formula" = "A flexible equation that adjusts the TG/5 ratio based on non-HDL-C levels.",  
  #  "Friedewald" = "Estimated LDL-C = TC - HDL-C - (TG / 5). Only for TG < 400 mg/dL.",
  #  "Sampson" = "A validated, direct method that can be used for TG values up to 800 mg/dL.",
  #  "Martin/Hopkins" = "A flexible equation that adjusts the TG/5 ratio based on non-HDL-C levels.",
  #  "Vujovic" = "An equation for use in normolipidaemic patients.",
  #  "Anandraja" = "A novel equation for estimating LDL-C in Asian Indian subjects.",
  #  "Ahmadi" = "An Iranian-based equation for LDL-C estimation.",
  #  "Puavillai" = "A Thailand-based equation for LDL-C estimation.",
  #  "Teerakanchana" = "A Thai equation that is highly correlated with direct LDL-C.",
  #  "Delong" = "A different approach to the Friedewald equation for patients with TG > 400 mg/dL.",
  #  "Rao" = "A new equation for use in diabetic patients.",
  #  "MFE" = "The new Modified Friedewald Equation.",
  #  "Gradient Boosting (GBM)" = "A machine learning model based on ensemble boosting method.",
  #  "kNN" = "A simple ML algorithm that finds data points closest to the new data.",
  #  "SVR (RBF kernel)" = "AI based estimation model.",
  #  "Elastic-net Regression" = "A regularized regression method that adds penalties to the loss function.",
  #  "Lasso Regression" = "A regression analysis method that performs both variable selection and regularization.",
  #  "Linear Regression" = "A linear approach to modeling the relationship between variables.",
  #  "MARS" = "A non-parametric regression method that builds a model from several smaller linear models.",
  #  "BRNN" = "A neural network model that avoids overfitting with Bayesian regularization.",
  #  "Random Forest" = "An ensemble learning method that builds multiple decision trees during training.",
  #  "XGBoost" = "An efficient and flexible machine learning algorithm."
  )
  
  
  fix_method_names_in_the_table <- function(nameMatrix, tooltip_descriptions) {
    # create new matrix
    newNames <- matrix(nrow = nrow(nameMatrix), ncol = ncol(nameMatrix))
    
    for (i in 1:nrow(nameMatrix)) {
      #get the method name
      originalName <- nameMatrix[i, 1]
      
      # find the nethod name
      displayName <- originalName
      if (originalName %in% names(mapping_list)) {
        displayName <- mapping_list[originalName]
      }
      
      # determine the method belongs which group (EQ or ML)
      methodType <- label_data(originalName)
      
      # Take the tooltip description
      description <- tooltip_descriptions[[displayName]]
      
      if (methodType == "ML") {
        formattedName <- sprintf('<strong>%s</strong>', displayName)
      } else {
        formattedName <- displayName
      }
      
      if (!is.null(description)) {
        newNames[i, 1] <- sprintf('<span title="%s">%s</span>', description, formattedName)
      } else {
        # If description is not provided, just take the formatted name
        newNames[i, 1] <- formattedName
      }
    }
    
    return(newNames)
  }
  
  
  # First group - EQ labels
  eq_list <- c(
    "newFormula" = "New Formula",
    "Friedewald" = "Friedewald",
    "Martin_Hopkins" = "Martin/Hopkins",
    "Sampson" = "Sampson",
    "Vujovic" = "Vujovic",
    "Anandraja" = "Anandraja",
    "Ahmadi" = "Ahmadi",
    "Puavillai" = "Puavillai",
    "Teerakanchana" = "Teerakanchana",
    "Delong" = "Delong",
    "Rao" = "Rao",
    "MFE" = "MFE",
    "Hattori" = "Hattori",
    "Cordova" = "Cordova",
    "Chen" = "Chen",
    "Caspian_Formula" = "Caspian_Formula",
    "Hata4" = "Hata",
    "Tsai" = "Tsai",
    "Calibrated_Tsai" = "Calibrated_Tsai",
    "Tsai_mul_Reg" = "TMR",
    "Balal" = "Balal",
    "Gowda" = "Gowda",
    "Saiedullah" = "Saiedullah",
    "Dansethakul" = "Dansethakul",
    "Lee_Hu" = "Lee_Hu",
    "Rasouli" = "Rasouli",
    "ORH" = "ORH",
    "Bauer" = "Bauer",
    "Choi" = "Choi"
  )
  
  # Second group - ML labels
  ml_list <- c(
    "Stochastic_Gradient_Boosting" = "gbm",
    "k_Nearest_Neighbors" = "knn",
    "Support_Vector_Machines_with_Radial_Basis_Function_Kernel" = "svr",
    "Elastic_Net" = "enet",
    "Lasso_Regression" = "lasso",
    "Linear_Regression" = "lm",
    "Multivariate_Adaptive_Regression_Spline" = "mars",
    "Bayesian_Regularized_Neural_Networks" = "nnr",
    "Random_Forest" = "rf",
    "eXtreme_Gradient_Boosting" = "xgb"
  )
  
  # function that
  # decides the method type according to method's name
  label_data <- function(data) {
    result <- ""
    if (data %in% names(eq_list)) {
      result <- "EQ"
    } else if (data %in% names(ml_list)) {
      result <- "ML"
    } else {
      result <- "UNKNOWN"
    }
    result
  }
  
  negative_est_value_check <- function(data) {
    # Checks if the data has negative est value
    # if data has negative est value then it returns true otherwise false
    
    if (any(data[, "EST"] < 0, na.rm = TRUE)) {
      return(TRUE)
    }
    return(FALSE)
  }
}
