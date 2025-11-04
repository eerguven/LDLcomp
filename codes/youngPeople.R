youngPeopleRisk <- R6::R6Class("youngPeopleRisk",
                            public = list(
                              smokeStatus = NULL,
                              bloodPressure = NULL,
                              cholesterol = NULL,
                              riskPoint = NULL,
                              initialize = function(smokeStatus, bloodPressure, cholesterol, riskPoint) {
                                self$smokeStatus <- smokeStatus
                                self$bloodPressure <- bloodPressure
                                self$cholesterol <- cholesterol
                                self$riskPoint <- riskPoint
                              }
                            )
)



# Function to find a specific young people risk point in the matrix based on multiple criteria
find_youngPeopleRisk_point <- function(matrix, smokeStatus, bloodPressure, cholesterol) {
  found_point <- NULL
  
  for (youngPeopleRisk in matrix) {
    if (
      youngPeopleRisk$smokeStatus == smokeStatus &&
      youngPeopleRisk$bloodPressure == bloodPressure &&
      youngPeopleRisk$cholesterol == cholesterol
    ) {
      found_youngPeopleRisk <- youngPeopleRisk
      break
    }
  }
  
  return(found_youngPeopleRisk)
}







target <- find_youngPeopleRisk_point(youngPeopleRisk_matrix, F, 160, 6)

# Print the result
if (!is.null(target)) {
  cat("Found person:\n")
  cat("Smoker:", target$smokeStatus, "\n")
  cat("BP:", target$bloodPressure, "\n")
  cat("Cho:", target$cholesterol, "\n")
  cat("RP:", target$riskPoint, "\n")


} else {
  cat("Person not found.\n")
}


#smoke bp cho rp
youngPeopleRisk1 <- youngPeopleRisk$new(F, 180, 4, 3)
youngPeopleRisk2 <- youngPeopleRisk$new(F, 180, 5, 3)
youngPeopleRisk3 <- youngPeopleRisk$new(F, 180, 6, 4)
youngPeopleRisk4 <- youngPeopleRisk$new(F, 180, 7, 5)
youngPeopleRisk5 <- youngPeopleRisk$new(F, 180, 8, 6)

#smoke bp cho rp
youngPeopleRisk6 <- youngPeopleRisk$new(F, 160, 4, 2)
youngPeopleRisk7 <- youngPeopleRisk$new(F, 160, 5, 3)
youngPeopleRisk8 <- youngPeopleRisk$new(F, 160, 6, 3)
youngPeopleRisk9 <- youngPeopleRisk$new(F, 160, 7, 4)
youngPeopleRisk10 <- youngPeopleRisk$new(F, 160, 8, 4)



#smoke bp cho rp
youngPeopleRisk11 <- youngPeopleRisk$new(F, 140, 4, 1)
youngPeopleRisk12 <- youngPeopleRisk$new(F, 140, 5, 2)
youngPeopleRisk13 <- youngPeopleRisk$new(F, 140, 6, 2)
youngPeopleRisk14 <- youngPeopleRisk$new(F, 140, 7, 2)
youngPeopleRisk15 <- youngPeopleRisk$new(F, 140, 8, 3)

#smoke bp cho rp
youngPeopleRisk16 <- youngPeopleRisk$new(F, 120, 4, 1)
youngPeopleRisk17 <- youngPeopleRisk$new(F, 120, 5, 1)
youngPeopleRisk18 <- youngPeopleRisk$new(F, 120, 6, 1)
youngPeopleRisk19 <- youngPeopleRisk$new(F, 120, 7, 2)
youngPeopleRisk20 <- youngPeopleRisk$new(F, 120, 8, 2)
###################################################
###################################################
###################################################
###################################################
###################################################
###################################################
###################################################
###################################################
###################################################
#smoke bp cho rp
youngPeopleRisk21 <- youngPeopleRisk$new(T, 180, 4, 6)
youngPeopleRisk22 <- youngPeopleRisk$new(T, 180, 5, 7)
youngPeopleRisk23 <- youngPeopleRisk$new(T, 180, 6, 8)
youngPeopleRisk24 <- youngPeopleRisk$new(T, 180, 7, 10)
youngPeopleRisk25 <- youngPeopleRisk$new(T, 180, 8, 12)

#smoke bp cho rp
youngPeopleRisk26 <- youngPeopleRisk$new(T, 160, 4, 4)
youngPeopleRisk27 <- youngPeopleRisk$new(T, 160, 5, 5)
youngPeopleRisk28 <- youngPeopleRisk$new(T, 160, 6, 6)
youngPeopleRisk29 <- youngPeopleRisk$new(T, 160, 7, 7)
youngPeopleRisk30 <- youngPeopleRisk$new(T, 160, 8, 8)



#smoke bp cho rp
youngPeopleRisk31 <- youngPeopleRisk$new(T, 140, 4, 3)
youngPeopleRisk32 <- youngPeopleRisk$new(T, 140, 5, 3)
youngPeopleRisk33 <- youngPeopleRisk$new(T, 140, 6, 4)
youngPeopleRisk34 <- youngPeopleRisk$new(T, 140, 7, 5)
youngPeopleRisk35 <- youngPeopleRisk$new(T, 140, 8, 6)

#smoke bp cho rp
youngPeopleRisk36 <- youngPeopleRisk$new(T, 120, 4, 2)
youngPeopleRisk37 <- youngPeopleRisk$new(T, 120, 5, 2)
youngPeopleRisk38 <- youngPeopleRisk$new(T, 120, 6, 3)
youngPeopleRisk39 <- youngPeopleRisk$new(T, 120, 7, 3)
youngPeopleRisk40 <- youngPeopleRisk$new(T, 120, 8, 4)



youngPeopleRisk_matrix <-matrix(c(youngPeopleRisk1, youngPeopleRisk2, youngPeopleRisk3, youngPeopleRisk4, youngPeopleRisk5, 
                                  youngPeopleRisk6, youngPeopleRisk7, youngPeopleRisk8, youngPeopleRisk9, youngPeopleRisk10,
                                  youngPeopleRisk11, youngPeopleRisk12, youngPeopleRisk13, youngPeopleRisk14, youngPeopleRisk15,
                                  youngPeopleRisk16, youngPeopleRisk17, youngPeopleRisk18, youngPeopleRisk19, youngPeopleRisk20,
                                  youngPeopleRisk21, youngPeopleRisk22, youngPeopleRisk23, youngPeopleRisk24,youngPeopleRisk25, 
                                  youngPeopleRisk26, youngPeopleRisk27, youngPeopleRisk28, youngPeopleRisk29, youngPeopleRisk30, 
                                  youngPeopleRisk31, youngPeopleRisk32, youngPeopleRisk33, youngPeopleRisk34, youngPeopleRisk35,
                                  youngPeopleRisk36, youngPeopleRisk37, youngPeopleRisk38, youngPeopleRisk39, youngPeopleRisk40), nrow = 4, ncol = 10, byrow = TRUE)

save(youngPeopleRisk_matrix, file = "data/youngPeopleRisk.RData")
