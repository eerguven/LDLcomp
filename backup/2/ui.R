library(shinyjs)
library(shinymanager)
ui <- fluidPage(
  tags$head(
    tags$script(src="getIP.js")
  ),
  useShinyjs(),
  title = "LDL-C",
  includeCSS("www/css/bootstrap.min.css"),
  includeCSS("www/css/fontawesome/css/fontawesome.css"),
  includeCSS("www/css/fontawesome/css/brands.css"),
  includeCSS("www/css/fontawesome/css/solid.css"),
  includeCSS("www/css/style.css"),
  tags$script(src ='https://unpkg.com/sweetalert/dist/sweetalert.min.js'),
  tags$script(src = "//cdn.jsdelivr.net/npm/sweetalert2@11"),
  tags$script(src = "js/site.js"),
  tags$head(HTML("<title>LDL-C Calculator</title>")),
  tags$style(HTML(".unit-label { margin-top: 25px; }")),
navbarPage(id = "generalTabSetPanel", HTML("<span style = 'margin-top: 20px'> LDL-C Calculator</span>"), 
           tabPanel("About",
                    #sidebarPanel(class="aboutSidebarPanel",HTML('<left><img src="images/func.png" style="width:100%;height:auto" ></center>'), width = 2),
                    
                    mainPanel( 
                      
                      h4(tags$b('A web tool to calculate LDL-C')),
                      
                                 HTML('<div class="row"> <div class="col-md-6"> <p align="justify" style="margin-left:45px;margin-top:24px">
                                 <strong> About the LDL-C Calculator </strong> <br>

Welcome to the LDL-C Calculator, a valuable tool designed to help you better understand and manage your cholesterol levels. This calculator was created with a focus on empowering individuals to take control of their cardiovascular health by providing a simple and convenient way to estimate their LDL-C levels, a key indicator of heart health.<br>

<strong>Our Mission</strong><br>

At the LDL-C Calculator, our mission is to promote heart health awareness and education. We believe that knowledge is the first step towards making informed decisions about your well-being. By offering this user-friendly platform, we aim to contribute to the prevention and management of heart-related conditions.<br>

<strong>How it Works</strong> <br>

Our calculator utilizes the latest medical guidelines and research to estimate your LDL-C level based on input data such as your total cholesterol, HDL cholesterol, and triglyceride levels. The results provided are intended to be informative and should not replace professional medical advice. Always consult with your healthcare provider for a comprehensive evaluation and personalized guidance.<br>

<strong>Why LDL-C Matters</strong> <br>

Low-Density Lipoprotein Cholesterol (LDL-C) is often referred to as "bad" cholesterol because elevated levels can increase the risk of cardiovascular diseases, including heart attacks and strokes. Monitoring your LDL-C level is a crucial step in managing your cardiovascular health. This calculator aims to make that process as straightforward as possible.<br>

<strong>Privacy and Security</strong> <br>

We take your privacy seriously. Any data you input into the calculator is treated with the utmost confidentiality. We do not store or share your personal information. Our goal is to provide a secure and anonymous environment for you to assess your LDL-C level.<br>

<strong>Get In Touch</strong> <br>

We value your feedback and suggestions. If you have any questions, concerns, or ideas for improvement, please do not hesitate to reach out to us. We are  here to support you on your journey to a heart-healthy lifestyle.

Thank you for choosing the LDL-C Calculator. Your health is important to us, and we are honored to be a part of your wellness journey.<br>
                                      
                                      Sincerely,<br>PMAA</p></div>
                      
                                 </div>
                                 '),

                      #            HTML('<p align="justify"> Here the web-tool application is presented to implement the combination approaches available in the dtComb package. This application allows users to upload their own data (Data Upload tab), build models (Analysis tab), present the results (Graphs tab)
                      # and make new predictions (Predict tab) from the model built. More detailed information about the combination methods and approaches through this web-tool and dtComb  package can be found in the paper of the package. All source codes are in GitHub.</p>'),
                      #            HTML('<div class="row">
                      #           <div class="col-lg-12" style="margin-top:35px">
                      #            <div class="col-lg-4"><center><img src="images/plot2.png" style="width:65%;height:auto" ></center></div>
                      #             <div class="col-lg-4"><center><img src="images/plot3.png" style="width:65%;height:auto" ></center></div>
                      #              <div class="col-lg-4"><center><img src="Fig.png" style="width:65%;height:auto" ></center></div>
                      #              </div>
                      #              </div>
                      #           '),
                      #            HTML('<p align="justify"> If you use this tool for your research please cite: …</p>'),

                      
                      
                      width = 9),
           ),
             tabPanel("Data Upload",
                        sidebarPanel(
                          "Input data", width = 3,
                          radioButtons("dataInput", "", list("Upload a file" = 1,"Data entry" = 2), selected = 2),
                          # switch unit button
                          fluidRow(
                            column(6,textOutput("inputUnit")),  # Use 9 out of 12 columns for the text output
                            column(6, align = "right",   style = "display: flex; align-items: center; justify-content: flex-end;",# Use 3 out of 12 columns for the button, aligning it to the right
                                   actionButton("unitSwitchBtn", "",icon = icon("exchange-alt"), width = 150))
                          ),
                          conditionalPanel(condition = "input.dataInput == '2'",
                                           numericInput("numericTC", "Total Cholesterol", value = 200),
                                           numericInput("numericTG","Triglycerides", value = 56),
                                           numericInput("numericHDL","High-Density Lipoprotein ", value = 30),
                                           
                          ),
                          conditionalPanel(condition = "input.dataInput == '1'",
                                           fileInput("upload", "", multiple = FALSE),
                                           radioButtons("fileSepDF", "Delimiter:", 
                                                        list("Comma" = 1, "Tab" = 2, "Semicolon" = 3, "Space" = 4),
                                                        selected = 2),
                                           selectInput("selectTC", "Total Cholesterol", choices = NULL),
                                           selectInput("selectTG", "Triglycerides", choices = NULL),
                                           selectInput("selectHDL", "High-Density Lipoprotein", choices = NULL),
                                           
                                           
                                           HTML('<br>'),
                                           HTML('<p>You can upload your data separated by comma, tab, semicolon or space.</p>'),
                                           HTML('<p><b>Note</b>: First row must be the header including the variable names.</p>')
                          ),
                          actionButton("nextTab","Next", style="color: #fff; background-color: #1ab083; border-color: #21ae7c")
                        ),
                        mainPanel(width = 9, DT::dataTableOutput("RawData"))
             ), tabPanel("Calculate",
                         sidebarPanel(
                           "", width = 3,
                           
                           selectInput("selectMethod", "Equations Method", multiple = TRUE, selected = "Martin_Hopkins", choices = list("Friedewald"="Friedewald",
                                                                                                                                        "Martin/Hopkins" = "Martin_Hopkins",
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
                                                                                                                                        "Hata"="Hata",
                                                                                                                                        "Tsai"="Tsai",
                                                                                                                                        "Calibrated_Tsai"="Calibrated_Tsai",
                                                                                                                                        "TMR"="TMR",
                                                                                                                                        "Balal"="Balal",
                                                                                                                                        "Gowda"="Gowda")),
                           HTML('<p>Select Equations Method if you want to use existing LDL-C formulas. Remember, you can choose more than one equation.</p>'),
                           HTML('<br>'),
                           
                           selectInput("selectMethod2", "Machine Learning Method", multiple = TRUE, selected = "svr", choices = list("Stochastic Gradient Boosting" = "gbm", 
                                                                                                                                     "k-Nearest Neighbors" = "knn",
                                                                                                                                     "Support Vector Machines with Radial Basis Function Kernel" = "svr", 
                                                                                                                                     "CART" = "cart", 
                                                                                                                                     "Elastic-Net" = "enet",
                                                                                                                                     "Lasso Regression" = "lasso", 
                                                                                                                                     "Linear Regression" = "lm", 
                                                                                                                                     "Multivariate Adaptive Regression Spline" = "mars", 
                                                                                                                                     "Bayesian Regularized Neural Networks" = "nnr",
                                                                                                                                     "Random Forest" = "rf", 
                                                                                                                                     "eXtreme Gradient Boosting" = "xgb")),

                           HTML('<p>If you want to use Machine-Learning (ML) algorithm for LDL-C prediction, please select one of the Methods.</p>'),
                           HTML('<br>'),
                           checkboxInput("chxAdvanced","Advanced",value=0),
                           conditionalPanel(id ="conditionAdvanced", condition = "input.chxAdvanced == '1'",
                                            
                                            numericInput("decimal",
                                                         "Number of Decimal",
                                                         value = 3,
                                                         step = 1,
                                                         max = 5,
                                                         min = 0)
                           ),conditionalPanel(id ="conditionAdvanced", condition = "input.chxAdvanced == '112'",
                                              
                                              textInput("hdnModalTxt","")
                           ),
                           conditionalPanel(id ="conditionAdvanced", condition = "input.chxAdvanced == '1'",
                                            selectInput("typeML", "Select Device", choices = c("Roche", "Beckman"),selected = "Roche")          
                                            
                           ),
                           
                           actionButton("go","GO", style="color: #fff; background-color: #1ab083; border-color: #21ae7c")
                         ),
                         mainPanel(id = "outputcalculate",
                                   width = 9,
                                   tabsetPanel(id = "results",
                                               tabPanel(id = "result", "Result",
                                                        DT::dataTableOutput("ResultData"),uiOutput("popup0"))
                                   )
                         )
             ),
           tabPanel("Manual",
                    mainPanel(
                      width = 9,
                      
                      HTML('<h2><strong>Here, you can find the steps of how to use this web tool. </h2></strong'),
                      br(), br(),br(),
                      
                      HTML('<p><strong>There are 4 tabs which are <em>About</em> , <em>Data Upload</em>, <em>Calculate</em> ,and <em>Manual</em>. </strong>
                      <br><br>
                      <center><img src="manual/Fig1.png" style="width:80%;height:20%" ></center>
                     
                      <br> <strong><span style="color: black;">About:</span></strong> About section is explains the project details. 
                      <br> <strong>Data Upload:</strong> Data Upload section is for uploading the data for the estimations.
                      <br> <strong>Calculate:</strong>  Once the data is uploaded, then under the calculation section. 
                      The LDL value can be estimated through various equations and also machine learning models.
                      <br> <strong> Manual:</strong>  Manual is where you can see instructions of how to use this web tool. 
                      <br><br>
                      </p> </p>'),
                      
                      
                      HTML('<p>
                      <br><br>
                      <strong>In this page you will see two options for input data. If you want to use data entry, choose the proper button.</strong>
                      <strong> Enter the needed information for calculation in <i>mg/dL</i> unit. </strong>
                      <center><img src="manual/1.png" style="width:80%;height:20%" ></center>
                     
                    <br> <br>
                    </p>'),
                      
                      HTML('<p>
                   <br><br>
                  <strong>If you want to enter your file, choose the first button. Then fill the form regarding your data </strong>
                  <center><img src="manual/2.png" style="width:80%;height:20%" ></center>
                  <br> <br>
                    </p>'),
                      
                      HTML('<p>
                      <br><br>
                      <strong>In this page you will see your data that you have uploaded.</strong>
                      <center><img src="manual/Fig4.png" style="width:80%;height:20%" ></center>
                    <br> <br>
                    </p>'),
                      HTML('<p>
                      <br><br>
                      <strong>After completing all the forms, click on the <i>Next</i> button.</strong>
                      <img src="manual/Fig5.png" style="width:80%;height:20%" ></center>
                    <br> <br>
                    </p>'),
                      
                      
                      HTML('<p>
                      <br><br>
                      <strong>In the this page, you can choose <i> Equations Method </i> and <i> Machine Learning Method </i>.  Also, you can adjust your needs with advanced options.</strong>
                      <center><img src="manual/Fig6.png" style="width:80%;height:20%" ></center>
                    <br> <br>
                    </p>'),
                      
                      HTML('<p>
                      <br><br>
                      <strong>In this page you will see the results and exporting options</strong>
                      <center><img src="manual/Fig7.png" style="width:80%;height:20%" ></center>
                    <br> <br>
                    </p>'),
                      
                      HTML('<p>
                      <br><br>
                      <strong>If you want to use <i> Data entry </i> option for input data. Enter the values in the forms, then click <i> Next </i> button.</strong>
                      <center><img src="manual/Fig8.png" style="width:80%;height:20%" ></center>
                    <br> <br>
                    </p>'),
                      
                      HTML('<p>
                      <br><br>
                      <strong>In the this page, you can choose <i> Equations Method </i> and <i> Machine Learning Method </i>.  Also, you can see the <i> interpretation </i> for each method</strong>
                      <center><img src="manual/Fig9.png" style="width:80%;height:20%" ></center>
                    <br> <br>
                    </p>'),
                      
                      HTML('<p>
                      <br><br>
                      <strong>After clicking <i> interpretation </i>, you can see the details</strong>
                      <center><img src="manual/Fig10.png" style="width:80%;height:20%" ></center>
                    <br> <br>
                    </p>'),
                      HTML('<p>
                      <br><br>
                      <strong>In this page you will see more details about method. Also, you can calculate the risk. </strong>
                      <center><img src="manual/Fig11.png" style="width:80%;height:20%" ></center>
                    <br> <br>
                    </p>'),
                      HTML('<p>
                      <br><br>
                      <strong>In this page you will see your risk category</strong>
                      <center><img src="manual/Fig12.png" style="width:80%;height:20%" ></center>
                    <br> <br>
                    </p>'),
                    ),
           ), 
             
             
  )
)








# secure app protects the application with username and password
ui <- secure_app(ui) 












