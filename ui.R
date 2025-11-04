library(shinyjs)
library(shinymanager)
library(shiny.i18n)

# create translator object 
i18n <- Translator$new(translation_json_path = "translator/translator.json")
i18n$set_translation_language("English") # here you select the default translation to display

# ---- manual helpers (LDLcomp) ----
manualImg <- function(src, caption = NULL, width = "100%"){
  tags$figure(
    class = "manual-figure",
    tags$img(
      src   = src,                 # ??r: "manual/01-navbar.png"
      alt   = ifelse(is.null(caption), basename(src), caption),
      class = "manual-img",
      style = paste0("max-width:", width, "; height:auto;")
    ),
    if (!is.null(caption)) tags$figcaption(caption)
  )
}

# ---- manual styles ----
manual_css <- HTML("
.manual-wrap{
  font-family:'Helvetica Neue',Helvetica,Arial,sans-serif;
  color:#333; line-height:1.7;
  max-width: 980px;          /* geni??li??i s??n??rlay??p */
  margin: 0 auto;            /* ortalad??k */
  padding: 0 16px;           /* kenarlardan nefes */
}
.manual-wrap h2{font-weight:700;margin:6px 0 2px;}
.manual-lead{font-size:16px;color:#444;margin-bottom:14px;}
.step-card{
  border:1px solid #e7e7e7; border-radius:12px;
  padding:18px 18px 10px; margin:16px auto;   /* kartlar?? da ortaya hizala */
  box-shadow:0 3px 10px rgba(0,0,0,.04); background:#fff;
}
.step-title{font-weight:700;margin-bottom:10px;color:#2a7066;}
.manual-img{margin:8px 0 0;}
.manual-img img{border-radius:10px;border:1px solid #eee;display:block;width:100%;height:auto;}
.manual-img + figcaption,.manual-figure figcaption{font-size:13px;color:#555;margin-top:6px}

/* G??rsellerin ??ST??NDEK?? a????klama metinlerini biraz b??y??t */
.step-card p{ font-size:16px; }
.step-card p a{ font-size:16px; }

/* ---- TOC (sol h??zl?? men??) ---- */
.manual-layout{display:grid;grid-template-columns:280px 1fr;gap:24px;}
@media(max-width: 992px){ .manual-layout{grid-template-columns:1fr;} }

/* YUMU??ATILMI??, G??LGEL?? ??ER??EVEL?? TOC */
.manual-toc{
  position: sticky; top: 80px;
  align-self: start;
  border-radius:12px; background:#fff;
  padding:12px;                 
  max-height: calc(100vh - 120px);
  overflow:auto;

  /* Daha az keskin g??r??n??m: ince s??n??r + i?? ye??il halo + d???? g??lge */
  border:1px solid rgba(120,195,181,.48);                /* az daha belirgin s??n??r */
  box-shadow:
    0 0 0 4px rgba(120,195,181,.24) inset,               /* i??e do??ru yumu??ak ye??il ??????ma (bir t??k artan) */
    0 8px 20px rgba(0,0,0,.05);                           /* hafif d???? g??lge */
}

/* Linkler */
.manual-toc a{
  display:block; text-decoration:none;
  margin:2px 0;                
  padding:6px 10px;            
  border-radius:6px;
  color:#2a7066; font-weight:600;
  line-height:1.2;
  font-size:15px;              /* bir t??k b??y??t??ld?? */
}
.manual-toc a:hover{ background:#eaf6f3; }

/* Girintiyi belirginle??tir */
.manual-toc .toc-sub{ font-weight:600; color:#255e56; padding-left:30px; }
.manual-toc .toc-sub2{ font-weight:600; color:#255e56; padding-left:46px; }
")

ui <- fluidPage(
  # needed for translations
  shiny.i18n::usei18n(i18n),
  
  tags$head(
    tags$script(src="getIP.js"),
    # yumu??ak kayd??rma
    tags$style(HTML("html{scroll-behavior:smooth;}"))
  ),
  useShinyjs(),
  # # Initialize shi18ny
  # useShi18ny(),
  # title = "LDL-C",
  includeCSS("www/css/bootstrap.min.css"),
  includeCSS("www/css/fontawesome/css/fontawesome.css"),
  includeCSS("www/css/fontawesome/css/brands.css"),
  includeCSS("www/css/fontawesome/css/solid.css"),
  includeCSS("www/css/style.css"),
  tags$script(src ='https://unpkg.com/sweetalert/dist/sweetalert.min.js'),
  tags$script(src = "//cdn.jsdelivr.net/npm/sweetalert2@11"),
  tags$script(src = "js/site.js"),
  #  tags$script(HTML("$(function () { $('[data-toggle=\"tooltip\"]').tooltip() })")),
  #  sprintf('<span data-toggle="tooltip" title=\"%s\">%s</span>', tooltip_text, display_name),
  
  # tags$head(HTML("<title>LDL-C Calculator</title>")),
  tags$style(HTML(".unit-label { margin-top: 25px; }")),
  navbarPage(
    id = "generalTabSetPanel", HTML("LDLcomp"),
    
    # ============ About (ApoBcomp g??r??n??m??) ============
    tabPanel(
      "About",
      mainPanel(
        width = 12,
        div(
          id = "about-section",
          
          # local styles for About
          tags$style(HTML("
:root{ --brand:#280c52; --accent:#78c3b5; --tint-brand:#f2eef9; --tint-accent:#eaf6f3;}
.ldl-card{ 
  padding:30px; 
  border-radius:14px; 
  background:#f9f9f9;   /* A????k gri arka plan */
  box-shadow:0 4px 12px rgba(0,0,0,.05); 
}
.ldl-card.purple{ border-top:4px solid var(--brand); }
.ldl-card.teal{ border-top:4px solid var(--accent); }
.ldl-card h3{ font-weight:600; margin-bottom:15px; color:var(--brand); }
.ldl-card.teal h3{ color:#2a7066; }
.ldl-card i{ margin-right:8px; color:var(--brand); vertical-align:-0.08em; }
.ldl-card.teal i{ color:var(--accent); }
.gradient-border{
  border:1px solid transparent;
  background:
    linear-gradient(#f9f9f9,#f9f9f9) padding-box,
    linear-gradient(90deg, var(--brand), var(--accent)) border-box;
}
")),
          
          style = "font-family:'Helvetica Neue',Helvetica,Arial,sans-serif;color:#333;line-height:1.7;",
          
          # Hero
          div(
            style = "padding:28px 0 10px; margin-bottom:20px; text-align:center;",
            HTML("
      <h1 style='font-size:38px;font-weight:700;margin-bottom:12px;color:#2a7066;'>LDLcomp</h1>
      <p style='font-size:18px;max-width:850px;margin:auto;color:#444;'>
        An interactive, comprehensive web tool to estimate Low-Density Lipoprotein Cholesterol (LDL-C)
        with equation-based and machine-learning methods.
      </p>
    ")
          ),
          
          # Row 1
          div(
            style="display:grid;grid-template-columns:repeat(3,1fr);gap:25px;",
            div(class="ldl-card teal",
                HTML("<h3><i class='fas fa-atom'></i> What is LDL-C?</h3>
                     <p align='justify'>LDL-C is commonly known as ???bad??? cholesterol. Elevated levels increase
                     cardiovascular risk, including heart attack and stroke. Monitoring LDL-C supports prevention,
                     treatment decisions, and follow-up.</p>")
            ),
            div(class="ldl-card teal", style="border-top:4px solid #2a7066;",
                HTML("<h3><i class='fas fa-lightbulb'></i> Why LDLcomp Was Developed</h3>
         <p align='justify'>Existing LDL-C tools are fragmented. LDLcomp unifies widely used equations
         and Machine Learning (ML) models in a single, fast and user-friendly platform for clinicians, researchers and learners.</p>")
            ),
            div(class="ldl-card teal",
                HTML("<h3><i class='fas fa-search'></i> Advanced Methodology</h3>
                     <p><i class='fas fa-check'></i> <strong>Dual Usage:</strong> Single-patient data entry & batch upload</p>
                     <p><i class='fas fa-check'></i> <strong>Comprehensive:</strong> 28 LDL-C Equation Methods & 10 Machine Learning Models</p>
                     <p><i class='fas fa-check'></i> <strong>Dual Output:</strong> LDL-C Levels Estimation & Cardiovascular Risk Score</p>
                     <p><i class='fas fa-check'></i> <strong>Instant Results:</strong> Immediate Estimation and Risk Assessment</p>")
            )
          ),
          
          # ---- Row 2----
          div(
            style="display:grid;grid-template-columns:repeat(3,minmax(280px,1fr));gap:25px;margin-top:25px;margin-bottom:30px;",
            
            # 4) Guideline Alignment
            div(class="ldl-card teal", style="border-top:4px solid #2a7066;",
                HTML("<h3><i class='fas fa-heartbeat'></i> Guideline Alignment</h3>
         <p align='justify'>Methods and interpretation follow major dyslipidemia guidelines (2019 ESC/EAS, 2019 ACC/AHA).
         Our model selection and validation adhere to these scientific standards.</p>")
            ),
            
            # 5) Privacy & Security
            div(class="ldl-card teal",
                HTML("<h3><i class='fas fa-lock'></i> Privacy & Security</h3>
           <p align='justify'>Your privacy and data security are fully protected. All data is processed locally, never stored or shared, giving you a safe and confidential LDLcomp assessment.</p>")
            ),
            
            # 6) Contact & Feedback 
            div(class="ldl-card teal", style="border-top:4px solid #2a7066;",
                HTML("<h3><i class='fas fa-envelope'></i> Contact & Feedback</h3>
         <p align='justify'>Your cardiovascular health is our priority. For questions or suggestions,
         feel free to contact us. Thank you for choosing LDLcomp.<br><br>Sincerely,<br>PMAA</p>")
            )
          ),
          
          # Footer
          tags$footer(
            style = "padding:15px 0; border-top:4px solid #2a7066; text-align:center; margin-top:50px; background-color:#f9f9f9;",
            fluidRow(
              column(
                6, align="left", style="padding-left:50px;",
                HTML("<span style='color:#2a7066; font-size:1.05em; font-weight:600;'>For More:</span><br>
             <a href='https://zararsizlab.erciyes.edu.tr/' target='_blank' 
                style='color:#000; font-size:1.05em; font-weight:400;'>PMAA Website</a>")
              ),
              column(
                6, align="right", style="padding-right:50px;",
                HTML("<span style='color:#2a7066; font-size:1.05em; font-weight:600;'>Contact us:</span><br>
             <a href='mailto:zararsizlab@erciyes.edu.tr' 
                style='color:#000; font-size:1.05em; font-weight:400;'>zararsizlab@erciyes.edu.tr</a>")
              )
            ),
            tags$hr(style="margin:15px 0; border-top:1px solid #ccc;"),  
            div(style="text-align:center; font-size:0.9em; color:#555;",
                HTML(paste0("&copy; ", format(Sys.Date(), "%Y"), " All rights reserved.")))
          )
        )
      )
    ),    # /tabPanel About
    
    tabPanel("Data Upload",
             sidebarPanel(
               "Input data", width = 3,
               radioButtons("dataInput", "", list("Upload a file" = 1,"Data entry" = 2), selected = 2),
               # switch unit button
               fluidRow(
                 column(6,textOutput("inputUnit")),
                 column(6, align = "right",
                        style = "display: flex; align-items: center; justify-content: flex-end;",
                        actionButton("unitSwitchBtn", "", icon = icon("exchange-alt"), width = 150))
               ),
               conditionalPanel(condition = "input.dataInput == '2'",
                                numericInput("numericTC", "Total Cholesterol", value = 200),
                                numericInput("numericTG","Triglycerides", value = 56),
                                numericInput("numericHDL","High-Density Lipoprotein Cholesterol", value = 30)
               ),
               conditionalPanel(condition = "input.dataInput == '1'",
                                fileInput("upload", "", multiple = FALSE),
                                radioButtons("fileSepDF", "Delimiter:", 
                                             list("Comma" = 1, "Tab" = 2, "Semicolon" = 3, "Space" = 4),
                                             selected = 2),
                                selectInput("selectTC", "Total Cholesterol", choices = NULL),
                                selectInput("selectTG", "Triglycerides", choices = NULL),
                                selectInput("selectHDL", "High-Density Lipoprotein Cholesterol", choices = NULL),
                                HTML('<br>'),
                                HTML('<p>You can upload your data separated by comma, tab, semicolon or space.</p>'),
                                HTML('<p><b>Note</b>: First row must be the header including the variable names.</p>')
               ),
               actionButton("nextTab","Next", style="color: #fff; background-color: #1ab083; border-color: #21ae7c")
             ),
             mainPanel(width = 9, DT::dataTableOutput("RawData"))
    ),
    
    tabPanel("Estimate", 
             sidebarPanel(
               "", width = 3,
               selectInput("selectMethod2", "Machine Learning Methods", selected = "svr",
                           choices = list(
                             "Gradient Boosting (BGM)" = "gbm",
                             "kNN"                     = "knn",
                             "SVR (RBF kernel)"        = "svr",
                             "Elastic-net Regression"  = "enet",
                             "Lasso Regression"        = "lasso",
                             "Linear Regression"       = "lm",
                             "MARS"                    = "mars",
                             "BRNN"                    = "nnr",
                             "Random Forest"           = "rf",
                             "XGBoost"                 = "xgb"
                           ),
                           multiple = TRUE
               ),
               HTML('<p>If you want to use Machine-Learning (ML) algorithm for LDL-C prediction, you can select more than one equation.</p>'),
               HTML('<br>'),
               
               selectInput("selectMethod", "Equation Methods", selected = "newFormula",
                           choices = list(
                             "New Formula"="newFormula",
                             "Friedewald"="Friedewald",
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
                             "Caspian Formula"="Caspian_Formula",
                             "Hata"="Hata",
                             "Tsai"="Tsai",
                             "Calibrated Tsai"="Calibrated_Tsai",
                             "TMR"="TMR",
                             "Balal"="Balal",
                             "Gowda"="Gowda",
                             "Saiedullah"="Saiedullah",
                             "Dansethakul" = "Dansethakul",
                             "Lee Hu" = "Lee_Hu",
                             "Rasouli" = "Rasouli",
                             "ORH" = "ORH",
                             "Bauer" = "Bauer",
                             "Choi" = "Choi"
                           ),
                           multiple = TRUE
               ),
               HTML('<p>Select Equation Methods if you want to use existing LDL-C formulas. Remember, you can choose more than one equation.</p>'),
               HTML('<br>'),
               
               conditionalPanel(id ="conditionAdvanced", condition = "input.chxAdvanced == '1'",
                                numericInput("decimal","Number of Decimal", value = 3, step = 1, max = 5, min = 0)
               ),
               conditionalPanel(id ="conditionAdvanced", condition = "input.chxAdvanced == '112'",
                                textInput("hdnModalTxt","")
               ),
               actionButton("go","ESTIMATE", style="color: #fff; background-color: #1ab083; border-color: #21ae7c")
             ),
             mainPanel(id = "outputcalculate",
                       width = 9,
                       tabsetPanel(id = "results",
                                   tabPanel(id = "result", "Result",
                                            DT::dataTableOutput("ResultData"), uiOutput("popup0"))
                       )
             )
    ),
    
    # ============ Manual (sol TOC + i??erik) ============
    tabPanel(
      "Manual",
      mainPanel(
        width = 12,
        tags$style(manual_css),
        tags$style(HTML("
          .manual-wrap .step-title{
            color:#000 !important;
            font-size:20px;     /* istersen 20???24px aras?? */
            font-weight:700;
            line-height:1.25;
            margin-bottom:12px;
          }
        ")),
        
        div(class = "manual-layout",
            
            # ---- SOL HIZLI MEN?? (TOC) ----
            div(class = "manual-toc",
                tags$a(href="#s2",  "Data upload"),
                tags$a(class="toc-sub", href="#s3",  "Data entry"),
                tags$a(class="toc-sub", href="#s4",  "Upload a file"),
                tags$a(href="#s7",  "Estimate"),
                tags$a(class="toc-sub", href="#s9",  "Results & export"),
                tags$a(class="toc-sub", href="#s10", "Interpretation"),
                tags$a(class="toc-sub2", href="#s11", "2019 ESC/ EAS"),
                tags$a(class="toc-sub2", href="#s14", "2019 ACC/ AHA")
            ),
            
            # ---- SA?? ????ER??K ----
            div(class = "manual-wrap",
                HTML("<h2 style='color:#2a7066;'><strong>How to use LDLcomp</strong></h2>"),
                div(class="manual-lead",
                    HTML("This quick guide walks you through each step with figures.
                 Workflow: <em>Data Upload</em> ??? <em>Estimate</em> ??? <em>Results & Interpretation</em>.")
                ),
                tags$hr(),
                
                # 1) Navigation
                div(id="s1", class="step-card",
                    div(class="step-title","1) Navigation"),
                    p("Use the top navigation to switch between ",
                      strong("About"), ", ", strong("Data Upload"), ", ",
                      strong("Estimate"), " and ", strong("Manual"), "."),
                    manualImg("manual/Fige1.PNG")
                ),
                
                # 2) Data upload
                div(id="s2", class="step-card",
                    div(class="step-title","2) Data upload"),
                    p("On this page, you will see two options for input: ", strong("Data Entry"), " and ", strong("Upload a file"),
                      ". If you want to enter a single patient???s values manually, choose ", strong("Data Entry"), "."),
                    manualImg("manual/Figee2.PNG")
                ),
                
                # 3) Data entry
                div(id="s3", class="step-card",
                    div(class="step-title","3) Data entry"),
                    p("In ", strong("Data entry"), " mode, please provide values for ",
                      strong("Total Cholesterol"), ", ", strong("Triglycerides"), " and ",
                      strong("High-Density Lipoprotein"), ", then click ", strong("Next"), "."),
                    manualImg("manual/Figee3.PNG")
                ),
                
                # 4) Upload a file
                div(id="s4", class="step-card",
                    div(class="step-title","4) Upload a file"),
                    p("If you want to upload your file, choose ", strong("Upload a file"), " button."),
                    manualImg("manual/Fige4.PNG")
                ),
                
                # 5) Preview of the uploaded file
                div(id="s5", class="step-card",
                    div(class="step-title","5) Preview of the uploaded file"),
                    p("Preview the uploaded file and select matching columns (TC, TG, HDL-C)."),
                    manualImg("manual/Fige5.PNG")
                ),
                
                # 6) Continue
                div(id="s6", class="step-card",
                    div(class="step-title","6) Continue"),
                    p("After completing all the forms, click ", strong("Next"), "."),
                    manualImg("manual/Fige6.PNG")
                ),
                
                # 7) If no method is selected
                div(id="s7", class="step-card",
                    div(class="step-title","7) If no method is selected"),
                    p("If you try to estimate without selecting any method, you will see an error message. ",
                      "Select at least one method and try again."),
                    manualImg("manual/error.png")
                ),
                
                # 8) Estimate Section
                div(id="s8", class="step-card",
                    div(class="step-title","8) Estimate Section"),
                    p("In the ", strong("Estimate"), " section, you may select one or more ",
                      strong("Machine Learning methods"), " and/or ", strong("Equation methods"),
                      ". Then, click the ", strong("Estimate"), " button to generate the results."),
                    manualImg("manual/Fige7kop.PNG"),
                    tags$div(
                      class = "step-note",
                      HTML("<p><strong>Machine Learning Methods included:</strong></p>"),
                      tags$ul(
                        tags$li(HTML("<strong>Gradient Boosting (GBM):</strong> Stochastic Gradient Boosting")),
                        tags$li(HTML("<strong>kNN:</strong> K Nearest Neighbors")),
                        tags$li(HTML("<strong>SVR (RBF kernel):</strong> Support Vector Machine with Radial Basis Kernel Function")),
                        tags$li(HTML("<strong>Elastic-net Regression</strong>")),
                        tags$li(HTML("<strong>Lasso Regression</strong>")),
                        tags$li(HTML("<strong>Linear Regression</strong>")),
                        tags$li(HTML("<strong>MARS:</strong> Multivariate Adaptive Regression Splines")),
                        tags$li(HTML("<strong>BRNN:</strong> Bayesian Regularized Neural Network")),
                        tags$li(HTML("<strong>Random Forest</strong>")),
                        tags$li(HTML("<strong>XGBoost</strong>"))
                      )
                    )
                ),
                
                # 9) Results & export
                div(id="s9", class="step-card",
                    div(class="step-title","9) Results & export"),
                    p("Results appear in a table. Use the export buttons (Copy, Excel, CSV, PDF, Print)."),
                    manualImg("manual/Figee8.png")
                ),
                
                # 10) Interpretation buttons
                div(id="s10", class="step-card",
                    div(class="step-title","10) Interpretation buttons"),
                    p("Click ", strong("Interpretation"), " next to any method to view clinical context and notes."),
                    manualImg("manual/Figee9.png")
                ),
                
                # 11) Interpretation modal
                div(id="s11", class="step-card",
                    div(class="step-title","11) Interpretation modal (2019 ESC/EAS)"),
                    p("The modal shows your ", strong("LDL-C estimate."),"For guideline-specific details, choose",
                      strong("2019 ESC/EAS"), " or ", strong("2019 ACC/AHA"), ". ",
                      "To use the" , strong("2019 ESC/EAS"),"guideline select its button, then click ", strong("Detailed Interpretation"), " to open the extended view."),
                    manualImg("manual/Fige10.PNG")
                ),
                
                # 12) Detailed Interpretation
                div(id="s12", class="step-card",
                    div(class="step-title","12) Detailed Interpretation (2019 ESC/EAS)"),
                    p("Based on your selections (country, age, gender, smoking, blood pressure), click ",
                      strong("Calculate Risk"), " to compute your guideline-based risk category."),
                    manualImg("manual/Fige11.png")
                ),
                
                # 13) Risk Summary (ESC/EAS 2019)
                div(id="s13", class="step-card",
                    div(class="step-title","13) Primary-Prevention Risk Summary (2019 ESC/EAS)"),
                    p("Based on ESC/EAS 2019 Guideline, the modal summarizes your primary-prevention cardiovascular risk: ",
                      strong("calculated risk (%)"), ", ", strong("guideline-defined category"), ", ",
                      strong("recommended intervention"), ", and ", strong("evidence class/level"), "."),
                    manualImg("manual/Fige12.PNG")
                ),
                
                # 14) Interpretation modal
                div(id="s14", class="step-card",
                    div(class="step-title","14) Interpretation modal (2019 ACC/AHA)"),
                    p("The modal shows your ", strong("LDL-C estimate."),
                      "To use the" , strong("2019 ACC/AHA"),"guideline select its button, then click ", strong("Detailed Interpretation"), " to open the extended view."),
                    manualImg("manual/Fige14.PNG")
                ),
                
                # 15) Detailed Interpretation (ACC/AHA form)
                div(id="s15", class="step-card",
                    div(class="step-title","15) Detailed Interpretation (2019 ACC/AHA)"),
                    p("Please choose your age group, and then click ",
                      strong("Calculate Risk"), " to compute your ACC/AHA 2019 guideline-based risk category."),
                    manualImg("manual/Fige15.PNG")
                ),
                
                # 16) Risk Summary (ACC/AHA 2019)
                div(id="s16", class="step-card",
                    div(class="step-title","16) Primary-Prevention Risk Summary (2019 ACC/AHA)"),
                    p("This panel shows the ", strong("ACC/AHA 2019 recommendations table"), ". ",
                      "It summarizes suggested clinical actions (e.g., statin initiation/intensity, CAC scoring, risk-enhancing factors) ",
                      "together with the ", strong("Class of Recommendation (COR)"), " and ",
                      strong("Level of Recommendation (LOR)"), "."),
                    manualImg("manual/Fige16.PNG")
                ),
                
                tags$hr()
            )
        )
      )
    )
  )
)