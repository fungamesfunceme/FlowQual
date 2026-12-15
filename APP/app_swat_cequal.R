
# Carregamento de bibliotecas e scripts auxiliares

# ============================================================
# Dependências e scripts auxiliares
# ============================================================
app_dir <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)

source(file.path(app_dir, "loadPackages.R"), local = TRUE)
dir_engenharia_reversa <- file.path(app_dir, "R", "engenharia_reversa")
source(file.path(dir_engenharia_reversa, "core.R"), local = TRUE)
source(file.path(dir_engenharia_reversa, "dados.R"), local = TRUE)
source(file.path(dir_engenharia_reversa, "api.R"), local = TRUE)
source(file.path(dir_engenharia_reversa, "cequal_exportacao.R"), local = TRUE)
source(file.path(dir_engenharia_reversa, "shiny.R"), local = TRUE)
source(file.path(app_dir, "R", "io_seguro.R"), local = TRUE)
source(file.path(app_dir, "R", "registro_otimizacao.R"), local = TRUE)

localizar_script_app <- function(nome_arquivo) {
  caminho <- file.path(app_dir, "R", nome_arquivo)
  if (!file.exists(caminho)) {
    stop(
      "O script ", nome_arquivo,
      " nao foi encontrado na subpasta R do aplicativo.",
      call. = FALSE
    )
  }
  caminho
}

source(localizar_script_app("ReadFile_Rch_SWAT.R"), local = TRUE)
source(localizar_script_app("ReadFile_cio_SWAT.R"), local = TRUE)
source(localizar_script_app("contexto_simulacao.R"), local = TRUE)
source(
  localizar_script_app("FUNC_simalation_calibration_otimizacao_CEQUALW2.R"),
  local = TRUE
)





botao_ajuda <- function(titulo, conteudo, largura = "420px") {
  div(
    class = "help-wrapper-inline",
    
    div(
      class = "help-button-inline",
      "?"
    ),
    
    div(
      class = "help-content-inline",
      style = paste0("width:", largura, ";"),
      
      tags$div(
        class = "help-title",
        titulo
      ),
      
      conteudo
    )
  )
}

ajuda_tipos_simulacao <- function() {
  botao_ajuda(
    titulo = "Tipos de Simulação e Otimização",
    conteudo = tagList(
      tags$p(HTML(
        "<b>Tipo 1 – Hidrodinâmica:</b><br>
        Ajuste de parâmetros hidrodinâmicos básicos responsáveis pela circulação e estrutura térmica do reservatório.
        <br><span>Parâmetros: AFW, BFW, CFW, WSC, SHADE.</span>"
      )),
      
      tags$p(HTML(
        "<b>Tipo 2 – Hidrodinâmica Avançada:</b><br>
        Inclui parâmetros adicionais associados à dispersão, troca vertical e processos hidrodinâmicos avançados.
        <br><span>Parâmetros: AFW, BFW, CFW, WSC, SHADE, AX, DX, CBHE, EXH2O, BETA.</span>"
      )),
      
      tags$p(HTML(
        "<b>Tipo 3 – Fósforo:</b><br>
        Calibração dos coeficientes relacionados à dinâmica do fósforo e processos biogeoquímicos.
        <br><span>Parâmetros: AG, AR, AE, AM, AS, AHSP, ASAT, SOD.</span>"
      ))
    )
  )
}


ui <- fluidPage(
  useShinyjs(),
  
  tags$head(
    tags$style(HTML("

    body {
      background-color: #f5f8fb;
      font-family: 'Segoe UI', Arial, sans-serif;
      color: #1f2d3d;
    }

    /* Painel lateral */
    .sidebar-flowqual {
      background: #f4f8fb !important;
      border: none !important;
      padding: 22px 16px !important;
      min-height: 100vh;
    }

    .sidebar-card {
      background: #ffffff;
      border-radius: 22px;
      padding: 22px;
      box-shadow: 0 10px 28px rgba(16, 47, 78, 0.08);
      border: 1px solid #e2edf3;
      min-height: calc(100vh - 45px);
    }

    .logo-area {
    display: flex;
    justify-content: center;
    align-items: center;
    margin-bottom: 14px;
      width: 100%;
    }

    .flowqual-logo {
    width: 85%;
    max-width: 390px;
     min-width: 180px;
     height: auto;
     display: block;
    }

    .app-title {
      font-size: 30px;
      font-weight: 600;
      color: #102f4e;
      margin-top: 8px;
      margin-bottom: 2px;
    }

    .app-subtitle {
      color: #52616b;
      font-size: 13px;
      margin-bottom: 18px;
    }

    .info-box {
      background: #f8fbfd;
      border: 1px solid #dfeaf1;
      border-radius: 16px;
      padding: 16px;
      line-height: 1.55;
    }

    .info-title {
      font-weight: 700;
      color: #102f4e;
      margin-bottom: 12px;
      font-size: 15px;
    }

    .info-box p {
      font-size: 13px;
      color: #2f3f4f;
      margin-bottom: 14px;
    }

    .footer-sidebar {
      color: #6b7c86;
      font-size: 12px;
      line-height: 1.5;
      margin-top: 18px;
    }

    /* SelectInput */
    label {
      color: #1f2d3d;
      font-weight: 600;
      margin-bottom: 6px;
    }

    .selectize-input {
      border-radius: 10px !important;
      border: 1px solid #d2e0e8 !important;
      padding: 9px 12px !important;
      box-shadow: none !important;
      background: #ffffff !important;
    }

    .selectize-input.focus {
      border-color: #1f6f8b !important;
      box-shadow: 0 0 0 3px rgba(31, 111, 139, 0.12) !important;
    }

    hr {
      border-top: 1px solid #e7eef3;
      margin-top: 20px;
      margin-bottom: 20px;
    }

    /* Área principal */
    .col-sm-8 {
      padding-top: 0;
    }

    /* Abas superiores */
.nav-tabs {
  border-bottom: 2px solid #0F4F9A !important;
  background: #ffffff;
  padding-left: 0;
}

/* Abas normais */
.nav-tabs > li > a {
  color: #0F4F9A !important;
  font-weight: 600;
  border: none !important;
  border-radius: 10px 10px 0 0 !important;
  padding: 12px 24px !important;
  background: #ffffff !important;
}

/* Ao passar o mouse */
.nav-tabs > li > a:hover {
  background: #EAF3FF !important;
  color: #0F4F9A !important;
  border: none !important;
}

/* Aba ativa */
.nav-tabs > li.active > a,
.nav-tabs > li.active > a:focus,
.nav-tabs > li.active > a:hover {
  background: #EAF3FF !important;
  color: #0F4F9A !important;
  border: none !important;
  border-top: 4px solid #0F4F9A !important;
  border-radius: 10px 10px 0 0 !important;
  font-weight: 700;
}
    .aba_inativa {
      opacity: 0.35 !important;
      pointer-events: none !important;
      cursor: not-allowed !important;
    }

    /* Tela inicial */
    .welcome-container {
      min-height: 68vh;
      display: flex;
      align-items: center;
      justify-content: center;
      padding: 34px;
      background: #eef6fa;
      border-radius: 22px;
      margin: 20px;
    }
    
    .help-wrapper {
  position: relative;
  display: inline-block;
  margin-top: 8px;
  margin-bottom: 12px;
}

.help-button {
  width: 34px;
  height: 34px;
  border-radius: 50%;
  background: #EAF7FB;
  color: #0F6787;
  border: 1px solid #B9E3EF;
  display: flex;
  align-items: center;
  justify-content: center;
  font-weight: 700;
  cursor: help;
  font-size: 18px;
}

.help-button:hover {
  background: #DDF2F8;
  color: #0A4F6A;
}

.help-content {
  display: none;
  position: absolute;
  left: 0;
  top: 42px;
  width: 390px;
  max-width: 80vw;
  background: #ffffff;
  border: 1px solid #d7e7ef;
  border-radius: 16px;
  padding: 18px;
  box-shadow: 0 12px 30px rgba(16, 47, 78, 0.14);
  z-index: 9999;
  line-height: 1.5;
}

.help-wrapper:hover .help-content {
  display: block;
}

.help-title {
  font-weight: 700;
  color: #102F4E;
  font-size: 15px;
  margin-bottom: 12px;
}

.help-content p {
  font-size: 13px;
  color: #2F3F4F;
  margin-bottom: 14px;
}

.help-content span {
  color: #52616B;
  font-size: 12px;
}

.label-help-row {
  display: flex;
  align-items: center;
  gap: 8px;
  margin-bottom: 6px;
}

.label-help-text {
  margin-bottom: 0 !important;
  font-weight: 600;
  color: #1f2d3d;
}

.help-wrapper-inline {
  position: relative;
  display: inline-block;
}

.help-button-inline {
  width: 22px;
  height: 22px;
  min-width: 22px;
  min-height: 22px;
  border-radius: 50%;
  background: #EAF7FB;
  color: #0F6787;
  border: 1px solid #B9E3EF;
  display: flex;
  align-items: center;
  justify-content: center;
  font-weight: 700;
  cursor: help;
  font-size: 13px;
  line-height: 1;
}

.help-button-inline:hover {
  background: #DDF2F8;
  color: #0A4F6A;
}

.help-content-inline {
  visibility: hidden;
  opacity: 0;
  pointer-events: none;

  position: absolute;
  left: 40px;
  top: 50%;
  transform: translateY(-50%);

  width: 420px;
  max-width: 70vw;

  background: #ffffff;
  border: 1px solid #d7e7ef;
  border-radius: 16px;
  padding: 18px;
  box-shadow: 0 12px 30px rgba(16, 47, 78, 0.14);
  z-index: 9999;
  line-height: 1.5;

  transition: opacity 0.15s ease-in-out;
}

.help-wrapper-inline:hover .help-content-inline {
  visibility: visible;
  opacity: 1;
}

.help-title {
  font-weight: 700;
  color: #102F4E;
  font-size: 15px;
  margin-bottom: 12px;
}

.help-content-inline p {
  font-size: 13px;
  color: #2F3F4F;
  margin-bottom: 14px;
}

.help-content-inline span {
  color: #52616B;
  font-size: 12px;
}

    .welcome-card {
      max-width: 950px;
      width: 100%;
      background: #ffffff;
      border-radius: 24px;
      padding: 42px;
      box-shadow: 0 14px 34px rgba(16, 47, 78, 0.08);
      border: 1px solid #dfeaf1;
    }

    .welcome-badge {
      display: inline-block;
      background: #e3f2f7;
      color: #0f6787;
      font-weight: 700;
      font-size: 13px;
      letter-spacing: 0.5px;
      padding: 8px 14px;
      border-radius: 999px;
      margin-bottom: 18px;
    }

    .welcome-card h2 {
      color: #102f4e;
      font-weight: 700;
      margin-top: 0;
      margin-bottom: 16px;
      line-height: 1.25;
    }

    .welcome-text {
      color: #475866;
      font-size: 17px;
      line-height: 1.6;
      max-width: 830px;
      margin-bottom: 24px;
    }

    .welcome-alert {
      background: #edf7fb;
      border-left: 5px solid #1f6f8b;
      color: #24495c;
      padding: 14px 18px;
      border-radius: 12px;
      font-size: 15px;
      margin-bottom: 28px;
    }

    .welcome-modules {
      display: flex;
      justify-content: flex-start;
      gap: 18px;
      flex-wrap: wrap;
    }

    .module-card {
      width: 275px;
      min-height: 135px;
      background: #f8fbfd;
      border: 1px solid #dceaf1;
      border-radius: 18px;
      padding: 20px;
      transition: all 0.2s ease-in-out;
    }

    .module-card h4 {
      color: #0f6787;
      font-weight: 700;
      margin-top: 0;
      margin-bottom: 10px;
    }

    .module-card p {
      color: #4f5f6b;
      font-size: 14px;
      line-height: 1.5;
      margin-bottom: 0;
    }

    .module-card-click {
      cursor: pointer;
    }

    .module-card-click:hover {
      transform: translateY(-4px);
      box-shadow: 0 10px 24px rgba(16, 47, 78, 0.10);
      background: #ffffff;
    }

    a:has(.module-card) {
      text-decoration: none !important;
      color: inherit !important;
    }

    .btn {
      border-radius: 10px;
      font-weight: 600;
      border: none;
    }

.btn-default {
  background-color: #0F4F9A;
  color: white;
  border-color: #0F4F9A;
}

.btn-default:hover {
  background-color: #0B3F7C;
  color: white;
  border-color: #0B3F7C;
}

    pre {
      background-color: #f7fafc;
      border: 1px solid #dfeaf1;
      border-radius: 12px;
      color: #2f3f4f;
    }

  "))
  ),
  
 
  
  sidebarLayout(
    sidebarPanel(
      class = "sidebar-flowqual",
      
      div(
        class = "sidebar-card",
        
        div(
          class = "logo-area",
          tags$img(
            src = "flowqual-logo.png",
            class = "flowqual-logo"
          )
        ),
        
        tags$hr(),
        
        selectInput(
          "reserv",
          "Selecione o Reservatório", 
          choices = list(
            " " = " ",
            "Acarape do Meio" = "Acarape do Meio",
            "Araras" = "Araras",
            "Banabuiú" = "Banabuiú",
            "Castanhão" = "Castanhão",
            "Curral Velho" = "Curral Velho",
            "Edson Queiroz" = "Edson Queiroz",
            "Jaburú 1" = "Jaburú 1",
            "Olho Dágua" = "Olho Dágua",
            "Orós" = "Orós",
            "Pacoti" = "Pacoti",
            "Pedras Brancas" = "Pedras Brancas",
            "Pentecostes" = "Pentecostes",
            "Rósario" = "Rósario"
          ), 
          selected = " "
        ),
        
        tags$hr(),
        

        tags$hr(),
        
        div(
          class = "footer-sidebar",
          "Desenvolvido pela Gerência de Estudos e Pesquisas em Recursos Hídricos (GEPEH) da FUNCEME"
        ),
        
        tags$hr(),
        
      
        
   
      )
    ),
  
    mainPanel(
      tabsetPanel(
        id = "abas_principais",
        selected = "inicio",
        
        tabPanel(
          "Início",
          value = "inicio",
          
          br(),
          
          div(
            class = "welcome-container",
            
            div(
              class = "welcome-card",
              
              div(
                class = "welcome-badge",
                "SWAT–CE-QUAL-W2"
              ),
              
              h2("Bem-vindo ao sistema de acoplamento de modelagem hidrológica e qualidade da água"),
              
              p(
                class = "welcome-text",
                "Esta plataforma integra ferramentas para preparação de dados, simulação, cenarização e otimização de modelos de qualidade da água em rio e reservatórios."
              ),
              
              div(
                class = "welcome-alert",
                paste(
                  "Para usar SWAT ou CE-QUAL-W2, selecione um reservatório",
                  "no campo ao lado. A Engenharia Reversa possui seleção própria."
                )
              ),
              
              div(
                class = "welcome-modules",
                
                actionLink(
                  inputId = "card_swat",
                  label = div(
                    class = "module-card module-card-click",
                    h4("SWAT"),
                    p("Geração de arquivos de entrada a partir das saídas hidrológicas do modelo.")
                  )
                ),
                
                actionLink(
                  inputId = "card_cequal",
                  label = div(
                    class = "module-card module-card-click",
                    h4("CE-QUAL-W2"),
                    p("Configuração, simulação e análise hidrodinâmica e de qualidade da água.")
                  )
                ),

                actionLink(
                  inputId = "card_engenharia_reversa",
                  label = div(
                    class = "module-card module-card-click",
                    h4("Engenharia Reversa"),
                    p(
                      paste(
                        "Cálculo da afluência a partir do comportamento",
                        "observado do reservatório."
                      )
                    )
                  )
                ),
                
                
              )
            )
          )
        ),
        
         
        tabPanel("SWAT",
                 value = "swat",
                 br(),br(),
                 
              #   tags$hr(),
                 tags$p(HTML("<b>1: Selecione o diretório que contem os arquivos <i>output.rch e file.cio</i>, saídas do modelo Swat</b>")),
                 shinyDirButton("directory", "Selecione o diretório dos dados", "Selecione a pasta"),
                 verbatimTextOutput("directorypath"),
                 
                 #imageOutput('image2', width = "100%"),# width=200, height=200),
              uiOutput("espaco_imagem"),
              
                 tags$hr(),
         
                 selectInput("var", label = ("2: Selecione a variável que deseja gerar o arquivo de entrada"), 
                             choices = list(" " = " ","Vazão Afluente" = "FLOW_INcms", "Vazão Efluente" = "FLOW_OUTcms", "Temperatura" = "WTMPdegc", "PO4 , CHLA, OD - Entrada" = "PO4 , CHLA, OD - Entrada","PO4 , CHLA, OD - Saída" = "PO4 , CHLA, OD - Saída", "PO4 , MO, CHLA, OD - Entrada" = "PO4 , MO, CHLA, OD - Entrada", "PO4 , MO, CHLA, OD - Saída" = "PO4 , MO, CHLA, OD - Saída"), 
                             selected = 1),
                 #tags$p(HTML("3: Variável que deseja salvar: ")),
                 verbatimTextOutput("selectvar"),
                 tags$hr(),
                 numericInput("n_rch","3: Digite o número do braço ou sub-bacia que deseja",
                           min=1, max=1000, value=NA),
         
                 dateRangeInput('dateRange',
                                label = '4: Selecione as datas de inicio e fim do periodo a ser simulado no CEQUAL-W2',
                                start = "2016-01-01", end = "2024-01-01" , language = "pt", separator = "a",
                                #start = NULL, end = NULL , language = "pt", separator = "a",
                                format= "dd-mm-yyyy"),
                 #tags$p(HTML("4: Período selecionado: ")),
                 verbatimTextOutput("dateRangeText"),
                 tags$hr(),
                 
                 #tags$p(HTML("5: Número do braço/sub-bacia selecionado:")),
               #  verbatimTextOutput("n_rchselec"),
              textInput(
                inputId = "output_filename",
                label   = "5: Nome do arquivo de saída (OBS: formato padrão: VAR_brX_Sy)",
                value   = ""   # começa em branco
              ),
                 tags$hr(),
                 actionButton("update", "Gerar Arquivo"),
                 
              
               tableOutput("view"),
                 
        ),
        
        tabPanel("CEQUAL",
                 value = "cequal",
                 br(),
                 
                 br(),br(),
                 tags$p(HTML("<b>1: Selecione o arquivo de controle .npt do CE-QUAL-W2</b>")),
                 
                 
                 actionButton(
                   "directory_cequal",
                   "Selecione o arquivo .npt"
                 ),
                 verbatimTextOutput("directory_cequal_texto"),
                 
                 
                 splitLayout(
                   cellWidths = c("33%", "33%", "33%"),
                   numericInput("TMSTRT", "Dia inicial:", value = NA),
                   numericInput("TMEND",  "Dia final:",  value = NA),
                   numericInput("YEAR",   "Ano:",   value = NA),
                 ),
                 splitLayout(
                   cellWidths = c("33%", "33%", "33%"),
                   numericInput("ELWS", "Cota inicial(m):", value = NA),
                   #numericInput("CTMAX", "Cota máxima:", value = NA),
                   #numericInput("EBOT",  "Cota mínima:",  value = NA),
                   # numericInput("CTVER",  "Cota Vertedouro:",   value = NA),
                   
                   #     numericInput("IMX", "Numero de Segmentos:", value = NA),
                   numericInput("TEMP",  "Temperatura inicial (ºC):",  value = NA),
                   numericInput("ITSR",  "Segmento Observado:",  value = NA),
                   
                 ),
                 splitLayout(
                   cellWidths = c("33%", "33%", "33%"),
                   numericInput("PO4", "Fosfato (g/m³):", value = NA),
                   numericInput("DO",  "Oxigênio Dissolvido (g/m³)",  value = NA),
                   numericInput("ALG1",  "Algas (g/m³)",  value = NA),
                   
                 ),
                 
              #   h4("Escolha qual módulo utilizar"),
                 br(),
                 
              checkboxInput(
                "use_windows",
                "Habilitar execução por janelas (guiadas por monitoramento)",
                value = FALSE
              ),
              tags$small("As janelas são definidas entre datas consecutivas de campanhas. Em média, 90 dias. "),
              numericInput(
                "limite_inatividade",
                "Limite de inatividade do CE-QUAL-W2 (segundos):",
                value = 300, min = 30, step = 30, width = "320px"
              ),
              tags$small(paste(
                "Se os arquivos de saída ficarem sem alteração por esse tempo, o modelo",
                "é considerado travado e encerrado. Aumente em máquinas lentas ou quando",
                "as saídas SNP/CPL/WL estiverem desligadas."
              )),
              tags$hr(),
              
                 tabsetPanel(
                   id = "cequal_modulos",
                   
                     tabPanel("Simulação",
                              

                      tags$hr(),
                      
                
                #      h5("Métricas por janela (quando habilitado)"),
                      tableOutput("janela_metricas"),

                              tags$hr(),

                div(
                  class = "label-help-row",
                  
                  tags$label(
                    "2: Selecione o tipo de simulação",
                    class = "label-help-text"
                  ),
                  
                  ajuda_tipos_simulacao()
                ),
                
                selectInput(
                  "tipo_simulacao",
                  label = NULL,
                  choices = list(
                    "Tipo 1" = "1",
                    "Tipo 2" = "2",
                    "Tipo 3" = "3"
                  ),
                  selected = 1
                ),

                              tags$hr(),
                           

                             tags$p(HTML("<b>3: Selecione o arquivo com os parametros para simulação</b>")),
                      fileInput(
                        "param_file",
                        "Escolha o arquivo contendo os parâmetros",
                        accept = c(".prn", ".txt", ".csv"),
                        buttonLabel = "Selecionar arquivo",   # 👈 aqui você muda o texto do botão
                        placeholder = "Nenhum arquivo selecionado" # 👈 e aqui a mensagem ao lado
                      ),
                      
                             tableOutput("param_table"),

                             tags$hr(),

                             actionButton("run_exe", "Rodar EXE"),
                             verbatimTextOutput("exe_log")


                              
                              
                              
                 
                 ),
              



                tabPanel("Otimização",
                         
                         
                         fluidRow(
                           br(),
                           column(
                             width = 6,
                             div(
                               class = "label-help-row",
                               
                               tags$span(
                                 "1: Selecione o tipo de otimização",
                                 class = "label-help-text"
                               ),
                               
                               ajuda_tipos_simulacao()
                             ),
                             
                             selectInput(
                               "tipo",
                               label = NULL,
                               choices = list(
                                 "Tipo 1" = "1",
                                 "Tipo 2" = "2",
                                 "Tipo 3" = "3"
                               ),
                               selected = "1",
                               width = "100%"
                             )
                             ),
                           
                           column(
                             width = 6,
                             selectizeInput(
                               "obj_fun",
                               "2: Função matemática utilizada",
                               choices = c(
                                 "Minimizar MAE"  = "mae",
                                 "Minimizar RMSE" = "rmse",
                                 "Maximizar NSE"  = "nse",
                                 "Maximizar KGE"  = "kge"
                               ),
                               selected = "mae",
                               options = list(maxOptions = 10),
                               width = "100%"
                             )
                           )
                         ),
                         
                         
                         
                         tags$hr(),
                         
                         fluidRow(
                           column(
                             width = 6,
                             uiOutput("vars_obj_ui"),
                             br(),
                             h5(strong("4: Parâmetros da Otmização")),
                             div(
                               style = "display: flex; align-items: center; gap: 10px;",
                               tags$label("Tamanho da População:",style = "margin-bottom: 0;font-weight: normal;"),
                               numericInput("popSize", NULL, value = 30, min = 0, step = 1,width = "80px")
                             ),
                             div(
                               style = "display: flex; align-items: center; gap: 16px;",
                               tags$label("Máximo de Interações  :", style = "margin-bottom: 0;font-weight: normal;"),
                               div(
                                 style = "margin-bottom: 0;",
                                 numericInput("maxiter", NULL, value = 20, min = 0, step = 1,width = "80px")
                               )
                             ),
                             
                             div(
                               style = "display: flex; align-items: center; gap: 105px;",
                               tags$label("Mutação:", style = "margin-bottom: 0;font-weight: normal;"),
                               div(
                                 style = "margin-bottom: 0;",
                                 numericInput("pmutation", NULL, value = 0.7, min = 0, max = 1, step = 0.1,width = "80px")
                               )
                             )
                             # 
                             # popSize   <- 20
                             # maxiter   <- 20
                             # pmutation <- 0.7
                           ),
                           
                           column(
                             width = 6,
                             div(
                         
                               h5(strong("5: Limites de busca dos parâmetros")),
                               style = "width:380px;",
                               DT::DTOutput("tabela_limites"),
                               tags$small(
                                 "Desmarcado: o parâmetro fica fixo no 'Valor fixo'",
                                 "(lido do .npt selecionado; pode ser editado)."
                               )
                             )
                           
                         ),
                           
                         ),
                        
                         
                         
                         tags$hr(),
      
                         
                        
                         
                         tags$hr(),
                         
                         actionButton("run_opt", "Executar Otimização"),
                         verbatimTextOutput("opt_log"),
                         #plotlyOutput("pareto_plot", height = "700px")
                         uiOutput("pareto_plot_ui")
                         
           ),
           
           tabPanel("Cenarização",
                    br(),
                    tags$p(HTML("<b>1: Selecione a pasta que contém os arquivos do cenário de afluência</b>")),
                    shinyDirButton("directory_cenario_cequal", "Selecionar pasta do cenário", "Selecione a pasta"),
                    verbatimTextOutput("directory_cenario_cequal_text"),
                    
                    tags$hr(),
                    tags$p(HTML("<b>2: Informe o identificador do cenário</b>")),
                    textInput("cenario_id", "Identificador do cenário", value = "S1"),
                    
                    tags$hr(),
                    tags$p(HTML("<b>3: Pré-visualização dos arquivos do cenário de afluência</b>")),
                    tableOutput("cenario_preview"),
                    
                    tags$hr(),
                    fluidRow(
                      column(6, actionButton("prepare_cenario_afluencia", "Preparar cenário de afluência")),
                      column(6, actionButton("run_cenario_afluencia", "Rodar cenário"))
                    ),
                    verbatimTextOutput("cenario_log")
           ),
           
          ),
        ),
        engenharia_reversa_tab_ui()
      )
    )
  )
)

server <- function(input, output, session) {
  registrar_servidor_engenharia_reversa(input, output, session, app_dir)

  # Limite de inatividade do monitor do CE-QUAL-W2, usado por
  # executar_cequal_w2() na Simulação, Otimização e Cenarização.
  observe({
    valor <- suppressWarnings(as.integer(input$limite_inatividade))
    options(flowqual.limite_inatividade =
              if (length(valor) == 1L && !is.na(valor) && valor >= 30L) valor else 300L)
  })

    
  diretorio_cequal_sel <- reactiveVal(NULL)
  arquivo_controle_sel <- reactiveVal(NULL)


  
  
  # ---- estado global de validação do arquivo ----
  param_ok <- reactiveVal(FALSE)
  projeto_ok<- reactiveVal(FALSE)
  

  observe({
    
    reservatorio_ok <- !is.null(input$reserv) &&
      !is.na(input$reserv) &&
      input$reserv != "" &&
      input$reserv != " "
    
    if (reservatorio_ok) {
      
      shinyjs::removeClass(
        selector = "#abas_principais li a[data-value='swat']",
        class = "aba_inativa"
      )
      
      shinyjs::removeClass(
        selector = "#abas_principais li a[data-value='cequal']",
        class = "aba_inativa"
      )
      
    } else {
      
      shinyjs::addClass(
        selector = "#abas_principais li a[data-value='swat']",
        class = "aba_inativa"
      )
      
      shinyjs::addClass(
        selector = "#abas_principais li a[data-value='cequal']",
        class = "aba_inativa"
      )
      
      if (isolate(input$abas_principais) %in% c("swat", "cequal")) {
        updateTabsetPanel(
          session,
          inputId = "abas_principais",
          selected = "inicio"
        )
      }
    }
  })
  
  observeEvent(input$card_swat, {
    
    reservatorio_ok <- !is.null(input$reserv) &&
      !is.na(input$reserv) &&
      input$reserv != "" &&
      input$reserv != " "
    
    if (reservatorio_ok) {
      updateTabsetPanel(
        session,
        inputId = "abas_principais",
        selected = "swat"
      )
    } else {
      showModal(modalDialog(
        title = "Reservatório não selecionado",
        "Selecione um reservatório antes de acessar o módulo SWAT.",
        easyClose = TRUE,
        footer = modalButton("OK")
      ))
    }
  })
  
  observeEvent(input$card_cequal, {
    
    reservatorio_ok <- !is.null(input$reserv) &&
      !is.na(input$reserv) &&
      input$reserv != "" &&
      input$reserv != " "
    
    if (reservatorio_ok) {
      updateTabsetPanel(
        session,
        inputId = "abas_principais",
        selected = "cequal"
      )
    } else {
      showModal(modalDialog(
        title = "Reservatório não selecionado",
        "Selecione um reservatório antes de acessar o módulo CE-QUAL-W2.",
        easyClose = TRUE,
        footer = modalButton("OK")
      ))
    }
  })


  
  # Pasta de rede (UNC) da FUNCEME. Antes era "\\tanatos...", que no R vira
  # "\tanatos..." (uma barra só: raiz do disco atual). O atalho só aparece no
  # seletor quando a pasta está acessível.
  tanatos <- "//tanatos.funceme.br/MODQUALIAGUA/7. ACOPLAMENTO"
  # EDQ_SWAT= "C:\\Users\\daniel.cid\\OneDrive\\Funceme\\Qualidade_da_agua\\2025_1\\SwatCequal\\Reservatorios\\EdsonQueiroz"
  # #outroc="C:/Users/daniel.cid/OneDrive/Funceme/Qualidade_da_agua/2024_2/EDQ_CEQUAL_2016_2020"
  # EDQ_CEQUAL_2016_2020="C:\\Users\\daniel.cid\\OneDrive\\Funceme\\Qualidade_da_agua\\2025_1\\SwatCequal\\Reservatorios\\EdsonQueiroz\\EDQ_CEQUAL_2016_2020"
  # JAB_CEQUAL_2016_2020="C:\\Users\\daniel.cid\\OneDrive\\Funceme\\Qualidade_da_agua\\2025_1\\SwatCequal\\Reservatorios\\JaburuI\\LUCIANA_PROD_3_1B\\Calibracao_Fosforo\\CalP_JAB2016_2020_Bath400m"
  # JAB_SWAT="C:\\Users\\daniel.cid\\OneDrive\\Funceme\\Qualidade_da_agua\\2025_1\\SwatCequal\\Reservatorios\\JaburuI"

  
  #outroc="/Users/danielcid/Library/CloudStorage/OneDrive-Pessoal/Funceme/Qualidade_da_agua/2025_1"
  volumes <- c("Pasta do app"= app_dir, Home = fs::path_home(), "R Installation" = R.home(), getVolumes()())#, "EDQ_SWAT" = EDQ_SWAT, "EDQ_CEQUAL_2016_2020" = EDQ_CEQUAL_2016_2020, "JAB_SWAT"=JAB_SWAT,"JAB_CEQUAL_2016_2020" = JAB_CEQUAL_2016_2020)
  if (isTRUE(tryCatch(dir.exists(tanatos), error = function(e) FALSE))) {
    volumes <- c(volumes, "tanatos.funceme.br" = tanatos)
  }
  shinyDirChoose(input, "directory", roots = volumes, session = session, restrictions = system.file(package = "base"), allowDirCreate = FALSE)

  
  
  
  shinyDirChoose(input, "directory_cenario_cequal", roots = volumes, session = session, restrictions = system.file(package = "base"), allowDirCreate = FALSE)

  observeEvent(input$directory_cequal, {
    showNotification(
      "Abrindo o seletor de arquivos do Windows. Verifique a barra de tarefas.",
      type = "message",
      duration = 5
    )

    pasta_inicial <- diretorio_cequal_sel()
    if (is.null(pasta_inicial) || !dir.exists(pasta_inicial)) {
      pasta_inicial <- app_dir
    }

    candidatos_seletor <- c(
      file.path(app_dir, "selecionar_arquivo_npt_windows.ps1"),
      file.path(app_dir, "scripts", "selecionar_arquivo_npt_windows.ps1")
    )
    candidatos_seletor <- candidatos_seletor[file.exists(candidatos_seletor)]
    if (length(candidatos_seletor) == 0L) {
      showNotification(
        "O auxiliar do seletor de arquivo .npt não foi encontrado.",
        type = "error"
      )
      return(NULL)
    }
    script_seletor <- candidatos_seletor[[1L]]

    arquivo_selecionado <- system2(
      "powershell.exe",
      args = c(
        "-NoProfile",
        "-STA",
        "-ExecutionPolicy", "Bypass",
        "-File", shQuote(script_seletor),
        "-PastaInicial", shQuote(normalizePath(
          pasta_inicial,
          winslash = "\\",
          mustWork = TRUE
        ))
      ),
      stdout = TRUE,
      stderr = FALSE
    )

    if (
      length(arquivo_selecionado) > 0L &&
      nzchar(arquivo_selecionado[[1L]]) &&
      file.exists(arquivo_selecionado[[1L]]) &&
      identical(tolower(tools::file_ext(arquivo_selecionado[[1L]])), "npt")
    ) {
      arquivo_normalizado <- normalizePath(
        arquivo_selecionado[[1L]],
        winslash = "/",
        mustWork = TRUE
      )
      arquivo_controle_sel(arquivo_normalizado)
      diretorio_cequal_sel(dirname(arquivo_normalizado))

      showNotification(
        paste("Arquivo selecionado:", basename(arquivo_controle_sel())),
        type = "message",
        duration = 4
      )
    }
  })

  observeEvent(input$card_engenharia_reversa, {
    updateTabsetPanel(
      session,
      inputId = "abas_principais",
      selected = "engenharia_reversa"
    )
  })
  
  
  
  
  


  output$RESERV <- renderPrint({
    if (input$reserv == " ") cat("Nenhum reservatório selecionado") else cat("Reservatório:", input$reserv)
  })
  
  output$directorypath <- renderPrint({
    if (is.integer(input$directory)) {
      cat("Nenhum diretório foi selecionado")
    } else {
      parseDirPath(volumes, input$directory)

    }
  })
  
  output$directory_cequal_texto <- renderPrint({
    
    if (is.null(arquivo_controle_sel())) {
      cat("Nenhum arquivo .npt foi selecionado")
    } else {
      cat(
        "Arquivo de controle:", arquivo_controle_sel(),
        "\nDiretório CE-QUAL-W2:", diretorio_cequal_sel()
      )
    }
  })
  

  output$directory_cenario_cequal_text <- renderPrint({
    if (is.null(input$directory_cenario_cequal) || is.integer(input$directory_cenario_cequal)) {
      cat("Nenhum diretório foi selecionado")
    } else {
      parseDirPath(volumes, input$directory_cenario_cequal)
    }
  })

  

  
  observeEvent(input$directory, {
    req(input$directory)
    
    diretorio <- parseDirPath(volumes, input$directory)
    
    # só continua se diretorio não for vazio
    if (length(diretorio) == 0 || diretorio == "") {
      return(NULL)
    }
    
    cio_file <- file.path(diretorio, "file.cio")
    rch_file <- file.path(diretorio, "output.rch")
    
    if (!(file.exists(cio_file) && file.exists(rch_file))) {
      missing <- c()
      if (!file.exists(cio_file)) missing <- c(missing, "file.cio")
      if (!file.exists(rch_file)) missing <- c(missing, "output.rch")
      
      showModal(modalDialog(
        title = "Arquivos obrigatórios não encontrados",
        HTML(paste0(
          "O(s) arquivo(s) <b>", paste(missing, collapse = ", "),
          "</b> não foi(foram) encontrado(s) em:<br><br><i>", diretorio,
          "</i><br><br>Por favor, selecione novamente o diretório correto."
        )),
        easyClose = TRUE,
        footer = modalButton("Fechar")
      ))
      return(NULL)
    }
  })
  
  
  
  ####
  
  
  observeEvent(arquivo_controle_sel(), {
  #  req(input$directory_cequal)
    
    d <- diretorio_cequal_sel()
    arquivo_controle <- arquivo_controle_sel()
    if (
      is.null(d) || length(d) == 0L || d == "" ||
      is.null(arquivo_controle) || !file.exists(arquivo_controle)
    ) {
      return(NULL)
    }
    
    
    # localiza os dados TMSTR, TEND, YEAR, ITSR no arquivo de controle
    
    projeto_ok(TRUE)
 
    linhas <- tentar_operacao_arquivo_shiny(
      function() {
        ler_linhas_seguro(
          arquivo_controle,
          warn = FALSE,
          descricao = "arquivo de controle do CE-QUAL-W2"
        )
      },
      caminho = arquivo_controle,
      verbo = "ler",
      session = session
    )
    if (is.null(linhas)) return(NULL)
    TMSTRT <- localiza_valor(linhas, "TMSTRT")
    TMEND  <- localiza_valor(linhas, "TMEND")
    YEAR   <- localiza_valor(linhas, "YEAR")
    ITSR   <- localiza_valor(linhas, "ITSR")
    TEMP   <- localiza_valor(linhas, "T2I")

    
    ini <- grep("^CST ICON", linhas)
    fim <- grep("^CST PRIN", linhas)
    trecho <- linhas[(ini + 1):(fim - 1)]
    # Cria um data.frame com duas colunas: nome e valor
    dados <- do.call(rbind, strsplit(trimws(trecho), "\\s+"))
    dados <- as.data.frame(dados, stringsAsFactors = FALSE)
    
   
    PO4<- dados %>%
      filter(V1 == "PO4") %>%
      pull(V2)
    
    DO<- dados %>%
      filter(V1 == "DO") %>%
      pull(V2)
    
    ALG1 <- dados %>%
      filter(V1 == "ALG1") %>%
      pull(V2)
    
 
    bth <- localiza_arquivo(linhas, "BTH FILE")
    
    if (!is.na(bth)) {
      arquivo_bth <- file.path(d, bth)
      if (file.exists(arquivo_bth)) {
        # lê o arquivo de batimetria (ajuste o separador conforme necessário)

        linhas_bth <- tentar_operacao_arquivo_shiny(
          function() {
            ler_linhas_seguro(
              arquivo_bth,
              warn = FALSE,
              descricao = "arquivo de batimetria"
            )
          },
          caminho = arquivo_bth,
          verbo = "ler",
          session = session
        )
        if (is.null(linhas_bth)) return(NULL)
     

          ELWS <- localiza_bloco(linhas_bth, "ELWS")[1]
        
         
      } else {
        showNotification(paste("Arquivo de batimetria não encontrado:", arquivo_bth),
                         type = "error")
      }
    }
    
    
    
    

    #Mostra os dados encontrados na tela 
    
    if (!is.na(TMSTRT)) updateNumericInput(session, "TMSTRT", value = TMSTRT)
    if (!is.na(TMEND))  updateNumericInput(session, "TMEND",  value = TMEND)
    if (!is.na(YEAR))   updateNumericInput(session, "YEAR",   value = YEAR)
    if (!is.na(ITSR))   updateNumericInput(session, "ITSR",   value = ITSR)
    if (!is.na(ELWS))   updateNumericInput(session, "ELWS",   value = ELWS)
    if (!is.na(TEMP))   updateNumericInput(session, "TEMP",   value = TEMP)
    if (!is.na(PO4))   updateNumericInput(session, "PO4",   value = PO4)
    if (!is.na(DO))   updateNumericInput(session, "DO",   value = DO)
    if (!is.na(ALG1))   updateNumericInput(session, "ALG1",   value = ALG1)
  })
  

  
  observeEvent(input$var, {
    if (input$var != " ") {
      updateTextInput(session, "output_filename",
                      value = paste0(input$var)
      )
    }
  })
  
  
  
  

  
  

  
  
  
  
  
  output$espaco_imagem <- renderUI({
    if (is.null(input$directory) || is.integer(input$directory)) {
      return(NULL)
    }
    
    diretorio <- parseDirPath(volumes, input$directory)
    img_path  <- file.path(diretorio, "images", "bch.png")
    
    if (!file.exists(img_path)) {
      return(NULL)
    }
    
    # carrega e codifica em base64
    img_base64 <- base64enc::dataURI(file = img_path, mime = "image/png")
    
    # insere a tag <img>
    tags$img(
      src   = img_base64,
      style = "max-width:100%; height:auto;"
    )
  })
  
  
  
  
  
  
  
  output$selectvar <- renderPrint({
    if (input$var == " ") cat("Nenhuma variável selecionada") else cat("Variável:", input$var)
  })
  
  output$dateRangeText <- renderText({
    paste("Período:", paste(as.character(input$dateRange), collapse = " a "))
  })
  
  output$n_rchselec <- renderText({ input$n_rch })
  
  
  output$param_filepath <- renderText({
    req(input$param_file)
    
    path <- input$param_file$datapath  # CORRETO: usando o input certo
    validate(need(file.exists(path), "Arquivo não encontrado."))
    
    param <- tentar_operacao_arquivo_shiny(
      function() {
        ler_linhas_seguro(
          path,
          warn = FALSE,
          descricao = "arquivo de parametros"
        )
      },
      caminho = path,
      verbo = "ler",
      session = session
    )
    if (is.null(param)) return(NULL)
    paste("Primeiras linhas do arquivo:\n", paste(param, collapse = "\n"))
  })
  
  
  output$param_table <- renderTable({
     req(input$param_file)

     path <- input$param_file$datapath

    # Mesma função usada na execução (ler_parametros), para que o arquivo
    # validado aqui seja exatamente o arquivo usado na simulação.
    df <- tryCatch(
      ler_parametros(path),
      error = function(e) {
        showModal(modalDialog(
          title = "Arquivo de parâmetros inválido",
          conditionMessage(e),
          easyClose = TRUE,
          footer = modalButton("OK")
        ))
        NULL
      }
    )
    if (is.null(df)) {
      param_ok(FALSE)
      return(NULL)
    }
    
    
    expected_cols <- switch(as.character(input$tipo_simulacao),
                            "1" = 5,
                            "2" = 10,
                            "3" = 8,
                            NA)
    
    if (!is.na(expected_cols) && ncol(df) != expected_cols) {
      showModal(modalDialog(
        title = "Arquivo inválido",
        paste0("O arquivo deve ter ", expected_cols,
               " parâmetros para o tipo de simulação selecionado (tipo ",
               input$tipo_simulacao, ")."),
        easyClose = TRUE,
        footer = modalButton("OK")
      ))
  
      param_ok(FALSE)   # marca como inválido
      return(NULL)  # Interrompe a renderização
    }
    
    param_ok(TRUE)      # marca como válido
    head(df, 20)
    
    
    
    
  }, rownames = FALSE)
  
 
 
  

observeEvent(input$update, {
  diretorio <- parseDirPath(volumes, input$directory)
  
  # --- valida diretório ---
  if (is.null(diretorio) || length(diretorio) == 0 || diretorio == "") {
    showModal(modalDialog(
      title = "Diretório não selecionado",
      "Selecione um diretório antes de prosseguir.",
      easyClose = TRUE,
      footer = modalButton("Fechar")
    ))
    return(NULL)
  }
  
  # --- valida arquivos obrigatórios ---
  cio_file <- file.path(diretorio, "file.cio")
  rch_file <- file.path(diretorio, "output.rch")
  if (!(file.exists(cio_file) && file.exists(rch_file))) {
    missing <- c()
    if (!file.exists(cio_file)) missing <- c(missing, "file.cio")
    if (!file.exists(rch_file)) missing <- c(missing, "output.rch")
    
    showModal(modalDialog(
      title = "Arquivos obrigatórios não encontrados",
      HTML(paste0(
        "Não foi possível iniciar a execução.<br><br>",
        "Faltando:<br><b>", paste(missing, collapse = ", "),
        "</b><br><br>Selecione novamente o diretório correto."
      )),
      easyClose = TRUE,
      footer = modalButton("Fechar")
    ))
    return(NULL)
  }
  
  # --- valida variável ---
  if (is.null(input$var) || input$var == " ") {
    showModal(modalDialog(
      title = "Variável não selecionada",
      "Selecione uma variável antes de prosseguir.",
      easyClose = TRUE,
      footer = modalButton("Fechar")
    ))
    return(NULL)
  }
  
  # --- valida datas ---
  if (is.null(input$dateRange) || any(is.na(input$dateRange))) {
    showModal(modalDialog(
      title = "Período não definido",
      "Defina as datas de início e fim antes de prosseguir.",
      easyClose = TRUE,
      footer = modalButton("Fechar")
    ))
    return(NULL)
  }
  if (input$dateRange[1] > input$dateRange[2]) {
    showModal(modalDialog(
      title = "Datas inválidas",
      "A data inicial deve ser anterior à final.",
      easyClose = TRUE,
      footer = modalButton("Fechar")
    ))
    return(NULL)
  }
  
  if (is.null(input$n_rch) || is.na(input$n_rch)) {
    showModal(modalDialog(
      title = "Número do braço não informado",
      "Digite o número do braço/sub-bacia antes de prosseguir.",
      easyClose = TRUE,
      footer = modalButton("Fechar")
    ))
    return(NULL)
  }
  
  # --- lê dados ---
  withProgress(message = 'Processando dados...', value = 0, {
    incProgress(0.1, detail = "Lendo arquivos...")
    data <- ReadFile_cio_SWAT(pathin_rch = paste0(diretorio, "/"))
    data_i <- as.Date(data[1], format = "%d-%m-%Y")
    data_f <- as.Date(data[2], format = "%d-%m-%Y")
    dado_swat <- ReadRCH_SWAT(
      pathin_rch = paste0(diretorio, "/"),
      data_i = data_i,
      data_f = data_f
    )
    
    
    ### Conversão de cargas (kg/dia) em concentrações (g/m3), por braço.
    # Vazão zero: repete a última concentração válida do braço
    # (concentracao_swat). ACHLA (mg de alga / ug de clorofila) vem do cartão
    # ALG STOI do .npt selecionado na aba CEQUAL, o mesmo usado pelo W2.
    ACHLA <- tryCatch(
      ler_achla(ler_linhas_seguro(arquivo_controle_sel(), warn = FALSE,
                                  descricao = "arquivo de controle")),
      error = function(e) NA_real_
    )
    # ORGP (fração de P na matéria orgânica) vem do cartão OM STOIC do mesmo .npt
    ORGP <- tryCatch(
      ler_orgp(ler_linhas_seguro(arquivo_controle_sel(), warn = FALSE,
                                 descricao = "arquivo de controle")),
      error = function(e) NA_real_
    )
    rch <- dado_swat$RCH

    # Clorofila (kg) -> alga (g/m3): kg * 1e9 ug * ACHLA mg/ug / (m3 * 1000 L)
    dado_swat$CHLA_INkg <- concentracao_swat(dado_swat$CHLA_INkg, dado_swat$FLOW_INcms, 1e6 * ACHLA, rch)
    names(dado_swat)[names(dado_swat) == "CHLA_INkg"] <- "ALGA_INg/m3"
    dado_swat$CHLA_OUTkg <- concentracao_swat(dado_swat$CHLA_OUTkg, dado_swat$FLOW_OUTcms, 1e6 * ACHLA, rch)
    names(dado_swat)[names(dado_swat) == "CHLA_OUTkg"] <- "ALGA_OUTg/m3"

    # Oxigênio dissolvido e fosfato mineral (kg) -> g/m3
    dado_swat$DISOX_INkg <- concentracao_swat(dado_swat$DISOX_INkg, dado_swat$FLOW_INcms, 1000, rch)
    names(dado_swat)[names(dado_swat) == "DISOX_INkg"] <- "DISOX_INg/m3"
    dado_swat$DISOX_OUTkg <- concentracao_swat(dado_swat$DISOX_OUTkg, dado_swat$FLOW_OUTcms, 1000, rch)
    names(dado_swat)[names(dado_swat) == "DISOX_OUTkg"] <- "DISOX_OUTg/m3"
    dado_swat$MINP_INkg <- concentracao_swat(dado_swat$MINP_INkg, dado_swat$FLOW_INcms, 1000, rch)
    names(dado_swat)[names(dado_swat) == "MINP_INkg"] <- "MINP_INg/m3"
    dado_swat$MINP_OUTkg <- concentracao_swat(dado_swat$MINP_OUTkg, dado_swat$FLOW_OUTcms, 1000, rch)
    names(dado_swat)[names(dado_swat) == "MINP_OUTkg"] <- "MINP_OUTg/m3"

    # Fósforo orgânico (kg) -> matéria orgânica (g/m3): P orgânico em g/m3
    # dividido por ORGP, metade lábil dissolvida (LDOM) e metade lábil
    # particulada (LPOM).
    porg_in <- concentracao_swat(dado_swat$ORGP_INkg, dado_swat$FLOW_INcms, 1000, rch)
    porg_out <- concentracao_swat(dado_swat$ORGP_OUTkg, dado_swat$FLOW_OUTcms, 1000, rch)
    dado_swat[["LDOM_INg/m3"]] <- porg_in / ORGP / 2
    dado_swat[["LPOM_INg/m3"]] <- porg_in / ORGP / 2
    dado_swat[["LDOM_OUTg/m3"]] <- porg_out / ORGP / 2
    dado_swat[["LPOM_OUTg/m3"]] <- porg_out / ORGP / 2
    
    
  
    # --- valida n_rch ---
    range_rch <- unique(dado_swat$RCH)
  
    if (input$n_rch < min(range_rch) || input$n_rch > max(range_rch)) {
      showModal(modalDialog(
        title = "Número inválido",
        paste0("O número deve estar entre ", min(range_rch), " e ", max(range_rch)),
        easyClose = TRUE,
        footer = modalButton("Fechar")
      ))
      return(NULL)
    }
    
    # --- seleciona variável ---
    incProgress(0.3, detail = "Filtrando variáveis...")
    var_swat <- subset(dado_swat, RCH == input$n_rch)
    var_swat$date <- seq.Date(from = data_i, to = data_f, by = "day")
    
    if (input$var == "PO4 , CHLA, OD - Entrada") {
      name_var <- c("MINP_INg/m3", "ALGA_INg/m3","DISOX_INg/m3")
    } else if (input$var == "PO4 , CHLA, OD - Saída") {
      name_var <- c("MINP_OUTg/m3", "ALGA_OUTg/m3","DISOX_OUTg/m3")
    } else if (input$var == "PO4 , MO, CHLA, OD - Entrada") {
      # ordem das colunas igual à do CIN CON do W2: PO4, LDOM, LPOM, ALG1, DO
      name_var <- c("MINP_INg/m3", "LDOM_INg/m3", "LPOM_INg/m3", "ALGA_INg/m3", "DISOX_INg/m3")
    } else if (input$var == "PO4 , MO, CHLA, OD - Saída") {
      name_var <- c("MINP_OUTg/m3", "LDOM_OUTg/m3", "LPOM_OUTg/m3", "ALGA_OUTg/m3", "DISOX_OUTg/m3")
    } else {
      name_var <- input$var
    }

    if (any(grepl("^ALGA_", name_var)) && !is.finite(ACHLA)) {
      showModal(modalDialog(
        title = "ACHLA não disponível",
        paste(
          "Para converter a clorofila do SWAT em algas é preciso o ACHLA do",
          "cartão ALG STOI. Selecione o arquivo .npt na aba CEQUAL e tente de novo."
        ),
        easyClose = TRUE,
        footer = modalButton("Fechar")
      ))
      return(NULL)
    }

    if (any(grepl("^L[DP]OM_", name_var)) && !is.finite(ORGP)) {
      showModal(modalDialog(
        title = "ORGP não disponível",
        paste(
          "Para converter o fósforo orgânico do SWAT em matéria orgânica é preciso o",
          "ORGP do cartão OM STOIC. Selecione o arquivo .npt na aba CEQUAL e tente de novo."
        ),
        easyClose = TRUE,
        footer = modalButton("Fechar")
      ))
      return(NULL)
    }

    # --- valida período dentro dos dados ---
    if (input$dateRange[1] < data_i || input$dateRange[2] > data_f) {
      showModal(modalDialog(
        title = "Período inválido",
        paste0("O período deve estar entre ",
               format(data_i, "%d-%m-%Y"), " e ", format(data_f, "%d-%m-%Y")),
        easyClose = TRUE,
        footer = modalButton("Fechar")
      ))
      return(NULL)
    }
    
    # --- filtra série ---
    var_swat1 <- subset(var_swat, select = c("date", name_var))
    var_swat1 <- dplyr::filter(var_swat1, date >= input$dateRange[1], date <= input$dateRange[2])
    
   
    
    # --- gera arquivo ---
    incProgress(0.7, detail = "Gerando arquivo...")
    if (!dir.exists(file.path(diretorio, "dadosCEQUAL"))) {
      dir.create(file.path(diretorio, "dadosCEQUAL"))
    }
    
    if (is.null(input$output_filename) || input$output_filename == "") {
      showNotification("Defina um nome para o arquivo de saída", type = "error")
      return(NULL)
    }
    file_name <- file.path(diretorio, "dadosCEQUAL", paste0(input$output_filename, ".prn"))
    
    cab <- paste0(year(input$dateRange[1]), " a ", year(input$dateRange[2]),
                  ", ", input$reserv, ", Braço ", input$n_rch, ", Variável ", input$var)
    cab2 <- t(as.matrix(c("JDAY", substring(name_var, 1, 7))))
    
    juliano.ref <- as.numeric(julian(as.Date(paste0("01-01-", year(input$dateRange[1])), "%d-%m-%Y")))
    julian.inicio <- julian(input$dateRange[1]) - juliano.ref + 1
    tam <- input$dateRange[2] - input$dateRange[1] + 1
    JDAY <- sprintf("%.2f", seq(from = julian.inicio, length.out = tam, by = 1))
    
    var <- as.matrix(var_swat1[, -1])
    var <- matrix(formatar_valor_8(var), nrow = nrow(var))
    dado_entrada <- cbind(JDAY, var)
    
    arquivo_salvo <- tentar_operacao_arquivo_shiny(
      function() {
        gravar_com_seguranca(
          file_name,
          function(destino) {
            write(cab, destino)
            write("", destino, append = TRUE)
            write.fwf(
              cab2,
              destino,
              sep = "",
              append = TRUE,
              colnames = FALSE,
              rownames = FALSE,
              width = rep(8, ncol(cab2)),
              justify = "right",
              eol = "\n"
            )
            write.fwf(
              as.data.frame(dado_entrada),
              destino,
              sep = "",
              append = TRUE,
              colnames = FALSE,
              rownames = FALSE,
              width = rep(8, ncol(dado_entrada)),
              justify = "right",
              eol = "\n"
            )
          },
          descricao = "arquivo de entrada do CE-QUAL-W2"
        )
      },
      caminho = file_name,
      verbo = "salvar",
      session = session
    )
    if (is.null(arquivo_salvo)) return(NULL)
    
    incProgress(1, detail = "Finalizado")
    
    showModal(modalDialog(
      title = "Dados gerados com sucesso",
      HTML(paste0("Arquivo salvo em: <b>", dirname(file_name), "</b>")),
      easyClose = TRUE,
      footer = modalButton("Fechar")
    ))
  })
})



  
  
  
   preparar_contexto <- function(tipo) {
   
###aqui comeca auxiliar
     
     
     
     d <- diretorio_cequal_sel()
     if (length(d) == 0 || d == "") {
       showModal(modalDialog(
         title = "Atenção",
         "Você precisa selecionar um diretório antes de continuar.",
         easyClose = TRUE,
         footer = modalButton("OK")
       ))
       return(NULL)
     }
     
  
     if (projeto_ok()==FALSE) {
       showModal(modalDialog(
         title = "Erro",
         "O diretorio selecionado não contem o arquivo de controle.",
         easyClose = TRUE,
         footer = modalButton("OK")
       ))
       return(NULL)
     }
     
     

     
 
     

     # Lê o arquivo como tabela (ajuste conforme o formato real)

  
  
     reserv_dict <- c(
       "Acarape do Meio" = "acm",
       "Araras" = "ara",
       "Banabuiú" = "ban",
       "Castanhão" = "cas",
       "Curral Velho" = "cvl",
       "Edson Queiroz" = "edq",
       "Jaburú 1" = "jab",
       "Orós" = "oro",
       "Olho Dágua" = "oda",
       "Pacoti" = "pac",
       "Pedras Brancas" = "pbr",
       "Pentecostes" = "pen",
       "Rósario" = "ros"
     )
  

  ##
  
  reserv_nome <- input$reserv
  res<-reserv_sigla <- reserv_dict[reserv_nome]
  diretorio_cequal <- diretorio_cequal_sel()
  
  caminho_arquivo <- file.path(
    diretorio_cequal, 
    paste0("dados_obs_", res, ".xlsx")
  )
  
  aba_esperada <- paste0("dados_obs_", res)
  
  if (!file.exists(caminho_arquivo)) {
    showModal(modalDialog(
      title = "Arquivo não encontrado",
      HTML(paste0(
        "<b>Arquivo esperado:</b> dados_obs_", res, ".xlsx<br>",
        "<b>Aba esperada:</b> ", aba_esperada, "<br><br>",
        "<b>Diretório:</b><br><i>", diretorio_cequal, "</i>"
      )),
      easyClose = TRUE,
      footer = modalButton("OK")
    ))
    return(NULL)
  }
  
  
  if (is.null(input$reserv) || input$reserv == " ") {
    showModal(modalDialog(
      title = "Reservatório não selecionado",
      "Você deve selecionar um reservatório antes de prosseguir.",
      easyClose = TRUE,
      footer = modalButton("OK")
    ))
    return(NULL)
  }
  
  abas_disponiveis <- tentar_operacao_arquivo_shiny(
    function() {
      validar_arquivo_para_leitura(
        caminho_arquivo,
        "arquivo de dados observados"
      )
      readxl::excel_sheets(caminho_arquivo)
    },
    caminho = caminho_arquivo,
    verbo = "ler",
    session = session
  )
  if (is.null(abas_disponiveis)) {
    return(NULL)
  }
  
  if (!(aba_esperada %in% abas_disponiveis)) {
    showModal(modalDialog(
      title = "Aba não encontrada",
      HTML(paste0(
        "<b>Arquivo encontrado:</b> ", basename(caminho_arquivo), "<br>",
        "<b>Aba esperada:</b> ", aba_esperada, "<br><br>",
        "<b>Abas disponíveis:</b><br><i>",
        paste(abas_disponiveis, collapse = "<br>"),
        "</i>"
      )),
      easyClose = TRUE,
      footer = modalButton("OK")
    ))
    return(NULL)
  }
##

  dados_sim <- data.frame(
    res          = reserv_sigla,
    ITSR          = input$ITSR,
    TMSTRT       = input$TMSTRT,
    TMEND        = input$TMEND,
    YEAR         = input$YEAR,
    ELWS         = input$ELWS,
    TEMP         = input$TEMP,
    tipo         = tipo,
    preproc      = 1, 
    PO4          = input$PO4,
    DO           = input$DO,
    ALG1         = input$ALG1,
    arquivo_controle = arquivo_controle_sel(),
    #  IMX          = input$IMX,
    #  CTMAX        = input$CTMAX, 
    #  EBOT         = input$EBOT,
    stringsAsFactors = FALSE
  )
  # preproc=dados_sim$preproc    
  
  
  dados_simulacao <- tentar_operacao_arquivo_shiny(
    function() {
      carregar_dados_simulacao(
        diretorio_cequal,
        dados_sim
      )
    },
    caminho = caminho_arquivo,
    verbo = "ler",
    session = session
  )
  if (is.null(dados_simulacao)) {
    return(NULL)
  }

  # Cartões do .npt que o app altera (BTH FILE, CST ICON com PO4/DO/ALG1 etc.)
  erro_controle <- tryCatch({
    validar_cartoes_controle(
      ler_linhas_seguro(arquivo_controle_sel(), warn = FALSE, descricao = "arquivo de controle"),
      diretorio_cequal, tipo, arquivo_controle_sel()
    )
    NULL
  }, error = function(e) conditionMessage(e))
  if (!is.null(erro_controle)) {
    showModal(modalDialog(
      title = "Arquivo de controle incompleto",
      HTML(gsub("\n", "<br>", erro_controle)),
      easyClose = TRUE,
      footer = modalButton("OK")
    ))
    return(NULL)
  }

  criar_contexto_simulacao(
    diretorio_cequal = diretorio_cequal,
    arquivo_controle = arquivo_controle_sel(),
    reserv_sigla = reserv_sigla,
    dados_sim = dados_sim,
    dados_simulacao = dados_simulacao
  )
  
  
}  
      
      
      
  ####aqui termina auxiliar
      
####### EXECUTAR RUN SIMULAÇÃO
   
      
      observeEvent(input$run_exe, {
        
        nobj=2
        
        if (is.null(input$param_file)) {
          showModal(modalDialog(
            title = "Arquivo não encontrado",
            "Você precisa selecionar o arquivo de parâmetros antes de executar a simulação.",
            easyClose = TRUE,
            footer = modalButton("OK")
          ))
          return(NULL)
        }
        
        #  req(input$param_file)  # garante que o arquivo existe
        path <- input$param_file$datapath
        validate(need(file.exists(path), "Arquivo não encontrado."))
        param <- tryCatch(
          ler_parametros(path),
          error = function(e) {
            showModal(modalDialog(
              title = "Arquivo de parâmetros inválido",
              conditionMessage(e),
              easyClose = TRUE,
              footer = modalButton("OK")
            ))
            NULL
          }
        )
        if (is.null(param)) return(NULL)
        
        
        
        if (!param_ok()) {
          showModal(modalDialog(
            title = "Erro",
            "O arquivo de parâmetros carregado não é compatível com o tipo selecionado.",
            easyClose = TRUE,
            footer = modalButton("OK")
          ))
          return(NULL)
        }
        
        contexto <- preparar_contexto(input$tipo_simulacao)
        if (is.null(contexto)) return(NULL)
        preproc <- contexto$dados_sim$preproc 
        
        diretorio_cequal <- contexto$diretorio_cequal
        dados_simulacao  <- contexto$dados_simulacao

        if (as.character(input$tipo_simulacao) %in% c("2", "3")) {
          perfil_observado_ok <- tentar_operacao_arquivo_shiny(
            function() {
              validar_arquivo_perfis_observados(
                contexto$caminhos$diretorio,
                contexto$configuracao$reservatorio
              )
              TRUE
            },
            caminho = contexto$caminhos$diretorio,
            verbo = "localizar o arquivo de perfis observados",
            session = session
          )
          if (is.null(perfil_observado_ok)) return(NULL)
        }

        executavel_pre <- file.path(app_dir, "bin", "W2Pre3.7.exe")
        executavel_cequal <- file.path(app_dir, "bin", "w2_3.7_64.exe")
        executaveis_ok <- tentar_operacao_arquivo_shiny(
          function() {
            validar_arquivo_para_leitura(
              executavel_pre,
              "pre-processador do CE-QUAL-W2"
            )
            validar_arquivo_para_leitura(
              executavel_cequal,
              "executavel do CE-QUAL-W2"
            )
            TRUE
          },
          caminho = executavel_cequal,
          verbo = "localizar",
          session = session
        )
        if (is.null(executaveis_ok)) return(NULL)
        
        ###inicio da simulação SEM janelas RUN
        
    if (isFALSE(input$use_windows)) {
    
     # Inicializa a matriz de erro
    
      erro_matrix <- matrix(NA, nrow = nrow(param), ncol = nobj)
      erro_list <- vector("list", nrow(param))
      falhas_execucao <- integer(0)
      
    
    
      
     for (i in 1:nrow(param)) {
    
       parametros_simul <- param[i, ]
       
       #crio os arquivos nescessario para simular com o CEQUAL-W2
       
       gera_arquivo<-Simula_Quali(diretorio_cequal,dados_simulacao=dados_simulacao, parametros = parametros_simul)  
 
       arq_exe1 <-paste0(diretorio_cequal,"/0_RunW2Pre.Bat")
       arq_exe2 <-paste0(diretorio_cequal,"/0_RunW2.Bat")

       
       bat_pre <- c(
         "@echo off",
         paste0("cd /d \"", diretorio_cequal, "\""),
         paste0("\"", executavel_pre, "\"")
       )
  
       # Conteúdo do BAT principal
       bat_run <- c(
         "@echo off",
         paste0("cd /d \"", diretorio_cequal, "\""),
         paste0("\"", executavel_cequal, "\"")
       )
       arquivos_bat_ok <- tentar_operacao_arquivo_shiny(
         function() {
           gravar_linhas_seguro(
             bat_pre,
             arq_exe1,
             descricao = "script de pre-processamento"
           )
           gravar_linhas_seguro(
             bat_run,
             arq_exe2,
             descricao = "script de execucao"
           )
           TRUE
         },
         caminho = arq_exe2,
         verbo = "salvar",
         session = session
       )
       if (is.null(arquivos_bat_ok)) return(NULL)
       
    
         if (preproc == 1) {
           shell(shQuote(arq_exe1), wait = TRUE)
         preproc <- 0
       }
     
       execucao <- executar_cequal_w2(executavel_cequal, diretorio_cequal, bat = arq_exe2)

       if (execucao$codigo != 0L) {
         # Não processa os arquivos da pasta (podem ser antigos ou parciais)
         metricas <- metricas_execucao_falha(paste(execucao$saida, collapse = " | "))
         falhas_execucao <- c(falhas_execucao, i)
       } else {
           ##analiso os resultados, salvo figuras, etc
         metricas<- Simula_Quali2(simul=i,diretorio_cequal=diretorio_cequal, dados_simulacao=dados_simulacao, preproc=preproc, salvar_figura=1,salvar_resultados=1,simul_aleatoria=0 )
       }

        erro_list[[i]] <- metricas
     
       preproc <- 0
     }
   
     # Salva a lista de metricas (ajuste o caminho conforme necessário)

      metricas_all <- bind_rows(
       lapply(erro_list, function(x) x$metricas),
       .id = "simulacao"
     )
     
     readr::write_csv(
       metricas_all,
       file.path(
         diretorio_cequal,
         paste0("resultados_tipo", input$tipo_simulacao, "/metricas.csv")
       )
     )
     
     
     
     if (length(falhas_execucao) == 0L) {
       showNotification(
         ui = "Simulação concluída com sucesso.",
         type = "message",   # "default", "message", "warning", "error"
         duration = 5        # tempo (segundos) que o banner fica visível
       )
     } else {
       showNotification(
         ui = paste0(
           "Simulação concluída com falha do CE-QUAL-W2 no(s) conjunto(s) de parâmetros ",
           paste(falhas_execucao, collapse = ", "),
           ". As métricas desses conjuntos ficaram NA (motivo na coluna 'falha' de metricas.csv)."
         ),
         type = "warning",
         duration = NULL
       )
     }
     
     
     
     ####---- fim da simulaçao sem janelas
     
     
    }else{
      
      ########--- iNICIO simulação janelas
     
      if (nrow(dados_simulacao$dados_janela) <= 1) {
        
        showModal(modalDialog(
          title = "Dados insuficientes",
          "A janela de dados selecionada possui apenas uma observação.",
          easyClose = TRUE,
          footer = modalButton("OK")
        ))
        
        return(NULL)
      }
      
      
      
      #erro_janela<- matrix(NA, nrow=nrow(dados_simulacao$dados_janela), ncol=nobj)
      erro_janela <- vector("list", nrow(dados_simulacao$dados_janela))
      erro_param <- vector("list", nrow(param))
      
      
      for (i in 1:nrow(param)) {
      parametros_simul <- param[i, ]
      
      for (sim_j in 1:(nrow(dados_simulacao$dados_janela)-1)){
        
        contexto_janela <- criar_contexto_janela(
          contexto = contexto,
          indice = sim_j,
          carregar_dados = carregar_dados_simulacao
        )
        dados_sim <- contexto_janela$dados_sim
        dados_simulacao_janela <- contexto_janela$dados_simulacao
     
    
       # print(dados_simulacao$julian_day_fim)
        gera_arquivo<-Simula_Quali(diretorio_cequal,dados_simulacao=dados_simulacao_janela, parametros = parametros_simul)
     
        arq_exe1 <- file.path(diretorio_cequal, "0_RunW2Pre.Bat")
        arq_exe2 <- file.path(diretorio_cequal, "0_RunW2.Bat")
        
        bat_pre <- c(
          "@echo off",
          paste0("cd /d \"", diretorio_cequal, "\""),
          paste0("\"", executavel_pre, "\"")
        )
        
        # Conteúdo do BAT principal
        bat_run <- c(
          "@echo off",
          paste0("cd /d \"", diretorio_cequal, "\""),
          paste0("\"", executavel_cequal, "\"")
        )
        arquivos_bat_ok <- tentar_operacao_arquivo_shiny(
          function() {
            gravar_linhas_seguro(
              bat_pre,
              arq_exe1,
              descricao = "script de pre-processamento"
            )
            gravar_linhas_seguro(
              bat_run,
              arq_exe2,
              descricao = "script de execucao"
            )
            TRUE
          },
          caminho = arq_exe2,
          verbo = "salvar",
          session = session
        )
        if (is.null(arquivos_bat_ok)) return(NULL)
        
        
        if (preproc == 1) {
          shell(shQuote(arq_exe1), wait = TRUE)
          preproc <- 0
        }
        
        execucao <- executar_cequal_w2(executavel_cequal, diretorio_cequal, bat = arq_exe2)

        identificador_execucao <- paste0(i, "_jan_", sim_j)

        if (execucao$codigo != 0L) {
          # Não processa os arquivos da pasta (podem ser antigos ou parciais)
          metricas <- metricas_execucao_falha(paste(execucao$saida, collapse = " | "))
        } else {
          metricas <- Simula_Quali2(
            simul = identificador_execucao,
            diretorio_cequal = diretorio_cequal,
            dados_simulacao = dados_simulacao_janela,
            preproc = preproc,
            salvar_figura = 1,
            salvar_resultados = 1,
            simul_aleatoria = 0,
            subpasta_resultados = "Janela"
          )
        }

        erro_janela[[sim_j]] <- metricas

      }
        metricas_consolidadas <- bind_rows(
          lapply(erro_janela, function(x) x$metricas),
          .id = "janela"
        ) %>%
          mutate(
            simulacao = i,
            janela = as.integer(janela),
            identificador = paste0(simulacao, "_jan_", janela)
          )
        
        arquivo_metricas <- file.path(diretorio_cequal, paste0(
          "/resultados_tipo", input$tipo_simulacao,
          "/Janela/metricas_simul_", i, ".csv"
        ))
        metricas_salvas <- gravar_tabela_segura(
          metricas_consolidadas,
          arquivo_metricas,
          readr::write_delim
        )
        if (!isTRUE(metricas_salvas)) return(NULL)
        
        arquivo_metricas_rds <- file.path(diretorio_cequal, paste0(
            "/resultados_tipo", input$tipo_simulacao,
            "/Janela/metricas_simul_", i, ".rds"
        ))
        rds_salvo <- tentar_operacao_arquivo_shiny(
          function() salvar_rds_seguro(erro_janela, arquivo_metricas_rds),
          caminho = arquivo_metricas_rds,
          verbo = "salvar",
          session = session
        )
        if (is.null(rds_salvo)) return(NULL)
       
        tabela_reorganizada <- metricas_consolidadas %>%
          pivot_wider(
            id_cols = c(simulacao, janela, identificador),
            names_from = variavel,
            values_from = c(RMSE, MAE, Bias, NSE, Skill_Persistencia),
            names_glue = "{.value}_{variavel}"
          )

       # print(tabela_reorganizada)
     
        
        
     
  
 
        
        
        metricas_para_graficos <- metricas_consolidadas %>%
          mutate(simulacao = janela)

        gerar_graficos_rmse(
          metricas_consolidadas = metricas_para_graficos,
          diretorio_cequal = diretorio_cequal,
          tipo = input$tipo_simulacao,
          subpasta_resultados = "Janela",
          identificador_simulacao = i
        )
    
        erro_param[[i]]<-erro_janela
      }
    
      metricas_consolidadas <- bind_rows(lapply(
        seq_along(erro_param),
        function(indice_simulacao) {
          bind_rows(
            lapply(erro_param[[indice_simulacao]], function(x) x$metricas),
            .id = "janela"
          ) %>%
            mutate(
              simulacao = indice_simulacao,
              janela = as.integer(janela),
              identificador = paste0(simulacao, "_jan_", janela)
            )
        }
      ))
      
      arquivo_metricas_param <- file.path(diretorio_cequal, paste0(
        "/resultados_tipo", input$tipo_simulacao,
        "/Janela/metricas_janela_param.csv"
      ))
      metricas_param_salvas <- gravar_tabela_segura(
        metricas_consolidadas,
        arquivo_metricas_param,
        readr::write_delim
      )
      if (!isTRUE(metricas_param_salvas)) return(NULL)
      
      arquivo_metricas_param_rds <- file.path(diretorio_cequal, paste0(
          "/resultados_tipo", input$tipo_simulacao,
          "/Janela/metricas_janela_param.rds"
      ))
      rds_param_salvo <- tentar_operacao_arquivo_shiny(
        function() salvar_rds_seguro(erro_param, arquivo_metricas_param_rds),
        caminho = arquivo_metricas_param_rds,
        verbo = "salvar",
        session = session
      )
      if (is.null(rds_param_salvo)) return(NULL)
   
   
      
    }
      
      
      
      output$exe_log <- renderText({
       paste("Simulação Concluída", collapse = "\n")
     })
   })
   
   
   
   
   

      output$cenario_preview <- renderTable({
        req(input$directory_cequal, input$directory_cenario_cequal, input$cenario_id)

        diretorio_base <- diretorio_cequal_sel()
        diretorio_cenario <- parseDirPath(volumes, input$directory_cenario_cequal)

        validate(
          need(length(diretorio_base) > 0 && diretorio_base != "", "Selecione o diretório base do CE-QUAL-W2."),
          need(length(diretorio_cenario) > 0 && diretorio_cenario != "", "Selecione a pasta do cenário.")
        )

        prev <- montar_preview_cenario_afluencia(
          diretorio_base = diretorio_base,
          diretorio_cenario = diretorio_cenario,
          scenario_id = input$cenario_id,
          arquivo_controle_base = arquivo_controle_sel()
        )

        prev$arquivos
      }, rownames = FALSE)

      observeEvent(input$prepare_cenario_afluencia, {
        diretorio_base <- diretorio_cequal_sel()
        diretorio_cenario <- parseDirPath(volumes, input$directory_cenario_cequal)

        if (length(diretorio_base) == 0 || diretorio_base == "") {
          showModal(modalDialog(
            title = "Diretório do CE-QUAL-W2 não selecionado",
            "Selecione a pasta base do projeto CE-QUAL-W2 antes de preparar a cenarização.",
            easyClose = TRUE,
            footer = modalButton("OK")
          ))
          return(NULL)
        }

        if (length(diretorio_cenario) == 0 || diretorio_cenario == "") {
          showModal(modalDialog(
            title = "Pasta do cenário não selecionada",
            "Selecione a pasta onde estão os arquivos do cenário de afluência.",
            easyClose = TRUE,
            footer = modalButton("OK")
          ))
          return(NULL)
        }

        if (is.null(input$cenario_id) || trimws(input$cenario_id) == "") {
          showModal(modalDialog(
            title = "Identificador do cenário não informado",
            "Informe o identificador do cenário, por exemplo S1.",
            easyClose = TRUE,
            footer = modalButton("OK")
          ))
          return(NULL)
        }

        resultado_cenario <- tryCatch(
          preparar_cenario_afluencia_cequal(
            diretorio_base = diretorio_base,
            diretorio_cenario = diretorio_cenario,
            scenario_id = input$cenario_id,
            arquivo_controle_base = arquivo_controle_sel()
          ),
          error = function(e) e
        )

        if (inherits(resultado_cenario, "error")) {
          showModal(modalDialog(
            title = "Erro ao preparar cenário",
            HTML(gsub("\n", "<br>", resultado_cenario$message)),
            easyClose = TRUE,
            footer = modalButton("OK")
          ))
          output$cenario_log <- renderText(resultado_cenario$message)
          return(NULL)
        }

        output$cenario_log <- renderText({
          paste(
            "Cenário preparado com sucesso.",
            paste0("Arquivo de controle salvo em: ", resultado_cenario$arquivo_controle_cenario),
            paste0("Arquivos copiados para a pasta raiz: ", resultado_cenario$diretorio_base),
            sep = "\n"
          )
        })

        showNotification(
          ui = paste0("Cenário ", resultado_cenario$scenario_id, " preparado com sucesso."),
          type = "message",
          duration = 5
        )
      })


      observeEvent(input$run_cenario_afluencia, {
        diretorio_base <- diretorio_cequal_sel()
        diretorio_cenario <- parseDirPath(volumes, input$directory_cenario_cequal)

        if (length(diretorio_base) == 0 || diretorio_base == "") {
          showModal(modalDialog(
            title = "Diretório do CE-QUAL-W2 não selecionado",
            "Selecione a pasta base do projeto CE-QUAL-W2 antes de rodar o cenário.",
            easyClose = TRUE,
            footer = modalButton("OK")
          ))
          return(NULL)
        }

        if (length(diretorio_cenario) == 0 || diretorio_cenario == "") {
          showModal(modalDialog(
            title = "Pasta do cenário não selecionada",
            "Selecione a pasta do cenário antes de iniciar a simulação.",
            easyClose = TRUE,
            footer = modalButton("OK")
          ))
          return(NULL)
        }

        if (is.null(input$cenario_id) || trimws(input$cenario_id) == "") {
          showModal(modalDialog(
            title = "Identificador do cenário não informado",
            "Informe o identificador do cenário, por exemplo S1.",
            easyClose = TRUE,
            footer = modalButton("OK")
          ))
          return(NULL)
        }

        withProgress(message = "Rodando cenário CE-QUAL-W2...", value = 0, {
          incProgress(0.1, detail = "Preparando arquivos do cenário...")
          resultado_execucao <- tryCatch(
            executar_cenario_afluencia_cequal(
              diretorio_base = diretorio_base,
              diretorio_cenario = diretorio_cenario,
              scenario_id = input$cenario_id,
              app_dir = app_dir,
              arquivo_controle_base = arquivo_controle_sel()
            ),
            error = function(e) e
          )

          if (inherits(resultado_execucao, "error")) {
            showModal(modalDialog(
              title = "Erro ao rodar cenário",
              HTML(gsub("\n", "<br>", resultado_execucao$message)),
              easyClose = TRUE,
              footer = modalButton("OK")
            ))
            output$cenario_log <- renderText(resultado_execucao$message)
            return(NULL)
          }

          incProgress(1, detail = "Concluído")

          output$cenario_log <- renderText({
            paste(
              paste0("Cenário ", resultado_execucao$scenario_id, " executado com sucesso."),
              paste0("Pasta de resultados: ", resultado_execucao$diretorio_resultados),
              paste0("Arquivo de controle usado: ", resultado_execucao$arquivo_controle_raiz),
              sep = "\n"
            )
          })

          showNotification(
            ui = paste0("Cenário ", resultado_execucao$scenario_id, " executado com sucesso."),
            type = "message",
            duration = 5
          )
        })
      })


      output$vars_obj_ui <- renderUI({
        
        choices_vars <- switch(input$tipo,
                               
                               "1" = c(
                                 "Cota" = "Cota",
                                 "Temperatura Superfície" = "TEMP",
                                 "Evaporação" = "EVAP"
                               ),
                               
                               "2" = c(
                                 "Cota" = "Cota",
                                 "Temperatura Superfície" = "TEMP",
                                 "Temperatura Perfil" = "TEMPPERFIL",
                                 "Evaporação" = "EVAP"
                               ),
                               
                               "3" = c(
                                 "Fósforo" = "PO4",
                                 "Clorofila" = "ALG1",
                                 "Oxigênio Dissolvido" = "DO",
                                 "Perfil Oxigênio Dissolvido" = "DOPERFIL"
                               )
        )
        
        checkboxGroupInput(
          "vars_obj",
          "3: Selecione as variáveis objetivo",
          choices = choices_vars,
          selected = choices_vars[1]
        )
      })

   # Tabela de limites: "otimizar" (caixa, marcada por padrão) e "fixo"
   # (valor usado quando desmarcado; vem do .npt selecionado e é editável).
   tabela_limites_inicial <- function(tipo) {
     tabela <- adicionar_coluna_fixo(gerar_limites(tipo))
     arquivo <- arquivo_controle_sel()
     if (!is.null(arquivo)) {
       tabela$fixo <- unname(ler_parametros_modelo(arquivo, tipo))
     }
     tabela
   }

   # inicia com tipo 1
   limites_reactive <- reactiveVal(adicionar_coluna_fixo(gerar_limites("1")))

   # atualiza quando muda o tipo
   observeEvent(input$tipo, {
     limites_reactive(tabela_limites_inicial(input$tipo))
   })

   # novo .npt: atualiza só os valores fixos (mantém limites e marcações)
   observeEvent(arquivo_controle_sel(), {
     req(input$tipo)
     tabela <- adicionar_coluna_fixo(limites_reactive())
     valores <- ler_parametros_modelo(arquivo_controle_sel(), input$tipo)
     if (identical(as.character(tabela$parametro), names(valores))) {
       tabela$fixo <- unname(valores)
       limites_reactive(tabela)
     } else {
       limites_reactive(tabela_limites_inicial(input$tipo))
     }
   }, ignoreNULL = TRUE)

   # renderiza tabela
   output$tabela_limites <- DT::renderDT({

     tabela <- adicionar_coluna_fixo(limites_reactive())
     caixas <- sprintf(
       '<input type="checkbox" class="chk-otimizar" data-linha="%d"%s>',
       seq_len(nrow(tabela)),
       ifelse(tabela$otimizar, " checked", "")
     )

     tabela_exibicao <- data.frame(
       caixas,
       tabela$parametro,
       tabela$lower,
       tabela$upper,
       # marcado (otimiza): o valor fixo fica oculto, mas guardado, e volta
       # a aparecer quando a caixa é desmarcada
       ifelse(tabela$otimizar, NA_real_, tabela$fixo),
       stringsAsFactors = FALSE
     )
     names(tabela_exibicao) <- c(
       "Otimizar", "Parâmetro", "Inferior", "Superior", "Valor fixo"
     )

     datatable(
       tabela_exibicao,
       escape = FALSE,
       editable = list(
         target = "cell",
         disable = list(columns = c(0, 1))
       ),
       rownames = FALSE,
       class = "compact",
       selection = "none",
       callback = DT::JS(
         "table.on('change', 'input.chk-otimizar', function() {",
         "  Shiny.setInputValue('tabela_limites_otimizar',",
         "    {linha: $(this).data('linha'), marcado: this.checked},",
         "    {priority: 'event'});",
         "});"
       ),
       options = list(
         dom = 't',
         paging = FALSE,
         ordering = FALSE,
         autoWidth = FALSE,
         columnDefs = list(list(className = "dt-center", targets = 0))
       )
     )

   })

   # caixa "Otimizar": desmarcada = usa o valor fixo
   observeEvent(input$tabela_limites_otimizar, {
     info <- input$tabela_limites_otimizar
     tabela <- adicionar_coluna_fixo(limites_reactive())
     linha <- as.integer(info$linha)
     if (is.na(linha) || linha < 1L || linha > nrow(tabela)) return(NULL)
     tabela$otimizar[linha] <- isTRUE(info$marcado)
     if (!tabela$otimizar[linha] && !is.finite(tabela$fixo[linha])) {
       showNotification(
         paste0(tabela$parametro[linha], ": valor não encontrado no .npt. ",
                "Digite o valor na coluna 'Valor fixo'."),
         type = "warning", duration = 8
       )
     }
     limites_reactive(tabela)
   })

   observeEvent(input$tabela_limites_cell_edit, {

     info <- input$tabela_limites_cell_edit
     tabela <- adicionar_coluna_fixo(limites_reactive())

     # colunas exibidas: 0 Otimizar, 1 Parâmetro, 2 Inferior, 3 Superior, 4 Fixo
     coluna <- switch(as.character(info$col),
                      "2" = "lower", "3" = "upper", "4" = "fixo", NULL)
     if (is.null(coluna)) return(NULL)

     texto <- trimws(as.character(info$value))
     vazio <- !length(texto) || is.na(texto) || !nzchar(texto)
     # aceita vírgula decimal (ex.: 0,003)
     valor <- if (vazio) NA_real_ else
       suppressWarnings(as.numeric(gsub(",", ".", texto, fixed = TRUE)))

     if (coluna == "fixo") {
       if (!vazio && is.na(valor)) {
         showNotification(
           paste0("Valor fixo inválido para ", tabela$parametro[info$row],
                  ": '", texto, "'."),
           type = "warning", duration = 8
         )
       }
     } else if (is.na(valor)) {
       # limites: vazio ou inválido vira 0 (comportamento anterior)
       valor <- 0
     }

     tabela[[coluna]][info$row] <- valor
     limites_reactive(tabela)

   })
   
   resultado_otm <- reactiveVal(NULL)
   
   
   observeEvent(input$run_opt, {
     
     mostrar_pareto(FALSE)
     d <- diretorio_cequal_sel()
     if (length(d) == 0 || d == "") {
       showModal(modalDialog(
         title = "Atenção",
         "Você precisa selecionar um diretório antes de continuar.",
         easyClose = TRUE,
         footer = modalButton("OK")
       ))
       return(NULL)
     }
     
     # if (is.null(input$reserv) || input$reserv == " ") {
     #   showModal(modalDialog(
     #     title = "Reservatório não selecionado",
     #     "Você deve selecionar um reservatório antes de prosseguir.",
     #     easyClose = TRUE,
     #     footer = modalButton("OK")
     #   ))
     #   return(NULL)
     # }
     
     
     contexto <- preparar_contexto(input$tipo)
     if (is.null(contexto)) return(NULL)

     if (isTRUE(input$use_windows) &&
         (is.null(contexto$monitoramento) || nrow(contexto$monitoramento) < 2L)) {
       showModal(modalDialog(
         title = "Dados insuficientes para janelas",
         paste(
           "A execução por janelas precisa de pelo menos duas campanhas",
           "(datas com temperatura observada) no período selecionado.",
           "Amplie o período ou desmarque a execução por janelas."
         ),
         easyClose = TRUE,
         footer = modalButton("OK")
       ))
       return(NULL)
     }

     if (any(c("TEMPPERFIL", "DOPERFIL") %in% input$vars_obj)) {
       perfil_observado_ok <- tentar_operacao_arquivo_shiny(
         function() {
           validar_arquivo_perfis_observados(
             contexto$caminhos$diretorio,
             contexto$configuracao$reservatorio
           )
           TRUE
         },
         caminho = contexto$caminhos$diretorio,
         verbo = "localizar o arquivo de perfis observados",
         session = session
       )
       if (is.null(perfil_observado_ok)) return(NULL)
     }
     
     
     
     tabela_final <- adicionar_coluna_fixo(limites_reactive())

     # Verificações: pelo menos um livre, lower < upper nos livres, sem
     # negativos (limites e valores fixos).
     problemas_tabela <- validar_tabela_otimizacao(tabela_final)
     if (length(problemas_tabela) > 0) {
       showModal(modalDialog(
         title = "Erro nos limites",
         tags$ul(lapply(problemas_tabela, tags$li)),
         easyClose = TRUE,
         footer = modalButton("Fechar")
       ))
       return(NULL)  # impede continuar
     }

     fora_limites <- fixos_fora_dos_limites(tabela_final)
     if (length(fora_limites) > 0) {
       showNotification(
         paste(
           "Valor fixo fora dos limites da tabela (será usado como está):",
           paste(fora_limites, collapse = ", ")
         ),
         type = "warning", duration = 10
       )
     }

     # Se passou na validação, continua
     # A tabela está na escala real; o otimizador recebe só os parâmetros
     # livres, com os limites na escala de busca (ex.: WSC ×10, EXH2O ×100,
     # AHSP ×100). Os fixos entram em cada avaliação por
     # montar_parametros_completos().
     plano_otm <- preparar_parametros_otimizacao(tabela_final, input$tipo)
     lower <- plano_otm$lower
     upper <- plano_otm$upper
     nvar  <- length(plano_otm$livres)
     if (length(plano_otm$fixos) > 0) {
       message(
         "Parâmetros fixos nesta otimização: ",
         paste(names(plano_otm$fixos), plano_otm$fixos, sep = " = ", collapse = "; "),
         " | Otimizados: ", paste(plano_otm$nomes_livres, collapse = ", ")
       )
     }
     varsobj <- input$vars_obj
     nobj <- length(varsobj)
     
  
     
     popSize   <- input$popSize
     maxiter   <- input$maxiter
     pmutation <- input$pmutation
     
     
   
     
     # Acompanhamento: pasta otimizacao/<data>_tipo<N> com avaliacoes.csv,
     # pareto_atual.csv e progresso.png, atualizados a cada avaliação.
     registro_otm <- tryCatch(
       criar_registro_otimizacao(
         diretorio_cequal = contexto$diretorio_cequal,
         tipo = input$tipo,
         nomes_param = plano_otm$nomes,
         nomes_obj = gerar_info_objetivo(input$vars_obj, input$obj_fun)$nomes_obj,
         popsize = popSize,
         maxgen = maxiter,
         configuracao = list(
           `Arquivo de controle` = basename(arquivo_controle_sel() %||% ""),
           `Execução por janelas` = isTRUE(input$use_windows),
           Mutacao = pmutation,
           `Parâmetros otimizados` = plano_otm$nomes_livres,
           `Parâmetros fixos` = if (length(plano_otm$fixos))
             paste(names(plano_otm$fixos), plano_otm$fixos, sep = " = ") else "nenhum",
           Limites = tabela_final[, c("parametro", "lower", "upper", "otimizar", "fixo")]
         )
       ),
       error = function(e) {
         message("Acompanhamento desativado: ", conditionMessage(e))
         NULL
       }
     )

################## CHAMA FUNÇÃO DE OTIMIZAÇÃO
     fitness_wrapper <- function(x){
       inicio_avaliacao <- Sys.time()
       completo <- montar_parametros_completos(x, plano_otm)
       resultado <- Otmiza_Quali(
         completo,
         contexto = contexto,
         diretorio_cequal = contexto$diretorio_cequal,
         varsobj = input$vars_obj,
         objfun = input$obj_fun,
         windows=input$use_windows
       )
       if (!is.null(registro_otm)) {
         tryCatch(
           registrar_avaliacao(
             registro_otm,
             parametros_reais = converter_parametros_otimizacao(completo, input$tipo),
             fo = resultado,
             situacao = attr(resultado, "situacao") %||% "valida",
             duracao_s = as.numeric(difftime(Sys.time(), inicio_avaliacao, units = "secs"))
           ),
           error = function(e) message("Acompanhamento: ", conditionMessage(e))
         )
       }
       as.numeric(resultado)
     }
     
     
     OTM <- mopsocd::mopsocd(
       fn = fitness_wrapper,
       varcnt = nvar,
       fncnt  = nobj,
       pMut   = pmutation,
       lowerbound = lower,
       upperbound = upper,
       opt = 0,
       popsize = popSize,
       maxgen = maxiter
     )
    
     
     ##### fim FUNÇÃO otimizacao
   
     
     # -----------------------------
     # nomes dos parâmetros e objetivos
     # -----------------------------
     nomes_param <- plano_otm$nomes

     info_obj <- gerar_info_objetivo(input$vars_obj, input$obj_fun)
     nomes_obj <- info_obj$nomes_obj
     
     # -----------------------------
     # monta data frames (robusto para vetor ou matriz)
     # -----------------------------
     # -----------------------------
     # Remonta cada solução com os parâmetros fixos e converte da escala de
     # busca para a escala real (ex.: EXH2O / 100 no tipo 2), para que
     # parametros_otm.csv tenha todas as colunas e possa ser usado direto na
     # aba Simulação.
     matriz_param <- expandir_solucoes_otimizacao(
       OTM$paramvalues, plano_otm, input$tipo
     )
     df_param <- as.data.frame(matriz_param)
     
     # -----------------------------
     # objetivos
     # -----------------------------
     if (is.null(dim(OTM$objfnvalues))) {
       df_obj <- as.data.frame(matrix(OTM$objfnvalues, nrow = 1))
     } else {
       df_obj <- as.data.frame(OTM$objfnvalues)
     }
     # -----------------------------
     # atribui nomes
     # -----------------------------
     colnames(df_param) <- nomes_param
     colnames(df_obj)   <- nomes_obj
     
     # -----------------------------
     # junta tudo
     # -----------------------------
     df_resultados <- cbind(
       Solucao = seq_len(nrow(df_param)),
       df_param,
       df_obj
     )
     
     
     

     

     # salva no reativo, junto com a configuração usada nesta otimização: o
     # gráfico de Pareto não deve depender do tipo/objetivos atuais da tela.
     attr(df_resultados, "config_otm") <- list(
       tipo = input$tipo,
       vars_obj = input$vars_obj,
       obj_fun = input$obj_fun,
       parametros_fixos = plano_otm$fixos
     )
     resultado_otm(df_resultados)
    
     arquivo_pareto <- paste0(
       contexto$diretorio_cequal,
       "/resultados_tipo",
       input$tipo,
       "/pareto_resultados.csv"
     )
     pareto_salvo <- gravar_tabela_segura(
       df_resultados,
       arquivo_pareto,
       utils::write.csv,
       row.names = FALSE
     )
     if (!isTRUE(pareto_salvo)) return(NULL)
     if (!is.null(registro_otm)) finalizar_registro_otimizacao(registro_otm, df_resultados)
     
     arquivo_parametros_otm <- paste0(
       contexto$diretorio_cequal,
       "/resultados_tipo",
       input$tipo,
       "/parametros_otm.csv"
     )
     parametros_salvos <- gravar_tabela_segura(
       df_param,
       arquivo_parametros_otm,
       utils::write.csv,
       row.names = FALSE
     )
     if (!isTRUE(parametros_salvos)) return(NULL)
     
     mostrar_pareto(TRUE)
     
     output$opt_log <- renderPrint({
       print("Otimização finalizada.")
    #   print(OTM)
     })
     
   })
   
   
   output$pareto_plot <- plotly::renderPlotly({
     
     req(resultado_otm())
     
     df <- resultado_otm()
     config_otm <- attr(df, "config_otm")
     req(config_otm)

     info_obj <- gerar_info_objetivo(config_otm$vars_obj, config_otm$obj_fun)
     nomes_obj <- info_obj$nomes_obj

     # não faz gráfico se houver menos de 2 objetivos
     req(length(nomes_obj) >= 2)

     nomes_param <- gerar_limites(config_otm$tipo)$parametro
     
     # checagens
     if (!all(nomes_obj %in% colnames(df))) {
       stop("As colunas das funções objetivo não foram encontradas no data frame de resultados.")
     }
     
     if (!all(nomes_param %in% colnames(df))) {
       stop("As colunas dos parâmetros não foram encontradas no data frame de resultados.")
     }
     
     # texto do hover com parâmetros
     texto_param <- apply(df[, nomes_param, drop = FALSE], 1, function(x) {
       paste(
         paste(nomes_param, round(as.numeric(x), 4), sep = ": "),
         collapse = "<br>"
       )
     })
     
     # texto do hover com objetivos
     texto_obj <- apply(df[, nomes_obj, drop = FALSE], 1, function(x) {
       paste(
         paste(nomes_obj, round(as.numeric(x), 4), sep = ": "),
         collapse = "<br>"
       )
     })
     
     hover_text <- paste0(
       "Solução: ", df$Solucao,
       "<br><br><b>Parâmetros</b><br>", texto_param,
       "<br><br><b>Objetivos</b><br>", texto_obj
     )
     
     n_obj <- length(nomes_obj)
     
     # -------------------------
     # 2 objetivos -> gráfico 2D
     # -------------------------
     if (n_obj == 2) {
       
       p <- plotly::plot_ly(
         data = df,
         x = as.formula(paste0("~`", nomes_obj[1], "`")),
         y = as.formula(paste0("~`", nomes_obj[2], "`")),
         type = "scatter",
         mode = "markers",
         text = hover_text,
         hoverinfo = "text"
       ) %>%
         plotly::layout(
           title = "Frente de Pareto",
           xaxis = list(title = nomes_obj[1]),
           yaxis = list(title = nomes_obj[2])
         )
       
       return(p)
     }
     
     # -------------------------
     # 3 objetivos -> gráfico 3D
     # -------------------------
     if (n_obj == 3) {
       
       p <- plotly::plot_ly(
         data = df,
         x = as.formula(paste0("~`", nomes_obj[1], "`")),
         y = as.formula(paste0("~`", nomes_obj[2], "`")),
         z = as.formula(paste0("~`", nomes_obj[3], "`")),
         type = "scatter3d",
         mode = "markers",
         text = hover_text,
         hoverinfo = "text"
       ) %>%
         plotly::layout(
           title = "Frente de Pareto",
           scene = list(
             xaxis = list(title = nomes_obj[1]),
             yaxis = list(title = nomes_obj[2]),
             zaxis = list(title = nomes_obj[3])
           )
         )
       
       return(p)
     }
     
     # ---------------------------------------
     # acima de 3 objetivos -> parallel coords
     # ---------------------------------------
     if (n_obj > 3) {
       
       dims_obj <- lapply(nomes_obj, function(col) {
         list(
           label = col,
           values = df[[col]]
         )
       })
       
       p <- plotly::plot_ly(
         type = "parcoords",
         line = list(
           color = df[[nomes_obj[1]]]
         ),
         dimensions = dims_obj
       ) %>%
         plotly::layout(
           title = "Frente de Pareto - Coordenadas Paralelas"
         )
       
       return(p)
     }
     
     return(NULL)
   })
   
   
   mostrar_pareto <- reactiveVal(FALSE)
   
   output$pareto_plot_ui <- renderUI({
     
     if (!mostrar_pareto()) {
       return(NULL)
     }
     
     plotlyOutput("pareto_plot", height = "700px")
   })
   
   

}

shinyApp(ui = ui, server = server)
