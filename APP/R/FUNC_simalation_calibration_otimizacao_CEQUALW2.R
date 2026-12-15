
library(gdata)
library(readxl)
library(ggplot2)


# ------------------------------------------------------------------
# Conversão das saídas do SWAT (aba SWAT)
# ------------------------------------------------------------------
# Concentração diária (g/m3 = mg/L) a partir da carga diária do SWAT e da
# vazão (m3/s): massa * fator / (vazão * 86400). Com vazão zero ou ausente a
# conta daria NaN/Inf; nesses dias repete a última concentração válida do
# mesmo braço (0 se ainda não houver nenhuma). A carga desses dias é zero de
# qualquer forma, pois a vazão é zero.
concentracao_swat <- function(massa, vazao_cms, fator, grupo = NULL) {
  conc <- rep(NA_real_, length(massa))
  ok <- is.finite(vazao_cms) & vazao_cms > 0 & is.finite(massa)
  conc[ok] <- massa[ok] * fator / (vazao_cms[ok] * 86400)
  preencher <- function(x) {
    ultimo <- 0
    for (i in seq_along(x)) {
      if (is.finite(x[i])) ultimo <- x[i] else x[i] <- ultimo
    }
    x
  }
  if (is.null(grupo)) preencher(conc) else stats::ave(conc, grupo, FUN = preencher)
}

# Formata valores para os campos de 8 colunas dos arquivos .prn do W2, com
# o máximo de casas decimais (até 5) que couber em 7 caracteres. Substitui o
# antigo signif(x, 2), que deixava só 2 algarismos significativos.
formatar_valor_8 <- function(x) {
  x <- as.numeric(x)
  x[!is.finite(x)] <- 0
  inteiros <- nchar(format(trunc(abs(x)), scientific = FALSE, trim = TRUE))
  casas <- pmax(0L, pmin(5L, 6L - inteiros - as.integer(x < 0)))
  sprintf("%.*f", as.integer(casas), x)
}

# Substitui, nas linhas indicadas, todos os valores de dados por `valor`
# (já formatado com 8 caracteres). As colunas 1-8 (rótulo, JDAY ou brancos)
# são mantidas; a quantidade de valores de cada linha é preservada.
substituir_campos_8 <- function(linhas, indices, valor) {
  for (j in indices) {
    if (j > length(linhas) || !nzchar(trimws(linhas[j]))) next
    rotulo <- formatC(substr(linhas[j], 1L, 8L), width = -8)
    resto <- trimws(substr(linhas[j], 9L, nchar(linhas[j])))
    if (!nzchar(resto)) next
    n <- length(strsplit(resto, "\\s+")[[1]])
    linhas[j] <- sub("\\s+$", "", paste0(rotulo, strrep(valor, n)))
  }
  linhas
}

# Confere, antes de preparar a simulação, os cartões do arquivo de controle
# que o app altera. Sem isso, a falta de um cartão gerava erros confusos ou,
# no caso de PO4/DO/ALG1 no CST ICON, a condição inicial não era gravada.
validar_cartoes_controle <- function(controle, dir, tipo, arquivo_controle = "") {
  problemas <- character()
  tem <- function(regex) length(grep(regex, controle)) > 0L

  for (cartao in c("^TIME CON", "^INIT CND", "^TSR SEG", "^CST ICON", "^CST PRIN")) {
    if (!tem(cartao)) problemas <- c(problemas, paste("cartão", sub("^\\^", "", cartao), "ausente"))
  }

  if (!tem("BTH FILE")) {
    problemas <- c(problemas, "cartão BTH FILE ausente")
  } else {
    bth <- localiza_arquivo(controle, "BTH FILE")
    if (is.na(bth) || !file.exists(file.path(dir, bth))) {
      problemas <- c(problemas, paste0("arquivo de batimetria do BTH FILE não encontrado na pasta: '", bth, "'"))
    }
  }

  ini <- grep("^CST ICON", controle)[1]
  fim <- grep("^CST PRIN", controle)[1]
  if (!is.na(ini) && !is.na(fim) && fim > ini + 1L) {
    trecho <- controle[(ini + 1L):(fim - 1L)]
    for (cst in c("PO4", "DO", "ALG1")) {
      if (!length(grep(paste0("^", cst, "\\s"), trecho))) {
        problemas <- c(problemas, paste("linha", cst, "ausente no cartão CST ICON"))
      }
    }
  } else if (!is.na(ini) && !is.na(fim)) {
    problemas <- c(problemas, "cartão CST ICON vazio ou fora de ordem")
  }

  if (as.character(tipo) %in% c("1", "2")) {
    if (!tem("^HEAT EXCH")) problemas <- c(problemas, "cartão HEAT EXCH ausente")
    if (!tem("^CST COMP")) problemas <- c(problemas, "cartão CST COMP ausente")
    if (!file.exists(file.path(dir, "wscR.prn"))) {
      problemas <- c(problemas, "arquivo wscR.prn (modelo do WSC) não encontrado na pasta")
    }
    if (as.character(tipo) == "2" && !tem("EX COEF")) {
      problemas <- c(problemas, "cartão EX COEF ausente")
    }
  }
  if (as.character(tipo) == "3") {
    for (cartao in c("^CST COMP", "ALGAL RATE", "S DEMAND", "REAERATION")) {
      if (!tem(cartao)) problemas <- c(problemas, paste("cartão", sub("^\\^", "", cartao), "ausente"))
    }
  }

  if (length(problemas)) {
    stop(
      "Arquivo de controle incompleto", if (nzchar(arquivo_controle)) paste0(" (", basename(arquivo_controle), ")"),
      ":\n- ", paste(problemas, collapse = "\n- "),
      call. = FALSE
    )
  }
  invisible(TRUE)
}

preparar_arquivos_cequal <- function(
    diretorio_cequal = NULL,
    dados_simulacao = NULL,
    parametros,
    contexto = NULL
){
  

  
  # --- trata parametros ---
  if (is.data.frame(parametros)) {
    # pega os valores em ordem de coluna
    parametros <- unlist(parametros[1, ], use.names = FALSE)
  }
  
  parametros <- suppressWarnings(as.numeric(parametros))

  if (any(is.na(parametros))) {
    warning("Alguns parâmetros não puderam ser convertidos para numérico: ",
            paste(parametros, collapse = ", "))
  }
  
  

 
  entrada <- preparar_entrada_simulacao(
    contexto = contexto,
    diretorio_cequal = diretorio_cequal,
    dados_simulacao = dados_simulacao
  )
  diretorio_cequal <- entrada$diretorio
  dir <- diretorio_cequal
  dados_simulacao <- entrada$dados
  carregar_campos_simulacao(
    dados_simulacao,
    c(
      "julian_day_ini", "julian_day_fim", "ano_simul", "nsegmentos",
      "seg", "preproc", "ctmax", "ctver", "ctmin", "res", "cota_obs",
      "temp_obs", "evap_obs", "fosfato_obs", "nitrito_obs", "chla_obs",
      "do_obs", "ELWS", "TEMP", "tipo", "PO4", "DO", "ALG1"
    ),
    environment()
  )
 

  
  pad_to_8 <- function(x) {
    sprintf("%-8s", x)  # Formata com 8 caracteres, alinhado à direita
  }
  
  pad_to_8d <- function(x) {
    sprintf("%8s", x)  # Formata com 8 caracteres, alinhado à direita
  }
  

  
 # Todos os parâmetros chegam aqui na escala real (simulação e otimização).
 # Antes eram arredondados para 2 casas, o que zeraria valores reais pequenos
 # como AHSP = 0,003. Cada valor é formatado no momento da gravação.
 parametros <- round(parametros, 6)

###FAER VERIFICACAO DE ACORDO COM O TIPO
  
  arquivo_controle <- dados_simulacao$arquivo_controle
  if (is.null(arquivo_controle) || !nzchar(arquivo_controle)) {
    arquivo_controle <- file.path(dir, "w2_conR.npt")
  }
  controle <- ler_linhas_seguro(arquivo_controle, warn = FALSE, descricao = "arquivo de controle")
  validar_cartoes_controle(controle, dir, tipo, arquivo_controle)
  dir.create(paste0(dir, "/Resultados_tipo", tipo), showWarnings = FALSE, recursive = TRUE)
  

  
  # === Atualizar ELWS (vem do arquivo de batimetria) ===
  
  arquivo_bth <- localiza_arquivo(controle, "BTH FILE")
  bth_linhas <- ler_linhas_seguro(
    file.path(dir, arquivo_bth),
    warn = FALSE,
    descricao = "arquivo de batimetria"
  )
  bth_linhas2 <- substitui_bloco(bth_linhas, "ELWS", ELWS)
  novo_arquivo_bth<-paste0("bath",ano_simul,"-",julian_day_ini,".prn")
  gravar_linhas_seguro(
    bth_linhas2,
    file.path(dir, novo_arquivo_bth),
    sep = "\n",
    descricao = "arquivo de batimetria preparado"
  )
  
  idx_bath<-grep("BTH FILE", controle)
  if (length(idx_bath) > 0 && (idx_bath + 1) <= length(controle)) {
    linha_bath <- unlist(strsplit(trimws(controle[idx_bath + 1]), "\\s+"))
    linha_bath[3] <- novo_arquivo_bth  
    controle[idx_bath + 1] <- paste(sprintf("%8s", c("WB 1  ",linha_bath[3])), collapse = "")
    
  }
  gravar_linhas_seguro(controle, file.path(diretorio_cequal, "w2_con.npt"), sep = "\n")
  
  
  
  
  
  # === Atualizar TIME CON ===
  idx_time <- grep("^TIME CON", controle)
  if (length(idx_time) > 0 && (idx_time + 1) <= length(controle)) {
    linha_time <- paste(
      "        ",
      sprintf("%8.2f", as.numeric(julian_day_ini)),
      sprintf("%8.2f", as.numeric(julian_day_fim)),
      sprintf("%8.0f", as.numeric(ano_simul)),
      sep = ""
    )
    controle[idx_time + 1] <- linha_time
  }
  

  # == Atualizar TEMP
  
  idx_temp <- grep("^INIT CND", controle)
  if (length(idx_temp) > 0 && (idx_temp + 1) <= length(controle)) {
    linha_temp <- unlist(strsplit(trimws(controle[idx_temp + 1]), "\\s+"))
    linha_temp[3] <- sprintf("%.3f", as.numeric(TEMP))  
    controle[idx_temp + 1] <- paste(sprintf("%8s", c("WB 1  ",linha_temp[3:6])), collapse = "")
  
  }
  
  #ATUALIZAR PO4, DO, ALG1
  ini <- grep("^CST ICON", controle)
  fim <- grep("^CST PRIN", controle)
  trecho <- controle[(ini + 1):(fim - 1)]
  linha_po4 <- grep("^PO4", trecho)
  
  trecho[linha_po4] <- sub(
    "PO4\\s+[-0-9\\.]+",
    paste0("PO4      ", sprintf("%.3f", as.numeric(PO4))),
    trecho[linha_po4]
  )
  
  linha_do <- grep("^DO", trecho)
  trecho[linha_do] <- sub(
    "DO\\s+[-0-9\\.]+",
    paste0("DO      ", sprintf("%.3f", as.numeric(DO))),
    trecho[linha_do]
  )
  
  linha_alg1 <- grep("^ALG1", trecho)
  trecho[linha_alg1] <- sub(
    "ALG1\\s+[-0-9\\.]+",
    paste0("ALG1      ", sprintf("%.3f", as.numeric(ALG1))),
    trecho[linha_alg1]
  )
  
  controle[(ini+1):(fim-1)]<-trecho
  
  
  

  
  
  
  
#  writeLines(controle, file.path(diretorio_cequal,"w2_con.npt"), sep = "\n")
  # === Atualizar ITSR (segmento da série temporal de saída) ===
  # O ITSR fica no cartão TSR SEG. O cartão TRIB SEG (segmento de entrada dos
  # tributários) não deve ser alterado aqui.
  # Somente o primeiro ITSR é substituído; os demais (se NITSR > 1) são mantidos.
  idx_tsr_seg <- grep("^TSR SEG", controle)
  if (length(idx_tsr_seg) > 0 && (idx_tsr_seg[1] + 1) <= length(controle)) {
    linha_tsr <- idx_tsr_seg[1] + 1
    valores_tsr <- strsplit(trimws(controle[linha_tsr]), "\\s+")[[1]]
    valores_tsr <- valores_tsr[nzchar(valores_tsr)]
    if (length(valores_tsr) == 0L) {
      valores_tsr <- sprintf("%d", as.integer(seg))
    } else {
      valores_tsr[1] <- sprintf("%d", as.integer(seg))
    }
    controle[linha_tsr] <- paste0(
      strrep(" ", 8),
      paste(sprintf("%8s", valores_tsr), collapse = "")
    )
  } else {
    warning("Cartão TSR SEG não encontrado; o ITSR não foi atualizado.")
  }



  
  
  if (tipo == 1 || tipo == 2){
    # === Atualizar CCC (ON ou OFF) ===
    idx_ccc <- grep("^CST COMP", controle)
        if (length(idx_ccc) > 0 && (idx_ccc + 1) <= length(controle)) {
      linha_ccc <- unlist(strsplit(trimws(controle[idx_ccc + 1]), "\\s+"))
      linha_ccc[1] <- "OFF"
      linha_ccc<-c(" ",linha_ccc)
      controle[idx_ccc + 1] <- paste(sprintf("%8s", linha_ccc), collapse = "")
    }
   
    
    linha_ABC <- grep("HEAT EXCH", controle)
    
     #p1="WB 1          ET     OFF     OFF      ON     OFF"
      p1="WB 1        TERM     OFF     OFF      ON     OFF"  

    p2=sprintf("%07.2f", parametros[1:3])
    p2=paste(p2[1],p2[2],p2[3])
    p3=sprintf("%07.2f", 10)
    l=paste(p1,p2,p3, sep=" ")
    l

    controle[linha_ABC+1]=l
    
    
    

    
    
    if (tipo == 2){
      
      
      linha_HYDCOEF <- grep("HYD COEF", controle)
      
      elements <- unlist(strsplit(controle[linha_HYDCOEF+1], "\\s+"))
      
      
      p1=sprintf("%-9s", "WB 1")
      
      #p2=sapply(parametros[6:8],pad_to_8d)
      
      p2=sprintf("%07.2f", parametros[6:8])
      p2=paste(p2, collapse=" ")
      
      p3=sapply(elements, pad_to_8d)
      p3=paste(p3[6:10], collapse = "")
      
      controle[linha_HYDCOEF+1] <- paste(c(p1, p2, p3), collapse = "")
      
      
      
      
      linha_EXCOEF <- grep("EX COEF", controle)
      
      elements <- unlist(strsplit(controle[linha_EXCOEF+1], "\\s+"))
      
      
      p1=sprintf("%-9s", "WB 1")
      
      p2=sapply(elements, pad_to_8)
      # EXH2O chega aqui na escala real (m-1). Na otimização ele é buscado
      # multiplicado por 100 e convertido em converter_parametros_otimizacao().
      p2[3]=sprintf("%-8s", round(parametros[9], 4))
      p2[6]=sprintf("%-8s", round(parametros[10], 4))
      
      p2=paste(p2[3:8], collapse = "")
      
      controle[linha_EXCOEF+1] <- paste(c(p1, p2), collapse = "")
      
      
      
    }
    
    
    gravar_linhas_seguro(controle, file.path(diretorio_cequal, "w2_con.npt"), sep = "\n")
    
   
    
    ## Arquivo WSC
    wsc <- ler_linhas_seguro(file.path(dir, "wscR.prn"), descricao = "arquivo WSC")
    # WSC sempre na escala real (o valor recebido é gravado como está).
    # Na otimização, a conversão da escala de busca é feita antes, em
    # converter_parametros_otimizacao(). As linhas de dados (a partir da 4ª)
    # são reescritas campo a campo: colunas 1-8 (JDAY ou brancos) mantidas e
    # cada valor de segmento substituído, em campos de 8 colunas alinhados à
    # esquerda, como no wscR.prn.
    wsc <- substituir_campos_8(
      wsc, seq.int(4L, length(wsc)),
      formatC(sprintf("%.2f", parametros[4]), width = -8)
    )
    gravar_linhas_seguro(wsc, file.path(diretorio_cequal, "wsc.prn"), sep = "\n")
  
  
    
    ##Arquivo Shade
    
    valorshade=as.numeric(parametros[5])
 
    for (j in 1:length(valorshade)){
      valor=sprintf("%.2f", rep(valorshade, nsegmentos))
     # d <- matrix(valor, ncol = 9, byrow = FALSE)   ###eh preciso completar com nulo
      n <- length(valor)
      cols <- 9
      resto <- n %% cols
      if (resto != 0) {
        valor <- c(valor, rep(NA, cols - resto))  # completa
      }
      d <- matrix(valor, ncol = cols, byrow = TRUE)
      
      
      }

    
    cab1=paste0("Shade - Sombreamento") 
    cab2=as.character(" ")
    
    Segment = append(c("Segment"),sprintf("%.0f", seq(from=1, length.out = nsegmentos, by=1)))
    DynSh = append(c("DynSh"),sprintf("%.2f", rep(valorshade, nsegmentos)))
    
    other= matrix(data="",nrow=nsegmentos+1,ncol=28)
    
    other[1,]=c("TTEleLB", "TTEleRB","ClDisLB", "ClDiRB" , 'SRFLB1',  'SRFLB2' , 'SRFRB1' , 'SRFRB2',  'TOPO1' ,  'TOPO2' ,  'TOPO3' ,  'TOPO4' ,  'TOPO5' ,  'TOPO6' ,  'TOPO7' ,  'TOPO8',   'TOPO9'   ,'TOPO10',  'TOPO11',  'TOPO12',  'TOPO13',  'TOPO14',  'TOPO15',  'TOPO16',  'TOPO17',  'TOPO18',  'SRFJD1' , 'SRFJD2')
    
    dado_entrada=cbind(Segment,DynSh,other)
    
    arquivo_shade <- file.path(diretorio_cequal, "shade.prn")
    gravar_com_seguranca(
      arquivo_shade,
      function(destino) {
        write(cab1, destino)
        write(cab2, destino, append = TRUE)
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
      descricao = "arquivo de sombreamento"
      )
   
    
    
  } else if (tipo == 3){
    
    
    
    # === Atualizar CCC (ON ou OFF) ===
    idx_ccc <- grep("^CST COMP", controle)
    if (length(idx_ccc) > 0 && (idx_ccc + 1) <= length(controle)) {
      linha_ccc <- unlist(strsplit(trimws(controle[idx_ccc + 1]), "\\s+"))
      linha_ccc[1] <- "ON"
      linha_ccc<-c(" ",linha_ccc)
      controle[idx_ccc + 1] <- paste(sprintf("%8s", linha_ccc), collapse = "")
    }

    
    ## Modifica parâmetros de algas
    #controle <- readLines(controle_file)
    linha_ALGALRATE <- grep("ALGAL RATE", controle)
    p1 <- "ALG1"
    # Parâmetros na escala real. Na otimização, a conversão das escalas de
    # busca (×10 e ×100) é feita em converter_parametros_otimizacao().
    AG <- sprintf("%04.5f", as.numeric(parametros[1])) #Algal growth, Kag (1/day)
    AR <- sprintf("%04.5f", as.numeric(parametros[2])) #Algal respiration, Kar (1/day)
    AE <- sprintf("%04.5f", as.numeric(parametros[3])) #Algal excretion, Kae (1/day)
    AM <- sprintf("%04.5f", as.numeric(parametros[4])) #Algal mortality, Kam (1/day)
    AS <- sprintf("%04.5f", as.numeric(parametros[5])) #Algal settling, ωa (m/day)
    AHSP <- sprintf("%04.5f", as.numeric(parametros[6])) #Algal half-saturation for phosphorus limited growth (mg/L)
    ASAT <- sprintf("%04.5f", as.numeric(parametros[7])) #Light saturation intensity at maximum photosynthetic rate (W/m2)
    SOD <- sprintf("%04.5f", as.numeric(parametros[8])) # Sediment oxygen demand, SOD [g/(m2 day)]
    # AHSN <- sprintf("%04.5f", as.numeric(parametros[7]))
    # AHSSI <- sprintf("%04.5f", as.numeric(parametros[8]))
    
    # Pegue a linha imediatamente após "ALGAL RATE"
    linha_valores <- controle[linha_ALGALRATE + 1]
    
    # Separe em substrings, remova espaços extras e converta para numérico

    valores <- suppressWarnings(as.numeric(
      strsplit(trimws(linha_valores), "\\s+")[[1]]
    ))

    AHSN=sprintf("%04.5f", as.numeric(valores[8]))
    AHSSI=sprintf("%04.5f", as.numeric(valores[9]))
    
    l <- c(p1, AG, AR, AE, AM, AS, AHSP, AHSN, AHSSI, ASAT)
    l <- c(
      sprintf("%8s", l[1]),
      sprintf("%7s", l[-1])
    )
    
    
  
    controle[linha_ALGALRATE + 1] <- paste0(l, collapse = " ")
    
    # SOD: todas as linhas do cartão S DEMAND até a primeira linha em branco,
    # campo a campo (um valor por segmento, campos de 8 colunas).
    linha_SDEMAND <- grep("S DEMAND", controle)[1]
    fim_SOD <- linha_SDEMAND + 1L
    while (fim_SOD <= length(controle) && nzchar(trimws(controle[fim_SOD]))) {
      fim_SOD <- fim_SOD + 1L
    }
    if (fim_SOD > linha_SDEMAND + 1L) {
      controle <- substituir_campos_8(
        controle, seq.int(linha_SDEMAND + 1L, fim_SOD - 1L),
        sprintf("%8.5f", as.numeric(parametros[8]))
      )
    }
    
    
    
    gravar_linhas_seguro(controle, file.path(diretorio_cequal, "w2_con.npt"), sep = "\n")
  }
  
 #preproc=1
 #
  ## REESCREVE O NOVO ARQUIVO DE CONTROLE
  return(controle)
 
}

  
# -----------------------------------------------------------------------------
# Perfis verticais de temperatura e OD (observado x SPR)
# -----------------------------------------------------------------------------

normalizar_utf8_prf <- function(texto) {
  convertido <- suppressWarnings(iconv(texto, from = "", to = "UTF-8", sub = ""))
  invalidos <- is.na(convertido)
  if (any(invalidos)) {
    convertido[invalidos] <- suppressWarnings(iconv(
      texto[invalidos],
      from = "windows-1252",
      to = "UTF-8",
      sub = ""
    ))
  }
  convertido[is.na(convertido)] <- ""
  convertido
}


normalizar_cabecalho_perfil <- function(x) {
  x <- normalizar_utf8_prf(as.character(x))
  x <- iconv(x, from = "UTF-8", to = "ASCII//TRANSLIT", sub = "")
  x <- tolower(x)
  gsub("[^a-z0-9]+", "_", x)
}


converter_data_hora_perfil <- function(data, hora = NULL, tz = "America/Fortaleza") {
  if (inherits(data, "POSIXt")) return(as.POSIXct(data, tz = tz))

  data_num <- suppressWarnings(as.numeric(data))
  hora_num <- if (is.null(hora)) 0 else suppressWarnings(as.numeric(hora))
  serial <- data_num + ifelse(is.finite(hora_num), hora_num, 0)
  saida <- as.POSIXct(rep(NA_real_, length(data)), origin = "1970-01-01", tz = tz)
  idx_serial <- is.finite(serial)
  saida[idx_serial] <- as.POSIXct(
    (serial[idx_serial] - 25569) * 86400,
    origin = "1970-01-01",
    tz = tz
  )

  idx_texto <- !idx_serial
  if (any(idx_texto)) {
    texto <- trimws(paste(
      as.character(data[idx_texto]),
      if (is.null(hora)) "" else as.character(hora[idx_texto])
    ))
    saida[idx_texto] <- lubridate::parse_date_time(
      texto,
      c("d/m/Y H:M:S", "d/m/Y H:M", "Y-m-d H:M:S", "m/d/Y H:M:S"),
      tz = tz,
      quiet = TRUE
    )
  }
  saida
}


ler_perfis_observados <- function(dir_meas, sim_start, sim_end,
                                  tz = "America/Fortaleza") {
  if (file.exists(dir_meas) && !dir.exists(dir_meas)) {
    arquivos <- dir_meas
  } else if (dir.exists(dir_meas)) {
    arquivos <- list.files(
      dir_meas,
      pattern = "\\.xlsx?$",
      full.names = TRUE,
      ignore.case = TRUE
    )
  } else {
    stop("Fonte de perfis observados não encontrada: ", dir_meas, call. = FALSE)
  }
  if (!length(arquivos)) {
    stop("Nenhum arquivo .xls ou .xlsx foi encontrado em ", dir_meas, call. = FALSE)
  }

  ler_arquivo <- function(arquivo) {
    abas <- readxl::excel_sheets(arquivo)
    aba_banco <- abas[tolower(abas) == "banco_perfis"]
    aba_perfil <- abas[tolower(abas) == "perfil"]
    abas_ler <- if (length(aba_banco)) {
      aba_banco[1]
    } else if (length(aba_perfil)) {
      aba_perfil[1]
    } else {
      abas
    }

    purrr::map_dfr(abas_ler, function(aba) {
      if (tolower(aba) == "banco_perfis") {
        df <- readxl::read_excel(arquivo, sheet = aba)
      } else {
        amostra <- readxl::read_excel(arquivo, sheet = aba, col_names = FALSE, n_max = 15)
        linhas <- apply(amostra, 1, function(x) {
          nomes_linha <- normalizar_cabecalho_perfil(x)
          sum(grepl("data|date|datetime|prof|depth|temp|od|oxygen|oxigen", nomes_linha))
        })
        linha_cabecalho <- which.max(linhas)
        df <- readxl::read_excel(
          arquivo,
          sheet = aba,
          skip = linha_cabecalho - 1L,
          col_names = TRUE
        )
      }

      nomes <- normalizar_cabecalho_perfil(names(df))
      localizar <- function(padrao) {
        achado <- grep(padrao, nomes)[1]
        if (is.na(achado)) NULL else achado
      }

      col_datetime <- localizar("^data_hora$|^data_horario|^datetime$")
      col_data <- localizar("^date|^data$")
      col_hora <- localizar("^time|^hora$")
      col_prof <- localizar("profundidade|^prof_|^prof$|depth")
      col_temp <- localizar("temperatura.*agua|^temp_|^temp$|temp_c")
      col_od <- localizar(
        "^od_mg_l_o2_?$|^od_sonda_?$|^odo_mg_l|oxigenio.*dissolvido|dissolved.*oxygen"
      )

      if (is.null(col_prof) || (is.null(col_temp) && is.null(col_od)) ||
          (is.null(col_datetime) && is.null(col_data))) {
        return(tibble::tibble())
      }

      if (!is.null(col_datetime)) {
        dt <- converter_data_hora_perfil(df[[col_datetime]], tz = tz)
      } else {
        dt <- converter_data_hora_perfil(
          df[[col_data]],
          if (is.null(col_hora)) NULL else df[[col_hora]],
          tz = tz
        )
      }

      tibble::tibble(
        datetime_meas = dt,
        date = as.Date(dt, tz = tz),
        prof_m = suppressWarnings(as.numeric(df[[col_prof]])),
        temp_C = if (is.null(col_temp)) rep(NA_real_, nrow(df)) else
          suppressWarnings(as.numeric(df[[col_temp]])),
        od_mgL = if (is.null(col_od)) rep(NA_real_, nrow(df)) else
          suppressWarnings(as.numeric(df[[col_od]])),
        arquivo_origem = basename(arquivo),
        aba_origem = aba
      )
    })
  }

  purrr::map_dfr(arquivos, ler_arquivo) |>
    dplyr::filter(
      !is.na(date), is.finite(prof_m),
      date >= as.Date(sim_start), date <= as.Date(sim_end)
    ) |>
    dplyr::distinct(date, prof_m, temp_C, od_mgL, .keep_all = TRUE)
}


parear_perfis_temperatura <- function(df_meas, df_prf, segmento) {
  df_prf <- df_prf |> dplyr::filter(Segmento == as.integer(segmento))
  if (!nrow(df_prf)) {
    stop("O segmento ", segmento, " não possui perfis de temperatura no spr.opt.", call. = FALSE)
  }

  sim_por_dia <- split(df_prf, df_prf$Date)
  sim_por_dia <- lapply(sim_por_dia, function(x) x[order(x$depth), , drop = FALSE])

  purrr::pmap_dfr(
    list(df_meas$date, df_meas$datetime_meas, df_meas$prof_m, df_meas$temp_C),
    function(data_medida, data_hora, profundidade, temperatura) {
      perfil <- sim_por_dia[[as.character(data_medida)]]
      if (is.null(perfil) || nrow(perfil) < 2L) return(tibble::tibble())

      tibble::tibble(
        Date = as.Date(data_medida),
        Hora_Medida = data_hora,
        Profundidade_Medida = profundidade,
        Temp_Medida = temperatura,
        Temp_Simulada = stats::approx(
          x = perfil$depth,
          y = perfil$value,
          xout = profundidade,
          rule = 2,
          ties = mean
        )$y
      )
    }
  )
}


parear_perfis_oxigenio <- function(df_meas, df_spr, segmento) {
  df_spr <- df_spr |> dplyr::filter(Segmento == as.integer(segmento))
  if (!nrow(df_spr)) {
    stop("O segmento ", segmento, " não possui perfis de oxigênio dissolvido no arquivo SPR.", call. = FALSE)
  }

  sim_por_dia <- split(df_spr, df_spr$Date)
  sim_por_dia <- lapply(sim_por_dia, function(x) x[order(x$depth), , drop = FALSE])

  purrr::pmap_dfr(
    list(df_meas$date, df_meas$datetime_meas, df_meas$prof_m, df_meas$od_mgL),
    function(data_medida, data_hora, profundidade, od_medido) {
      perfil <- sim_por_dia[[as.character(data_medida)]]
      if (is.null(perfil) || nrow(perfil) < 2L) return(tibble::tibble())

      tibble::tibble(
        Date = as.Date(data_medida),
        Hora_Medida = data_hora,
        Profundidade_Medida = profundidade,
        OD_Medido = od_medido,
        OD_Simulado = stats::approx(
          x = perfil$depth,
          y = perfil$value,
          xout = profundidade,
          rule = 2,
          ties = mean
        )$y
      )
    }
  )
}


ler_spr_temperatura <- function(arquivo_spr, ano_simul, segmento,
                                constituinte = "Temperature") {
  if (!file.exists(arquivo_spr)) {
    stop("Arquivo spr.opt não encontrado: ", arquivo_spr, call. = FALSE)
  }

  cabecalho <- readLines(
    arquivo_spr,
    n = 1L,
    warn = FALSE,
    encoding = "windows-1252"
  )
  cabecalho <- normalizar_utf8_prf(cabecalho)
  if (!length(cabecalho) || !nzchar(trimws(cabecalho))) {
    stop(
      "O arquivo spr.opt existe, mas não contém resultados. Verifique a configuração da saída SPR no w2_con.npt.",
      call. = FALSE
    )
  }

  segmentos <- stringr::str_match_all(
    cabecalho[1],
    stringr::regex("SEG[_ ]*([0-9]+)", ignore_case = TRUE)
  )[[1]]
  segmentos <- if (nrow(segmentos)) as.integer(segmentos[, 2]) else integer()
  posicao_segmento <- match(as.integer(segmento), segmentos)
  if (is.na(posicao_segmento)) {
    stop(
      "O segmento ", segmento, " não foi encontrado no cabeçalho do spr.opt. ",
      "Segmentos disponíveis: ",
      if (length(segmentos)) paste(segmentos, collapse = ", ") else "nenhum",
      ".",
      call. = FALSE
    )
  }

  # O cabeçalho SPR possui um rótulo Elevation adicional; por isso os dados são
  # lidos sem usar o cabeçalho e as posições são calculadas pela ordem dos SEG.
  dados_spr <- suppressWarnings(readr::read_table(
    arquivo_spr,
    skip = 1L,
    col_names = FALSE,
    show_col_types = FALSE,
    progress = FALSE,
    na = c("", "NA")
  ))
  if (!nrow(dados_spr)) {
    stop(
      "O arquivo spr.opt existe, mas não contém resultados. Verifique a configuração da saída SPR no w2_con.npt.",
      call. = FALSE
    )
  }

  coluna_elevacao <- 4L + 2L * (posicao_segmento - 1L)
  coluna_valor <- coluna_elevacao + 1L
  if (ncol(dados_spr) < coluna_valor) {
    stop("Estrutura de colunas inválida no spr.opt.", call. = FALSE)
  }

  resultado <- tibble::tibble(
    Constituinte = as.character(dados_spr[[1]]),
    JDAY = suppressWarnings(as.numeric(dados_spr[[2]])),
    depth = suppressWarnings(as.numeric(dados_spr[[3]])),
    Elevation = suppressWarnings(as.numeric(dados_spr[[coluna_elevacao]])),
    value = suppressWarnings(as.numeric(dados_spr[[coluna_valor]]))
  ) |>
    dplyr::filter(
      tolower(Constituinte) == tolower(constituinte),
      is.finite(JDAY), is.finite(depth), is.finite(value),
      value > -90
    ) |>
    dplyr::mutate(
      Date = as.Date(floor(JDAY) - 1, origin = paste0(as.integer(ano_simul), "-01-01")),
      Segmento = as.integer(segmento)
    ) |>
    dplyr::select(Date, JDAY, Segmento, depth, value, Elevation) |>
    dplyr::arrange(Date, depth)

  if (!nrow(resultado)) {
    stop(
      "O spr.opt não contém linhas válidas de ", constituinte, " para o segmento ",
      segmento,
      ". Verifique a configuração da saída SPR no w2_con.npt.",
      call. = FALSE
    )
  }
  resultado
}


identificar_arquivo_perfis <- function(dir, reserv_sigla) {
  pasta_modelo <- normalizePath(dir, winslash = "/", mustWork = FALSE)
  reserv_sigla <- tolower(trimws(as.character(reserv_sigla)[1]))
  if (!nzchar(reserv_sigla) || is.na(reserv_sigla) ||
      !grepl("^[a-z0-9]+$", reserv_sigla)) {
    stop(
      "Sigla interna do reservatório ausente ou inválida para localizar os perfis. ",
      "Pasta do modelo: '", pasta_modelo, "'.",
      call. = FALSE
    )
  }
  nome_arquivo_perfis <- paste0("Perfis_", reserv_sigla, ".xlsx")

  list(
    pasta_modelo = pasta_modelo,
    nome_arquivo = nome_arquivo_perfis,
    caminho = file.path(pasta_modelo, nome_arquivo_perfis)
  )
}


validar_arquivo_perfis_observados <- function(dir, reserv_sigla) {
  arquivo_perfis <- identificar_arquivo_perfis(dir, reserv_sigla)
  if (!file.exists(arquivo_perfis$caminho)) {
    stop(
      "Arquivo de perfis observados não encontrado. Arquivo esperado: '",
      arquivo_perfis$nome_arquivo,
      "'. Pasta pesquisada: '",
      arquivo_perfis$pasta_modelo,
      "'.",
      call. = FALSE
    )
  }
  arquivo_perfis
}


localizar_arquivo_spr_controle <- function(dir) {
  arquivo_controle <- file.path(dir, "w2_con.npt")
  linhas_controle <- ler_linhas_seguro(
    arquivo_controle,
    warn = FALSE,
    descricao = "arquivo de controle"
  )
  nome_spr <- localiza_arquivo(linhas_controle, "SPR FILE")
  if (length(nome_spr) != 1L || is.na(nome_spr) || !nzchar(nome_spr)) {
    stop(
      "Não foi possível identificar o arquivo SPR na seção 'SPR FILE' de '",
      arquivo_controle,
      "'.",
      call. = FALSE
    )
  }
  file.path(dir, nome_spr)
}


calcular_perfis_temperatura <- function(dir, segmento, reserv_sigla, ano_simul,
                                        tz = "America/Fortaleza") {
  arquivo_spr <- localizar_arquivo_spr_controle(dir)
  df_spr <- ler_spr_temperatura(arquivo_spr, ano_simul, segmento)

  arquivo_perfis <- validar_arquivo_perfis_observados(dir, reserv_sigla)
  pasta_modelo <- arquivo_perfis$pasta_modelo
  nome_arquivo_perfis <- arquivo_perfis$nome_arquivo
  fonte_perfis <- arquivo_perfis$caminho

  medidas <- ler_perfis_observados(
    fonte_perfis,
    min(df_spr$Date), max(df_spr$Date), tz
  )
  pareado <- parear_perfis_temperatura(medidas, df_spr, segmento)
  if (!nrow(pareado)) {
    stop("Não existem datas coincidentes entre o spr.opt e os perfis observados.", call. = FALSE)
  }

  rmse_diario <- pareado |>
    dplyr::mutate(Erro_Quad = (Temp_Medida - Temp_Simulada)^2) |>
    dplyr::group_by(Date) |>
    dplyr::summarise(
      RMSE = sqrt(mean(Erro_Quad, na.rm = TRUE)),
      .groups = "drop"
    )

  fo3 <- sqrt(mean(rmse_diario$RMSE^2, na.rm = TRUE))
  if (!is.finite(fo3)) stop("FO3 do perfil de temperatura é inválido.", call. = FALSE)

  list(FO3 = fo3, df_paired = pareado, rmse_diario = rmse_diario, df_spr = df_spr)
}


calcular_perfis_oxigenio <- function(dir, segmento, reserv_sigla, ano_simul,
                                     tz = "America/Fortaleza") {
  arquivo_spr <- localizar_arquivo_spr_controle(dir)
  df_spr <- ler_spr_temperatura(
    arquivo_spr, ano_simul, segmento,
    constituinte = "Dissolved_oxygen"
  )

  arquivo_perfis <- validar_arquivo_perfis_observados(dir, reserv_sigla)
  medidas <- ler_perfis_observados(
    arquivo_perfis$caminho,
    min(df_spr$Date), max(df_spr$Date), tz
  ) |>
    dplyr::filter(is.finite(od_mgL))
  pareado <- parear_perfis_oxigenio(medidas, df_spr, segmento)
  if (!nrow(pareado)) {
    stop(
      "Não existem datas coincidentes entre o arquivo SPR e os perfis observados de oxigênio dissolvido.",
      call. = FALSE
    )
  }

  rmse_diario <- pareado |>
    dplyr::mutate(Erro_Quad = (OD_Medido - OD_Simulado)^2) |>
    dplyr::group_by(Date) |>
    dplyr::summarise(
      RMSE = sqrt(mean(Erro_Quad, na.rm = TRUE)),
      .groups = "drop"
    )

  fo_perfil <- sqrt(mean(rmse_diario$RMSE^2, na.rm = TRUE))
  if (!is.finite(fo_perfil)) {
    stop("A função objetivo do perfil de oxigênio dissolvido é inválida.", call. = FALSE)
  }

  list(
    FO3 = fo_perfil,
    df_paired = pareado,
    rmse_diario = rmse_diario,
    df_spr = df_spr
  )
}


# Salva os gráficos de perfil em páginas de até `por_pagina` perfis
# (padrão 4 x 4). Uma figura única crescia 4 polegadas a cada 4 campanhas e
# passava do limite de 50 polegadas do ggsave com mais de 48 campanhas.
# Com uma página só, grava <arquivo_base>.png; com mais, _p01, _p02, ...
salvar_perfis_paginados <- function(graficos, arquivo_base, descricao,
                                    por_pagina = 16, ncol = 4) {
  if (!length(graficos)) return(invisible(character(0)))
  paginas <- split(graficos, ceiling(seq_along(graficos) / por_pagina))
  arquivos <- character(length(paginas))
  for (k in seq_along(paginas)) {
    arquivo <- if (length(paginas) == 1L) {
      paste0(arquivo_base, ".png")
    } else {
      sprintf("%s_p%02d.png", arquivo_base, k)
    }
    validar_arquivo_para_gravacao(arquivo, descricao)
    n <- length(paginas[[k]])
    ggplot2::ggsave(
      filename = arquivo,
      plot = patchwork::wrap_plots(paginas[[k]], ncol = ncol),
      width = 16,
      height = max(6, ceiling(n / ncol) * 4),
      units = "in",
      dpi = 300
    )
    arquivos[k] <- arquivo
  }
  invisible(arquivos)
}

plot_perf_temp <- function(df_paired, xlim_temp = NULL, ylim_depth = NULL) {
  if (is.null(xlim_temp)) {
    faixa <- range(c(df_paired$Temp_Medida, df_paired$Temp_Simulada), na.rm = TRUE)
    margem <- max(diff(faixa) * 0.05, 0.5)
    xlim_temp <- faixa + c(-margem, margem)
  }
  if (is.null(ylim_depth)) {
    ylim_depth <- c(max(df_paired$Profundidade_Medida, na.rm = TRUE) * 1.05, 0)
  }

  datas <- sort(unique(as.Date(df_paired$Date)))
  plots <- list()
  for (data_atual in datas) {
    sub <- df_paired |> dplyr::filter(as.Date(Date) == as.Date(data_atual))
    if (nrow(sub) < 2L) next
    rmse_dia <- sqrt(mean((sub$Temp_Medida - sub$Temp_Simulada)^2, na.rm = TRUE))
    df_plot <- dplyr::bind_rows(
      sub |> dplyr::transmute(depth = Profundidade_Medida, temp = Temp_Medida, serie = "Medida"),
      sub |> dplyr::transmute(depth = Profundidade_Medida, temp = Temp_Simulada, serie = "Simulada")
    )
    plots[[as.character(data_atual)]] <- ggplot2::ggplot(
      df_plot,
      ggplot2::aes(x = temp, y = depth, color = serie)
    ) +
      ggplot2::geom_path(linewidth = 0.9) +
      ggplot2::geom_point(
        data = df_plot |> dplyr::filter(serie == "Medida"),
        size = 1.8
      ) +
      ggplot2::scale_x_continuous(limits = xlim_temp) +
      ggplot2::scale_y_reverse(limits = ylim_depth) +
      ggplot2::scale_color_manual(values = c(Medida = "black", Simulada = "red")) +
      ggplot2::labs(
        title = sprintf("%s | RMSE %.2f °C", format(as.Date(data_atual), "%d/%m/%Y"), rmse_dia),
        x = "Temperatura (°C)", y = "Profundidade (m)", color = NULL
      ) +
      ggplot2::theme_minimal(base_size = 10) +
      ggplot2::theme(legend.position = "bottom", plot.title = ggplot2::element_text(size = 9))
  }
  plots
}


plot_perf_od <- function(df_paired, xlim_od = NULL, ylim_depth = NULL) {
  if (is.null(xlim_od)) {
    faixa <- range(c(df_paired$OD_Medido, df_paired$OD_Simulado), na.rm = TRUE)
    margem <- max(diff(faixa) * 0.05, 0.25)
    xlim_od <- faixa + c(-margem, margem)
  }
  if (is.null(ylim_depth)) {
    ylim_depth <- c(max(df_paired$Profundidade_Medida, na.rm = TRUE) * 1.05, 0)
  }

  datas <- sort(unique(as.Date(df_paired$Date)))
  plots <- list()
  for (data_atual in datas) {
    sub <- df_paired |> dplyr::filter(as.Date(Date) == as.Date(data_atual))
    if (nrow(sub) < 2L) next
    rmse_dia <- sqrt(mean((sub$OD_Medido - sub$OD_Simulado)^2, na.rm = TRUE))
    df_plot <- dplyr::bind_rows(
      sub |> dplyr::transmute(depth = Profundidade_Medida, od = OD_Medido, serie = "Medida"),
      sub |> dplyr::transmute(depth = Profundidade_Medida, od = OD_Simulado, serie = "Simulada")
    )
    plots[[as.character(data_atual)]] <- ggplot2::ggplot(
      df_plot,
      ggplot2::aes(x = od, y = depth, color = serie)
    ) +
      ggplot2::geom_path(linewidth = 0.9) +
      ggplot2::geom_point(
        data = df_plot |> dplyr::filter(serie == "Medida"),
        size = 1.8
      ) +
      ggplot2::scale_x_continuous(limits = xlim_od) +
      ggplot2::scale_y_reverse(limits = ylim_depth) +
      ggplot2::scale_color_manual(values = c(Medida = "black", Simulada = "blue")) +
      ggplot2::labs(
        title = sprintf("%s | RMSE %.2f mg/L", format(as.Date(data_atual), "%d/%m/%Y"), rmse_dia),
        x = "Oxigênio dissolvido (mg/L)", y = "Profundidade (m)", color = NULL
      ) +
      ggplot2::theme_minimal(base_size = 10) +
      ggplot2::theme(legend.position = "bottom", plot.title = ggplot2::element_text(size = 9))
  }
  plots
}


# Razão ACHLA (mg de alga / ug de clorofila-a) do ALG1 no cartão ALG STOI
# do arquivo de controle (5º valor após o rótulo ALG1).
ler_achla <- function(controle) {
  idx <- grep("^ALG STOI", controle)
  if (length(idx) == 0L) {
    stop("Cartão ALG STOI não encontrado no arquivo de controle; ",
         "não é possível converter ALG1 em clorofila-a.", call. = FALSE)
  }
  valores <- strsplit(trimws(controle[idx[1] + 1L]), "\\s+")[[1]]
  achla <- suppressWarnings(as.numeric(valores[6]))
  if (!is.finite(achla) || achla <= 0) {
    stop("ACHLA inválido no cartão ALG STOI: '", valores[6], "'.", call. = FALSE)
  }
  achla
}

# Razão ORGP (fração de fósforo na matéria orgânica) do cartão OM STOIC do
# arquivo de controle (1º valor após o rótulo "WB 1"). Usada para converter o
# fósforo orgânico do SWAT (ORGP) em matéria orgânica do W2 (LDOM e LPOM).
ler_orgp <- function(controle) {
  idx <- grep("^OM STOIC", controle)
  if (length(idx) == 0L) {
    stop("Cartão OM STOIC não encontrado no arquivo de controle; ",
         "não é possível converter o fósforo orgânico em matéria orgânica.", call. = FALSE)
  }
  valores <- strsplit(trimws(substring(controle[idx[1] + 1L], 9)), "\\s+")[[1]]
  orgp <- suppressWarnings(as.numeric(valores[1]))
  if (!is.finite(orgp) || orgp <= 0) {
    stop("ORGP inválido no cartão OM STOIC: '", valores[1], "'.", call. = FALSE)
  }
  orgp
}

processar_resultados_cequal <- function(
    simul,
    diretorio_cequal = NULL,
    dados_simulacao = NULL,
    preproc = NULL,
    salvar_figura = 1,
    salvar_resultados = 1,
    simul_aleatoria = 0,
    varsobj = c("Cota", "Tempo"),
    objfun = c("mae"),
    subpasta_resultados = NULL,
    contexto = NULL
) {

  entrada <- preparar_entrada_simulacao(
    contexto = contexto,
    diretorio_cequal = diretorio_cequal,
    dados_simulacao = dados_simulacao
  )
  diretorio_cequal <- entrada$diretorio
  dir <- diretorio_cequal
  dados_simulacao <- entrada$dados
  carregar_campos_simulacao(
    dados_simulacao,
    c(
      "julian_day_ini", "julian_day_fim", "ano_simul", "nsegmentos",
      "seg", "preproc", "ctmax", "ctver", "ctmin", "res", "cota_obs",
      "temp_obs", "evap_obs", "fosfato_obs", "nitrito_obs", "chla_obs",
      "do_obs", "tipo"
    ),
    environment()
  )
  reserv_sigla_perfil <- if (!is.null(contexto)) {
    contexto$configuracao$reservatorio
  } else {
    res
  }
  diretorio_resultados <- file.path(dir, paste0("resultados_tipo", tipo))
  if (!is.null(subpasta_resultados) && nzchar(subpasta_resultados)) {
    diretorio_resultados <- file.path(
      diretorio_resultados,
      subpasta_resultados
    )
  }
  dir.create(diretorio_resultados, recursive = TRUE, showWarnings = FALSE)
  
 




  arquivo=paste0(dir,"/tsr_1_SEG",seg,".OPT")
  arquivo_c=paste0(dir,"/w2_con.npt")
  arquivo_f=paste0(dir,"/FLOWBAL.OPT")
  arquivo_s=paste0(dir,"/shade.prn")
  arquivo_w=paste0(dir,"/wsc.prn")
  linhas <- ler_linhas_seguro(arquivo_c, warn = FALSE, descricao = "arquivo de controle")
  arquivo_bath=localiza_arquivo(linhas, "BTH FILE")
  arquivo_b= file.path(dir, arquivo_bath)
  arquivo_spr=localizar_arquivo_spr_controle(dir)

  
  
  
  txt <- ler_linhas_seguro(arquivo, descricao = "resultado TSR")
  txt <- str_replace_all(
  txt,
    "([0-9]E[-+][0-9]+)-",
    "\\1 -"
  )
  
  dados <- read_table(
    I(txt),
    skip = 11,
    show_col_types = FALSE
  )
 

  dados_flux <- suppressWarnings(
    ler_tabela_segura(
      arquivo_f,
      readr::read_csv,
      show_col_types = FALSE,
      descricao = "balanço de fluxo"
    )
  )
  
  
  if (is.null(dados_flux) || nrow(dados_flux) == 0L) {
    stop("O arquivo FLOWBAL.OPT está vazio; a simulação não produziu resultados.",
         call. = FALSE)
  }
  if (nrow(dados) == 0L || !("JDAY" %in% names(dados))) {
    stop("O arquivo TSR está vazio ou sem a coluna JDAY.", call. = FALSE)
  }

  if (dim(dados_flux)[1] != 0){

  # ------------------------------------------------------------------
  # Alinhamento modelo x observado pelo JDAY
  # ------------------------------------------------------------------
  # Cada série do modelo é associada ao dia (JDAY inteiro) da planilha
  # observada. Antes a comparação era feita pela posição das linhas.
  jday_obs <- dados_simulacao$jday_obs
  if (is.null(jday_obs) || length(jday_obs) != length(cota_obs)) {
    jday_obs <- seq(floor(julian_day_ini), length.out = length(cota_obs))
  }
  jday_obs <- as.numeric(jday_obs)

  jday_mod <- as.numeric(dados$JDAY)
  frac_ini <- julian_day_ini %% 1
  distancia_fracao <- function(jday, fracao) {
    d <- abs((jday - fracao) %% 1)
    pmin(d, 1 - d)
  }
  tolerancia <- 0.02  # aceita, p. ex., o primeiro registro em 1.004

  # Saídas no mesmo horário do início da simulação (ex.: x.000) -> cota,
  # fósforo, OD e clorofila. Saídas meio dia depois (ex.: x.500) ->
  # temperatura, como no código original.
  linhas_dia  <- distancia_fracao(jday_mod, frac_ini) <= tolerancia
  linhas_meio <- distancia_fracao(jday_mod, frac_ini + 0.5) <= tolerancia
  dia_mod  <- round(jday_mod - frac_ini)
  dia_meio <- round(jday_mod - frac_ini - 0.5)

  get_col <- function(df, col, default = NA_real_) {
    if (col %in% names(df)) as.numeric(df[[col]]) else rep(default, nrow(df))
  }

  alinhar_modelo <- function(col, linhas, dias) {
    valores <- get_col(dados, col)[linhas]
    dias <- dias[linhas]
    valores[match(jday_obs, dias)]
  }

  cota_model    <- alinhar_modelo("ELWS", linhas_dia, dia_mod)
  if (any(linhas_meio)) {
    temp_model  <- alinhar_modelo("T2", linhas_meio, dia_meio)
  } else {
    # TSR com frequência diária: não há registro de meio-dia
    temp_model  <- alinhar_modelo("T2", linhas_dia, dia_mod)
  }
  nitrito_model <- alinhar_modelo("NO3",  linhas_dia, dia_mod)
  # Clorofila-a (ug/L). Se o derivado CHLA não estiver na TSR, converte a
  # biomassa algal ALG1 (mg/L) pela razão ACHLA do cartão ALG STOI
  # (mg de alga / ug de clorofila-a): CHLA = ALG1 / ACHLA.
  if ("CHLA" %in% names(dados)) {
    chla_model  <- alinhar_modelo("CHLA", linhas_dia, dia_mod)
  } else if ("ALG1" %in% names(dados)) {
    chla_model  <- alinhar_modelo("ALG1", linhas_dia, dia_mod) /
      ler_achla(linhas)
  } else {
    chla_model  <- rep(NA_real_, length(jday_obs))  # tipos 1 e 2 (CCC OFF)
  }
  do_model      <- alinhar_modelo("DO",   linhas_dia, dia_mod)
  fosfato_model <- alinhar_modelo("PO4",  linhas_dia, dia_mod) #/1000

  # Evaporação diária a partir do volume evaporado acumulado (volev, m3,
  # negativo). Evaporação do dia d = volev(início do dia d) - volev(início
  # do dia d+1). Antes havia uma defasagem de um dia nessa conta.
  jday_flux <- round(as.numeric(dados_flux[[1]]))
  volev <- as.numeric(dados_flux$volev)
  evap_model <- (
    volev[match(jday_obs, jday_flux)] -
      volev[match(jday_obs + 1, jday_flux)]
  ) / 10^6
  

  
  # ==========================
  # Funções de Métricas Padronizadas
  # ==========================
  
  # 1) Root Mean Square Error
  rmse <- function(sim, obs) {
    ok <- suppressWarnings(is.finite(sim) & is.finite(obs) & (sim >= 0) & (obs >= 0))
    if (!any(ok)) return(NA_real_)
    sqrt(mean((sim[ok] - obs[ok])^2))
  }
  
  # 2) Mean Absolute Error
  mae <- function(sim, obs) {
    ok <- suppressWarnings(is.finite(sim) & is.finite(obs) & (sim >= 0) & (obs >= 0))
    if (!any(ok)) return(NA_real_)
    mean(abs(sim[ok] - obs[ok]))
  }
  
  # 3) Bias (Erro médio)
  bias <- function(sim, obs) {
    ok <- suppressWarnings(is.finite(sim) & is.finite(obs) & (sim >= 0) & (obs >= 0))
    if (!any(ok)) return(NA_real_)
    mean(sim[ok] - obs[ok])
  }
  
  # 4) Nash–Sutcliffe Efficiency
  nse <- function(obs, sim) {
    ok <- suppressWarnings(is.finite(sim) & is.finite(obs) & (sim >= 0) & (obs >= 0))
    if (!any(ok)) return(NA_real_)
    denominador <- sum((obs[ok] - mean(obs[ok]))^2)
    if (!is.finite(denominador) || denominador == 0) return(NA_real_)
    1 - sum((sim[ok] - obs[ok])^2) / denominador
  }

  # 5) Kling-Gupta Efficiency
  kge <- function(obs, sim) {
    ok <- suppressWarnings(is.finite(sim) & is.finite(obs) & (sim >= 0) & (obs >= 0))
    if (sum(ok) < 2L) return(NA_real_)
    obs_ok <- obs[ok]
    sim_ok <- sim[ok]
    media_obs <- mean(obs_ok)
    sd_obs <- stats::sd(obs_ok)
    if (!is.finite(media_obs) || media_obs == 0 || !is.finite(sd_obs) || sd_obs == 0) {
      return(NA_real_)
    }
    r <- suppressWarnings(stats::cor(sim_ok, obs_ok))
    alpha <- stats::sd(sim_ok) / sd_obs
    beta <- mean(sim_ok) / media_obs
    if (!all(is.finite(c(r, alpha, beta)))) return(NA_real_)
    1 - sqrt((r - 1)^2 + (alpha - 1)^2 + (beta - 1)^2)
  }
  
  # 6) Skill (comparação com baseline, p. ex. persistência ou interpolação)
  skill_vs <- function(sim, obs, base_pred) {
    ok <- suppressWarnings(is.finite(sim) & is.finite(obs) & is.finite(base_pred) &
      (sim >= 0) & (obs >= 0) & (base_pred >= 0))
    if (!any(ok)) return(NA_real_)
    mse_model <- mean((sim[ok] - obs[ok])^2)
    mse_base  <- mean((base_pred[ok] - obs[ok])^2)
    if (!is.finite(mse_base) || mse_base == 0) return(NA_real_)
    1 - mse_model / mse_base
  }
  
  make_persist <- function(obs) {
    if (length(obs) == 0 || all(!is.finite(obs))) return(rep(NA_real_, length(obs)))
    v0 <- obs[which(is.finite(obs) & obs >= 0)[1]]  # primeiro valor válido
    rep(v0, length(obs))
  }
  
  # Cria baseline para cada variável
  cota_obs_start      <- make_persist(cota_obs)
  temp_obs_start      <- make_persist(temp_obs)
  fosfato_obs_start   <- make_persist(fosfato_obs)
  do_obs_start        <- make_persist(do_obs)
  chla_obs_start      <- make_persist(chla_obs)
  evap_obs_start      <- make_persist(evap_obs)
  

  ###fim 5)
  
  # ==========================================
  # Cálculo de métricas por variável (ordem definida)
  # ==========================================

  metricas <- tibble(
    variavel = c("Data Ini","Data fim","Cota", "Temperatura", "Evaporação", "Fosfato", "Oxigênio Dissolvido", "Clorofila-a"),
    
    RMSE = c(
      julian_day_ini,
      julian_day_fim,
      rmse(cota_model, cota_obs),
      rmse(temp_model, temp_obs),
      rmse(evap_model, evap_obs),
      rmse(fosfato_model, fosfato_obs),
      rmse(do_model, do_obs),
      rmse(chla_model, chla_obs)
    ),
    
    MAE = c(
      julian_day_ini,
      julian_day_fim,
      mae(cota_model, cota_obs),
      mae(temp_model, temp_obs),
      mae(evap_model, evap_obs),
      mae(fosfato_model, fosfato_obs),
      mae(do_model, do_obs),
      mae(chla_model, chla_obs)
    ),
    
    Bias = c(
      julian_day_ini,
      julian_day_fim,
      bias(cota_model, cota_obs),
      bias(temp_model, temp_obs),
      bias(evap_model, evap_obs),
      bias(fosfato_model, fosfato_obs),
      bias(do_model, do_obs),
      bias(chla_model, chla_obs)
    ),
    
    NSE = c(
      julian_day_ini,
      julian_day_fim,
      nse(cota_obs, cota_model),
      nse(temp_obs, temp_model),
      nse(evap_obs, evap_model),
      nse(fosfato_obs, fosfato_model),
      nse(do_obs, do_model),
      nse(chla_obs, chla_model)
    ),

    KGE = c(
      julian_day_ini,
      julian_day_fim,
      kge(cota_obs, cota_model),
      kge(temp_obs, temp_model),
      kge(evap_obs, evap_model),
      kge(fosfato_obs, fosfato_model),
      kge(do_obs, do_model),
      kge(chla_obs, chla_model)
    ),
    
    Skill_Persistencia = c(
      julian_day_ini,
      julian_day_fim,
      skill_vs(cota_model, cota_obs, base_pred = cota_obs_start),
      skill_vs(temp_model, temp_obs, temp_obs_start),
      skill_vs(evap_model, evap_obs, evap_obs_start),
      skill_vs(fosfato_model, fosfato_obs, fosfato_obs_start),
      skill_vs(do_model, do_obs, do_obs_start),
      skill_vs(chla_model, chla_obs, chla_obs_start)
    )
  )

  # Os perfis são necessários para as respectivas simulações e objetivos.
  # A ausência de um perfil válido interrompe a otimização, mas não impede que os
  # demais gráficos da simulação sejam produzidos.
  perfil_temperatura_solicitado <-
    (identical(as.integer(tipo), 2L) && identical(as.integer(salvar_figura), 1L)) ||
    "TEMPPERFIL" %in% varsobj
  perfil_temperatura <- NULL
  if (perfil_temperatura_solicitado) {
    perfil_temperatura <- tryCatch(
      calcular_perfis_temperatura(dir, seg, reserv_sigla_perfil, ano_simul),
      error = function(e) {
        if ("TEMPPERFIL" %in% varsobj) {
          stop(conditionMessage(e), call. = FALSE)
        }
        if (!is.null(shiny::getDefaultReactiveDomain())) {
          shiny::showNotification(
            conditionMessage(e),
            type = "warning",
            duration = 10
          )
        }
        warning(
          "Não foi possível calcular/plotar o perfil de temperatura: ",
          conditionMessage(e),
          call. = FALSE
        )
        NULL
      }
    )
  }

  perfil_oxigenio_solicitado <-
    (identical(as.integer(tipo), 3L) && identical(as.integer(salvar_figura), 1L)) ||
    "DOPERFIL" %in% varsobj
  perfil_oxigenio <- NULL
  if (perfil_oxigenio_solicitado) {
    perfil_oxigenio <- tryCatch(
      calcular_perfis_oxigenio(dir, seg, reserv_sigla_perfil, ano_simul),
      error = function(e) {
        if ("DOPERFIL" %in% varsobj) {
          stop(conditionMessage(e), call. = FALSE)
        }
        if (!is.null(shiny::getDefaultReactiveDomain())) {
          shiny::showNotification(
            conditionMessage(e),
            type = "warning",
            duration = 10
          )
        }
        warning(
          "Não foi possível calcular/plotar o perfil de oxigênio dissolvido: ",
          conditionMessage(e),
          call. = FALSE
        )
        NULL
      }
    )
  }

  if (!is.null(perfil_temperatura)) {
    perfil_obs <- perfil_temperatura$df_paired$Temp_Medida
    perfil_sim <- perfil_temperatura$df_paired$Temp_Simulada
    metricas <- dplyr::bind_rows(
      metricas,
      tibble::tibble(
        variavel = "Temperatura Perfil",
        RMSE = perfil_temperatura$FO3,
        MAE = mae(perfil_sim, perfil_obs),
        Bias = bias(perfil_sim, perfil_obs),
        NSE = nse(perfil_obs, perfil_sim),
        KGE = kge(perfil_obs, perfil_sim),
        Skill_Persistencia = skill_vs(
          perfil_sim,
          perfil_obs,
          make_persist(perfil_obs)
        )
      )
    )
  }

  if (!is.null(perfil_oxigenio)) {
    perfil_obs <- perfil_oxigenio$df_paired$OD_Medido
    perfil_sim <- perfil_oxigenio$df_paired$OD_Simulado
    metricas <- dplyr::bind_rows(
      metricas,
      tibble::tibble(
        variavel = "Oxigênio Dissolvido Perfil",
        RMSE = perfil_oxigenio$FO3,
        MAE = mae(perfil_sim, perfil_obs),
        Bias = bias(perfil_sim, perfil_obs),
        NSE = nse(perfil_obs, perfil_sim),
        KGE = kge(perfil_obs, perfil_sim),
        Skill_Persistencia = skill_vs(
          perfil_sim,
          perfil_obs,
          make_persist(perfil_obs)
        )
      )
    )
  }
  


  
  if (simul_aleatoria==1){
    
    n <- 10
    chars <- c(LETTERS, letters, 0:9)
    simul <- paste0(sample(chars, n, replace = TRUE), collapse = "")
  } else {
    simul=simul
  }
  
  # write.table(erro_2, paste0(dir,"/resultados_tipo",tipo,"/simul_erro_",simul,".txt"))
  

  if (salvar_resultados==1){

    copiar_resultado <- function(origem, destino, descricao) {
      if (!file.exists(origem)) {
        shiny::showNotification(
          paste("Arquivo não encontrado:", descricao, "-", origem),
          type = "warning",
          duration = 8
        )
        return(FALSE)
      }

      copiado <- tryCatch(
        copiar_arquivo_seguro(origem, destino),
        error = function(e) {
          shiny::showNotification(
            conditionMessage(e),
            type = "error",
            duration = 8
          )
          FALSE
        }
      )

      if (!isTRUE(copiado)) {
        shiny::showNotification(
          paste("Não foi possível copiar:", descricao, "-", origem),
          type = "error",
          duration = 8
        )
      }

      isTRUE(copiado)
    }

    copiar_resultado(
      file.path(dir, "w2_con.npt"),
      file.path(diretorio_resultados, paste0("w2_con_simul_", simul, ".npt")),
      "arquivo de controle"
    )
    copiar_resultado(
      arquivo_b,
      file.path(diretorio_resultados, arquivo_bath),
      "arquivo de batimetria"
    )
    copiar_resultado(
      file.path(dir, "shade.prn"),
      file.path(diretorio_resultados, paste0("shade_simul_", simul, ".prn")),
      "arquivo de sombreamento"
    )
    copiar_resultado(
      file.path(dir, "FLOWBAL.OPT"),
      file.path(diretorio_resultados, paste0("FLOWBAL_simul_", simul, ".OPT")),
      "balanço de fluxo"
    )
    copiar_resultado(
      file.path(dir, paste0("tsr_1_SEG", seg, ".OPT")),
      file.path(
        diretorio_resultados,
        paste0("tsr_1_SEG_simul_", simul, ".OPT")
      ),
      "resultado temporal do segmento"
    )
    copiar_resultado(
      file.path(dir, "wsc.prn"),
      file.path(diretorio_resultados, paste0("wsc_simul_", simul, ".prn")),
      "arquivo wsc"
    )
    copiar_resultado(
      arquivo_spr,
      file.path(diretorio_resultados, paste0("spr_simul_", simul, ".opt")),
      "arquivo de perfis SPR"
    )
   
  }


  if (salvar_figura == 1){
    
 
          tam=(julian_day_fim-julian_day_ini+1)
        
          # Datas dos gráficos a partir do JDAY observado (mesmo eixo das
          # séries alinhadas do modelo).
          Data <- as.Date(jday_obs - 1, origin = paste0(ano_simul, "-01-01"))
           n <- length(Data)
           idx <- seq(1, n, by = 30) 
           col_metrica <- switch(objfun,
                                 "mae"   = "MAE",
                                 "rmse"  = "RMSE",
                                 "nse"   = "NSE",
                                 "kge"   = "KGE",
                                 "bias"  = "Bias",
                                 "skill" = "Skill_Persistencia")
           
           get_metrica <- function(nome_variavel) {
             metricas[metricas$variavel == nome_variavel, col_metrica, drop = TRUE]
           }
           
          

    if (tipo == 1 || tipo == 2){
     

           
      arquivo_figura_hd <- file.path(
        diretorio_resultados,
        paste0("simul_hd_", simul, ".png")
      )
      validar_arquivo_para_gravacao(arquivo_figura_hd, "figura da simulação")
      png(filename = arquivo_figura_hd,
          width = 1200, height = 1600, res = 150)
      
      # Layout: 3 linhas, 1 coluna
      # Ajuste de margens e espaçamento vertical entre gráficos
      par(mfrow = c(3, 1),
          mar = c(5,7,3.5,2),  # margens internas
          oma = c(1,2,1,1),    # margens externas
          mgp = c(2.5, 0.8, 0),
          las = 1,
          xaxs = "i", yaxs = "i")
      
      plot_safe(Data, cota_obs, cota_model,
                main = "Evolução da Cota de acumulação do Reservatório",
                ylab = "Cota (m)",
                valor_metrica  = get_metrica("Cota"),
                nome_metrica  = col_metrica,
                base_cex = 1.2)
      
      plot_safe(Data, temp_obs, temp_model,
                main = "Temperatura da Água do Reservatório",
                ylab = "ºC",
                valor_metrica  = get_metrica("Temperatura"),
                nome_metrica  = col_metrica,
                base_cex = 1.2,
                force_nonneg = TRUE)
      
      plot_safe(Data, evap_obs, evap_model,
                main = "Evaporação do Reservatório",
                ylab = expression("Evaporação (hm"^3*")"),
                valor_metrica  = get_metrica("Evaporação"),
                nome_metrica  = col_metrica,
                base_cex = 1.2)

      dev.off()

      if (identical(as.integer(tipo), 2L) && !is.null(perfil_temperatura)) {
        graficos_perfil <- plot_perf_temp(perfil_temperatura$df_paired)
        salvar_perfis_paginados(
          graficos_perfil,
          arquivo_base = file.path(
            diretorio_resultados,
            paste0("perfis_temperatura_", simul)
          ),
          descricao = "figura dos perfis de temperatura"
        )
      }
      
      
  }
           
           
   else if (tipo == 3){
     
     
     
     arquivo_figura_p <- file.path(
       diretorio_resultados,
       paste0("simul_P_", simul, ".png")
     )
     validar_arquivo_para_gravacao(arquivo_figura_p, "figura da simulação")
     png(filename = arquivo_figura_p,
         width = 1500, height = 2000, res = 150)
     
     # Layout: 3 linhas, 1 coluna
     # Ajuste de margens e espaçamento vertical entre gráficos
     par(mfrow = c(6, 1),
         mar = c(5,7,3.5,2),  # margens internas
         oma = c(1,2,1,1),    # margens externas
         mgp = c(2.5, 0.8, 0),
         las = 1,
         xaxs = "i", yaxs = "i")
     
     plot_safe(Data, cota_obs, cota_model,
               main = "Evolução da Cota de acumulação do Reservatório",
               ylab = "Cota (m)",
               valor_metrica  = get_metrica("Cota"),
               nome_metrica  = col_metrica,
               base_cex = 1.2)
     
     plot_safe(Data, temp_obs, temp_model,
               main = "Temperatura da Água do Reservatório",
               ylab = "ºC",
               valor_metrica  = get_metrica("Temperatura"),
               nome_metrica  = col_metrica,
               base_cex = 1.2,
               force_nonneg = TRUE)
     
     plot_safe(Data, evap_obs, evap_model,
               main = "Evaporação do Reservatório",
               ylab = expression("Evaporação (hm"^3*")"),
               valor_metrica = get_metrica("Evaporação"),
               nome_metrica  = col_metrica,
               base_cex = 1.2)
     
     plot_safe(Data, fosfato_obs, fosfato_model,
               main = "Fosfato",
               ylab = expression("Fosfato (mg/L)"),
               valor_metrica  = get_metrica("Fosfato"),
               nome_metrica  = col_metrica,
               base_cex = 1.2)
     
     plot_safe(Data, do_obs, do_model,
               main = "Oxigênio Dissolvido",
               ylab = expression("Oxigênio Dissolvido (mg/L)"),
               valor_metrica  = get_metrica("Oxigênio Dissolvido"),
               nome_metrica  = col_metrica,
               base_cex = 1.2)
     
     plot_safe(Data, chla_obs, chla_model,
               main = "Clorofila-a",
               ylab = expression("Clorofila-a (" * mu * "g/L)"),
               valor_metrica  = get_metrica("Clorofila-a"),
               nome_metrica  = col_metrica,
               base_cex = 1.2)
     
     dev.off()

     if (!is.null(perfil_oxigenio)) {
       graficos_perfil <- plot_perf_od(perfil_oxigenio$df_paired)
       salvar_perfis_paginados(
         graficos_perfil,
         arquivo_base = file.path(
           diretorio_resultados,
           paste0("perfis_oxigenio_dissolvido_", simul)
         ),
         descricao = "figura dos perfis de oxigênio dissolvido"
       )
     }
     
     
   }
     
     
     
     
     
  }
  }

  return(list(
    metricas = metricas,
    perfil_temperatura = perfil_temperatura,
    perfil_oxigenio = perfil_oxigenio
  ))
  
}





# Compatibilidade com scripts externos que ainda utilizam os nomes antigos.
Simula_Quali <- preparar_arquivos_cequal
Simula_Quali2 <- processar_resultados_cequal

# Escalas: a tela, os arquivos de parâmetros da Simulação e os arquivos de
# resultado usam SEMPRE a escala real. Internamente, o otimizador (mopsocd)
# busca alguns parâmetros multiplicados pelos fatores abaixo; os limites reais
# da tabela são multiplicados antes da otimização e cada solução é dividida de
# volta antes de gravar o arquivo de controle.
#   Tipos 1 e 2: WSC ×10
#   Tipo 2:      EXH2O ×100
#   Tipo 3:      AG, AR, AE, AM, AS e SOD ×10; AHSP ×100
fatores_escala_otimizacao <- function(tipo) {
  switch(
    as.character(tipo),
    "1" = c(AFW = 1, BFW = 1, CFW = 1, WSC = 10, SHADE = 1),
    "2" = c(AFW = 1, BFW = 1, CFW = 1, WSC = 10, SHADE = 1,
            AX = 1, DX = 1, CBHE = 1, EXH2O = 100, BETA = 1),
    "3" = c(AG = 10, AR = 10, AE = 10, AM = 10, AS = 10,
            AHSP = 100, ASAT = 1, SOD = 10),
    stop("Tipo de simulação inválido: ", tipo, call. = FALSE)
  )
}

# Escala real -> escala de busca (usada só nos limites passados ao mopsocd)
para_escala_busca <- function(x, tipo) {
  as.numeric(x) * unname(fatores_escala_otimizacao(tipo))
}

# Escala de busca -> escala real (cada solução avaliada e os resultados salvos)
converter_parametros_otimizacao <- function(x, tipo) {
  fatores <- unname(fatores_escala_otimizacao(tipo))
  x <- as.numeric(x)
  if (length(x) != length(fatores)) {
    stop(
      "Número de parâmetros (", length(x), ") incompatível com o tipo ",
      tipo, " (", length(fatores), ").",
      call. = FALSE
    )
  }
  x / fatores
}

# Parâmetros fixos na otimização ------------------------------------------
# A tabela de limites da tela tem a caixa "otimizar" (marcada por padrão) e a
# coluna "fixo" (escala real). Marcado = o parâmetro é otimizado entre lower e
# upper; desmarcado = fica fixo no valor da coluna "fixo", preenchida com o
# valor atual do .npt/arquivos-modelo (ler_parametros_modelo) e editável.
# O mopsocd recebe só os parâmetros livres; antes de cada
# avaliação o vetor completo é remontado (fixos + solução), na ordem de
# gerar_limites(), para que Otmiza_Quali e preparar_arquivos_cequal não mudem.

# Garante as colunas "otimizar" (TRUE = entra na otimização; padrão) e
# "fixo" (valor usado quando otimizar = FALSE; vem do .npt selecionado e pode
# ser editado) na tabela de limites.
adicionar_coluna_fixo <- function(tabela) {
  if (!"otimizar" %in% names(tabela)) tabela$otimizar <- TRUE
  tabela$otimizar <- !is.na(tabela$otimizar) & as.logical(tabela$otimizar)
  if (!"fixo" %in% names(tabela)) tabela$fixo <- NA_real_
  tabela$fixo <- suppressWarnings(as.numeric(tabela$fixo))
  tabela
}

# Valores atuais dos parâmetros nos arquivos-modelo (escala real), na ordem
# de gerar_limites(tipo); NA quando não encontrado. Usados como "valor fixo"
# dos parâmetros desmarcados na tabela de otimização.
#   AFW, BFW, CFW: cartão HEAT EXCH do .npt (campos 7-9, 8 colunas)
#   AX, DX, CBHE:  HYD COEF;  EXH2O, BETA: EX COEF
#   WSC:   wscR.prn (modelo do wsc.prn), 1º segmento da 1ª data
#   SHADE: shade.prn da pasta (DynSh do 1º segmento; é o gravado na última
#          execução dos tipos 1/2, pois não há modelo de sombreamento)
#   AG, AR, AE, AM, AS, AHSP, ASAT: ALGAL RATE (ALG1);  SOD: S DEMAND (1º segm.)
ler_parametros_modelo <- function(arquivo_controle, tipo) {
  nomes <- gerar_limites(tipo)$parametro
  valores <- stats::setNames(rep(NA_real_, length(nomes)), nomes)
  if (is.null(arquivo_controle) || !length(arquivo_controle) ||
      !nzchar(arquivo_controle) || !file.exists(arquivo_controle)) {
    return(valores)
  }
  dir <- dirname(arquivo_controle)
  num <- function(x) suppressWarnings(as.numeric(x))
  linha_apos <- function(linhas, cartao) {
    i <- grep(paste0("^", cartao), linhas)[1]
    if (is.na(i) || i + 1L > length(linhas)) "" else linhas[i + 1L]
  }
  tokens <- function(linha) strsplit(trimws(linha), "\\s+")[[1]]
  campo_8 <- function(linha, k) num(trimws(substr(linha, 8L * (k - 1L) + 1L, 8L * k)))
  controle <- tryCatch(readLines(arquivo_controle, warn = FALSE), error = function(e) character())
  if (!length(controle)) return(valores)
  definir <- function(nome, valor) {
    if (nome %in% names(valores) && length(valor) == 1L && is.finite(valor)) {
      valores[[nome]] <<- valor
    }
  }

  if (as.character(tipo) %in% c("1", "2")) {
    heat <- linha_apos(controle, "HEAT EXCH")
    definir("AFW", campo_8(heat, 7)); definir("BFW", campo_8(heat, 8)); definir("CFW", campo_8(heat, 9))
    arq_wsc <- file.path(dir, "wscR.prn")
    if (file.exists(arq_wsc)) {
      wsc <- readLines(arq_wsc, warn = FALSE)
      if (length(wsc) >= 4L) definir("WSC", campo_8(wsc[4], 2))
    }
    arq_shade <- file.path(dir, "shade.prn")
    if (file.exists(arq_shade)) {
      sh <- readLines(arq_shade, warn = FALSE)
      dados <- sh[grepl("^\\s*[0-9]+\\s+[0-9.]+", sh)]
      if (length(dados)) definir("SHADE", num(tokens(dados[1])[2]))
    }
    hyd <- tokens(linha_apos(controle, "HYD COEF"))
    definir("AX", num(hyd[3])); definir("DX", num(hyd[4])); definir("CBHE", num(hyd[5]))
    exc <- tokens(linha_apos(controle, "EX COEF"))
    definir("EXH2O", num(exc[3])); definir("BETA", num(exc[6]))
  } else if (as.character(tipo) == "3") {
    alg <- tokens(linha_apos(controle, "ALGAL RATE"))
    for (k in seq_along(c("AG", "AR", "AE", "AM", "AS", "AHSP"))) {
      definir(c("AG", "AR", "AE", "AM", "AS", "AHSP")[k], num(alg[k + 1L]))
    }
    definir("ASAT", num(alg[10]))
    definir("SOD", campo_8(linha_apos(controle, "S DEMAND"), 2))
  }
  valores
}

# Prepara a otimização a partir da tabela (escala real). Devolve os índices
# livres, os limites dos livres e o vetor-base completo na escala de busca
# (fixos com o valor escolhido; livres com o limite inferior, só como
# preenchimento, pois são substituídos pela solução do otimizador).
preparar_parametros_otimizacao <- function(tabela, tipo) {
  tabela <- adicionar_coluna_fixo(tabela)
  livres <- which(tabela$otimizar)
  base_real <- ifelse(tabela$otimizar, tabela$lower, tabela$fixo)
  lower_busca <- para_escala_busca(tabela$lower, tipo)
  upper_busca <- para_escala_busca(tabela$upper, tipo)
  list(
    livres = livres,
    nomes = as.character(tabela$parametro),
    nomes_livres = as.character(tabela$parametro[livres]),
    fixos = stats::setNames(tabela$fixo[!tabela$otimizar],
                            tabela$parametro[!tabela$otimizar]),
    base_busca = para_escala_busca(base_real, tipo),
    lower = lower_busca[livres],
    upper = upper_busca[livres]
  )
}

# Solução do otimizador (só livres, escala de busca) -> vetor completo
# (escala de busca), na ordem da tabela.
montar_parametros_completos <- function(x_livres, plano) {
  x_livres <- as.numeric(x_livres)
  if (length(x_livres) != length(plano$livres)) {
    stop(
      "A solução tem ", length(x_livres), " valores, mas há ",
      length(plano$livres), " parâmetros livres.",
      call. = FALSE
    )
  }
  completo <- plano$base_busca
  completo[plano$livres] <- x_livres
  completo
}

# Matriz de soluções do mopsocd (só livres) -> matriz completa na escala
# real, com uma linha por solução e uma coluna por parâmetro da tabela.
expandir_solucoes_otimizacao <- function(paramvalues, plano, tipo) {
  n_livres <- length(plano$livres)
  if (is.null(dim(paramvalues))) {
    # Vetor: uma solução com vários livres, ou várias soluções com um livre.
    paramvalues <- if (n_livres == 1L) {
      matrix(paramvalues, ncol = 1L)
    } else {
      matrix(paramvalues, nrow = 1L)
    }
  }
  paramvalues <- as.matrix(paramvalues)
  completa <- t(apply(paramvalues, 1, function(linha) {
    converter_parametros_otimizacao(montar_parametros_completos(linha, plano), tipo)
  }))
  if (length(plano$nomes) == 1L) completa <- t(completa)
  colnames(completa) <- plano$nomes
  completa
}

# Problemas na tabela (escala real) antes de otimizar; vetor vazio = ok.
validar_tabela_otimizacao <- function(tabela) {
  tabela <- adicionar_coluna_fixo(tabela)
  livres <- tabela$otimizar
  problemas <- character()
  if (!any(livres)) {
    problemas <- c(problemas,
                   "Todos os parâmetros estão desmarcados: marque pelo menos um para otimizar.")
  }
  sem_valor <- !livres & !is.finite(tabela$fixo)
  if (any(sem_valor)) {
    problemas <- c(problemas, paste(
      "Parâmetros desmarcados sem valor fixo (não encontrado no .npt; digite o valor):",
      paste(tabela$parametro[sem_valor], collapse = ", ")
    ))
  }
  invertidos <- livres & tabela$lower >= tabela$upper
  if (any(invertidos)) {
    problemas <- c(problemas, paste(
      "Limite Inferior maior ou igual ao Limite Superior:",
      paste(tabela$parametro[invertidos], collapse = ", ")
    ))
  }
  negativos <- tabela$lower < 0 | tabela$upper < 0 | (!livres & tabela$fixo < 0)
  if (any(negativos, na.rm = TRUE)) {
    problemas <- c(problemas, paste(
      "Valores negativos não são permitidos:",
      paste(tabela$parametro[which(negativos)], collapse = ", ")
    ))
  }
  problemas
}

# Fixos fora dos limites da tabela (apenas aviso; o valor é usado como está).
fixos_fora_dos_limites <- function(tabela) {
  tabela <- adicionar_coluna_fixo(tabela)
  fora <- !tabela$otimizar & is.finite(tabela$fixo) &
    (tabela$fixo < tabela$lower | tabela$fixo > tabela$upper)
  as.character(tabela$parametro[fora])
}

Otmiza_Quali <- function(x, contexto, diretorio_cequal, varsobj, objfun, windows=FALSE){
  x <- converter_parametros_otimizacao(x, contexto$configuracao$tipo)
  penalizar_execucao <- function(motivo) {
    cat(
      "Execução penalizada:",
      motivo,
      "| Parâmetros:",
      paste(round(x, 4), collapse = ", "),
      "\n"
    )
    # A situação segue como atributo para o registro da otimização
    # (registro_otimizacao.R); o mopsocd recebe só os números.
    structure(rep(10^6, length(varsobj)),
              situacao = paste("penalizada:", motivo))
  }

  if (any(c("TEMPPERFIL", "DOPERFIL") %in% varsobj)) {
    validar_arquivo_perfis_observados(
      contexto$caminhos$diretorio,
      contexto$configuracao$reservatorio
    )
  }

  if (isFALSE(windows)) {
  
  gera_arquivo <- preparar_arquivos_cequal(
    parametros = x,
    contexto = contexto
  )
  
  arq_exe1 <- file.path(diretorio_cequal, "0_RunW2Pre.Bat")
  arq_exe2 <- file.path(diretorio_cequal, "0_RunW2.Bat")
  
  
  bat_pre <- c(
    "@echo off",
    paste0("cd /d \"", diretorio_cequal, "\""),
    paste0("\"", file.path(app_dir, "bin", "W2Pre3.7.exe"), "\"")
  )
  
  gravar_linhas_seguro(bat_pre, arq_exe1, descricao = "script de pré-processamento")
  
  # Conteúdo do BAT principal
  bat_run <- c(
    "@echo off",
    paste0("cd /d \"", diretorio_cequal, "\""),
    paste0("\"", file.path(app_dir, "bin", "w2_3.7_64.exe"), "\"")
  )
  gravar_linhas_seguro(bat_run, arq_exe2, descricao = "script de execução")

  execucao_cequal <- executar_cequal_w2(
    file.path(app_dir, "bin", "w2_3.7_64.exe"), diretorio_cequal,
    bat = arq_exe2, em_otimizacao = TRUE
  )
  if (execucao_cequal$codigo != 0L) {
    return(penalizar_execucao(paste(execucao_cequal$saida, collapse = " ")))
  }
  
  resultado_simulacao <- tryCatch(
    processar_resultados_cequal(
      simul = 1,
      salvar_figura = 0,
      salvar_resultados = 0,
      simul_aleatoria = 1,
      varsobj = varsobj,
      objfun = objfun,
      contexto = contexto
    ),
    error = function(e) {
      cat("Falha ao processar resultados:", conditionMessage(e), "\n")
      NULL
    }
  )
  if (is.null(resultado_simulacao)) {
    return(penalizar_execucao("resultados ausentes ou inválidos"))
  }

  
  metricas <- resultado_simulacao$metricas
 
  
  }else{

    # A tela já impede iniciar a otimização com menos de duas campanhas; aqui
    # só se garante que o mopsocd receba um vetor (e não NULL).
    if (is.null(contexto$monitoramento) || nrow(contexto$monitoramento) < 2L) {
      return(penalizar_execucao("menos de duas campanhas: nenhuma janela"))
    }

    erro_janela <- vector("list", nrow(contexto$monitoramento))

    for (sim_j in 1:(nrow(contexto$monitoramento)-1)){
     
      contexto_janela <- criar_contexto_janela(
        contexto = contexto,
        indice = sim_j,
        carregar_dados = carregar_dados_simulacao
      )
      gera_arquivo <- preparar_arquivos_cequal(
        parametros = x,
        contexto = contexto_janela
      )
 
      
      arq_exe1 <- file.path(diretorio_cequal, "0_RunW2Pre.Bat")
      arq_exe2 <- file.path(diretorio_cequal, "0_RunW2.Bat")
      
      
      bat_pre <- c(
        "@echo off",
        paste0("cd /d \"", diretorio_cequal, "\""),
        paste0("\"", file.path(app_dir, "bin", "W2Pre3.7.exe"), "\"")
      )
      
      gravar_linhas_seguro(bat_pre, arq_exe1, descricao = "script de pré-processamento")
      
      # Conteúdo do BAT principal
      bat_run <- c(
        "@echo off",
        paste0("cd /d \"", diretorio_cequal, "\""),
        paste0("\"", file.path(app_dir, "bin", "w2_3.7_64.exe"), "\"")
      )
      gravar_linhas_seguro(bat_run, arq_exe2, descricao = "script de execução")

      execucao_cequal <- executar_cequal_w2(
        file.path(app_dir, "bin", "w2_3.7_64.exe"), diretorio_cequal,
        bat = arq_exe2, em_otimizacao = TRUE
      )
      if (execucao_cequal$codigo != 0L) {
        return(penalizar_execucao(paste(
          "janela", sim_j,
          paste(execucao_cequal$saida, collapse = " ")
        )))
      }
      
      metricas <- tryCatch(
        processar_resultados_cequal(
          simul = sim_j,
          salvar_figura = 0,
          salvar_resultados = 0,
          simul_aleatoria = 0,
          varsobj = varsobj,
          objfun = objfun,
          contexto = contexto_janela
        ),
        error = function(e) {
          cat(
            "Falha ao processar resultados da janela",
            sim_j, ":", conditionMessage(e), "\n"
          )
          NULL
        }
      )
      if (is.null(metricas)) {
        return(penalizar_execucao(paste(
          "resultados ausentes ou inválidos na janela", sim_j
        )))
      }
      
      erro_janela[[sim_j]] <- metricas
      
      
    }
    metricas <- bind_rows(
      lapply(erro_janela, function(x) x$metricas),
      .id = "simulacao"
    )
    
    metricas <- metricas |>
      dplyr::filter(!variavel %in% c("Data Ini", "Data fim")) |>
      dplyr::group_by(variavel) |>
      dplyr::summarise(
        RMSE = mean(RMSE, na.rm = TRUE),
        MAE = mean(MAE, na.rm = TRUE),
        Bias = mean(Bias, na.rm = TRUE),
        NSE = mean(NSE, na.rm = TRUE),
        KGE = mean(KGE, na.rm = TRUE),
        Skill_Persistencia = mean(Skill_Persistencia, na.rm = TRUE),
        .groups = "drop"
      )
    
    
  
  }


  info_obj <- gerar_info_objetivo(varsobj, objfun)
  variaveis_tabela <- info_obj$variaveis_tabela
  col_metrica      <- info_obj$col_metrica
  
  FO <- purrr::map_dbl(
    variaveis_tabela,
    function(nome_variavel) {
      valor <- metricas |>
        dplyr::filter(variavel == nome_variavel) |>
        dplyr::pull(.data[[col_metrica]])

      if (length(valor) != 1L) return(NA_real_)
      if (objfun %in% c("nse", "kge", "skill")) {
        valor <- -valor
      }
      as.numeric(valor)
    }
  )
  
  if (length(FO) != length(varsobj)) {
    stop("O número de objetivos retornados não coincide com o número de variáveis selecionadas.")
  }
  
  # Mantém a penalidade positiva após converter NSE, KGE e skill (métricas de
  # maximização) para o problema de minimização.
  metrica_invalida <- !is.finite(FO)
  FO[metrica_invalida] <- 10^6

  cat(
    "Variáveis:", paste(round(x, 4), collapse = ", "),
    "| Função objetivo:", paste(round(FO, 4), collapse = ", "),
    "\n"
  )

  return(structure(
    as.numeric(FO),
    situacao = if (any(metrica_invalida)) "penalizada: métrica NA ou infinita" else "valida"
  ))
}


gerar_info_objetivo <- function(varsobj, objfun) {
  
  mapa_variaveis <- c(
    Cota = "Cota",
    TEMP = "Temperatura",
    TEMPPERFIL = "Temperatura Perfil",
    DOPERFIL = "Oxigênio Dissolvido Perfil",
    EVAP = "Evaporação",
    DO   = "Oxigênio Dissolvido",
    PO4  = "Fosfato",
    ALG1 = "Clorofila-a"

  )
 
  col_metrica <- switch(objfun,
                        "mae"   = "MAE",
                        "rmse"  = "RMSE",
                        "nse"   = "NSE",
                        "kge"   = "KGE",
                        "bias"  = "Bias",
                        "skill" = "Skill_Persistencia",
                        NULL)
  
  if (is.null(col_metrica)) {
    stop("objfun inválido.")
  }
  
  variaveis_tabela <- unname(mapa_variaveis[varsobj])
  
  if (any(is.na(variaveis_tabela))) {
    stop("Há variáveis em 'varsobj' sem correspondência no mapa de variáveis.")
  }
  
  nomes_obj <- paste0(variaveis_tabela, "_", col_metrica)
  
  list(
    variaveis_tabela = variaveis_tabela,
    col_metrica = col_metrica,
    nomes_obj = nomes_obj
  )
}



nse <- function(x, y) {
  1 - (sum((x - y)^2) / sum((x - mean(x))^2))
}

carregar_dados_simulacao <- function(diretorio_cequal,dados_sim) {


 
  ##Localiza alguns dados diretor do arquivo de controle
  arquivo_controle <- dados_sim$arquivo_controle
  if (is.null(arquivo_controle) || !nzchar(arquivo_controle)) {
    arquivo_controle <- file.path(diretorio_cequal, "w2_conR.npt")
  }
  if (!file.exists(arquivo_controle)) {
    showModal(modalDialog(
      title = "Arquivo de controle não encontrado",
      HTML(paste0(
        "O arquivo de controle não foi encontrado:<br><i>",
        arquivo_controle, "</i>"
      )),
      easyClose = TRUE,
      footer = modalButton("OK")
    ))
    return(NULL)
  }
  
  linhas <- ler_linhas_seguro(arquivo_controle, warn = FALSE, descricao = "arquivo de controle")
  ctmin   <- localiza_valor(linhas, "EBOT")
  nsegmentos   <- localiza_valor(linhas, "IMX")
  ctmax <- localiza_valor(linhas, "ELTRT") #volume-máximo
  ctver <- localiza_valor(linhas, "ESTR")  #vertedouro

  
  ##Localiza dados direto da tela, que anteriomente foram carregados do arquivo de controle e podem ter sofrido modificações
  
  res <- dados_sim$res
  seg <- dados_sim$ITSR
  julian_day_ini <- dados_sim$TMSTRT
  julian_day_fim <- dados_sim$TMEND
  ano_simul<-dados_sim$YEAR
  tipo <- dados_sim$tipo
  preproc <- dados_sim$preproc
  ELWS<-dados_sim$ELWS
  TEMP<-dados_sim$TEMP
  PO4<-dados_sim$PO4
  DO<-dados_sim$DO
 
  ALG1<-dados_sim$ALG1

  
  # Leitura dos dados observados
  caminho_arquivo <- file.path(diretorio_cequal, paste0("dados_obs_", res, ".xlsx"))
  nome_aba <- paste0("dados_obs_", res)
  
  if (!file.exists(caminho_arquivo)) {
    
    showModal(modalDialog(
      title = "Arquivo de dados observado não encontrado",
      HTML(paste0(
        "O arquivo <b>dados_obs_", res, ".xlsx</b> não foi encontrado no diretório:<br><i>",
        diretorio_cequal, "</i>"
      )),
      easyClose = TRUE,
      footer = modalButton("OK")
    ))
    return(NULL)   # Interrompe a execução sem erro
  }


  dados_obs <- ler_tabela_segura(
    caminho_arquivo,
    readxl::read_excel,
    sheet = nome_aba,
    descricao = "planilha de dados observados"
  )

  
  # Seleciona o período pelo valor da coluna JDAY (e não pela posição da
  # linha). Se a planilha não tiver a coluna JDAY, mantém o comportamento
  # anterior (linha n = JDAY n).
  if ("JDAY" %in% names(dados_obs)) {
    jday_planilha <- suppressWarnings(as.numeric(dados_obs$JDAY))
    dados_obs <- dados_obs[
      !is.na(jday_planilha) &
        jday_planilha >= floor(julian_day_ini) &
        jday_planilha <= julian_day_fim,
      ,
      drop = FALSE
    ]
    dados_obs <- dados_obs[order(as.numeric(dados_obs$JDAY)), , drop = FALSE]
    jday_obs <- as.numeric(dados_obs$JDAY)
  } else {
    warning("A planilha observada não tem coluna JDAY; usando a posição das linhas.")
    dados_obs <- dados_obs[floor(julian_day_ini):julian_day_fim, ]
    jday_obs <- seq(floor(julian_day_ini), length.out = nrow(dados_obs))
  }

  if (nrow(dados_obs) == 0L) {
    stop(
      "A planilha de dados observados não possui linhas entre os JDAY ",
      floor(julian_day_ini), " e ", julian_day_fim, ".",
      call. = FALSE
    )
  }


  # Fosfato observado: coluna "Fosfato(mg/L)" (coluna 10 da planilha padrão).
  # O modelo simula PO4 (fosfato dissolvido); antes era comparado com a
  # coluna 8 (Fósforo Total), que inclui o fósforo das algas e da matéria
  # orgânica. Procura pelo nome; se não achar, usa a coluna 10.
  coluna_fosfato_obs <- function(dados_obs) {
    nomes <- gsub("[^a-z0-9]", "", tolower(iconv(names(dados_obs), to = "ASCII//TRANSLIT")))
    nomes[is.na(nomes)] <- ""
    i <- which(startsWith(nomes, "fosfato"))[1]
    if (is.na(i)) i <- 10L
    dados_obs[[i]]
  }

  # Nitrito-nitrato observado: coluna "Nitrito-Nitrato(mg/L)" (coluna 11 da
  # planilha padrão). Antes lia a coluna 9 (Nitrogênio total).
  coluna_nitrito_obs <- function(dados_obs) {
    nomes <- gsub("[^a-z0-9]", "", tolower(iconv(names(dados_obs), to = "ASCII//TRANSLIT")))
    nomes[is.na(nomes)] <- ""
    i <- which(startsWith(nomes, "nitritonitrato"))[1]
    if (is.na(i)) i <- 11L
    dados_obs[[i]]
  }

  # Campanhas (datas com temperatura observada) que definem as janelas. Leva
  # também fosfato (coluna 10), clorofila (12) e OD (13) da campanha, usados
  # como condição inicial das janelas do Tipo 3 (criar_contexto_janela).
  .extract_obs_df <- function(dados_obs) {
    num <- function(x) suppressWarnings(as.numeric(x))
    df <- dados_obs %>%
      mutate(
        PO4_obs  = num(coluna_fosfato_obs(dados_obs)),
        CHLA_obs = num(dados_obs[[12]]),
        DO_obs   = num(dados_obs[[13]])
      ) %>%
      filter(`TempAgua(C)` != -999) %>%
      select(JDAY, Cota, `TempAgua(C)`, PO4_obs, CHLA_obs, DO_obs)
    return(df)
  }

  dados_janela=.extract_obs_df(dados_obs)

  # Variáveis observadas
  cota_obs     <- dados_obs[[3]]
  temp_obs     <- dados_obs[[6]]
  evap_obs     <- dados_obs[[7]]
  fosfato_obs  <- coluna_fosfato_obs(dados_obs)
  nitrito_obs  <- coluna_nitrito_obs(dados_obs)
  chla_obs     <- dados_obs[[12]]
  do_obs       <- dados_obs[[13]]

  dados_reservatorio<-list(
    julian_day_ini = julian_day_ini,
    julian_day_fim = julian_day_fim,
    ano_simul = ano_simul,
    preproc = preproc,
    tipo=tipo,
    ELWS=ELWS,
    TEMP=TEMP,
    ctmax = ctmax,
    ctver = ctver,
    ctmin = ctmin,
    res = res,
    seg = seg,
    nsegmentos = nsegmentos,
    jday_obs = jday_obs,
    cota_obs = cota_obs,
    temp_obs = temp_obs,
    evap_obs = evap_obs,
    fosfato_obs = fosfato_obs,
    nitrito_obs = nitrito_obs,
    chla_obs = chla_obs,
    do_obs = do_obs,
    dados_janela  = dados_janela,
    PO4=PO4,
    DO=DO,
    ALG1=ALG1
    ,arquivo_controle=arquivo_controle
  )

  return(dados_reservatorio)
}

localiza_valor <- function(linhas, palavra) {
  idx <- grep(paste0("\\b", palavra, "\\b"), linhas, perl = TRUE)
  if (length(idx) == 0) {
    warning(paste("Variável", palavra, "não encontrada."))
    return(NA)
  }
  
  header <- strsplit(trimws(linhas[idx[1]]), "\\s+")[[1]]
  valores <- strsplit(trimws(linhas[idx[1] + 1]), "\\s+")[[1]]
  
  # Se a linha de valores começar com "WB" ou "BR", remove os 2 primeiros itens
  if (valores[1] %in% c("WB", "BR")) {
    valores <- valores[-c(1,2)]
  }
  
  if (valores[1] %in% c("BR1")) {
    valores <- valores[-c(1)]
  }
  # Se header for maior que valores, corta o excesso da esquerda
  if (length(valores) < length(header)) {
    header <- tail(header, length(valores))
  }
  
  pos <- match(palavra, header)
  if (is.na(pos)) {
    warning(paste("Variável", palavra, "não encontrada no arquivo de controle"))
    return(NA)
  }
  
  return(as.numeric(valores[pos]))
}

localiza_arquivo <- function(linhas, palavra) {
  idx <- grep(palavra, linhas)
  if (length(idx) == 0) {
    warning(paste("Bloco", palavra, "não encontrado no arquivo."))
    return(NA)
  }
  
  # pega a linha seguinte
  valores <- strsplit(trimws(linhas[idx[1] + 1]), "\\s+")[[1]]
  
  # se tiver "WB" ou "BR" no início, remove
  if (valores[1] %in% c("WB", "BR")) {
    valores <- valores[-c(1,2)]
  }
  
  # normalmente sobra só o nome do arquivo
  return(valores[1])
}


# Função genérica para extrair um bloco do arquivo de batimetria
localiza_bloco <- function(linhas, bloco) {
  # posição onde o bloco começa
  start <- grep(paste0("^", bloco, "\\b"), linhas)
  if (length(start) == 0) {
    warning(paste("Bloco", bloco, "não encontrado"))
    return(NA)
  }
  
  # pega todas as linhas seguintes até encontrar um novo cabeçalho (linha com letras)
  end <- which(grepl("^[A-Za-z]", linhas))
  end <- end[end > start]
  if (length(end) == 0) {
    fim <- length(linhas)
  } else {
    fim <- min(end) - 1
  }
  
  # pega as linhas de valores
  valores_linhas <- linhas[(start+1):fim]
  
  # transforma em vetor numérico
  valores <- scan(text = paste(valores_linhas, collapse = " "), quiet = TRUE)
  return(valores)
}

# Leitura única do arquivo de parâmetros (.csv, .txt ou .prn), usada tanto na
# validação da tela quanto na execução. Aceita separador ";", tab, "," ou
# espaços, e vírgula decimal quando o separador for ";" ou espaço/tab.
# A primeira linha deve ser o cabeçalho. Interrompe com erro se algum valor
# não for numérico, para nunca gravar "NA" no arquivo de controle.
ler_parametros <- function(path) {
  linhas <- ler_linhas_seguro(
    path,
    warn = FALSE,
    encoding = "UTF-8",
    descricao = "arquivo de parametros"
  )
  # remove BOM (arquivos salvos pelo Excel como "CSV UTF-8")
  linhas[1] <- sub("^﻿", "", linhas[1])
  linhas[1] <- sub("^ï»¿", "", linhas[1])
  linhas <- linhas[nzchar(trimws(linhas))]

  if (length(linhas) < 2L) {
    stop(
      "O arquivo de parâmetros deve ter uma linha de cabeçalho e ",
      "pelo menos uma linha de valores.",
      call. = FALSE
    )
  }

  cabecalho <- linhas[1]
  separador <- if (grepl(";", cabecalho, fixed = TRUE)) {
    ";"
  } else if (grepl("\t", cabecalho, fixed = TRUE)) {
    "\t"
  } else if (grepl(",", cabecalho, fixed = TRUE)) {
    ","
  } else {
    ""  # um ou mais espaços
  }

  dados_linhas <- linhas[-1]
  decimal <- if (separador != "," &&
                 any(grepl("[0-9],[0-9]", dados_linhas))) "," else "."

  param <- utils::read.table(
    text = linhas,
    header = TRUE,
    sep = separador,
    dec = decimal,
    stringsAsFactors = FALSE,
    check.names = FALSE,
    strip.white = TRUE,
    comment.char = "",
    quote = "\"'"
  )

  for (coluna in names(param)) {
    valores <- param[[coluna]]
    if (!is.numeric(valores)) {
      valores <- suppressWarnings(as.numeric(
        gsub(",", ".", trimws(as.character(valores)), fixed = TRUE)
      ))
    }
    if (any(is.na(valores))) {
      linhas_na <- which(is.na(valores))
      stop(
        "O arquivo de parâmetros possui valor vazio ou não numérico na coluna '",
        coluna, "' (linha(s) de dados: ",
        paste(utils::head(linhas_na, 10), collapse = ", "), ").",
        call. = FALSE
      )
    }
    param[[coluna]] <- valores
  }

  param
}


substitui_bloco <- function(linhas, chave, novo_valor) {
  # encontra índice da chave
  idx_ini <- grep(paste0("^", chave, "$"), trimws(linhas))
  if (length(idx_ini) == 0) {
    warning(paste("Chave", chave, "não encontrada"))
    return(linhas)
  }
  
  # encontra onde termina o bloco: primeira linha vazia ou próxima seção
  idx_fim <- idx_ini + 1
  while (idx_fim <= length(linhas) && trimws(linhas[idx_fim]) != "" &&
         !grepl("^[A-Za-z]", trimws(linhas[idx_fim]))) {
    idx_fim <- idx_fim + 1
  }
  idx_fim <- idx_fim - 1
  
  # gera linhas novas com o novo valor, mantendo 10 valores por linha
  n_valores <- sum(strsplit(paste(linhas[(idx_ini+1):idx_fim], collapse=" "), "\\s+")[[1]] != "")
  novos <- rep(sprintf("%7.3f", as.numeric(novo_valor)), n_valores)
  novas_linhas <- sapply(split(novos, ceiling(seq_along(novos)/10)), paste, collapse=" ")
  
  # substitui no objeto
  linhas[(idx_ini+1):idx_fim] <- novas_linhas
  return(linhas)
}

plot_safe <- function(Data, obs, model,
                      main = "", xlab = "Data", ylab = "",
                      ylim = NULL, valor_metrica = NULL,
                      nome_metrica = NULL,
                      base_cex = 1.6,
                      force_nonneg = FALSE,
                      ylab_line = 3.5,
                      xlab_line = 3.5,
                      pch_size = 1.2) {
  
  # trata valores -999
  obs[obs == -999] <- NA
  model[model == -999] <- NA
  
  n <- min(length(Data), length(obs), length(model))
  if (n == 0) {
    warning("Séries vazias, nada a plotar.")
    return(NULL)
  }
  
  Data  <- Data[1:n]
  obs   <- obs[1:n]
  model <- model[1:n]
  
  if (is.null(ylim)) {
    ylim <- range(c(obs, model), na.rm = TRUE)
    ylim <- c(ylim[1] * 0.95, ylim[2] * 1.05)
    if (force_nonneg) ylim[1] <- max(0, ylim[1])
  }
  
  # Observados em pontos
  plot(Data, obs,
       type = "p", pch = 16, col = "#1f77b4", cex = pch_size,
       ylim = ylim,
       main = main,
       xlab = "", ylab = "",
       xaxt = "n", bty = "l",
       cex.main = base_cex * 1.2,
       cex.lab  = base_cex,
       cex.axis = base_cex * 0.9,
       font.main = 2,
       mgp = c(3, 1, 0))
  
  # Modelo em linha
  lines(Data, model, lwd = 2, col = "#d62728")
  
  if (!is.null(obs) && !all(is.na(obs)) && !all(is.na(model))) {
    box(col = "gray50", lwd = 1.2)
  }
  
  # Eixo X manual
  n_ticks <- max(2, round(n / 90))
  idx <- round(seq(1, n, length.out = n_ticks))
  
  axis(1, at = Data[idx], labels = FALSE)
  
  text(x = Data[idx],
       y = par("usr")[3] - 0.04 * diff(par("usr")[3:4]),
       labels = format(Data[idx], "%d/%m/%Y"),
       srt = 45,
       adj = 1,
       xpd = TRUE,
       cex = base_cex * 0.8)
  
  grid(nx = NA, ny = NULL, col = "gray90", lty = "dotted")
  
  legend("topleft", legend = c("Observado", "Calculado"),
         col = c("#1f77b4", "#d62728"),
         pch = c(16, NA), lty = c(NA, 1), lwd = 2,
         bty = "n", cex = base_cex)
  
  if (!is.null(valor_metrica) && !is.null(nome_metrica)) {
    mtext(paste(nome_metrica, "=", round(valor_metrica, 2)),
          side = 3, line = -2,
          adj = 1, col = "black", font = 2,
          cex = base_cex * 0.8)
  }
  
  if (ylab != "") {
    usr <- par("usr")
    y_centro <- mean(usr[3:4])
    x_pos <- usr[1] - 0.08 * diff(usr[1:2])
    
    text(x = x_pos, y = y_centro,
         labels = ylab,
         srt = 90,
         adj = 0.5,
         xpd = TRUE)
  }
  
  if (xlab != "") {
    mtext(xlab, side = 1, line = xlab_line + 1.2, cex = base_cex * 0.7)
  }
}

gerar_graficos_rmse <- function(
    metricas_consolidadas,
    diretorio_cequal,
    tipo,
    subpasta_resultados = NULL,
    identificador_simulacao = NULL
) {

  diretorio_resultados <- file.path(
    diretorio_cequal,
    paste0("resultados_tipo", tipo)
  )
  if (!is.null(subpasta_resultados) && nzchar(subpasta_resultados)) {
    diretorio_resultados <- file.path(
      diretorio_resultados,
      subpasta_resultados
    )
  }
  dir.create(diretorio_resultados, recursive = TRUE, showWarnings = FALSE)

  prefixo_simulacao <- if (
    is.null(identificador_simulacao) ||
    !nzchar(as.character(identificador_simulacao))
  ) {
    ""
  } else {
    paste0("simul_", identificador_simulacao, "_")
  }
  
  if (tipo ==1 || tipo==2){
    variaveis <- c("Cota", "Temperatura", "Evaporação")
    
    unidades <- c("m", "ºC", "hm³")
  } else {
    variaveis <- c("Cota", "Temperatura", "Evaporação", 
                   "Fosfato", "Oxigênio Dissolvido", "Clorofila-a")
    
    unidades <- c("m", "ºC", "hm³", "mg/L", "mg/L", "µg/L")
  }
  
  # ---- 1. Reorganizar as métricas em formato largo ----
  tabela_reorganizada <- metricas_consolidadas %>%
    tidyr::pivot_wider(
      id_cols = simulacao,
      names_from = variavel,
      values_from = c(RMSE, MAE, Bias, NSE, Skill_Persistencia),
      names_glue = "{.value}_{variavel}"
    )
  
  # ---- 2. Definir variáveis e suas unidades ----
 
  nomes_salvos <- gsub(" ", "_", variaveis)  # remove espaços para salvar arquivos
  
  # ---- 3. Gerar e salvar gráficos ----
  for (i in seq_along(variaveis)) {
    v <- variaveis[i]
    unidade <- unidades[i]
    coluna <- paste0("RMSE_", v)
    
    if (coluna %in% names(tabela_reorganizada)) {
      p <- ggplot2::ggplot(tabela_reorganizada, 
                           ggplot2::aes(x = factor(simulacao, levels = as.character(sort(unique(as.numeric(simulacao))))), y = .data[[coluna]])
                           ) +
        ggplot2::geom_col(fill = "#2E86DE", color = "black", width = 0.7) +
        ggplot2::geom_text(ggplot2::aes(label = round(.data[[coluna]], 3)),
                           vjust = -0.5, size = 3.5, color = "black") +
        ggplot2::labs(
          title = paste(v),
          x = "Simulação",
          y = paste0("RMSE (", unidade, ")")
        ) +
        ggplot2::theme_minimal(base_size = 13) +
        ggplot2::theme(
          plot.title = ggplot2::element_text(hjust = 0.5, face = "bold"),
          axis.text.x = ggplot2::element_text(angle = 45, hjust = 1)
        )

      # caminho de saída
      caminho_saida <- file.path(
        diretorio_resultados,
        paste0("RMSE_", prefixo_simulacao, nomes_salvos[i], ".jpg")
      )
      
      validar_arquivo_para_gravacao(caminho_saida, "gráfico de RMSE")
      ggplot2::ggsave(
        filename = caminho_saida,
        plot = p,
        width = 8, height = 5, dpi = 300,
        bg = "white"
      )
    }
  }
  
  

  # ---- 4. Gerar boxplot individual para cada variável ----

  
  # data de referência
  data_ref <- as.Date("2016-01-01")  # ano arbitrário

  tabela_com_data <- tabela_reorganizada %>%
    mutate(
      data_ini = data_ref + (`RMSE_Data Ini` - 1),
      mes_ini  = lubridate::month(data_ini)
    )
  
  
 
  
  # ---- Tabela 1: antes de junho (jan a mai) ----
  tabela_chuvoso <- tabela_com_data %>%
    filter(mes_ini < 6)
  tabela_chuvoso <- tabela_chuvoso %>%
    select(-matches("Data Ini|Data fim"))
  
  
  
  # ---- Tabela 2: depois de julho (jul a dez) ----
  tabela_seco <- tabela_com_data %>%
    filter(mes_ini > 6)
   tabela_seco <- tabela_seco %>%
     select(-matches("Data Ini|Data fim"))
   
   

  
##### para dois boxplot
  
   
  
  for (i in seq_along(variaveis))  {
    
    nome_variavel <- paste0("RMSE_", variaveis[i])
    unidade <- unidades[i]

    # Junta as duas tabelas em formato longo
    dados_var <- bind_rows(
      tabela_chuvoso %>%
        select(simulacao, all_of(nome_variavel)) %>%
        mutate(Periodo = "Periodo Chuvoso"),
      
      tabela_seco %>%
        select(simulacao, all_of(nome_variavel)) %>%
        mutate(Periodo = "Periodo Seco")
    ) %>%
      rename(RMSE = all_of(nome_variavel))
    
    # Cria o gráfico
    p_box <- ggplot(dados_var, aes(x = Periodo, y = RMSE, fill = Periodo)) +
      geom_boxplot(width = 0.5, alpha = 0.85, color = "black") +
      scale_fill_manual(
        values = c(
          "Periodo Chuvoso" = "#00BFC4",  
          "Periodo Seco"    = "#F8766D"   
        ) 
      ) +
      stat_summary(fun = mean, geom = "point",
                   shape = 18, size = 3, color = "red") +
      labs(
        title = paste("Distribuição do RMSE –", gsub("^RMSE_","",nome_variavel)),
        x = "",
        y = paste0("RMSE (", unidade, ")")
      ) +
      theme_minimal(base_size = 13) +
      theme(
        plot.title = element_text(hjust = 0.5, face = "bold"),
        legend.position = "none"
      )

    # Caminho de saída
    caminho_box <- file.path(
      diretorio_resultados,
      paste0(
        "RMSE_boxplot_periodos_",
        prefixo_simulacao,
        nome_variavel,
        ".jpg"
      )
    )
    
    # Salva o gráfico
    validar_arquivo_para_gravacao(caminho_box, "gráfico de RMSE")
    ggsave(
      filename = caminho_box,
      plot = p_box,
      width = 7, height = 5, dpi = 300, bg = "white"
    )
  }
  
  
  
  
}


gerar_limites <- function(tipo){
  # Limites na ESCALA REAL (os mesmos mostrados e editados na tabela da tela).
  # A conversão para a escala de busca do otimizador é feita em
  # para_escala_busca(). Os limites deixam os valores padrão do CE-QUAL-W2 e os
  # valores usuais da literatura no interior da faixa, e não nas bordas.
  # Exceção: WSC vai até 1,0 (padrão na borda). O manual do CE-QUAL-W2 (v4.1,
  # cap. 3, calibração de temperatura) cita 0,5-0,9 para terreno montanhoso ou
  # com vegetação densa e 1,0 para terreno aberto; acima de 1,0 só em "muito
  # poucos casos", por canalização do vento em margens íngremes. Na otimização
  # do EDQ, WSC > 1 concentrou as rodadas que secaram o braço 2.
  #
  # Parâmetro  Escala real      Referência (padrão / literatura)
  # AFW        0 - 20           9,2
  # BFW        0 - 10           0,46 (calibrações do EDQ: 5,9 a 8,8)
  # CFW        0 - 4            2,0 (Shasta calibrou 2,05)
  # WSC        0,3 - 1,0        1,0 (0,5-0,9 abrigado; 1,0 terreno aberto)
  # SHADE      0 - 1            fração
  # AX         0 - 5 m2/s       1,0
  # DX         0 - 5 m2/s       1,0
  # CBHE       0 - 2            0,30 (0,879 em calibração do USGS)
  # EXH2O      0,10 - 1,0 m-1   0,45 (0,21 em calibração do USGS)
  # BETA       0 - 1            0,45
  # AG         0 - 5 /d         2,0 (0,8 a 3,09 na literatura)
  # AR         0 - 0,2 /d       0,04 (0,03 a 0,06)
  # AE         0 - 0,2 /d       0,04 (0,04 a 0,06)
  # AM         0 - 0,6 /d       0,1 (0,005 a 0,41)
  # AS         0 - 1,2 m/d      0,1 (0,005 a 0,80)
  # AHSP       0 - 0,1 mg/L     0,003 (0,001 a 0,03)
  # ASAT       10 - 150 W/m2    20 a 100
  # SOD        0,1 - 3 g/m2/d   1,0 (template)

  if(tipo == "1"){
    data.frame(
      parametro = c("AFW","BFW","CFW","WSC","SHADE"),
      lower = c( 0,  0, 0, 0.3, 0),
      upper = c(20, 10, 4, 1.0, 1)
    )
  }
  
  else if(tipo == "2"){
    data.frame(
      parametro = c("AFW","BFW","CFW","WSC","SHADE",
                    "AX","DX","CBHE","EXH2O","BETA"),
      lower = c( 0,  0, 0, 0.3, 0, 0, 0, 0, 0.10, 0),
      upper = c(20, 10, 4, 1.0, 1, 5, 5, 2, 1.00, 1)
    )
  }
  
  else if(tipo == "3"){
    data.frame(
      parametro = c("AG","AR","AE","AM","AS","AHSP","ASAT","SOD"),
      lower = c(0, 0,   0,   0,   0,   0,    10, 0.1),
      upper = c(5, 0.2, 0.2, 0.6, 1.2, 0.1, 150, 3)
    )
  }
}




# =========================
# CENARIZAÇÃO DE AFLUÊNCIAS
# =========================

extrair_blocos_tributarios <- function(linhas, cabecalho_regex) {
  idx_ini <- grep(cabecalho_regex, linhas)
  if (length(idx_ini) == 0) {
    stop(paste("Bloco não encontrado no arquivo de controle:", cabecalho_regex))
  }

  inicio <- idx_ini[1] + 1
  fim <- inicio

  while (fim <= length(linhas) && trimws(linhas[fim]) != "") {
    fim <- fim + 1
  }

  linhas_bloco <- linhas[inicio:(fim - 1)]
  linhas_bloco <- linhas_bloco[trimws(linhas_bloco) != ""]

  dados <- lapply(linhas_bloco, function(x) {
    partes <- strsplit(trimws(x), "\\s+")[[1]]
    data.frame(
      braco = partes[1],
      arquivo = partes[2],
      stringsAsFactors = FALSE
    )
  })

  dplyr::bind_rows(dados)
}

montar_nomes_arquivos_cenario <- function(bracos, scenario_id) {
  br_num <- tolower(gsub("[^0-9]", "", bracos))

  data.frame(
    braco = bracos,
    QINFN = paste0("FLOW_OUTcms_br", br_num, "_", scenario_id, ".prn"),
    TINFN = paste0("WTMPdegc_br", br_num, "_", scenario_id, ".prn"),
    CINFN = paste0("PO4_br", br_num, "_", scenario_id, ".prn"),
    stringsAsFactors = FALSE
  )
}

montar_preview_cenario_afluencia <- function(
    diretorio_base,
    diretorio_cenario,
    scenario_id = "S1",
    arquivo_controle_base = file.path(diretorio_base, "w2_conR.npt")
) {
  if (!file.exists(arquivo_controle_base)) {
    stop("O arquivo de controle selecionado não foi encontrado: ", arquivo_controle_base)
  }

  linhas <- ler_linhas_seguro(arquivo_controle_base, warn = FALSE, descricao = "arquivo de controle")
  qin <- extrair_blocos_tributarios(linhas, "^QIN FILE")
  tin <- extrair_blocos_tributarios(linhas, "^TIN FILE")
  cin <- extrair_blocos_tributarios(linhas, "^CIN FILE")

  preview <- qin |>
    dplyr::rename(QINFN_atual = arquivo) |>
    dplyr::left_join(tin |> dplyr::rename(TINFN_atual = arquivo), by = "braco") |>
    dplyr::left_join(cin |> dplyr::rename(CINFN_atual = arquivo), by = "braco") |>
    dplyr::left_join(montar_nomes_arquivos_cenario(qin$braco, scenario_id), by = "braco") |>
    dplyr::mutate(
      existe_QINFN = file.exists(file.path(diretorio_cenario, QINFN)),
      existe_TINFN = file.exists(file.path(diretorio_cenario, TINFN)),
      existe_CINFN = file.exists(file.path(diretorio_cenario, CINFN))
    )

  list(
    arquivos = preview,
    faltantes = unique(c(
      preview$QINFN[!preview$existe_QINFN],
      preview$TINFN[!preview$existe_TINFN],
      preview$CINFN[!preview$existe_CINFN]
    ))
  )
}

substituir_bloco_arquivos <- function(linhas, cabecalho_regex, mapa_braco_arquivo) {
  idx_ini <- grep(cabecalho_regex, linhas)
  if (length(idx_ini) == 0) {
    stop(paste("Bloco não encontrado:", cabecalho_regex))
  }

  inicio <- idx_ini[1] + 1
  fim <- inicio
  while (fim <= length(linhas) && trimws(linhas[fim]) != "") {
    fim <- fim + 1
  }

  for (i in inicio:(fim - 1)) {
    linha_trim <- trimws(linhas[i])
    if (linha_trim == "") next

    partes <- strsplit(linha_trim, "\\s+")[[1]]
    braco <- partes[1]

    if (!braco %in% names(mapa_braco_arquivo)) {
      stop(paste("Braço não encontrado no mapa de substituição:", braco))
    }

    linhas[i] <- sprintf("%-8s%s", braco, mapa_braco_arquivo[[braco]])
  }

  linhas
}

preparar_cenario_afluencia_cequal <- function(
    diretorio_base,
    diretorio_cenario,
    scenario_id = "S1",
    arquivo_controle_base = file.path(diretorio_base, "w2_conR.npt")
) {
  if (!file.exists(arquivo_controle_base)) {
    stop("O arquivo de controle selecionado não foi encontrado: ", arquivo_controle_base)
  }

  dir.create(diretorio_cenario, recursive = TRUE, showWarnings = FALSE)

  preview <- montar_preview_cenario_afluencia(
    diretorio_base = diretorio_base,
    diretorio_cenario = diretorio_cenario,
    scenario_id = scenario_id,
    arquivo_controle_base = arquivo_controle_base
  )

  faltantes <- preview$faltantes[!is.na(preview$faltantes) & nzchar(preview$faltantes)]
  if (length(faltantes) > 0) {
    stop(
      paste0(
        "Os seguintes arquivos do cenário não foram encontrados na pasta selecionada:\n",
        paste(faltantes, collapse = "\n")
      )
    )
  }

  arquivo_controle_R <- file.path(
    diretorio_cenario,
    basename(arquivo_controle_base)
  )
  arquivo_controle_cenario <- file.path(diretorio_cenario, "w2_con.npt")
  ok_copy <- copiar_arquivo_seguro(
    arquivo_controle_base,
    arquivo_controle_R
  )
  if (!ok_copy) {
    stop("Não foi possível copiar o arquivo de controle para a pasta do cenário.")
  }

  linhas <- ler_linhas_seguro(arquivo_controle_R, warn = FALSE, descricao = "arquivo de controle")

  mapa_qin <- setNames(preview$arquivos$QINFN, preview$arquivos$braco)
  mapa_tin <- setNames(preview$arquivos$TINFN, preview$arquivos$braco)
  mapa_cin <- setNames(preview$arquivos$CINFN, preview$arquivos$braco)

  linhas <- substituir_bloco_arquivos(linhas, "^QIN FILE", mapa_qin)
  linhas <- substituir_bloco_arquivos(linhas, "^TIN FILE", mapa_tin)
  linhas <- substituir_bloco_arquivos(linhas, "^CIN FILE", mapa_cin)

  gravar_linhas_seguro(linhas, arquivo_controle_cenario, sep = "\n")

  # Copia para a pasta base só o que o cenário altera: o w2_con.npt do
  # cenário e os arquivos QIN/TIN/CIN de cada braço. Antes, todos os arquivos
  # da pasta do cenário eram copiados, sobrescrevendo sem aviso arquivos da
  # pasta base com o mesmo nome.
  arquivos_para_copiar <- unique(c(
    arquivo_controle_cenario,
    file.path(diretorio_cenario, c(preview$arquivos$QINFN,
                                   preview$arquivos$TINFN,
                                   preview$arquivos$CINFN))
  ))

  copias <- vapply(
    arquivos_para_copiar,
    function(origem) copiar_arquivo_seguro(origem, diretorio_base),
    logical(1)
  )

  if (!all(copias)) {
    stop("Nem todos os arquivos da pasta do cenário puderam ser copiados para a pasta raiz do CE-QUAL-W2.")
  }

  list(
    scenario_id = scenario_id,
    diretorio_base = diretorio_base,
    diretorio_cenario = diretorio_cenario,
    arquivo_controle_R = arquivo_controle_R,
    preview = preview$arquivos
  )
}



executar_cenario_afluencia_cequal <- function(
    diretorio_base,
    diretorio_cenario,
    scenario_id = "S1",
    app_dir = getwd(),
    arquivo_controle_base = file.path(diretorio_base, "w2_conR.npt")
) {
  resultado_preparo <- preparar_cenario_afluencia_cequal(
    diretorio_base = diretorio_base,
    diretorio_cenario = diretorio_cenario,
    scenario_id = scenario_id,
    arquivo_controle_base = arquivo_controle_base
  )
  
  exe_pre <- file.path(app_dir, "bin", "W2Pre3.7.exe")
  exe_run <- file.path(app_dir, "bin", "w2_3.7_64.exe")
  
  if (!file.exists(exe_pre)) {
    stop(paste("Executável não encontrado:", exe_pre))
  }
  if (!file.exists(exe_run)) {
    stop(paste("Executável não encontrado:", exe_run))
  }
  
  arquivo_controle_raiz <- arquivo_controle_base
  if (!file.exists(arquivo_controle_raiz)) {
    stop("O arquivo de controle selecionado não está disponível para executar o cenário.")
  }
  
  arq_exe1 <- file.path(diretorio_base, "0_RunW2Pre_cenario.BAT")
  arq_exe2 <- file.path(diretorio_base, "0_RunW2_cenario.BAT")
  
  bat_pre <- c(
    "@echo off",
    paste0('cd /d "', diretorio_base, '"'),
    paste0('"', exe_pre, '"')
  )
  gravar_linhas_seguro(bat_pre, arq_exe1, descricao = "script de pré-processamento")
  
  bat_run <- c(
    "@echo off",
    paste0('cd /d "', diretorio_base, '"'),
    paste0('"', exe_run, '"')
  )
  gravar_linhas_seguro(bat_run, arq_exe2, descricao = "script de execução")
  
  status_pre <- shell(shQuote(arq_exe1), wait = TRUE)
  if (!identical(status_pre, 0L)) {
    stop(paste("Erro ao executar o pré-processamento do cenário. Código de retorno:", status_pre))
  }
  
  execucao_run <- executar_cequal_w2(exe_run, diretorio_base, bat = arq_exe2)
  if (!identical(execucao_run$codigo, 0L)) {
    stop(paste0(
      "Erro ao executar a simulação do cenário (código ", execucao_run$codigo, "). ",
      mensagem_falha_cequal(execucao_run$saida), "\n",
      paste(execucao_run$saida, collapse = "\n")
    ))
  }
  
  diretorio_resultados <- file.path(diretorio_cenario, paste0("resultados_", scenario_id))
  dir.create(diretorio_resultados, recursive = TRUE, showWarnings = FALSE)
  
 # metricas<- Simula_Quali2(simul=i,diretorio_cequal=diretorio_resultados, dados_simulacao=dados_simulacao, preproc=preproc, salvar_figura=1,salvar_resultados=1,simul_aleatoria=0 )
  
  
  padroes_resultado <- c(
    "*.OPT", "*.opt", "*.csv", "*.npt", "*.NPT",
    "*.prn", "*.PRN", "*.dat", "*.DAT", "*.log", "*.LOG"
  )
  
  arquivos_resultado <- unique(unlist(lapply(
    padroes_resultado,
    function(pat) list.files(diretorio_base, pattern = glob2rx(pat), full.names = TRUE)
  )))
  
  arquivos_resultado <- arquivos_resultado[file.info(arquivos_resultado)$isdir %in% FALSE]
  message("Arquivos de resultado do cenário: ", paste(basename(arquivos_resultado), collapse = ", "))
  if (length(arquivos_resultado) > 0) {
    copias_resultado <- vapply(
      arquivos_resultado,
      function(origem) copiar_arquivo_seguro(origem, diretorio_resultados),
      logical(1)
    )
    
    if (!all(copias_resultado)) {
      warning("Nem todos os arquivos de resultado puderam ser copiados para a pasta do cenário.")
    }
  }
  
  linhas_controle <- ler_linhas_seguro(
    arquivo_controle_raiz,
    warn = FALSE,
    descricao = "arquivo de controle"
  )
  ano_simul <- localiza_valor(linhas_controle, "YEAR")
  
  arquivo_figura <- gerar_figura_cenario_qualidade(
    diretorio_resultados = diretorio_resultados,
    ano_simul = ano_simul
  )
  
  
  list(
    scenario_id = scenario_id,
    diretorio_base = diretorio_base,
    diretorio_cenario = diretorio_cenario,
    diretorio_resultados = diretorio_resultados,
    arquivo_controle_raiz = arquivo_controle_raiz,
    arquivo_figura = arquivo_figura,
    resultado_preparo = resultado_preparo
  )
}









localizar_arquivo_tsr <- function(diretorio) {
  arqs <- list.files(
    diretorio,
    pattern = "tsr",
    full.names = TRUE,
    ignore.case = TRUE
  )
  
  arqs <- arqs[grepl("\\.opt$", arqs, ignore.case = TRUE)]
  
  if (length(arqs) == 0) {
    stop("Nenhum arquivo TSR (.OPT) foi encontrado na pasta de resultados.")
  }
  
  info <- file.info(arqs)
  arqs[which.max(info$mtime)]
}

ler_tsr_resultado <- function(arquivo_tsr) {
  txt <- ler_linhas_seguro(arquivo_tsr, warn = FALSE, descricao = "resultado TSR")
  txt <- stringr::str_replace_all(
    txt,
    "([0-9]E[-+][0-9]+)-",
    "\\1 -"
  )
  
  readr::read_table(
    I(txt),
    skip = 11,
    show_col_types = FALSE
  )
}

classificar_iet_reservatorio <- function(iet) {
  dplyr::case_when(
    is.na(iet)      ~ NA_character_,
    iet <= 47       ~ "Ultraoligotrófico",
    iet <= 52       ~ "Oligotrófico",
    iet <= 59       ~ "Mesotrófico",
    iet <= 63       ~ "Eutrófico",
    iet <= 67       ~ "Supereutrófico",
    TRUE            ~ "Hipereutrófico"
  )
}

gerar_figura_cenario_qualidade <- function(diretorio_resultados,ano_simul,nome_saida = "cenario_qualidade_reservatorio.png") {
  
  arquivo_tsr <- localizar_arquivo_tsr(diretorio_resultados)
  dados <- ler_tsr_resultado(arquivo_tsr)
  
  if (!"JDAY" %in% names(dados)) stop("A coluna JDAY não foi encontrada no arquivo TSR.")
  if (!"ELWS" %in% names(dados)) stop("A coluna ELWS não foi encontrada no arquivo TSR.")
  if (!"PO4"  %in% names(dados)) stop("A coluna PO4 não foi encontrada no arquivo TSR.")
  
  # =========================
  # Datas e séries a partir do w2_con.npt + TSR
  # =========================
  arquivo_controle <- file.path(diretorio_resultados, "w2_con.npt")
  if (!file.exists(arquivo_controle)) {
    stop("O arquivo w2_con.npt não foi encontrado na pasta de resultados do cenário.")
  }
  
  linhas_controle <- ler_linhas_seguro(
    arquivo_controle,
    warn = FALSE,
    descricao = "arquivo de controle"
  )
  
  ano_simul   <- localiza_valor(linhas_controle, "YEAR")
  tmstrt_ctrl <- localiza_valor(linhas_controle, "TMSTRT")
  tmend_ctrl  <- localiza_valor(linhas_controle, "TMEND")
  
  if (!is.finite(ano_simul)) {
    stop("Não foi possível ler o YEAR no arquivo w2_con.npt.")
  }
  
  # Consolida o TSR em uma linha por dia
  # Mantém a última linha disponível de cada dia juliano
  dados_plot <- dados %>%
    dplyr::mutate(
      JDAY_NUM = suppressWarnings(as.numeric(JDAY)),
      JDAY_DIA = floor(JDAY_NUM)
    ) %>%
    dplyr::filter(is.finite(JDAY_NUM), is.finite(JDAY_DIA)) %>%
    dplyr::group_by(JDAY_DIA) %>%
    dplyr::slice_tail(n = 1) %>%
    dplyr::ungroup() %>%
    dplyr::arrange(JDAY_DIA)
  
  if (nrow(dados_plot) == 0) {
    stop("Não foi possível consolidar a série diária a partir do arquivo TSR.")
  }
  
  jday <- as.numeric(dados_plot$JDAY_DIA)
  
  # Usa YEAR e JDAY do controle para montar a data correta
  data <- as.Date(jday - 1, origin = paste0(as.integer(ano_simul), "-01-01"))
  
  cota_m  <- suppressWarnings(as.numeric(dados_plot$ELWS))
  po4_mgL <- suppressWarnings(as.numeric(dados_plot$PO4))
  
  # Prioriza TP do próprio TSR
  if ("TP" %in% names(dados_plot)) {
    tp_ugL <- suppressWarnings(as.numeric(dados_plot$TP))
  } else {
    tp_ugL <- po4_mgL * 1000
  }
  
  # Mantém apenas registros válidos
  ok <- is.finite(jday) &
    !is.na(data) &
    is.finite(cota_m) &
    is.finite(po4_mgL) &
    is.finite(tp_ugL)
  
  jday    <- jday[ok]
  data    <- data[ok]
  cota_m  <- cota_m[ok]
  po4_mgL <- po4_mgL[ok]
  tp_ugL  <- tp_ugL[ok]
  
  # Restringe ao período da simulação definido no w2_con.npt
  if (is.finite(tmstrt_ctrl) && is.finite(tmend_ctrl)) {
    ok_periodo <- jday >= floor(tmstrt_ctrl) & jday <= floor(tmend_ctrl)
    jday    <- jday[ok_periodo]
    data    <- data[ok_periodo]
    cota_m  <- cota_m[ok_periodo]
    po4_mgL <- po4_mgL[ok_periodo]
    tp_ugL  <- tp_ugL[ok_periodo]
  }
  
  if (length(data) == 0) {
    stop("Após aplicar o período do w2_con.npt, a série temporal ficou vazia.")
  }
  
  tp_mgL <- tp_ugL / 1000
  
  # IET de reservatório a partir do fósforo total (ug/L)
  iet <- ifelse(
    is.finite(tp_ugL) & tp_ugL > 0,
    10 * (6 - ((1.77 - 0.42 * log(tp_ugL)) / log(2))),
    NA_real_
  )
  
  classe_iet <- classificar_iet_reservatorio(iet)
  
  # Limites CONAMA 357/2005 para fósforo total em águas doces lênticas
  lim_classe_1 <- 0.02
  lim_classe_2 <- 0.03
  lim_classe_3 <- 0.05
  
  caminho_figura <- file.path(diretorio_resultados, nome_saida)
  
  validar_arquivo_para_gravacao(caminho_figura, "figura do cenário")
  png(caminho_figura, width = 1400, height = 1800, res = 150)
  
  par(
    mfrow = c(4, 1),
    mar = c(5, 7, 3, 2),
    oma = c(1, 1, 1, 1),
    las = 1
  )
  
  plot(
    data, cota_m,
    type = "l", lwd = 2,
    main = "Cota do Reservatório",
    xlab = "",
    ylab = "Cota (m)"
  )
  grid()
  
  plot(
    data, po4_mgL,
    type = "l", lwd = 2,
    main = "Fosfato",
    xlab = "",
    ylab = "PO4 (mg/L)"
  )
  grid()
  
  plot(
    data, tp_mgL,
    type = "l", lwd = 2,
    main = "Fósforo Total",
    xlab = "",
    ylab = "PT (mg/L)"
  )
  abline(h = lim_classe_1, lty = 2)
  abline(h = lim_classe_2, lty = 2)
  abline(h = lim_classe_3, lty = 2)
  legend(
    "topleft",
    legend = c(
      "Classe 1 = 0,02 mg/L",
      "Classe 2 = 0,03 mg/L",
      "Classe 3 = 0,05 mg/L"
    ),
    lty = c(2, 2, 2),
    bty = "n",
    cex = 0.9
  )
  grid()
  
  plot(
    data, iet,
    type = "l", lwd = 2,
    main = "Índice de Estado Trófico (IET - reservatório)",
    xlab = "Data",
    ylab = "IET"
  )
  abline(h = c(47, 52, 59, 63, 67), lty = 3)
  grid()
  
  dev.off()
  
  resumo <- data.frame(
    Data = data,
    JDAY = jday,
    Cota_m = cota_m,
    PO4_mgL = po4_mgL,
    PT_ugL = tp_ugL,
    PT_mgL = tp_mgL,
    IET = iet,
    Classe_IET = classe_iet,
    stringsAsFactors = FALSE
  )
  message(paste(utils::capture.output(print(resumo)), collapse = "\n"))
  
  gravar_tabela_segura(
    resumo,
    file.path(diretorio_resultados, "serie_qualidade_cenario.csv"),
    readr::write_csv
  )
  
  return(caminho_figura)
}


# ------------------------------------------------------------------
# Execução do CE-QUAL-W2 (Simulação, Otimização e Cenarização)
# ------------------------------------------------------------------
# Limite de inatividade (s) do monitor: tempo máximo sem alteração nos
# arquivos de saída antes de considerar o W2 travado. Definido na tela
# (option "flowqual.limite_inatividade"); padrão 300 s.
limite_inatividade_cequal <- function() {
  valor <- suppressWarnings(as.integer(getOption("flowqual.limite_inatividade", 300L)))
  if (length(valor) != 1L || is.na(valor) || valor < 30L) 300L else valor
}

# Último JDAY gravado num arquivo de saída do W2 (FLOWBAL.OPT em CSV ou TSR
# em colunas): primeiro campo da última linha não vazia.
ultimo_jday_saida <- function(arquivo) {
  linhas <- tryCatch(readLines(arquivo, warn = FALSE), error = function(e) character())
  linhas <- linhas[nzchar(trimws(linhas))]
  if (!length(linhas)) return(NA_real_)
  campo <- sub("^\\s*([^,[:space:]]+).*$", "\\1", linhas[length(linhas)])
  suppressWarnings(as.numeric(campo))
}

# Confere se a simulação chegou ao TMEND do w2_con.npt da pasta. O W2 só grava
# parte das saídas ao ser interrompido (erro, janela fechada), então TSR e
# FLOWBAL curtos indicam uma rodada incompleta.
verificar_simulacao_completa <- function(diretorio, inicio, tolerancia = 1) {
  controle <- file.path(diretorio, "w2_con.npt")
  if (!file.exists(controle)) {
    return(list(completa = NA, mensagem = "CHECAGEM_TMEND_NAO_FEITA (w2_con.npt ausente)"))
  }
  linhas <- readLines(controle, warn = FALSE)
  i <- grep("^TIME CON", linhas)[1]
  tmend <- if (is.na(i)) NA_real_ else
    suppressWarnings(as.numeric(strsplit(trimws(linhas[i + 1L]), "\\s+")[[1]][2]))
  if (!is.finite(tmend)) {
    return(list(completa = NA, mensagem = "CHECAGEM_TMEND_NAO_FEITA (TMEND ilegível)"))
  }
  arquivos <- list.files(diretorio, pattern = "^(FLOWBAL\\.OPT|tsr_.*\\.OPT)$",
                         full.names = TRUE, ignore.case = TRUE)
  arquivos <- arquivos[file.info(arquivos)$mtime >= (inicio - 2)]
  if (!length(arquivos)) {
    return(list(completa = FALSE, mensagem = "SIMULACAO_INCOMPLETA sem saídas novas"))
  }
  ultimos <- vapply(arquivos, ultimo_jday_saida, numeric(1))
  completa <- all(is.finite(ultimos) & ultimos >= tmend - tolerancia)
  detalhe <- paste0(basename(arquivos), "=", round(ultimos, 3), collapse = " ")
  list(
    completa = completa,
    mensagem = paste0(
      if (completa) "SIMULACAO_COMPLETA" else "SIMULACAO_INCOMPLETA",
      " TMEND=", tmend, " ultimo JDAY: ", detalhe
    )
  )
}

# Erro de volume registrado pelo W2 no w2.wrn ("Computational warning ...
# volume error = x m^3"). O W2 pode continuar rodando depois de um erro grande
# (ex.: superfície abaixo da camada, SZ negativo) e terminar "normalmente" com
# um balanço de água errado. Limite padrão: 1 hm³ (option
# "flowqual.limite_erro_volume", em m³). Avisos pequenos (centenas de m³ a
# dezenas de milhares) são comuns e não invalidam a rodada.
limite_erro_volume_cequal <- function() {
  valor <- suppressWarnings(as.numeric(getOption("flowqual.limite_erro_volume", 1e6)))
  if (length(valor) != 1L || !is.finite(valor) || valor <= 0) 1e6 else valor
}

verificar_erro_volume <- function(diretorio, inicio, limite = limite_erro_volume_cequal()) {
  arquivo <- file.path(diretorio, "w2.wrn")
  if (!file.exists(arquivo) || file.info(arquivo)$mtime < (inicio - 2)) {
    return(list(erro = FALSE, mensagem = NULL))
  }
  linhas <- tryCatch(readLines(arquivo, warn = FALSE), error = function(e) character())
  i_vol <- grep("volume error", linhas, ignore.case = TRUE)
  if (!length(i_vol)) return(list(erro = FALSE, mensagem = NULL))
  valores <- suppressWarnings(as.numeric(sub(".*=\\s*([-+0-9.Ee]+).*", "\\1", linhas[i_vol])))
  i_dia <- grep("Computational warning at Julian day", linhas, ignore.case = TRUE)
  dias <- suppressWarnings(as.numeric(sub(".*=\\s*([-+0-9.Ee]+).*", "\\1", linhas[i_dia])))
  pior <- which.max(abs(valores))
  if (!length(pior) || !is.finite(valores[pior])) return(list(erro = FALSE, mensagem = NULL))
  dia_pior <- if (length(dias) >= pior) dias[pior] else NA_real_
  texto <- sprintf("%d aviso(s) de erro de volume no w2.wrn; maior = %.3g m3 (JDAY %s)",
                   length(valores), valores[pior],
                   if (is.finite(dia_pior)) format(round(dia_pior, 3)) else "?")
  if (abs(valores[pior]) > limite) {
    list(erro = TRUE, mensagem = paste0("ERRO_DE_VOLUME ", texto,
                                        sprintf(", acima do limite de %.3g m3", limite)))
  } else {
    list(erro = FALSE, mensagem = paste0("AVISO_VOLUME_PEQUENO ", texto))
  }
}

# Executa o CE-QUAL-W2 com o monitor (scripts/executar_cequal_monitorado.ps1).
# Se o monitor não conseguir iniciar o W2 (PowerShell bloqueado, script
# ausente etc.), volta automaticamente ao modo BAT. Depois de qualquer
# execução sem erro, confere se a simulação chegou ao TMEND (código 6 se não).
# Códigos: 0 ok; 2 erro do W2; 3 sem atualização das saídas (nem uso de CPU);
# 4 tempo máximo; 5 resultados não atualizados; 6 simulação incompleta;
# 7 erro de volume grande no w2.wrn (só na otimização).
executar_cequal_w2 <- function(
    executavel,
    diretorio,
    bat = file.path(diretorio, "0_RunW2.Bat"),
    limite_inatividade = limite_inatividade_cequal(),
    tempo_maximo = 21600L,
    em_otimizacao = FALSE,
    notificar = TRUE
) {
  inicio <- Sys.time()
  modo <- "monitor"
  execucao <- tryCatch(
    executar_cequal_monitorado(
      executavel = executavel,
      diretorio = diretorio,
      limite_inatividade = limite_inatividade,
      tempo_maximo = tempo_maximo,
      em_otimizacao = em_otimizacao,
      notificar = FALSE
    ),
    error = function(e) list(codigo = 9L, saida = paste("MONITOR_FALHOU:", conditionMessage(e)))
  )

  if (!any(grepl("PROCESSO_INICIADO", execucao$saida))) {
    motivo_monitor <- paste(execucao$saida, collapse = " ")
    if (!file.exists(bat)) {
      gravar_linhas_seguro(
        c("@echo off", paste0("cd /d \"", diretorio, "\""), paste0("\"", executavel, "\"")),
        bat, descricao = "script de execução"
      )
    }
    execucao <- executar_cequal_bat(bat)
    execucao$saida <- c(paste("MONITOR_INDISPONIVEL, execução pelo modo BAT:", motivo_monitor),
                        execucao$saida)
    modo <- "bat"
  }

  if (execucao$codigo == 0L) {
    checagem <- verificar_simulacao_completa(diretorio, inicio)
    execucao$saida <- c(execucao$saida, checagem$mensagem)
    if (isFALSE(checagem$completa)) execucao$codigo <- 6L
  }

  # Erro de volume grande: na otimização a rodada é penalizada (código 7);
  # na Simulação e na Cenarização os resultados seguem para análise, com aviso.
  erro_volume <- NULL
  if (execucao$codigo == 0L) {
    volume <- verificar_erro_volume(diretorio, inicio)
    if (!is.null(volume$mensagem)) execucao$saida <- c(execucao$saida, volume$mensagem)
    if (isTRUE(volume$erro)) {
      if (isTRUE(em_otimizacao)) execucao$codigo <- 7L else erro_volume <- volume$mensagem
    }
  }

  gravar_linhas_seguro(
    c(
      paste("Data:", format(Sys.time(), "%Y-%m-%d %H:%M:%S")),
      paste("Modo:", modo, "| Limite de inatividade (s):", limite_inatividade),
      paste("Duração (s):", round(as.numeric(difftime(Sys.time(), inicio, units = "secs")), 1)),
      paste("Código final:", execucao$codigo),
      execucao$saida
    ),
    file.path(diretorio, "execucao_cequal.log"),
    descricao = "log da execução do CE-QUAL-W2"
  )

  if (isTRUE(notificar)) {
    if (execucao$codigo != 0L) {
      notificar_usuario(mensagem_falha_cequal(execucao$saida, em_otimizacao))
    } else if (!is.null(erro_volume)) {
      notificar_usuario(
        paste("Atenção: o CE-QUAL-W2 terminou, mas registrou erro de volume grande",
              "no w2.wrn (balanço de água comprometido). Confira os resultados.",
              sub("^ERRO_DE_VOLUME ", "", erro_volume)),
        tipo = "warning", duracao = 15
      )
    } else if (modo == "bat") {
      notificar_usuario(
        "Monitor do CE-QUAL-W2 indisponível nesta máquina; execução feita pelo modo BAT.",
        tipo = "message", duracao = 5
      )
    }
  }

  list(codigo = as.integer(execucao$codigo), saida = execucao$saida, modo = modo)
}

# Métricas vazias (NA) de uma execução que falhou, no mesmo formato de
# processar_resultados_cequal()$metricas, com o motivo na coluna "falha".
metricas_execucao_falha <- function(motivo) {
  list(metricas = tibble::tibble(
    variavel = c("Data Ini", "Data fim", "Cota", "Temperatura", "Evaporação",
                 "Fosfato", "Oxigênio Dissolvido", "Clorofila-a"),
    RMSE = NA_real_, MAE = NA_real_, Bias = NA_real_, NSE = NA_real_,
    KGE = NA_real_, Skill_Persistencia = NA_real_,
    falha = motivo
  ))
}

executar_cequal_bat <- function(bat) {
  pasta <- dirname(bat)
  log <- file.path(pasta, "execucao_cequal_bat.log")
  estado <- function(padrao) {
    arquivos <- list.files(pasta, pattern = padrao, full.names = TRUE,
                           ignore.case = TRUE)
    info <- file.info(arquivos)
    setNames(as.numeric(info$mtime), arquivos)
  }
  resultado <- "^(FLOWBAL\\.OPT|tsr_.*\\.OPT)$"
  erro <- "^W2Errordump\\.opt$"
  antes <- estado(resultado)
  erro_antes <- estado(erro)
  partida <- paste("Execução via BAT:", format(Sys.time()), basename(bat))
  gravar_linhas_seguro(partida, log)

  codigo <- shell(shQuote(bat), wait = TRUE, timeout = 21600L, mustWork = NA)
  saida <- paste("Código do BAT:", codigo)
  depois <- estado(resultado)
  erro_depois <- estado(erro)
  novos <- function(atual, anterior) {
    any(!names(atual) %in% names(anterior) |
        atual != anterior[names(atual)], na.rm = TRUE)
  }
  if (codigo == 0L && novos(erro_depois, erro_antes)) {
    codigo <- 2L
    saida <- c(saida, "W2_ERRORDUMP_DETECTADO")
  }
  if (codigo == 0L && !novos(depois, antes)) {
    codigo <- 5L
    saida <- c(saida, "RESULTADOS_NAO_ATUALIZADOS_NESTA_EXECUCAO")
  }
  gravar_linhas_seguro(c(partida, saida, paste("Código final:", codigo)), log)
  list(codigo = codigo, saida = saida)
}

