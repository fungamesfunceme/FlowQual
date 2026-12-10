# Registro e acompanhamento da otimização ----------------------------------
#
# Cada otimização ganha uma pasta própria:
#   <pasta do .npt>/otimizacao/<AAAA-MM-DD_HHhMM>_tipo<N>/
#     configuracao.txt   tipo, objetivos, métrica, população, gerações,
#                        limites, parâmetros fixos
#     avaliacoes.csv     uma linha por avaliação: nº, geração, hora, duração,
#                        parâmetros (escala real, todos), FOs, situação
#     pareto_atual.csv   soluções não dominadas entre as avaliações válidas
#     progresso.png      gráfico de acompanhamento (atualizado a cada avaliação)
#     pareto_final.csv   Pareto devolvido pelo MOPSO-CD (ao terminar)
#
# Os CSV usam ";" e vírgula decimal (abrem direto no Excel em português).
# Os arquivos são regravados inteiros a cada avaliação a partir da memória:
# se estiverem abertos no Excel (bloqueados), a gravação é adiada para a
# avaliação seguinte, sem interromper a otimização.
# Quando o app roda no RStudio, o gráfico também é desenhado na aba Plots.

PENALIDADE_OTIMIZACAO <- 10^6

criar_registro_otimizacao <- function(diretorio_cequal, tipo, nomes_param,
                                      nomes_obj, popsize, maxgen,
                                      configuracao = list(),
                                      desenhar_no_rstudio = NULL) {
  carimbo <- format(Sys.time(), "%Y-%m-%d_%Hh%M")
  pasta <- file.path(diretorio_cequal, "otimizacao", paste0(carimbo, "_tipo", tipo))
  sufixo <- 1L
  while (dir.exists(pasta)) {
    sufixo <- sufixo + 1L
    pasta <- file.path(diretorio_cequal, "otimizacao",
                       paste0(carimbo, "_tipo", tipo, "_", sufixo))
  }
  dir.create(pasta, recursive = TRUE, showWarnings = FALSE)

  if (is.null(desenhar_no_rstudio)) {
    desenhar_no_rstudio <- interactive() && identical(Sys.getenv("RSTUDIO"), "1")
  }

  reg <- new.env(parent = emptyenv())
  reg$pasta <- pasta
  reg$tipo <- tipo
  reg$nomes_param <- nomes_param
  reg$nomes_obj <- nomes_obj
  reg$popsize <- popsize
  reg$maxgen <- maxgen
  reg$total <- popsize * (maxgen + 1L)
  reg$inicio <- Sys.time()
  reg$linhas <- list()
  reg$avisou_bloqueio <- FALSE
  reg$desenhar_no_rstudio <- isTRUE(desenhar_no_rstudio)

  texto <- c(
    paste("Início:", format(reg$inicio, "%d/%m/%Y %H:%M:%S")),
    paste("Tipo:", tipo),
    paste("Objetivos:", paste(nomes_obj, collapse = ", ")),
    paste("População:", popsize, "| Gerações:", maxgen,
          "| Avaliações previstas:", reg$total),
    vapply(names(configuracao), function(nome) {
      valor <- configuracao[[nome]]
      if (is.data.frame(valor)) {
        paste0(nome, ":\n", paste(utils::capture.output(print(valor, row.names = FALSE)),
                                  collapse = "\n"))
      } else {
        paste0(nome, ": ", paste(format(valor), collapse = ", "))
      }
    }, character(1))
  )
  tryCatch(writeLines(texto, file.path(pasta, "configuracao.txt"), useBytes = TRUE),
           error = function(e) NULL)
  message("Acompanhamento da otimização em: ", normalizePath(pasta, winslash = "/"))
  reg
}

# Geração do MOPSO-CD a que pertence a avaliação n (0 = população inicial).
geracao_da_avaliacao <- function(n, popsize) {
  ifelse(n <= popsize, 0L, (n - popsize - 1L) %/% popsize + 1L)
}

# Índices das linhas não dominadas (todas as FOs minimizadas).
indices_nao_dominados <- function(fo) {
  fo <- as.matrix(fo)
  if (!nrow(fo)) return(integer())
  which(vapply(seq_len(nrow(fo)), function(i) {
    !any(apply(fo, 1, function(o) all(o <= fo[i, ]) && any(o < fo[i, ])))
  }, logical(1)))
}

registrar_avaliacao <- function(reg, parametros_reais, fo, situacao, duracao_s) {
  n <- length(reg$linhas) + 1L
  fo <- as.numeric(fo)
  linha <- data.frame(
    Avaliacao = n,
    Geracao = geracao_da_avaliacao(n, reg$popsize),
    Hora = format(Sys.time(), "%d/%m/%Y %H:%M:%S"),
    Duracao_s = round(duracao_s, 1),
    t(stats::setNames(round(as.numeric(parametros_reais), 6), reg$nomes_param)),
    t(stats::setNames(fo, reg$nomes_obj)),
    Situacao = situacao,
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
  reg$linhas[[n]] <- linha
  atualizar_arquivos_registro(reg)
  invisible(n)
}

tabela_registro <- function(reg) {
  if (!length(reg$linhas)) return(NULL)
  do.call(rbind, reg$linhas)
}

gravar_csv_registro <- function(df, arquivo) {
  utils::write.table(df, arquivo, sep = ";", dec = ",", row.names = FALSE,
                     fileEncoding = "UTF-8", qmethod = "double")
}

atualizar_arquivos_registro <- function(reg) {
  df <- tabela_registro(reg)
  if (is.null(df)) return(invisible(NULL))
  validas <- df[df$Situacao == "valida", , drop = FALSE]
  pareto <- if (nrow(validas)) {
    validas[indices_nao_dominados(validas[, reg$nomes_obj, drop = FALSE]), , drop = FALSE]
  } else validas

  falhou <- character()
  for (alvo in list(list(df, "avaliacoes.csv"), list(pareto, "pareto_atual.csv"))) {
    ok <- tryCatch({
      gravar_csv_registro(alvo[[1]], file.path(reg$pasta, alvo[[2]]))
      TRUE
    }, error = function(e) FALSE, warning = function(w) FALSE)
    if (!ok) falhou <- c(falhou, alvo[[2]])
  }

  grafico <- tryCatch(grafico_progresso_otimizacao(reg, df, pareto),
                      error = function(e) NULL)
  if (!is.null(grafico)) {
    # Avisos do ggplot (ex.: série com um ponto no início) não interessam aqui.
    ok <- tryCatch({
      suppressWarnings(suppressMessages(
        ggplot2::ggsave(file.path(reg$pasta, "progresso.png"), grafico,
                        width = 12, height = 7.5, dpi = 90, bg = "white")
      ))
      TRUE
    }, error = function(e) FALSE)
    if (!ok) falhou <- c(falhou, "progresso.png")
    if (reg$desenhar_no_rstudio) {
      tryCatch(suppressWarnings(suppressMessages(print(grafico))),
               error = function(e) NULL)
    }
  }

  if (length(falhou) && !reg$avisou_bloqueio) {
    message("Acompanhamento: não foi possível gravar ", paste(falhou, collapse = ", "),
            " (arquivo aberto em outro programa?). Será tentado de novo na próxima avaliação.")
    reg$avisou_bloqueio <- TRUE
  } else if (!length(falhou)) {
    reg$avisou_bloqueio <- FALSE
  }
  invisible(NULL)
}

grafico_progresso_otimizacao <- function(reg, df, pareto) {
  nomes_obj <- reg$nomes_obj
  validas <- df[df$Situacao == "valida", , drop = FALSE]
  n <- nrow(df)
  n_pen <- sum(df$Situacao != "valida")
  ger <- max(df$Geracao)
  decorrido <- as.numeric(difftime(Sys.time(), reg$inicio, units = "mins"))
  restante <- if (n > 0) decorrido / n * max(reg$total - n, 0) else NA_real_
  fmt_tempo <- function(min) {
    if (!is.finite(min)) return("-")
    sprintf("%dh%02d", as.integer(min %/% 60), as.integer(round(min %% 60)))
  }
  titulo <- sprintf(
    "Tipo %s | avaliação %d de %d | geração %d de %d | válidas %d | penalizadas %d (%.0f%%)",
    reg$tipo, n, reg$total, ger, reg$maxgen, nrow(validas), n_pen, 100 * n_pen / n
  )
  subtitulo <- sprintf("Decorrido %s | restante estimado %s | atualizado %s",
                       fmt_tempo(decorrido), fmt_tempo(restante),
                       format(Sys.time(), "%d/%m %H:%M"))

  paineis <- lapply(nomes_obj, function(fo) {
    dados <- validas[, c("Avaliacao", fo)]
    names(dados) <- c("Avaliacao", "FO")
    dados$melhor <- if (nrow(dados)) cummin(dados$FO) else numeric()
    pen <- df[df$Situacao != "valida", "Avaliacao", drop = FALSE]
    melhor_txt <- if (nrow(dados)) sprintf("melhor = %.4g", min(dados$FO)) else "sem válidas"
    p <- ggplot2::ggplot(dados, ggplot2::aes(Avaliacao, FO)) +
      ggplot2::geom_point(colour = "grey55", size = 1.4, alpha = 0.7) +
      ggplot2::geom_step(ggplot2::aes(y = melhor), colour = "#c0392b", linewidth = 0.9) +
      ggplot2::labs(title = fo, subtitle = melhor_txt, x = "Avaliação", y = NULL) +
      ggplot2::theme_bw(base_size = 10)
    if (nrow(pen)) {
      p <- p + ggplot2::geom_rug(data = pen, ggplot2::aes(x = Avaliacao), inherit.aes = FALSE,
                                 colour = "#e67e22", sides = "b", length = grid::unit(0.04, "npc"))
    }
    if (reg$popsize > 0 && n > reg$popsize) {
      p <- p + ggplot2::geom_vline(
        xintercept = seq(reg$popsize + 0.5, n, by = reg$popsize),
        colour = "grey85", linewidth = 0.3
      )
    }
    p
  })

  if (length(nomes_obj) >= 2 && nrow(validas)) {
    eixo_x <- nomes_obj[1]; eixo_y <- nomes_obj[2]
    base <- validas[, nomes_obj, drop = FALSE]
    par <- pareto[, nomes_obj, drop = FALSE]
    p_par <- ggplot2::ggplot(base, ggplot2::aes(.data[[eixo_x]], .data[[eixo_y]])) +
      ggplot2::geom_point(colour = "grey75", size = 1.3)
    if (length(nomes_obj) >= 3) {
      p_par <- p_par +
        ggplot2::geom_point(data = par, ggplot2::aes(colour = .data[[nomes_obj[3]]]), size = 2.6) +
        ggplot2::scale_colour_viridis_c(name = nomes_obj[3], direction = -1)
    } else {
      p_par <- p_par + ggplot2::geom_point(data = par, colour = "#2c7fb8", size = 2.6)
    }
    p_par <- p_par +
      ggplot2::labs(title = sprintf("Pareto atual (%d soluções)", nrow(par)),
                    subtitle = "cinza: avaliações válidas") +
      ggplot2::theme_bw(base_size = 10)
    paineis <- c(paineis, list(p_par))
  }

  patchwork::wrap_plots(paineis, ncol = min(length(paineis), 2)) +
    patchwork::plot_annotation(
      title = titulo, subtitle = subtitulo,
      caption = "Vermelho: melhor valor até a avaliação | marcas laranja: avaliações penalizadas | linhas verticais: gerações"
    )
}

finalizar_registro_otimizacao <- function(reg, df_resultados) {
  tryCatch(
    gravar_csv_registro(df_resultados, file.path(reg$pasta, "pareto_final.csv")),
    error = function(e) message("Acompanhamento: não foi possível gravar pareto_final.csv: ",
                                conditionMessage(e))
  )
  cat(paste("Fim:", format(Sys.time(), "%d/%m/%Y %H:%M:%S")),
      file = file.path(reg$pasta, "configuracao.txt"), append = TRUE, sep = "\n")
  invisible(NULL)
}
