# ============================================================
# MOTOR NBR 14.653-2 — Avaliação de Imóveis Urbanos por Regressão
# Parte do projeto Sistema Solum (Seu Brasil Engenharia)
# Licença de uso livre — código aberto e auditável.
# ------------------------------------------------------------
# Este arquivo contém APENAS o motor estatístico, genérico e
# reutilizável para qualquer avaliação de imóvel urbano sob a
# NBR 14.653-2. Não contém dados de nenhum caso específico.
#
# Uso básico:
#   source("motor_nbr14653_2.R")
#   resultado <- avaliar_nbr14653_2(
#     dados_csv = "meus_dados.csv",
#     dep       = "vu",
#     indeps    = c("area_constr", "area_terreno", "padrao_acab"),
#     avaliando = data.frame(area_constr = 90, area_terreno = 700,
#                            padrao_acab = 1),
#     modo      = "bestfit",     # ou "replica"
#     rotulo    = "CASA TÉRREA",
#     unidade   = "R$/m2"
#   )
#
# Veja exemplo_uso.R para um exemplo completo e reprodutível.
# ============================================================

# ---- BLOCO 0 — Dependências --------------------------------
.motor_pkgs <- c("ggplot2", "gridExtra", "nortest", "lmtest",
                  "car", "dplyr", "broom", "scales", "knitr")

instalar_dependencias <- function(pkgs = .motor_pkgs) {
  faltando <- pkgs[!pkgs %in% installed.packages()[, "Package"]]
  if (length(faltando) > 0) {
    message("Instalando: ", paste(faltando, collapse = ", "))
    install.packages(faltando, repos = "https://cloud.r-project.org")
  }
}
.tem <- function(p) requireNamespace(p, quietly = TRUE)
# Carregamento tolerante: o motor funciona em R base; pacotes
# ausentes apenas desativam gráficos/testes extras (fallback).
for (.p in .motor_pkgs) if (.tem(.p)) suppressMessages(library(.p, character.only = TRUE))

# ---- BLOCO 1 — Transformações -------------------------------
.identity_t <- function(x) x
.log_t      <- function(x) log(x)
.sqrt_t     <- function(x) sqrt(x)
.sqr_t      <- function(x) x ^ 2
.rec_t      <- function(x) 1 / x
.rsqrt_t    <- function(x) 1 / sqrt(x)
.inv_identity <- function(x) x
.inv_log      <- function(x) exp(x)
.inv_sqrt     <- function(x) x ^ 2
.inv_sqr      <- function(x) sqrt(x)
.inv_rec      <- function(x) 1 / x
.inv_rsqrt    <- function(x) 1 / x ^ 2
# Aliases usados nas fórmulas (lm avalia rec(), rsqrt() etc. no
# ambiente global onde a fórmula é resolvida).
rec   <- function(x) 1 / x
rsqrt <- function(x) 1 / sqrt(x)
sqr   <- function(x) x ^ 2
# (log e sqrt já existem no R base)

TRANSFORMACOES <- list(
  identity = list(fn = .identity_t, inv = .inv_identity, label = "identity"),
  log      = list(fn = .log_t,      inv = .inv_log,      label = "log"),
  sqrt     = list(fn = .sqrt_t,     inv = .inv_sqrt,      label = "sqrt"),
  sqr      = list(fn = .sqr_t,      inv = .inv_sqr,       label = "sqr"),
  rec      = list(fn = .rec_t,      inv = .inv_rec,       label = "rec"),
  rsqrt    = list(fn = .rsqrt_t,    inv = .inv_rsqrt,     label = "rsqrt")
)
aplicar_transf  <- function(x, nome) TRANSFORMACOES[[nome]]$fn(x)
reverter_transf <- function(x, nome) TRANSFORMACOES[[nome]]$inv(x)

.montar_formula <- function(dep, dep_t, indeps, indep_ts) {
  dep_str <- if (dep_t == "identity") dep else paste0(dep_t, "(", dep, ")")
  indep_strs <- mapply(function(v, t) if (t == "identity") v else paste0(t, "(", v, ")"),
                        indeps, indep_ts, SIMPLIFY = TRUE)
  paste(dep_str, "~", paste(indep_strs, collapse = " + "))
}

# ---- BLOCO 2 — Motor bestfit (busca exaustiva) --------------
.ajustar_modelo <- function(formula_str, data) {
  tryCatch({
    fit <- lm(as.formula(formula_str), data = data)
    list(fit = fit, adj_r2 = summary(fit)$adj.r.squared, formula = formula_str)
  }, error = function(e) NULL, warning = function(w) NULL)
}

#' Busca exaustiva (bestfit) do melhor modelo entre todas as
#' combinações de transformações possíveis para a variável
#' dependente e cada variável independente.
#'
#' @param formula fórmula base (ex.: vu ~ area_constr + area_terreno)
#' @param data data.frame com os dados já saneados
#' @param transf vetor com os nomes das transformações a testar
#' @param top_n quantos modelos exibir no ranking (não afeta o resultado)
#' @param verbose se TRUE, imprime o progresso e o ranking no console
#' @return lista com tab (ranking dos modelos), dep, indeps, data, n
bestfit <- function(formula, data,
                     transf = c("identity", "log", "sqrt", "rec", "rsqrt"),
                     top_n = 10, verbose = TRUE) {
  vars <- all.vars(formula); dep <- vars[1]; indeps <- vars[-1]
  data <- data[complete.cases(data[, vars]), ]; n <- nrow(data)
  transf <- intersect(transf, names(TRANSFORMACOES))
  combos <- expand.grid(rep(list(transf), length(indeps) + 1), stringsAsFactors = FALSE)
  names(combos) <- c(dep, indeps)
  res <- vector("list", nrow(combos))
  for (i in seq_len(nrow(combos))) {
    dep_t <- combos[[dep]][i]; indep_ts <- unlist(combos[i, indeps, drop = FALSE])
    fs <- .montar_formula(dep, dep_t, indeps, indep_ts)
    r <- .ajustar_modelo(fs, data)
    if (!is.null(r)) { r$dep_t <- dep_t; r$indep_ts <- indep_ts; r$id <- i }
    res[[i]] <- r
  }
  res <- Filter(Negate(is.null), res)
  tab <- do.call(rbind, lapply(res, function(r) {
    row <- data.frame(id = r$id, adj_R2 = round(r$adj_r2, 7), stringsAsFactors = FALSE)
    row[[dep]] <- r$dep_t; for (v in indeps) row[[v]] <- r$indep_ts[[v]]
    row$formula <- r$formula; row
  }))
  tab <- tab[order(tab$adj_R2, decreasing = TRUE), ]; tab$rank <- seq_len(nrow(tab))
  rownames(tab) <- NULL
  if (verbose) {
    cat("bestfit: testados", nrow(tab), "modelos | n =", n, "\n")
    print(head(tab[, c("rank", dep, indeps, "adj_R2")], top_n), row.names = FALSE)
  }
  invisible(list(tab = tab, dep = dep, indeps = indeps, data = data, n = n))
}

# ---- BLOCO 3 — Tabela de fundamentação (Anexo NBR 14.653-2) --
#' Calcula a tabela de fundamentação de 6 itens do Anexo da
#' NBR 14.653-2. Os itens 1 e 3 dependem de documentação do laudo
#' (não derivam da regressão) e devem ser informados manualmente.
grau_fundamentacao_2 <- function(lm_fit, data, avaliando, indeps_orig,
                                  func_inv, item1_grau = 2L, item3_grau = 2L) {
  s <- summary(lm_fit); k <- length(coef(lm_fit)) - 1; n <- nrow(data)
  labs <- c("Insuf.", "I", "II", "III")
  pts <- list()

  # Item 2: quantidade mínima de dados de mercado (3/4/6)*(k+1)
  n_I <- 3 * (k + 1); n_II <- 4 * (k + 1); n_III <- 6 * (k + 1)
  g2 <- as.integer(ifelse(n >= n_III, 3, ifelse(n >= n_II, 2, ifelse(n >= n_I, 1, 0))))
  pts$item2 <- c(grau = g2, pontos = ifelse(g2 == 3, 3, ifelse(g2 == 2, 2, ifelse(g2 == 1, 1, 0))))

  # Item 4: EXTRAPOLAÇÃO (0 se há extrapolação em 2+ variáveis)
  ext <- analise_extrapolacao(lm_fit, data, avaliando, indeps_orig, func_inv, verbose = FALSE)
  n_ext <- sum(ext$extrapola)
  g4 <- as.integer(ifelse(n_ext == 0, 3, ifelse(n_ext == 1, 2, 0)))
  pts$item4 <- c(grau = g4, pontos = ifelse(g4 == 3, 3, ifelse(g4 == 2, 2, 0)))

  # Item 5: significância dos regressores (teste t bicaudal): 10/20/30%
  p_max <- unname(max(coef(s)[-1, 4]) * 100)
  g5 <- as.integer(ifelse(p_max <= 10, 3, ifelse(p_max <= 20, 2, ifelse(p_max <= 30, 1, 0))))
  pts$item5 <- c(grau = g5, pontos = ifelse(g5 == 3, 3, ifelse(g5 == 2, 2, ifelse(g5 == 1, 1, 0))))

  # Item 6: significância do modelo (teste F de Snedecor): 1/2/5%
  fst <- s$fstatistic; p_f <- unname(pf(fst[1], fst[2], fst[3], lower.tail = FALSE) * 100)
  g6 <- as.integer(ifelse(p_f < 1, 3, ifelse(p_f < 2, 2, ifelse(p_f < 5, 1, 0))))
  pts$item6 <- c(grau = g6, pontos = ifelse(g6 == 3, 3, ifelse(g6 == 2, 2, ifelse(g6 == 1, 1, 0))))

  # Itens 1 e 3: dependem de documentação do laudo, informados pelo usuário.
  g1 <- as.integer(item1_grau); g3 <- as.integer(item3_grau)
  pts$item1 <- c(grau = g1, pontos = g1)
  pts$item3 <- c(grau = g3, pontos = g3)

  total <- sum(sapply(pts, function(x) as.integer(x["pontos"])))
  grau_soma <- ifelse(total >= 16, 3, ifelse(total >= 10, 2, ifelse(total >= 6, 1, 0)))
  obrig_II <- all(c(as.integer(pts$item2["grau"]), as.integer(pts$item4["grau"]),
                    as.integer(pts$item5["grau"]), as.integer(pts$item6["grau"])) >= 2)
  grau_final <- grau_soma
  if (grau_soma >= 2 && !obrig_II) grau_final <- 1  # rebaixa se itens obrigatórios falham

  invisible(list(total = total, grau_final = grau_final, grau_label = labs[grau_final + 1],
                 n_extrapola = n_ext, p_max = p_max, p_f = p_f, pts = pts, ext = ext, k = k, n = n))
}

# ---- BLOCO 4 — Análise de extrapolação (NBR 14.653-2) --------
#' Para cada variável independente original, verifica se o
#' avaliando está fora do intervalo amostral e a magnitude
#' dessa extrapolação sobre o valor estimado.
analise_extrapolacao <- function(lm_fit, data, avaliando, indeps_orig,
                                  func_inv, verbose = TRUE) {
  linhas <- lapply(indeps_orig, function(v) {
    xmin <- min(data[[v]], na.rm = TRUE); xmax <- max(data[[v]], na.rm = TRUE)
    xav <- avaliando[[v]]
    fora <- xav < xmin | xav > xmax
    viola_sup <- xav > xmax * 2
    viola_inf <- xav < xmin / 2
    fronteira <- avaliando
    fronteira[[v]] <- if (xav > xmax) xmax else if (xav < xmin) xmin else xav
    vu_av <- reverter_transf(predict(lm_fit, avaliando), func_inv)
    vu_fr <- reverter_transf(predict(lm_fit, fronteira), func_inv)
    var_pct <- if (xav >= xmin & xav <= xmax) 0 else (vu_av - vu_fr) / vu_fr * 100
    data.frame(variavel = v, avaliando = xav, min = xmin, max = xmax,
               extrapola = fora, viola_limite = (viola_sup | viola_inf),
               var_fronteira_pct = round(var_pct, 2), stringsAsFactors = FALSE)
  })
  res <- do.call(rbind, linhas)
  if (verbose) {
    cat("Variáveis extrapoladas:", sum(res$extrapola),
        "| violam limite Grau II:", sum(res$viola_limite), "\n")
  }
  invisible(res)
}

# ---- BLOCO 5 — Grau de precisão e campo de arbítrio ----------
grau_precisao_2 <- function(lm_fit, newdata, nivel, func_inv, intervalo = "confidence") {
  pred <- predict(lm_fit, newdata = newdata, interval = intervalo, level = nivel)
  fit_o <- reverter_transf(pred[, "fit"], func_inv)
  lwr_o <- reverter_transf(pred[, "lwr"], func_inv)
  upr_o <- reverter_transf(pred[, "upr"], func_inv)
  lo <- pmin(lwr_o, upr_o); hi <- pmax(lwr_o, upr_o)
  amp <- (hi - lo) / fit_o * 100
  grau <- ifelse(amp <= 30, "III", ifelse(amp <= 50, "II", ifelse(amp <= 80, "I", "Insuf.")))
  data.frame(fit = round(fit_o, 2), lwr = round(lo, 2), upr = round(hi, 2),
             amplitude = round(amp, 2), grau = grau, stringsAsFactors = FALSE)
}
campo_arbitrio_2 <- function(valor, pct) {
  data.frame(estimado = round(valor, 2), CA_inf = round(valor * (1 - pct), 2),
             CA_sup = round(valor * (1 + pct), 2))
}

# ---- BLOCO 6 — Diagnóstico de resíduos -----------------------
testes_residuos <- function(lm_fit) {
  list(
    sw = tryCatch(shapiro.test(residuals(lm_fit)), error = function(e) NULL),
    lt = if (.tem("nortest")) tryCatch(nortest::lillie.test(residuals(lm_fit)), error = function(e) NULL) else NULL,
    ad = if (.tem("nortest")) tryCatch(nortest::ad.test(residuals(lm_fit)), error = function(e) NULL) else NULL,
    bp = if (.tem("lmtest"))  tryCatch(lmtest::bptest(lm_fit), error = function(e) NULL) else NULL
  )
}

# ---- BLOCO 7 — Gráficos (opcionais, requerem ggplot2) --------
plot_residuos <- function(lm_fit, titulo = "Diagnóstico de Resíduos") {
  df_res <- data.frame(fitted = fitted(lm_fit), residuos = residuals(lm_fit),
                        std_res = rstandard(lm_fit), obs = seq_along(residuals(lm_fit)))
  p1 <- ggplot2::ggplot(df_res, ggplot2::aes(x = fitted, y = residuos)) +
    ggplot2::geom_point(color = "#2C3E50", alpha = 0.7, size = 2) +
    ggplot2::geom_hline(yintercept = 0, color = "#E74C3C", linetype = "dashed", linewidth = 0.8) +
    ggplot2::geom_smooth(method = "loess", se = FALSE, color = "#3498DB", linewidth = 0.7) +
    ggplot2::labs(title = "Resíduos vs Ajustados", x = "Ajustados", y = "Resíduos") +
    ggplot2::theme_minimal(base_size = 11)
  p2 <- ggplot2::ggplot(df_res, ggplot2::aes(sample = std_res)) +
    ggplot2::stat_qq(color = "#2C3E50", alpha = 0.7, size = 2) +
    ggplot2::stat_qq_line(color = "#E74C3C", linewidth = 0.8) +
    ggplot2::labs(title = "Q-Q Plot", x = "Quantis Teóricos", y = "Quantis Amostrais") +
    ggplot2::theme_minimal(base_size = 11)
  p3 <- ggplot2::ggplot(df_res, ggplot2::aes(x = fitted, y = sqrt(abs(std_res)))) +
    ggplot2::geom_point(color = "#2C3E50", alpha = 0.7, size = 2) +
    ggplot2::geom_smooth(method = "loess", se = FALSE, color = "#3498DB", linewidth = 0.7) +
    ggplot2::labs(title = "Escala-Localização", x = "Ajustados", y = "sqrt(|Res.Pad.|)") +
    ggplot2::theme_minimal(base_size = 11)
  p4 <- ggplot2::ggplot(df_res, ggplot2::aes(x = obs, y = std_res)) +
    ggplot2::geom_point(color = "#2C3E50", alpha = 0.7, size = 2) +
    ggplot2::geom_hline(yintercept = c(-2, 0, 2), color = "#E74C3C",
                         linetype = c("dashed", "solid", "dashed"), linewidth = 0.7) +
    ggplot2::labs(title = "Resíduos por Observação", x = "Obs", y = "Res.Pad.") +
    ggplot2::theme_minimal(base_size = 11)
  gridExtra::grid.arrange(p1, p2, p3, p4, ncol = 2, top = titulo)
}

power_plot <- function(lm_fit, func_inv, unidade, titulo = "Poder de Predição") {
  obs_orig  <- reverter_transf(model.response(model.frame(lm_fit)), func_inv)
  ajus_orig <- reverter_transf(fitted(lm_fit), func_inv)
  df_pp <- data.frame(observado = obs_orig, ajustado = ajus_orig)
  lim <- range(c(obs_orig, ajus_orig))
  ggplot2::ggplot(df_pp, ggplot2::aes(x = ajustado, y = observado)) +
    ggplot2::geom_point(color = "#2C3E50", alpha = 0.7, size = 2.5) +
    ggplot2::geom_abline(slope = 1, intercept = 0, color = "#E74C3C", linewidth = 0.8) +
    ggplot2::geom_smooth(method = "lm", se = TRUE, color = "#3498DB", fill = "#3498DB", alpha = 0.1, linewidth = 0.7) +
    ggplot2::labs(title = titulo, subtitle = "Linha vermelha: predição perfeita | Azul: ajuste",
                  x = paste0("VU Ajustado (", unidade, ")"), y = paste0("VU Observado (", unidade, ")")) +
    ggplot2::theme_minimal(base_size = 11) + ggplot2::coord_fixed(xlim = lim, ylim = lim)
}

plot_modelo_avaliando <- function(lm_fit, avaliando, var_x, data, func_inv, unidade, nivel) {
  x_vals <- seq(min(data[[var_x]], na.rm = TRUE), max(data[[var_x]], na.rm = TRUE), length.out = 100)
  newdata_seq <- as.data.frame(lapply(names(avaliando),
    function(v) if (v == var_x) x_vals else rep(median(data[[v]], na.rm = TRUE), 100)))
  names(newdata_seq) <- names(avaliando)
  pred <- predict(lm_fit, newdata = newdata_seq, interval = "prediction", level = nivel)
  inv <- function(z) reverter_transf(z, func_inv)
  df_l <- data.frame(x = x_vals, fit = inv(pred[, "fit"]),
                      lwr = pmin(inv(pred[, "lwr"]), inv(pred[, "upr"])),
                      upr = pmax(inv(pred[, "lwr"]), inv(pred[, "upr"])))
  av_x <- avaliando[[var_x]]; av_fit <- inv(predict(lm_fit, newdata = avaliando))
  obs_y <- inv(fitted(lm_fit) + residuals(lm_fit))
  ggplot2::ggplot() +
    ggplot2::geom_ribbon(data = df_l, ggplot2::aes(x = x, ymin = lwr, ymax = upr), fill = "#3498DB", alpha = 0.15) +
    ggplot2::geom_line(data = df_l, ggplot2::aes(x = x, y = fit), color = "#2C3E50", linewidth = 0.9) +
    ggplot2::geom_point(data = data.frame(x = data[[var_x]], y = obs_y),
                         ggplot2::aes(x = x, y = y), color = "#7F8C8D", alpha = 0.6, size = 2) +
    ggplot2::geom_point(ggplot2::aes(x = av_x, y = av_fit), color = "#E74C3C", size = 4, shape = 17) +
    ggplot2::labs(title = paste("Modelo no ponto de avaliação —", var_x),
                  subtitle = paste0("Triângulo = avaliando | Int. predição ", nivel * 100, "%"),
                  x = var_x, y = paste0("VU (", unidade, ")")) +
    ggplot2::theme_minimal(base_size = 11)
}

plot_extrapolacao <- function(lm_fit, data, avaliando, var_x, ext_df, func_inv, unidade) {
  xmin <- min(data[[var_x]], na.rm = TRUE); xmax <- max(data[[var_x]], na.rm = TRUE)
  xav <- avaliando[[var_x]]
  rng_lo <- min(xmin, xav); rng_hi <- max(xmax, xav)
  x_vals <- seq(rng_lo, rng_hi, length.out = 120)
  newdata_seq <- as.data.frame(lapply(names(avaliando),
    function(v) if (v == var_x) x_vals else rep(median(data[[v]], na.rm = TRUE), 120)))
  names(newdata_seq) <- names(avaliando)
  inv <- function(z) reverter_transf(z, func_inv)
  df_l <- data.frame(x = x_vals, fit = inv(predict(lm_fit, newdata = newdata_seq)))
  obs_y <- inv(fitted(lm_fit) + residuals(lm_fit))
  av_fit <- inv(predict(lm_fit, newdata = avaliando))
  fora <- xav < xmin | xav > xmax
  p <- ggplot2::ggplot() +
    ggplot2::geom_line(data = df_l, ggplot2::aes(x = x, y = fit), color = "#2C3E50", linewidth = 0.9)
  if (xav > xmax) p <- p + ggplot2::annotate("rect", xmin = xmax, xmax = rng_hi, ymin = -Inf, ymax = Inf, fill = "#E74C3C", alpha = 0.08)
  if (xav < xmin) p <- p + ggplot2::annotate("rect", xmin = rng_lo, xmax = xmin, ymin = -Inf, ymax = Inf, fill = "#E74C3C", alpha = 0.08)
  p + ggplot2::geom_vline(xintercept = c(xmin, xmax), linetype = "dashed", color = "#B8860B", linewidth = 0.7) +
    ggplot2::geom_point(data = data.frame(x = data[[var_x]], y = obs_y),
                         ggplot2::aes(x = x, y = y), color = "#7F8C8D", alpha = 0.6, size = 2) +
    ggplot2::geom_point(ggplot2::aes(x = xav, y = av_fit), color = "#E74C3C", size = 4, shape = 18) +
    ggplot2::labs(title = paste("Extrapolação —", var_x),
                  subtitle = ifelse(fora,
                    sprintf("Avaliando (%.2f) FORA do intervalo amostral [%.2f ; %.2f]", xav, xmin, xmax),
                    sprintf("Avaliando (%.2f) dentro do intervalo [%.2f ; %.2f]", xav, xmin, xmax)),
                  x = var_x, y = paste0("VU estimado (", unidade, ")")) +
    ggplot2::theme_minimal(base_size = 11)
}

# ============================================================
# FUNÇÃO PRINCIPAL — ponto de entrada único do motor
# ============================================================
#' Executa uma avaliação completa sob a NBR 14.653-2.
#'
#' @param dados_csv caminho para o CSV com os dados de mercado.
#'   Deve conter as colunas de `dep` e `indeps`; opcionalmente uma
#'   coluna `desab` (1 = dado desabilitado/excluído da amostra).
#' @param dep nome da variável dependente (ex.: "vu")
#' @param indeps vetor com os nomes das variáveis independentes
#' @param avaliando data.frame de uma linha com os valores das
#'   variáveis independentes para o imóvel avaliando
#' @param modo "bestfit" (busca o melhor modelo) ou "replica"
#'   (usa transformações fixas informadas em dep_t/indep_t, para
#'   auditar/reproduzir um modelo já existente)
#' @param dep_t,indep_t transformações fixas — obrigatórias apenas
#'   se modo = "replica"
#' @param rotulo rótulo descritivo do objeto avaliado (ex.: "CASA TÉRREA")
#' @param unidade unidade do valor unitário (ex.: "R$/m2")
#' @param nivel_conf nível de confiança dos intervalos (padrão 0.80)
#' @param ca_pct percentual do campo de arbítrio (padrão 0.07)
#' @param item1_grau,item3_grau graus (0-3) dos itens documentais
#'   da tabela de fundamentação (não derivam da regressão)
#' @param gerar_graficos se TRUE, gera e salva os gráficos em `dir_saida`
#' @param dir_saida diretório para salvar gráficos e relatório .txt
#' @return lista com fit, summary, extrapolação, fundamentação,
#'   precisão, campo de arbítrio e o texto do relatório
avaliar_nbr14653_2 <- function(dados_csv, dep, indeps, avaliando,
                                modo = c("bestfit", "replica"),
                                dep_t = "identity",
                                indep_t = setNames(rep("identity", length(indeps)), indeps),
                                rotulo = "IMÓVEL AVALIANDO",
                                unidade = "R$/m2",
                                nivel_conf = 0.80,
                                ca_pct = 0.07,
                                item1_grau = 2L,
                                item3_grau = 2L,
                                gerar_graficos = TRUE,
                                dir_saida = "graficos_laudo") {
  modo <- match.arg(modo)

  # Leitura e saneamento — remove registros com desab == 1
  dados_full <- read.csv(dados_csv, stringsAsFactors = FALSE)
  if (!"desab" %in% names(dados_full)) dados_full$desab <- 0
  dados <- dados_full[dados_full$desab == 0, , drop = FALSE]
  n <- nrow(dados)
  cat(sprintf("Dados: %d de %d coletados (habilitados) | dep=%s | indeps=%s\n",
              n, nrow(dados_full), dep, paste(indeps, collapse = ", ")))

  # Seleção da fórmula conforme o modo
  if (modo == "replica") {
    formula_str <- .montar_formula(dep, dep_t, indeps, indep_t)
    func_inv_dep <- dep_t
    cat("MODO REPLICA — fórmula fixa informada:\n  ", formula_str, "\n\n")
  } else {
    f0 <- as.formula(paste(dep, "~", paste(indeps, collapse = " + ")))
    bf <- bestfit(f0, dados)
    formula_str <- bf$tab$formula[1]
    func_inv_dep <- bf$tab[[dep]][1]
    cat("\nMODO BESTFIT — melhor fórmula encontrada:\n  ", formula_str, "\n\n")
  }
  fit <- lm(as.formula(formula_str), data = dados)
  s <- summary(fit)
  cat(sprintf("R2 = %.7f | R2 aj = %.7f | F = %.2f\n\n",
              s$r.squared, s$adj.r.squared, s$fstatistic[1]))

  # Análises normativas
  ext  <- analise_extrapolacao(fit, dados, avaliando, indeps, func_inv_dep)
  gf   <- grau_fundamentacao_2(fit, dados, avaliando, indeps, func_inv_dep, item1_grau, item3_grau)
  gpc  <- grau_precisao_2(fit, avaliando, nivel_conf, func_inv_dep, "confidence")
  gpp  <- grau_precisao_2(fit, avaliando, nivel_conf, func_inv_dep, "prediction")
  ca   <- campo_arbitrio_2(gpc$fit, ca_pct)
  tst  <- testes_residuos(fit)

  cat("--- GRAU DE PRECISÃO ---\n")
  cat("Confiança:\n"); print(gpc, row.names = FALSE)
  cat("Predição :\n"); print(gpp, row.names = FALSE)
  cat(sprintf("\n--- CAMPO DE ARBÍTRIO (%g%%) ---\n", ca_pct * 100)); print(ca, row.names = FALSE)
  cat(sprintf("\n>> GRAU DE FUNDAMENTAÇÃO: %s (%d pts)\n", gf$grau_label, gf$total))

  # Gráficos (opcionais)
  if (gerar_graficos && .tem("ggplot2") && .tem("gridExtra")) {
    dir.create(dir_saida, showWarnings = FALSE)
    pref <- file.path(dir_saida, paste0(gsub("[^A-Za-z0-9]+", "_", rotulo), "_", modo, "_"))
    pp <- power_plot(fit, func_inv_dep, unidade, paste("Poder de Predição —", rotulo))
    ggplot2::ggsave(paste0(pref, "poder_predicao.png"), pp, width = 8, height = 6, dpi = 300, bg = "white")
    png(paste0(pref, "residuos.png"), width = 2400, height = 1800, res = 300)
    plot_residuos(fit, paste("Diagnóstico —", rotulo)); dev.off()
    for (v in indeps) {
      pm <- plot_modelo_avaliando(fit, avaliando, v, dados, func_inv_dep, unidade, nivel_conf)
      ggplot2::ggsave(paste0(pref, "ponto_", v, ".png"), pm, width = 8, height = 6, dpi = 300, bg = "white")
      if (ext$extrapola[ext$variavel == v]) {
        pe <- plot_extrapolacao(fit, dados, avaliando, v, ext, func_inv_dep, unidade)
        ggplot2::ggsave(paste0(pref, "extrap_", v, ".png"), pe, width = 8, height = 6, dpi = 300, bg = "white")
      }
    }
    cat(">> Gráficos exportados em", dir_saida, "\n")
  }

  invisible(list(fit = fit, summary = s, formula = formula_str, modo = modo,
                 n = n, n_total = nrow(dados_full), dados = dados,
                 extrapolacao = ext, fundamentacao = gf,
                 precisao_confianca = gpc, precisao_predicao = gpp,
                 campo_arbitrio = ca, residuos = tst))
}
