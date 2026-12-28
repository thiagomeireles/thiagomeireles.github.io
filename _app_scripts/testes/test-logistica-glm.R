# =============================================================================
# Script:  test-logistica-glm.R (testes do app Regressão logística, Poisson e GLMs)
# Autor:  Thiago Meireles
# Atualizado: 2026-12-28
#
# Entrada:
#   - _app_scripts/apps/comum/utilitarios.R
#   - _app_scripts/apps/logistica-glm/app.R
#   - _app_scripts/apps/logistica-glm/modulos/*.R
# Saída:
#   - resultado dos testes no console (testthat)
#
# Uso: Rscript _app_scripts/testes/test-logistica-glm.R [pt|en]
# =============================================================================

options(sass.cache = FALSE)
pacman::p_load(testthat, here, shiny, purrr, withr, yaml, htmltools, ggplot2)

args <- commandArgs(trailingOnly = TRUE)
idioma_teste <- if (length(args) > 0) args[1] else "pt"
Sys.setenv(APP_IDIOMA = idioma_teste)

pasta_app <- here::here("_app_scripts", "apps", "logistica-glm")
modulos <- sort(list.files(file.path(pasta_app, "modulos"), pattern = "\\.R$", full.names = TRUE))
modulos <- c(modulos[basename(modulos) == "dados.R"], modulos[basename(modulos) != "dados.R"])
c(list.files(here::here("_app_scripts", "apps", "comum"), pattern = "\\.R$", full.names = TRUE), modulos) |>
  purrr::walk(source)

testthat::test_that("Aba 1: Cartão de crédito (A&F Tab. 15.1), Challenger (C&B Tab. 12.3.1) e base latente", {
  rc <- ajustar_binaria_comp(dados_cartao_af(), x0 = 33.4, dx = 1)
  testthat::expect_equal(rc$n, 100L)
  testthat::expect_equal(round(rc$b_logit[[1]], 4), -3.5179)
  testthat::expect_equal(round(rc$b_logit[[2]], 4), 0.1054)
  testthat::expect_equal(round(rc$se_logit[[2]], 4), 0.0262)
  testthat::expect_equal(round(rc$or_1, 3), 1.111)
  testthat::expect_equal(round(rc$or_1_ic, 3), c(1.056, 1.170))
  testthat::expect_equal(round(rc$x50_logit, 1), 33.4)
  testthat::expect_equal(round(rc$p_x0_logit, 2), 0.50)
  testthat::expect_equal(round(rc$regra_b4, 4), 0.0264)
  testthat::expect_equal(rc$n_fora_lpm, 1L)
  testthat::expect_true(rc$razao_logit_probit > 1.5 && rc$razao_logit_probit < 1.8)
  testthat::expect_equal(round(-2 * as.numeric(stats::logLik(rc$mod_logit)), 2), 97.23)

  ch <- ajustar_binaria_comp(dados_challenger_cb(), x0 = 31, dx = 1)
  testthat::expect_equal(ch$n, 23L)
  testthat::expect_equal(round(ch$b_logit[[1]], 3), 15.043)
  testthat::expect_equal(round(ch$b_logit[[2]], 3), -0.232)
  p31 <- stats::plogis(ch$b_logit[[1]] + ch$b_logit[[2]] * 31)
  testthat::expect_equal(round(p31, 4), 0.9996)
  testthat::expect_true(min(ch$grade$x) <= 31)

  base_b <- gerar_base_binaria(n_max = 300L, semente = 99L)
  s150 <- simular_binaria(n = 150L, alpha = -0.5, beta = 1.8, base = base_b)
  s250 <- simular_binaria(n = 250L, alpha = -0.5, beta = 1.8, base = base_b)
  testthat::expect_identical(s150$x, s250$x[seq_len(150L)])
  testthat::expect_identical(s150$s, s250$s[seq_len(150L)])
})

testthat::test_that("Aba 2: Pena de morte (A&F Tab. 15.3), UCBadmit, ROC/Youden e base latente", {
  pm <- ajustar_aba2_inferencia("pena_morte")
  testthat::expect_equal(round(pm$coefs$b, 3), c(-3.596, -0.868, 2.404))
  testthat::expect_equal(round(pm$coefs$wald, 2), c(50.33, 5.59, 16.03))
  testthat::expect_equal(round(pm$coefs$or[2:3], 3), c(0.420, 11.072))
  testthat::expect_equal(round(pm$g2, 3), 0.380)
  testthat::expect_equal(round(pm$x2, 3), 0.198)
  testthat::expect_equal(pm$gl_g2, 1L)
  testthat::expect_equal(round(pm$p_g2, 3), 0.538)
  testthat::expect_equal(round(abs(pm$tab_obs$res_pad), 3), rep(0.445, 4L))

  ucb_agg <- ajustar_aba2_inferencia("ucbadmit", controlar_dept = FALSE)
  ucb_dep <- ajustar_aba2_inferencia("ucbadmit", controlar_dept = TRUE)
  testthat::expect_equal(round(ucb_agg$b_foco, 2), 0.61)
  testthat::expect_equal(round(ucb_dep$b_foco, 2), -0.10)
  testthat::expect_equal(round(ucb_agg$diff_bruta_pp, 1), 14.2)
  testthat::expect_equal(ucb_dep$gl_g2, 5L)
  testthat::expect_equal(round(ucb_dep$g2, 2), 20.20)
  testthat::expect_equal(ucb_dep$rotulo_foco, if (identical(idioma_teste, "en")) "male" else "homem")

  di <- expandir_binaria(dados_cartao_af())
  m_c <- stats::glm(y ~ x, family = stats::binomial, data = di)
  rr <- calcular_roc_classificacao(di$y, stats::fitted(m_c), corte = 0.5)
  testthat::expect_true(rr$auc > 0.7 && rr$auc < 0.85)
  testthat::expect_equal(rr$vp + rr$fn + rr$fp + rr$vn, 100L)
  testthat::expect_equal(rr$youden_atual, rr$sens + rr$espec - 1, tolerance = 1e-12)
  testthat::expect_true(rr$youden_max >= rr$youden_atual - 1e-12)

  c_youden_cartao <- round(min(max(rr$corte_youden, 0.01), 0.99), 3)
  testthat::expect_equal(calcular_roc_classificacao(di$y, stats::fitted(m_c), corte = c_youden_cartao)$youden_atual,
                         rr$youden_max, tolerance = 1e-12)

  d_desb <- simular_binaria(n = 400L, alpha = -2.55, beta = 1.8, sd_x = 1.0, semente = 1020L)
  testthat::expect_true(abs(mean(d_desb$s) - 0.15) < 0.02)
  m_desb <- stats::glm(s ~ x, family = stats::binomial, data = d_desb)
  r_desb <- calcular_roc_classificacao(d_desb$s, stats::fitted(m_desb), corte = 0.50)
  c_youden_grid <- round(min(max(r_desb$corte_youden, 0.01), 0.99), 3)
  r_youden <- calcular_roc_classificacao(d_desb$s, stats::fitted(m_desb), corte = c_youden_grid)
  testthat::expect_equal(r_youden$youden_atual, r_desb$youden_max, tolerance = 1e-12)

  base_m <- gerar_base_multipla_logit(n_max = 300L, semente = 77L)
  m120 <- simular_logistica_multipla(n = 120L, base = base_m)
  m240 <- simular_logistica_multipla(n = 240L, base = base_m)
  testthat::expect_identical(m120$x1, m240$x1[seq_len(120L)])
  testthat::expect_identical(m120$y, m240$y[seq_len(120L)])
})

testthat::test_that("Aba 3: Kline com interação (m11.10), Mosteiros (offset), NB, ZIP e cauda 15+", {
  kl <- ajustar_aba3_poisson("kline")
  testthat::expect_equal(nrow(kl$df), 10L)
  testthat::expect_equal(nrow(kl$coefs_df), 4L)
  testthat::expect_equal(kl$mod_p$df.residual, 6L)
  testthat::expect_equal(round(kl$coefs_df$est[2], 3), 0.402)
  testthat::expect_equal(round(kl$coefs_df$ep_mle[2], 3), 0.054)
  b_sem_hw <- stats::coef(summary(kl$mod_p_no_hawaii))
  testthat::expect_equal(round(b_sem_hw["x", "Estimate"], 3), 0.332)
  testthat::expect_equal(round(b_sem_hw["x", "Std. Error"], 3), 0.164)
  testthat::expect_true(kl$sigma_hat > 1.2)
  testthat::expect_equal(kl$coefs_df$ep_qmle, kl$coefs_df$ep_mle * kl$sigma_hat, tolerance = 1e-12)

  m_com <- ajustar_aba3_poisson("mosteiros", usar_offset = TRUE)
  m_sem <- ajustar_aba3_poisson("mosteiros", usar_offset = FALSE)
  testthat::expect_equal(m_sem$taxa_novo / m_com$taxa_novo, 7, tolerance = 1e-10)
  testthat::expect_equal(m_com$taxa_antigo, m_sem$taxa_antigo, tolerance = 1e-10)

  s_nb <- ajustar_aba3_poisson("simulacao", regime = "nb", n = 250L, phi = 1.2)
  testthat::expect_true(s_nb$nb_fit$convergiu)
  testthat::expect_true(abs(s_nb$zeros_esp_nb - s_nb$zeros_obs) < abs(s_nb$zeros_esp_pois - s_nb$zeros_obs))
  testthat::expect_equal(sum(s_nb$dist_df$obs), 250L)
  testthat::expect_equal(sum(s_nb$dist_df$poisson), 250, tolerance = 1e-8)
  testthat::expect_equal(sum(s_nb$dist_df$nb), 250, tolerance = 1e-8)

  s_zip <- ajustar_aba3_poisson("simulacao", regime = "zip", n = 250L, pi_zero = 0.35)
  testthat::expect_true(s_zip$zip_fit$convergiu)
  testthat::expect_true(s_zip$zeros_esp_zip > s_zip$zeros_esp_pois)
  testthat::expect_equal(sum(s_zip$dist_df$zip), 250, tolerance = 1e-8)

  base_c <- gerar_base_contagens(n_max = 300L, semente = 55L)
  c120 <- simular_contagens(regime = "nb", n = 120L, phi = 1.2, base = base_c)
  c250 <- simular_contagens(regime = "nb", n = 250L, phi = 1.2, base = base_c)
  testthat::expect_identical(c120$x, c250$x[seq_len(120L)])
  testthat::expect_identical(c120$y, c250$y[seq_len(120L)])
})

testthat::test_that("Aba 4: Ligações, prior predictive, IRLS e separação/Hauck-Donner", {
  lk <- curvas_ligacoes_bin(0, 1.5)
  testthat::expect_equal(stats::plogis(0), 0.5)
  testthat::expect_equal(1 - exp(-exp(0)), 1 - exp(-1), tolerance = 1e-12)
  testthat::expect_equal(nrow(lk), 200L)

  pr_l <- simular_prior_predictive("logit", sigma_a = 10, n_sim = 1000L)
  pr_c <- simular_prior_predictive("logit", sigma_a = 1.5, n_sim = 1000L)
  testthat::expect_true(mean(pr_l$p0 < 0.01 | pr_l$p0 > 0.99) > mean(pr_c$p0 < 0.01 | pr_c$p0 > 0.99))

  pr_p_hi <- simular_prior_predictive("poisson", sigma_a = 10, n_sim = 1000L)
  pr_p_lo <- simular_prior_predictive("poisson", sigma_a = 1.5, n_sim = 1000L)
  testthat::expect_true(pr_p_hi$frac_gt_100 > pr_p_lo$frac_gt_100)

  dc <- dados_cartao_af()
  ir <- executar_irls_logit(dc$x, dc$s, n_trials = dc$n, b_init = c(0, 0), max_iter = 8L)
  m_ref <- stats::glm(cbind(s, n - s) ~ x, family = stats::binomial, data = dc)
  testthat::expect_equal(unname(c(ir$traj$alpha[9L], ir$traj$beta[9L])),
                         unname(stats::coef(m_ref)), tolerance = 1e-6)

  # v0.3: ‖escore‖ de cada linha é avaliado no próprio iterado (não no anterior)
  escore_em <- function(a, b) {
    p <- stats::plogis(a + b * dc$x)
    sqrt(sum(c(sum(dc$s - dc$n * p), sum(dc$x * (dc$s - dc$n * p)))^2))
  }
  testthat::expect_equal(ir$traj$grad_norm[1L], escore_em(0, 0), tolerance = 1e-8)
  testthat::expect_equal(ir$traj$grad_norm[3L], escore_em(ir$traj$alpha[3L], ir$traj$beta[3L]), tolerance = 1e-8)
  testthat::expect_true(ir$traj$grad_norm[9L] < 1e-6)
  testthat::expect_true(all(c("x", "n", "p", "w") %in% names(ir$pesos)))

  # v0.3: card da priori de Poisson usa a média da lognormal, que cresce com σ_α
  testthat::expect_equal(pr_p_lo$media_teorica, exp(1.5^2 / 2), tolerance = 1e-12)
  testthat::expect_equal(pr_p_hi$media_teorica, exp(50), tolerance = 1e-6)
  testthat::expect_match(fmt_grande(exp(50)), "× 10²¹", fixed = TRUE)
  testthat::expect_equal(fmt_grande(exp(1.5^2 / 2)), fmt_num(exp(1.5^2 / 2), 2))

  # v0.3: rótulo de probabilidade extrema acompanha o número de casas
  testthat::expect_equal(fmt_prob_glm(0.9995, 3), paste0("> ", fmt_num(0.999, 3)))
  testthat::expect_equal(fmt_prob_glm(0.00005, 4), paste0("< ", fmt_num(0.0001, 4)))
  testthat::expect_equal(fmt_prob_glm(0.25, 3), fmt_num(0.25, 3))

  sp0 <- comparar_separacao_glm(simular_separacao_gelman(n = 400L, n_sucessos_black = 0L), prior_scale = 2.5)
  testthat::expect_equal(sp0$n_black_rep, 0L)
  testthat::expect_true(sp0$p_wald_black > 0.5)
  testthat::expect_true(sp0$p_lrt_black < 1e-4)
  testthat::expect_true(is.finite(sp0$b_black_bayes) && abs(sp0$b_black_bayes) < 8)
  testthat::expect_true(sp0$se_black_bayes < 5)
  testthat::expect_false(any(sp0$tabela$rotulo %in% c("(Intercept)", "c_female", "c_black", "z_income")))

  sp3 <- comparar_separacao_glm(simular_separacao_gelman(n = 400L, n_sucessos_black = 3L), prior_scale = 2.5)
  testthat::expect_equal(sp3$n_black_rep, 3L)
  testthat::expect_true(abs(sp3$b_black_mle) < 5)
  testthat::expect_true(sp3$p_wald_black < 0.05)
})

testthat::test_that("Módulos Shiny carregam e renderizam sem erro em claro/escuro via testServer", {
  modo_rv <- shiny::reactiveVal("light")

  shiny::testServer(mod_binaria_logit_server, args = list(modo = modo_rv), {
    session$setInputs(fonte = "cartao", escala = "prob", x0 = 33.4, dx = 1, mostrar_tangente = TRUE,
                      n_sim = 250L, alpha_sim = -0.5, beta_sim = 1.8)
    session$flushReact(); session$elapse(300); session$flushReact()
    testthat::expect_true(nzchar(output$vb_or))
    testthat::expect_true(nzchar(output$vb_x50))
    testthat::expect_false(is.null(output$tabela_bin))
    testthat::expect_false(is.null(output$grafico_bin))

    modo_rv("dark")
    session$setInputs(fonte = "challenger", escala = "logit", x0 = 31, dx = 1)
    session$flushReact(); session$elapse(300); session$flushReact()
    testthat::expect_true(grepl("0.9996|0,9996", output$nota_bin))
    testthat::expect_false(is.null(output$grafico_bin))
  })

  modo_rv("light")
  shiny::testServer(mod_inferencia_logit_server, args = list(modo = modo_rv), {
    session$setInputs(submodo = "inferencia", fonte_inf = "pena_morte", controlar_dept = TRUE,
                      visao_inf = "ajuste", n_inf = 240L, b1_inf = 1.4, b2_inf = 1.6,
                      nivel_inf = "0.95", fonte_roc = "sim_desbal", corte = 0.50)
    session$flushReact(); session$elapse(300); session$flushReact()
    testthat::expect_true(nzchar(output$vb1_val))
    testthat::expect_false(is.null(output$tabela_inf))
    testthat::expect_false(is.null(output$grafico_inf))

    session$setInputs(fonte_inf = "ucbadmit", visao_inf = "perfil", nivel_inf = "0.99")
    session$flushReact(); session$elapse(300); session$flushReact()
    tab_ucb <- paste(as.character(output$tabela_inf), collapse = "\n")
    testthat::expect_true(grepl("99%", tab_ucb, fixed = TRUE))
    testthat::expect_false(grepl("deptB", tab_ucb, fixed = TRUE))
    if (identical(idioma_teste, "en")) {
      testthat::expect_false(grepl("homem", output$nota_inf, fixed = TRUE))
      testthat::expect_false(grepl("Depto.", tab_ucb, fixed = TRUE))
    }

    modo_rv("dark")
    session$setInputs(submodo = "roc", corte = 0.25)
    session$flushReact(); session$elapse(300); session$flushReact()
    testthat::expect_true(nzchar(output$vb1_val))
    testthat::expect_false(is.null(output$grafico_inf))
  })

  modo_rv("light")
  shiny::testServer(mod_poisson_contagens_server, args = list(modo = modo_rv), {
    session$setInputs(fonte = "simulacao", regime = "nb", usar_offset = TRUE,
                      n_p = 250L, beta1_p = 0.7, phi = 1.2, pi_zero = 0.35)
    session$flushReact(); session$elapse(300); session$flushReact()
    testthat::expect_true(nzchar(output$vb_sigma))
    testthat::expect_false(is.null(output$tabela_p))
    testthat::expect_false(is.null(output$grafico_p))

    session$setInputs(fonte = "kline")
    session$flushReact(); session$elapse(300); session$flushReact()
    testthat::expect_true(grepl("17.35", output$nota_p, fixed = TRUE))
    testthat::expect_false(is.null(output$grafico_p))

    modo_rv("dark")
    session$setInputs(fonte = "mosteiros", usar_offset = FALSE)
    session$flushReact(); session$elapse(300); session$flushReact()
    testthat::expect_true(nzchar(output$vb4_p_val))
    testthat::expect_false(is.null(output$grafico_p))
  })

  modo_rv("light")
  shiny::testServer(mod_alem_glm_server, args = list(modo = modo_rv), {
    session$setInputs(topico = "separacao", fam_prior = "logit", sigma_a = 1.5,
                      iter_t = 4L, a0_irls = 0, b0_irls = 0, n_suc_black = 0L, escala_cauchy = 2.5)
    session$flushReact(); session$elapse(300); session$flushReact()
    testthat::expect_true(nzchar(output$vb1_v))
    tab_sep <- paste(as.character(output$tabela_alem), collapse = "\n")
    testthat::expect_false(grepl("c_black", tab_sep, fixed = TRUE))
    testthat::expect_false(grepl("(Intercept)", tab_sep, fixed = TRUE))
    if (identical(idioma_teste, "en")) {
      testthat::expect_false(grepl("Intercepto", tab_sep, fixed = TRUE))
      testthat::expect_false(grepl("Mulher", tab_sep, fixed = TRUE))
    }
    testthat::expect_false(is.null(output$grafico_alem))

    session$setInputs(topico = "ligacoes_prior", fam_prior = "links")
    session$flushReact(); session$elapse(300); session$flushReact()
    testthat::expect_true(nzchar(output$vb3_v))
    testthat::expect_false(is.null(output$grafico_alem))

    modo_rv("dark")
    session$setInputs(topico = "ligacoes_prior", fam_prior = "poisson", sigma_a = 10)
    session$flushReact(); session$elapse(300); session$flushReact()
    testthat::expect_match(output$vb1_v, "× 10", fixed = TRUE)

    session$setInputs(topico = "irls", iter_t = 6L)
    session$flushReact(); session$elapse(300); session$flushReact()
    testthat::expect_true(nzchar(output$vb2_v))
    testthat::expect_match(output$nota_alem, "x = 25", fixed = TRUE)
    testthat::expect_false(is.null(output$grafico_alem))
  })
})

testthat::test_that("UI inglesa não vaza português nem vírgula decimal", {
  old_wd <- getwd()
  on.exit(setwd(old_wd), add = TRUE)
  setwd(pasta_app)

  env_app <- new.env(parent = globalenv())
  sys.source("app.R", envir = env_app)
  html_ui <- as.character(env_app$ui)

  marcadores_pt <- c(
    "Regressão logística", "Binária:", "Conjunto de dados", "Ponto de avaliação",
    "Tamanho da amostra", "Nova amostra", "Entenda", "Cuidados", "Experimente",
    "Superdispersão", "Sobredispersão", "Separação completa", "Para ir além", "Referências",
    "Escala do gráfico", "Razão de chances", "Curva ROC", "Matriz de confusão",
    "(Orgs.)", "Em Heckman"
  )
  achados <- purrr::keep(marcadores_pt, \(m) grepl(m, html_ui, fixed = TRUE))
  if (identical(idioma_teste, "en")) {
    testthat::expect_equal(achados, character(0))
    html_abas <- as.character(shiny::tagList(
      mod_binaria_logit_ui("t1"),
      mod_inferencia_logit_ui("t2"),
      mod_poisson_contagens_ui("t3"),
      mod_alem_glm_ui("t4")
    ))
    texto_abas <- gsub("<[^>]+>", " ", html_abas)
    testthat::expect_false(grepl("[áàâãéêíóôõúçÁÀÂÃÉÊÍÓÔÕÚÇ]", texto_abas))
    texto_sem_milhar <- gsub("\\b[0-9]{1,3},[0-9]{3}\\b", "", texto_abas)
    testthat::expect_false(grepl("[0-9],[0-9]", texto_sem_milhar))
  } else {
    testthat::expect_true(length(achados) >= 12L)
  }
})

testthat::test_that("Auditoria estática de estilo, cabeçalhos e pacotes do Dockerfile", {
  arqs <- c(file.path(pasta_app, "app.R"), modulos)
  linhas_por_arq <- purrr::map(arqs, readLines, warn = FALSE, encoding = "UTF-8")
  txt <- paste(unlist(linhas_por_arq), collapse = "\n")

  testthat::expect_false(grepl("\\bbase::", txt))
  testthat::expect_false(grepl("\\b(for|while)\\s*\\(", txt))
  testthat::expect_false(grepl("\\b(lapply|sapply|vapply|apply)\\s*\\(", txt))
  testthat::expect_false(grepl("\\bpurrr::map_df[rc]?\\b", txt))
  testthat::expect_false(grepl("`%\\|\\|%`\\s*<-", txt))
  pkgs_usados <- unique(unlist(purrr::map(arqs, \(arq) {
    pd <- utils::getParseData(parse(arq, keep.source = TRUE, encoding = "UTF-8"))
    pd$text[pd$token == "SYMBOL_PACKAGE"]
  })))
  pkgs_permitidos <- c("shiny", "htmltools", "bslib", "ggplot2", "purrr", "scales",
                       "withr", "yaml", "stats", "utils", "grDevices", "graphics")
  testthat::expect_equal(setdiff(pkgs_usados, pkgs_permitidos), character(0))
  testthat::expect_true(all(purrr::map_lgl(linhas_por_arq, \(ls) any(grepl("Autor:\\s+Thiago Meireles", ls)))))
  # Sem divisores extensos fora do bloco de cabeçalho (linhas > 20)
  corpo <- paste(unlist(purrr::map(linhas_por_arq, \(ls) if (length(ls) > 20L) ls[21:length(ls)] else character(0))), collapse = "\n")
  testthat::expect_false(grepl("#\\s*[=-]{10,}", corpo))
})
