# =============================================================================
# Script:  test-ordinais-selecao.R (testes do app Ordinais, multinomiais, Tobit e seleção)
# Autor:  Thiago Meireles
# Atualizado: 2026-12-29
#
# Entrada:
#   - _app_scripts/apps/comum/utilitarios.R
#   - _app_scripts/apps/ordinais-selecao/app.R
#   - _app_scripts/apps/ordinais-selecao/modulos/*.R
# Saída:
#   - resultado dos testes no console (testthat)
#
# Uso: Rscript _app_scripts/testes/test-ordinais-selecao.R [pt|en]
# =============================================================================

options(sass.cache = FALSE)
pacman::p_load(testthat, here, shiny, purrr, withr, yaml, htmltools, ggplot2, scales, bslib)

args <- commandArgs(trailingOnly = TRUE)
idioma_teste <- if (length(args) > 0) args[1] else "pt"
Sys.setenv(APP_IDIOMA = idioma_teste)

pasta_app <- here::here("_app_scripts", "apps", "ordinais-selecao")
modulos <- sort(list.files(file.path(pasta_app, "modulos"), pattern = "\\.R$", full.names = TRUE))
modulos <- c(modulos[basename(modulos) == "dados.R"], modulos[basename(modulos) != "dados.R"])
c(list.files(here::here("_app_scripts", "apps", "comum"), pattern = "\\.R$", full.names = TRUE), modulos) |>
  purrr::walk(source)

testthat::test_that("Aba 1: Ideologia × partido (A&F Tab. 15.7/15.8), LRT de PO, simplex (McElreath 12.4) e base latente", {
  # Exemplo 15.6 (5 categorias)
  af5 <- dados_ideologia_af(agrupar_3 = FALSE)
  testthat::expect_equal(nrow(af5$df), 165L)
  m5 <- ajustar_logit_ordinal(af5$df$x, af5$df$y, k = 5L)
  testthat::expect_true(m5$convergiu)
  testthat::expect_equal(round(m5$beta, 3), -2.241)
  testthat::expect_equal(round(m5$se_beta, 3), 0.338)
  testthat::expect_equal(round(m5$alfa, 3), c(-3.051, -2.150, -0.183, 0.983))
  testthat::expect_equal(round(m5$se_alfa, 2), c(0.34, 0.30, 0.23, 0.25))
  testthat::expect_equal(m5$wald_beta, 44.05, tolerance = 0.05)
  testthat::expect_equal(round(m5$or_acumulado, 2), 9.41)
  testthat::expect_equal(round(m5$or_ic, 1), c(4.9, 18.2))
  testthat::expect_equal(round(m5$m2ll_nulo, 1), 507.8)
  testthat::expect_equal(round(m5$m2ll_mod, 1), 456.1)
  testthat::expect_equal(round(m5$lrt, 1), 51.8)
  testthat::expect_equal(af5$gl_chi2, 4L)
  testthat::expect_lt(af5$gamma_gk, -0.65)

  if (requireNamespace("MASS", quietly = TRUE)) {
    mp <- MASS::polr(factor(af5$df$y) ~ af5$df$x, Hess = TRUE)
    testthat::expect_equal(unname(m5$beta), unname(stats::coef(mp)), tolerance = 1e-4)
    testthat::expect_equal(unname(m5$alfa), unname(mp$zeta), tolerance = 1e-4)
  }

  # Invariância ao agrupar em 3 categorias (Agresti e Finlay, p. 500)
  af3 <- dados_ideologia_af(agrupar_3 = TRUE)
  m3 <- ajustar_logit_ordinal(af3$df$x, af3$df$y, k = 3L)
  testthat::expect_equal(round(m3$beta, 3), -2.258)
  testthat::expect_lt(abs(m5$beta - m3$beta), 0.03)
  # Enquanto isso, a inclinação de MQO muda substancialmente de escala
  testthat::expect_gt(abs(stats::coef(m5$mqo)[2L] - stats::coef(m3$mqo)[2L]), 0.45)

  # LRT válido de chances proporcionais: ll_ur >= ll_PO sempre sob H0 e rejeita sob violação forte
  verif_aninhamento <- purrr::map_lgl(1:20, function(s) {
    bo <- gerar_base_ordinal(n_max = 220L, semente = s)
    dfo <- construir_dados_ordinal(bo, n = 220L, beta = 1.2, violacao_po = 0.0, k = 4L)
    mo <- ajustar_logit_ordinal(dfo$x, dfo$y, k = 4L)
    lo <- ajustar_logit_nao_proporcional(dfo$x, dfo$y, k = 4L, mod_po = mo)
    lo$log_lik >= mo$log_lik - 1e-8 && lo$lrt_po >= 0
  })
  testthat::expect_true(all(verif_aninhamento))

  bo_v <- gerar_base_ordinal(n_max = 500L, semente = 42L)
  df_v <- construir_dados_ordinal(bo_v, n = 500L, beta = 1.2, violacao_po = 1.1, k = 4L)
  mo_v <- ajustar_logit_ordinal(df_v$x, df_v$y, k = 4L)
  lo_v <- ajustar_logit_nao_proporcional(df_v$x, df_v$y, k = 4L, mod_po = mo_v)
  testthat::expect_lt(lo_v$p_po, 0.05)

  pred_o <- predizer_ordinal(mo_v, seq(-2, 2, length.out = 20L))
  testthat::expect_equal(rowSums(pred_o$p_cat), rep(1, 20L), tolerance = 1e-10)

  # Preditor ordinal monotônico em simplex (McElreath, seção 12.4)
  sp <- construir_dados_preditor_ordinal(bo_v, n = 500L, beta_e = 2.0, concentracao_salto = 0.80, k = 4L)
  aj_sp <- ajustar_preditor_ordinal_simplex(sp$df$e_ord, sp$df$y, m_niveis = 5L, k = 4L)
  testthat::expect_true(aj_sp$convergiu)
  testthat::expect_equal(sum(aj_sp$delta), 1.0, tolerance = 1e-10)
  testthat::expect_true(all(aj_sp$delta >= 0))
  testthat::expect_gt(aj_sp$delta[3L], 0.50)
  testthat::expect_gte(aj_sp$log_lik_simplex, aj_sp$mod_linear$log_lik - 1e-6)
  testthat::expect_lt(aj_sp$p_vs_linear, 0.05)

  # Preservação da amostra ao variar n
  d150 <- construir_dados_ordinal(bo_v, n = 150L, beta = 1.2, k = 4L)
  d300 <- construir_dados_ordinal(bo_v, n = 300L, beta = 1.2, k = 4L)
  testthat::expect_identical(d150$x, d300$x[seq_len(150L)])
  testthat::expect_identical(d150$y, d300$y[seq_len(150L)])
})

testthat::test_that("Aba 2: Vida após a morte (A&F Tab. 15.9/15.10), equivalência Poisson, invariância ao pivô e softmax", {
  vm3 <- ajustar_vida_apos_morte_af(ref = 3L)
  testthat::expect_true(vm3$convergiu)
  testthat::expect_equal(vm3$n, 991L)
  testthat::expect_equal(round(vm3$tabela$alpha, 3), c(1.225, -0.487))
  testthat::expect_equal(round(vm3$tabela$se_alpha, 3), c(0.128, 0.183))
  testthat::expect_equal(round(vm3$tabela$b_fem, 3), c(0.419, 0.105))
  testthat::expect_equal(round(vm3$tabela$se_fem, 3), c(0.171, 0.247))
  testthat::expect_equal(round(vm3$tabela$b_negra, 3), c(-0.342, -0.271))
  testthat::expect_equal(round(vm3$tabela$se_negra, 3), c(0.237, 0.354))
  testthat::expect_equal(round(vm3$lrt_sexo, 2), 7.19)
  testthat::expect_equal(round(vm3$lrt_raca, 2), 1.99)
  testthat::expect_equal(round(vm3$g2, 3), 0.854)

  # Equivalência exata Multinomial-Poisson (Gelman 16.6, eq. 16.14; McElreath 11.3.3; A&F 15.7)
  testthat::expect_equal(vm3$g2, vm3$g2_poisson, tolerance = 1e-6)
  testthat::expect_lt(vm3$diff_max_fe_pois, 1e-4)

  # Troca de pivô para Indeciso (ref = 2): Sim vs. Indeciso = 1,712 + 0,313 fem - 0,071 negra (0,314 com arredondados na p. 502)
  vm2 <- ajustar_vida_apos_morte_af(ref = 2L)
  testthat::expect_equal(vm3$log_lik, vm2$log_lik, tolerance = 1e-6)
  testthat::expect_equal(vm2$tabela$alpha[1L], vm3$tabela$alpha[1L] - vm3$tabela$alpha[2L], tolerance = 1e-4)
  testthat::expect_equal(vm2$tabela$b_fem[1L], vm3$tabela$b_fem[1L] - vm3$tabela$b_fem[2L], tolerance = 1e-4)
  testthat::expect_equal(round(vm2$tabela$alpha[1L], 3), 1.712)
  testthat::expect_equal(round(vm2$tabela$b_fem[1L], 3), 0.313)
  testthat::expect_equal(round(vm2$tabela$b_negra[1L], 3), -0.071)
  testthat::expect_equal(
    as.matrix(vm3$probs_grupos[, c("p1", "p2", "p3")]),
    as.matrix(vm2$probs_grupos[, c("p1", "p2", "p3")]),
    tolerance = 1e-5
  )

  # Simulação atributo do indivíduo e armadilha de sinal (beta1 > 0 com P(Y = 1 | X) decrescente em X alto)
  bm <- gerar_base_multinomial(n_max = 500L, semente = 101L)
  sim_m <- construir_dados_multinomial_ind(bm, n = 450L, beta1 = 0.5, beta2 = 1.8)
  mr3 <- ajustar_multinomial_ind(sim_m$df$x, sim_m$df$y, ref = 3L)
  mr1 <- ajustar_multinomial_ind(sim_m$df$x, sim_m$df$y, ref = 1L)
  testthat::expect_equal(mr3$log_lik, mr1$log_lik, tolerance = 1e-5)
  pr_m <- predizer_multinomial_ind(mr3, c(0, 2.5))
  testthat::expect_gt(mr3$tabela$beta[1L], 0)
  testthat::expect_lt(pr_m$p1[2L], pr_m$p1[1L])

  # Atributo da alternativa e preservação de amostra
  sim_a200 <- construir_dados_multinomial_alt(bm, n = 200L, beta_attr = 1.3)
  sim_a400 <- construir_dados_multinomial_alt(bm, n = 400L, beta_attr = 1.3)
  testthat::expect_identical(sim_a200$df$y, sim_a400$df$y[seq_len(200L)])
  ma <- ajustar_multinomial_alt(sim_a400$x_alt, sim_a400$df$y, ref = 3L)
  testthat::expect_equal(ma$beta, 1.3, tolerance = 0.25)
})

testthat::test_that("Aba 3: Tobit (APE vs. MQO vs. COP e hurdle de Cragg), censura à direita e truncamento", {
  bt <- gerar_base_tobit(n_max = 800L, semente = 77L)
  df_c <- construir_dados_tobit(bt, n = 800L, b0 = -0.6, b1 = 1.5, sigma = 1.2, tipo = "canto")
  mt <- ajustar_tobit(df_c$x, df_c$y)
  testthat::expect_true(mt$convergiu)
  testthat::expect_equal(mt$b1, 1.5, tolerance = 0.18)
  testthat::expect_gt(mt$n_neg_mqo, 10L)

  b_ols_all <- unname(stats::coef(mt$mqo)[2L])
  b_ols_cop <- unname(stats::coef(mt$mqo_pos)[2L])
  # APE do Tobit fica próximo da inclinação MQO global (A&P Tab. 3.4.2), não de beta_1 latente
  testthat::expect_lt(abs(mt$ape_b1 - b_ols_all), 0.15)
  testthat::expect_lt(mt$ape_b1, mt$b1)
  testthat::expect_lt(b_ols_cop, mt$b1)

  pt_grid <- predizer_tobit(mt, seq(-2.5, 2.5, length.out = 30L))
  testthat::expect_true(all(pt_grid$ey_inc > 0))
  testthat::expect_true(all(pt_grid$ey_pos > pt_grid$ey_inc))

  # Violação em duas partes (Cragg, 1971; Wooldridge, p. 603): participação negativa e intensidade positiva
  df_h <- construir_dados_tobit(bt, n = 800L, b0 = 0.2, b1 = 1.5, sigma = 1.2, tipo = "canto", desvio_hurdle = -2.0)
  mh <- ajustar_tobit(df_h$x, df_h$y)
  testthat::expect_lt(mh$probit_g1, -0.5)
  testthat::expect_gt(unname(stats::coef(mh$mqo_pos)[2L]), 0.35)
  testthat::expect_lt(mh$b1, 0)
  testthat::expect_gt(abs(mh$razao_tobit - mh$probit_g1), 0.45)

  # Censura à direita e truncamento
  df_cens <- construir_dados_tobit(bt, n = 800L, b0 = 0.5, b1 = 1.5, sigma = 1.2, limite_c = 1.6, tipo = "censura")
  mc <- ajustar_censurada_dir(df_cens$x, df_cens$y, df_cens$cens)
  testthat::expect_true(mc$convergiu)
  testthat::expect_equal(mc$b1, 1.5, tolerance = 0.2)
  testthat::expect_lt(unname(stats::coef(mc$mqo_todos)[2L]), mc$b1 - 0.2)
  testthat::expect_lt(unname(stats::coef(mc$mqo_obs)[2L]), mc$b1 - 0.2)

  df_tr <- construir_dados_tobit(bt, n = 800L, b0 = 0.5, b1 = 1.5, sigma = 1.2, limite_c = 1.6, tipo = "truncamento")
  mtr <- ajustar_truncada_dir(df_tr$x, df_tr$y, limite_c = 1.6)
  testthat::expect_true(mtr$convergiu)
  testthat::expect_equal(mtr$b1, 1.5, tolerance = 0.25)
  testthat::expect_lt(unname(stats::coef(mtr$mqo)[2L]), mtr$b1 - 0.2)

  # Preservação da amostra ao variar n
  t200 <- construir_dados_tobit(bt, n = 200L, tipo = "canto")
  t400 <- construir_dados_tobit(bt, n = 400L, tipo = "canto")
  testthat::expect_identical(t200$y, t400$y[seq_len(200L)])
})

testthat::test_that("Aba 4: Heckit em 2 estágios, seleção exógena vs. endógena, exclusão e EP corrigido vs. ingênuo", {
  bh <- gerar_base_heckit(n_max = 1200L, semente = 99L)
  df_h <- construir_dados_heckit(bh, n = 1000L, b0 = 2.0, b1 = 1.0, g0 = -0.1, g1 = 0.85, gz = 0.9, rho = 0.82)
  hk_com <- ajustar_heckit(df_h, usar_exclusao = TRUE)
  hk_sem <- ajustar_heckit(df_h, usar_exclusao = FALSE)

  testthat::expect_equal(hk_com$b1, 1.0, tolerance = 0.18)
  testthat::expect_lt(unname(stats::coef(hk_com$mqo_ing)[2L]), 0.80)
  testthat::expect_gt(abs(hk_sem$corr_x_lam), 0.95)
  testthat::expect_gt(hk_sem$ep_2s[2L], hk_com$ep_2s[2L] * 1.8)
  # Sob rho alto, EP corrigido de Heckman > EP ingênuo do lm() de 2.º estágio
  testthat::expect_gt(hk_com$ep_2s[2L], hk_com$ep_ols2_ing[2L])

  # Seleção exógena (rho = 0): MQO nos selecionados permanece consistente
  df_exo <- construir_dados_heckit(bh, n = 1000L, b0 = 2.0, b1 = 1.0, g0 = -0.1, g1 = 0.85, gz = 0.9, rho = 0.0)
  hk_exo <- ajustar_heckit(df_exo, usar_exclusao = TRUE)
  testthat::expect_equal(unname(stats::coef(hk_exo$mqo_ing)[2L]), 1.0, tolerance = 0.15)
  testthat::expect_gt(hk_exo$p_lam, 0.05)

  # Preservação da amostra ao variar n
  h300 <- construir_dados_heckit(bh, n = 300L)
  h600 <- construir_dados_heckit(bh, n = 600L)
  testthat::expect_identical(h300$x, h600$x[seq_len(300L)])
  testthat::expect_identical(h300$s, h600$s[seq_len(300L)])
})

testthat::test_that("v0.3: teste PO nos dados reais, poder do LRT, Hessiana sem NaN e promessas do Tobit", {
  # Teste de chances proporcionais na Tab. 15.7 (x binário: irrestrito = saturado)
  af5 <- dados_ideologia_af(agrupar_3 = FALSE)
  m5 <- ajustar_logit_ordinal(af5$df$x, af5$df$y, k = 5L)
  l5 <- ajustar_logit_nao_proporcional(af5$df$x, af5$df$y, k = 5L, mod_po = m5)
  tab <- af5$tabela_contingencia
  g2_sat <- 2 * (sum(tab * log(tab / rowSums(tab))) - m5$log_lik)
  testthat::expect_equal(l5$gl_po, 3L)
  testthat::expect_equal(l5$lrt_po, g2_sat, tolerance = 1e-4)
  testthat::expect_equal(round(l5$lrt_po, 2), 5.31)
  testthat::expect_equal(round(l5$p_po, 2), 0.15)
  af3 <- dados_ideologia_af(agrupar_3 = TRUE)
  m3 <- ajustar_logit_ordinal(af3$df$x, af3$df$y, k = 3L)
  l3 <- ajustar_logit_nao_proporcional(af3$df$x, af3$df$y, k = 3L, mod_po = m3)
  testthat::expect_equal(l3$gl_po, 1L)
  testthat::expect_equal(round(l3$p_po, 2), 0.32)
  testthat::expect_equal(round(unname(stats::coef(m5$mqo)[2L]), 2), -1.35)
  testthat::expect_equal(round(unname(stats::coef(m3$mqo)[2L]), 2), -0.85)

  # "Experimente" (2): com Δβ = 0,4 e n = 300 o LRT de PO rejeita na grande maioria das amostras
  p_po <- purrr::map_dbl(1:40, function(r) {
    b <- gerar_base_ordinal(600L, semente = 1000L + r)
    d <- construir_dados_ordinal(b, n = 300L, beta = 1.2, violacao_po = 0.4, k = 4L)
    m <- ajustar_logit_ordinal(d$x, d$y, k = 4L)
    ajustar_logit_nao_proporcional(d$x, d$y, k = 4L, mod_po = m)$p_po
  })
  testthat::expect_gt(mean(p_po < 0.05), 0.75)

  # Hessiana não positiva definida: EP vira NA sem o aviso "NaNs produced"
  h_ruim <- matrix(c(1, 0, 0, -4), 2L, 2L)
  testthat::expect_no_warning(res_h <- ep_de_hessiana(h_ruim))
  testthat::expect_equal(res_h$ep[1L], 1)
  testthat::expect_true(is.na(res_h$ep[2L]))
  testthat::expect_no_warning(purrr::walk(1:15, function(r) {
    b <- gerar_base_ordinal(600L, semente = 2000L + r)
    s <- construir_dados_preditor_ordinal(b, n = 350L, beta_e = 1.8, concentracao_salto = 0.8)
    ajustar_preditor_ordinal_simplex(s$df$e_ord, s$df$y)
  }))

  # "Experimente" (1) da Aba 3: com β₀ = −1, APE ≈ MQO global e o COP não estima β₁ nem o APE condicional
  med <- purrr::map(1:40, function(r) {
    b <- gerar_base_tobit(600L, semente = 3000L + r)
    d <- construir_dados_tobit(b, n = 300L, b0 = -1, b1 = 1.5, sigma = 1.5)
    m <- ajustar_tobit(d$x, d$y)
    c(ape = m$ape_b1, mqo = unname(stats::coef(m$mqo)[2L]), apec = m$ape_cond, cop = unname(stats::coef(m$mqo_pos)[2L]))
  }) |>
    purrr::reduce(`+`) / 40
  testthat::expect_lt(abs(med[["ape"]] - med[["mqo"]]), 0.05)
  testthat::expect_gt(med[["cop"]], med[["apec"]] + 0.1)
  testthat::expect_lt(med[["cop"]], 1.5 - 0.5)

  # "Experimente" (3): com c = 1 o MQO fica perto de 0,9 e o MLE perto de 1,5
  med_c <- purrr::map(1:40, function(r) {
    b <- gerar_base_tobit(600L, semente = 3000L + r)
    d <- construir_dados_tobit(b, n = 300L, b0 = 0.5, b1 = 1.5, sigma = 1.5, limite_c = 1, tipo = "censura")
    m <- ajustar_censurada_dir(d$x, d$y, d$cens)
    c(mle = m$b1, mqo = unname(stats::coef(m$mqo_todos)[2L]))
  }) |>
    purrr::reduce(`+`) / 40
  testthat::expect_lt(abs(med_c[["mle"]] - 1.5), 0.08)
  testthat::expect_lt(abs(med_c[["mqo"]] - 0.9), 0.1)
})

testthat::test_that("sprintf_p formata tanto p < 0.0001 quanto p >= 0.0001 com prefixo completo", {
  testthat::expect_equal(sprintf_p(NA_real_), "p = —")
  testthat::expect_equal(sprintf_p(1e-6), if (identical(idioma_teste, "en")) "p < 0.0001" else "p < 0,0001")
  testthat::expect_equal(sprintf_p(0.0275), paste0("p = ", fmt_num(0.0275, 4L)))
})

testthat::test_that("Módulos Shiny renderizam gráficos, notas e tabelas HTML sem erro em claro e escuro", {
  modo_rv <- shiny::reactiveVal("light")

  shiny::testServer(mod_ordinal_server, args = list(modo = modo_rv), {
    session$setInputs(
      fonte_ord = "ideologia_af", agrupar_3 = FALSE, visao_af = "cat",
      k_cat = "4", n_obs = 250L, beta_true = 1.2, espalhamento = 1.0,
      violacao_po = 0.0, visao_ord = "cum", mostrar_livre = TRUE,
      n_pred = 300L, beta_e = 1.8, conc_salto = 0.75, sortear = 1L
    )
    session$flushReact(); session$elapse(300); session$flushReact()
    testthat::expect_true(nzchar(output$vb_beta))
    testthat::expect_true(nzchar(output$vb_or))
    testthat::expect_false(grepl("p = <", output$vb_lrt, fixed = TRUE))
    testthat::expect_false(grepl("p = <", output$nota_ord, fixed = TRUE))
    testthat::expect_false(is.null(output$tabela_ord))
    testthat::expect_false(is.null(output$grafico_ord))
    testthat::expect_match(as.character(output$tabela_ord$html), "<table", fixed = TRUE)
    testthat::expect_match(output$nota_ord, "5[.,]31")

    session$setInputs(agrupar_3 = TRUE, visao_af = "cum")
    session$flushReact(); session$elapse(300); session$flushReact()
    testthat::expect_match(output$vb_beta, "2[.,]258")

    modo_rv("dark")
    session$setInputs(fonte_ord = "simulacao", visao_ord = "cat")
    session$flushReact(); session$elapse(300); session$flushReact()
    testthat::expect_false(is.null(output$tabela_ord))
    testthat::expect_false(is.null(output$grafico_ord))

    session$setInputs(fonte_ord = "preditor_ord")
    session$flushReact(); session$elapse(300); session$flushReact()
    testthat::expect_true(nzchar(output$vb_lrt))
    testthat::expect_match(as.character(output$tabela_ord$html), "δ1", fixed = TRUE)
    testthat::expect_false(is.null(output$grafico_ord))
  })

  modo_rv("light")
  shiny::testServer(mod_multinomial_server, args = list(modo = modo_rv), {
    session$setInputs(
      tipo_pred = "vida_af", ref_cat = "3", n_obs = 240L,
      beta1 = -1.2, beta2 = 0.8, beta_attr = 1.1, alt_foco = "1", sortear = 1L
    )
    session$flushReact(); session$elapse(300); session$flushReact()
    testthat::expect_true(nzchar(output$vb_ll))
    testthat::expect_match(output$nota_mult, "15.7", fixed = TRUE)
    testthat::expect_match(as.character(output$tabela_mult$html), "1[.,]225")
    testthat::expect_false(is.null(output$grafico_mult))

    session$setInputs(ref_cat = "2")
    session$flushReact(); session$elapse(300); session$flushReact()
    testthat::expect_match(as.character(output$tabela_mult$html), "1[.,]712")

    modo_rv("dark")
    session$setInputs(tipo_pred = "ind", ref_cat = "3")
    session$flushReact(); session$elapse(300); session$flushReact()
    testthat::expect_match(as.character(output$tabela_mult$html), "<table", fixed = TRUE)
    testthat::expect_false(is.null(output$grafico_mult))

    session$setInputs(tipo_pred = "alt", ref_cat = "1")
    session$flushReact(); session$elapse(300); session$flushReact()
    testthat::expect_match(as.character(output$tabela_mult$html), "<table", fixed = TRUE)
    testthat::expect_false(is.null(output$grafico_mult))
  })

  modo_rv("light")
  shiny::testServer(mod_tobit_censura_server, args = list(modo = modo_rv), {
    session$setInputs(
      tipo_ldv = "canto", n_obs = 240L, b0_true = 0.3, b1_true = 1.5,
      sigma_true = 1.3, desvio_hurdle = 0.0, mostrar_cop = TRUE, limite_c = 2.0, sortear = 1L
    )
    session$flushReact(); session$elapse(300); session$flushReact()
    testthat::expect_true(nzchar(output$vb_b1_mle))
    testthat::expect_match(as.character(output$tabela_tobit$html), "COP", fixed = TRUE)
    testthat::expect_false(is.null(output$grafico_tobit))

    modo_rv("dark")
    session$setInputs(tipo_ldv = "censura")
    session$flushReact(); session$elapse(300); session$flushReact()
    testthat::expect_true(nzchar(output$vb_frac))
    testthat::expect_match(as.character(output$tabela_tobit$html), "<table", fixed = TRUE)
    testthat::expect_false(is.null(output$grafico_tobit))

    session$setInputs(tipo_ldv = "truncamento")
    session$flushReact(); session$elapse(300); session$flushReact()
    testthat::expect_true(nzchar(output$vb_extra))
    testthat::expect_match(as.character(output$tabela_tobit$html), "<table", fixed = TRUE)
    testthat::expect_false(is.null(output$grafico_tobit))
  })

  modo_rv("light")
  shiny::testServer(mod_heckit_alem_server, args = list(modo = modo_rv), {
    session$setInputs(
      n_obs = 400L, b1_true = 1.0, rho_true = 0.75, gz_true = 1.1,
      usar_exclusao = TRUE, sortear = 1L
    )
    session$flushReact(); session$elapse(300); session$flushReact()
    testthat::expect_true(nzchar(output$vb_heck))
    testthat::expect_false(grepl("p = <", as.character(output$tabela_heckit$html), fixed = TRUE))
    testthat::expect_match(as.character(output$tabela_heckit$html), "Heckman", fixed = TRUE)
    testthat::expect_false(is.null(output$grafico_heckit))

    modo_rv("dark")
    session$setInputs(usar_exclusao = FALSE)
    session$flushReact(); session$elapse(300); session$flushReact()
    testthat::expect_true(nzchar(output$vb_corr))
    testthat::expect_match(as.character(output$tabela_heckit$html), "<table", fixed = TRUE)
    testthat::expect_false(is.null(output$grafico_heckit))
    testthat::expect_match(output$nota_heckit, "Corr\\(X, λ̂\\)")

    # Com z no Probit mas γ_z = 0, o aviso usa o valor com debounce guardado no resultado
    session$setInputs(usar_exclusao = TRUE, gz_true = 0)
    session$flushReact(); session$elapse(300); session$flushReact()
    testthat::expect_match(output$nota_heckit, "Corr\\(X, λ̂\\)")
    session$setInputs(gz_true = 1.1)
    session$flushReact(); session$elapse(300); session$flushReact()
    testthat::expect_false(grepl("Corr(X, λ̂)", output$nota_heckit, fixed = TRUE))
  })
})

testthat::test_that("UI inglesa não vaza português nem vírgula decimal (detector validado em pt)", {
  old_wd <- getwd()
  on.exit(setwd(old_wd), add = TRUE)
  setwd(pasta_app)

  env_app <- new.env(parent = globalenv())
  sys.source("app.R", envir = env_app)
  html_ui <- as.character(htmltools::renderTags(env_app$ui)$html)

  marcadores_pt <- c(
    "Modelos ordinais", "Ordinais (", "Tamanho da amostra", "Nova amostra",
    "Entenda", "Cuidados", "Experimente", "Para ir além", "Referências",
    "Solução de canto", "Seleção amostral", "Razão de chances",
    "Vida após a morte", "Ideologia × partido", "(Org.)", "Em P. Zarembka"
  )
  achados <- purrr::keep(marcadores_pt, \(m) grepl(m, html_ui, fixed = TRUE))

  if (identical(idioma_teste, "en")) {
    testthat::expect_equal(achados, character(0))
    html_abas <- as.character(shiny::tagList(
      mod_ordinal_ui("t1"),
      mod_multinomial_ui("t2"),
      mod_tobit_censura_ui("t3"),
      mod_heckit_alem_ui("t4")
    ))
    texto_abas <- gsub("<[^>]+>", " ", html_abas)
    # Remove sobrenomes próprios com trema/acento (Bürkner) antes de checar diacríticos do português
    texto_sem_nomes <- gsub("Bürkner", "Burkner", texto_abas, fixed = TRUE)
    testthat::expect_false(grepl("[áàâãéêíóôõúçÁÀÂÃÉÊÍÓÔÕÚÇ]", texto_sem_nomes))
    texto_sem_milhar <- gsub("\\b[0-9]{1,3},[0-9]{3}\\b", "", texto_sem_nomes)
    testthat::expect_false(grepl("[0-9],[0-9]", texto_sem_milhar))
  } else {
    testthat::expect_gte(length(achados), 14L)
  }
})

testthat::test_that("Auditoria estática: AST, pacotes do Dockerfile, sem laços/apply/<<- e sem divisores no corpo", {
  arqs <- c(file.path(pasta_app, "app.R"), modulos)
  linhas_por_arq <- purrr::map(arqs, readLines, warn = FALSE, encoding = "UTF-8")
  txt <- paste(unlist(linhas_por_arq), collapse = "\n")

  testthat::expect_false(grepl("\\bbase::", txt))
  testthat::expect_false(grepl("<<-", txt, fixed = TRUE))
  testthat::expect_false(grepl("\\bpurrr::map_df[rc]?\\b", txt))

  proibidos <- c("for", "while", "repeat", "lapply", "sapply", "vapply", "apply", "Reduce", "Map", "Filter")
  pkgs_permitidos <- c("shiny", "htmltools", "bslib", "ggplot2", "purrr", "scales",
                       "withr", "yaml", "stats", "utils", "grDevices", "graphics")

  purrr::walk(arqs, function(arq) {
    pd <- utils::getParseData(parse(arq, keep.source = TRUE, encoding = "UTF-8"))
    pkgs <- unique(pd$text[pd$token == "SYMBOL_PACKAGE"])
    testthat::expect_equal(setdiff(pkgs, pkgs_permitidos), character(0))

    toks <- pd$text[pd$token %in% c("FOR", "WHILE", "REPEAT", "SYMBOL_FUNCTION_CALL")]
    testthat::expect_equal(intersect(toks, proibidos), character(0))
  })

  testthat::expect_true(all(purrr::map_lgl(linhas_por_arq, \(ls) any(grepl("Autor:\\s+Thiago Meireles", ls)))))
  corpo <- paste(unlist(purrr::map(linhas_por_arq, \(ls) if (length(ls) > 15L) ls[16:length(ls)] else character(0))), collapse = "\n")
  testthat::expect_false(grepl("#\\s*[=-]{10,}", corpo))
})
