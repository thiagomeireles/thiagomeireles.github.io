# =============================================================================
# Script:  test-qui-quadrado.R (testes do app Qui-quadrado de aderência e independência)
# Autor:  Thiago Meireles
# Atualizado: 2026-12-08
#
# Entrada:
#   - _app_scripts/apps/comum/utilitarios.R
#   - _app_scripts/apps/qui-quadrado/modulos/*.R
# Saída:
#   - resultado dos testes no console (testthat)
#
# Uso: Rscript _app_scripts/testes/test-qui-quadrado.R [pt|en]
# Fica fora da pasta do app porque montar_apps.R copia a pasta inteira para o Space.
# =============================================================================

pacman::p_load(testthat, here, shiny, purrr, withr)

args <- commandArgs(trailingOnly = TRUE)
Sys.setenv(APP_IDIOMA = if (length(args) > 0) args[1] else "pt")

pasta_app <- here::here("_app_scripts", "apps", "qui-quadrado")
modulos <- sort(list.files(file.path(pasta_app, "modulos"), pattern = "\\.R$", full.names = TRUE))
modulos <- c(modulos[basename(modulos) == "dados.R"], modulos[basename(modulos) != "dados.R"])
c(list.files(here::here("_app_scripts", "apps", "comum"), pattern = "\\.R$", full.names = TRUE), modulos) |>
  purrr::walk(source)

testthat::test_that("Aba 1: calcular_aderencia reproduz Morettin & Bussab Exs. 14.1, 14.4 e 14.5 e trata contagens zero", {
  pr <- presets_aderencia()

  # Ex. 14.1: 300 lançamentos do dado (soma exata dos quadrados = 448, chi2 = 8,96)
  r141 <- calcular_aderencia(pr$mb_14_1$o, pr$mb_14_1$p0, n_par_est = 0L, alpha = 0.05)
  testthat::expect_equal(r141$n, 300)
  testthat::expect_equal(r141$e, rep(50, 6))
  testthat::expect_equal(r141$chi2, 8.96, tolerance = 1e-12)
  testthat::expect_equal(r141$gl, 5L)
  testthat::expect_equal(round(r141$valor_p, 4), 0.1107)
  testthat::expect_false(r141$rejeita)

  # Ex. 14.4: 150 acidentes nos 5 dias úteis
  r144_05 <- calcular_aderencia(pr$mb_14_4$o, pr$mb_14_4$p0, n_par_est = 0L, alpha = 0.05)
  r144_10 <- calcular_aderencia(pr$mb_14_4$o, pr$mb_14_4$p0, n_par_est = 0L, alpha = 0.10)
  testthat::expect_equal(round(r144_05$chi2, 4), 7.9333)
  testthat::expect_equal(r144_05$gl, 4L)
  testthat::expect_equal(round(r144_05$valor_p, 4), 0.0941)
  testthat::expect_false(r144_05$rejeita)
  testthat::expect_true(r144_10$rejeita)

  # Exs. 6.17 e 14.5: Rutherford e Geiger (Poisson com lambda estimado)
  r145_m1 <- calcular_aderencia(pr$mb_14_5$o, pr$mb_14_5$p0, n_par_est = 1L, alpha = 0.05)
  r145_m0 <- calcular_aderencia(pr$mb_14_5$o, pr$mb_14_5$p0, n_par_est = 0L, alpha = 0.05)
  testthat::expect_equal(r145_m1$n, 2608)
  testthat::expect_equal(round(r145_m1$chi2, 2), 12.88)
  testthat::expect_equal(r145_m1$gl, 9L)
  testthat::expect_equal(r145_m0$gl, 10L)
  testthat::expect_equal(round(r145_m1$valor_p, 4), 0.1680)
  testthat::expect_equal(round(r145_m0$valor_p, 4), 0.2304)
  testthat::expect_equal(r145_m1$n_menor_5, 0L)

  # G^2 seguro quando alguma categoria observada é zero
  r_zero <- calcular_aderencia(c(12, 0, 6), rep(1 / 3, 3L), n_par_est = 0L)
  testthat::expect_true(is.finite(r_zero$g2))
  testthat::expect_equal(r_zero$chi2, 12)
})

testthat::test_that("Aba 2: calcular_contingencia e gamma ordinal reproduzem A&F Cap. 8 e M&B Cap. 4/14", {
  pr <- presets_contingencia()

  # A&F Exs. 8.1/8.3/8.4: Sexo x Partido (2x3, n = 2771)
  r81 <- calcular_contingencia(pr$af_8_1$mat, pr$af_8_1$linhas, pr$af_8_1$colunas)
  testthat::expect_equal(r81$n, 2771)
  testthat::expect_equal(round(r81$chi2, 3), 16.202)
  testthat::expect_equal(round(r81$g2, 3), 16.273)
  testthat::expect_equal(r81$gl, 2L)
  testthat::expect_equal(round(r81$valor_p, 4), 0.0003)
  z_dem_f <- r81$grade$stdres[r81$grade$i == 1 & r81$grade$j == 1]
  z_dem_m <- r81$grade$stdres[r81$grade$i == 2 & r81$grade$j == 1]
  testthat::expect_equal(round(z_dem_f, 2), 4.02)
  testthat::expect_equal(round(z_dem_f, 1), 4.0)
  testthat::expect_equal(z_dem_f, -z_dem_m, tolerance = 1e-12)

  # A&F Ex. 8.5: Papéis de gênero 1977 vs 2006 (2x2, chi2 = z^2)
  r85 <- calcular_contingencia(pr$af_8_5$mat, pr$af_8_5$linhas, pr$af_8_5$colunas)
  testthat::expect_equal(r85$n, 3471)
  testthat::expect_equal(round(r85$chi2, 2), 307.57)
  testthat::expect_equal(round(r85$chi2, 1), 307.6)
  testthat::expect_equal(r85$grade$stdres^2, rep(r85$chi2, 4L), tolerance = 1e-10)
  testthat::expect_equal(round(r85$or_2x2, 2), 3.45)

  # M&B Ex. 14.2: Humanas vs Biológicas (2x5, n = 200)
  r142 <- calcular_contingencia(pr$mb_14_2$mat, pr$mb_14_2$linhas, pr$mb_14_2$colunas)
  testthat::expect_equal(round(r142$chi2, 3), 9.094)
  testthat::expect_equal(r142$gl, 4L)
  testthat::expect_equal(round(r142$valor_p, 4), 0.0588)
  testthat::expect_false(r142$rejeita)

  # M&B Exs. 4.3 e 14.8: Cooperativas x Estado (3x4, n = 1551)
  r148 <- calcular_contingencia(pr$mb_14_8$mat, pr$mb_14_8$linhas, pr$mb_14_8$colunas)
  testthat::expect_equal(r148$n, 1551)
  testthat::expect_equal(round(r148$chi2, 2), 173.38)
  testthat::expect_equal(r148$gl, 6L)
  testthat::expect_equal(round(r148$coef_c, 3), 0.317)
  testthat::expect_equal(round(r148$coef_t, 3), 0.136)
  testthat::expect_equal(round(r148$cramer_v, 3), 0.236)

  # A&F Exs. 8.7–8.9: Renda x Felicidade (3x3 ordinal, n = 157)
  r87 <- calcular_contingencia(pr$af_8_7$mat, pr$af_8_7$linhas, pr$af_8_7$colunas, ordinal = TRUE)
  testthat::expect_equal(round(r87$chi2, 2), 3.82)
  testthat::expect_equal(round(r87$valor_p, 4), 0.4315)
  testthat::expect_false(r87$rejeita)
  testthat::expect_equal(r87$gamma$c_pares, 2784)
  testthat::expect_equal(r87$gamma$d_pares, 1749)
  testthat::expect_equal(round(r87$gamma$gamma, 3), 0.228)
  testthat::expect_equal(round(r87$gamma$ep, 4), 0.1139)
  testthat::expect_equal(round(r87$gamma$z_stat, 2), 2.01)
  testthat::expect_equal(round(r87$gamma$valor_p, 4), 0.0449)

  # A&F Tabela 8.19: dependência não monótona (gamma = 0 com chi2 = 100)
  r819 <- calcular_contingencia(pr$af_8_19$mat, pr$af_8_19$linhas, pr$af_8_19$colunas, ordinal = TRUE)
  testthat::expect_equal(r819$gamma$c_pares, 1250)
  testthat::expect_equal(r819$gamma$d_pares, 1250)
  testthat::expect_equal(r819$gamma$gamma, 0)
  testthat::expect_equal(r819$chi2, 100)

  # Invariância de permutação no nominal e totais fixos na homogeneidade
  m_perm <- pr$mb_14_8$mat[c(3, 1, 2), c(4, 2, 1, 3)]
  r_perm <- calcular_contingencia(m_perm, pr$mb_14_8$linhas, pr$mb_14_8$colunas)
  testthat::expect_equal(r_perm$chi2, r148$chi2, tolerance = 1e-12)
  testthat::expect_equal(r_perm$g2, r148$g2, tolerance = 1e-12)

  m_hom <- withr::with_seed(2026, sortear_tabela(180L, forca = 0.4, desenho = "homog"))
  testthat::expect_equal(rowSums(m_hom), c(60, 60, 60))
})

testthat::test_that("Aba 3: K-S e correlação reproduzem M&B Exs. 14.6, 14.8, 14.9 e 4.4", {
  # K-S no Ex. 14.6 (30 valores contra N(10, 5^2))
  r_ks <- calcular_ks_amostra(dados_mb_14_6(), media0 = 10, dp0 = 5, alpha = 0.05)
  testthat::expect_equal(r_ks$n, 30L)
  testthat::expect_equal(r_ks$d_stat, r_ks$d_calc, tolerance = 1e-12)
  testthat::expect_equal(round(r_ks$d_stat, 4), 0.1163)
  testthat::expect_equal(round(r_ks$d_mb, 4), 0.1044)
  testthat::expect_equal(r_ks$x_mb, 14.75)
  testthat::expect_equal(round(r_ks$valor_p, 4), 0.7690)
  testthat::expect_false(r_ks$rejeita)

  # Correlação no Ex. 14.9 (5 agentes)
  pr_c <- presets_correlacao()
  rc_149 <- calcular_corr_teste(pr_c$mb_14_9$x, pr_c$mb_14_9$y, rho0 = 0, alpha = 0.05)
  ct_149 <- stats::cor.test(pr_c$mb_14_9$x, pr_c$mb_14_9$y)
  testthat::expect_equal(rc_149$r, 0.95, tolerance = 1e-12)
  testthat::expect_equal(rc_149$gl, 3L)
  testthat::expect_equal(rc_149$t_stat, unname(ct_149$statistic), tolerance = 1e-12)
  testthat::expect_equal(rc_149$ic_fisher, as.numeric(ct_149$conf.int), tolerance = 1e-10)

  # Correlação no Ex. 4.4 (10 agentes)
  rc_44 <- calcular_corr_teste(pr_c$mb_4_4$x, pr_c$mb_4_4$y)
  testthat::expect_equal(round(rc_44$r, 4), 0.8768)
  testthat::expect_equal(round(rc_44$t_stat, 3), 5.157)
  testthat::expect_equal(round(rc_44$ic_fisher, 3), c(0.552, 0.971))

  # Ex. 14.8 da seção 14.5 (resumo: n = 28, r = 0,65, H0: rho = 0,50)
  rc_148 <- calcular_corr_resumo(r = 0.65, n = 28L, rho0 = 0.50, alpha = 0.05)
  testthat::expect_false(rc_148$usa_t)
  testthat::expect_equal(round(rc_148$xi, 4), 0.7753)
  testthat::expect_equal(round(rc_148$xi0, 4), 0.5493)
  testthat::expect_equal(rc_148$ep_xi, 0.20, tolerance = 1e-12)
  testthat::expect_equal(round(rc_148$z_xi, 3), 1.130)
  testthat::expect_equal(round(rc_148$valor_p_ativo, 4), 0.2585)
})

testthat::test_that("Aba 4: comparar_fisher_qui2 verifica fronteira de decisão, Ex. 7.9, dama do chá e escala × k", {
  # Fronteira (2, 7; 6, 2): chi2 sem correção rejeita a 5%, Yates e Fisher não rejeitam
  rf_17 <- comparar_fisher_qui2(2, 7, 6, 2, alt = "bilateral", alpha = 0.05)
  testthat::expect_lt(rf_17$min_esp, 5)
  testthat::expect_true(rf_17$rej_qui2)
  testthat::expect_false(rf_17$rej_yates)
  testthat::expect_false(rf_17$rej_fisher)
  testthat::expect_equal(rf_17$z_stat^2, rf_17$chi2, tolerance = 1e-12)
  testthat::expect_equal(sum(rf_17$hiper_df$prob), 1, tolerance = 1e-12)
  testthat::expect_equal(sum(rf_17$hiper_df$prob[rf_17$hiper_df$na_cauda]), rf_17$p_fisher, tolerance = 1e-10)

  # Multiplicar células por 3 preserva dif_p e OR e triplica chi2 e G^2
  rf_51 <- comparar_fisher_qui2(6, 21, 18, 6, alt = "bilateral", alpha = 0.05)
  testthat::expect_equal(rf_51$dif_p, rf_17$dif_p, tolerance = 1e-12)
  testthat::expect_equal(rf_51$or_est, rf_17$or_est, tolerance = 1e-12)
  testthat::expect_equal(rf_51$chi2, 3 * rf_17$chi2, tolerance = 1e-12)
  testthat::expect_equal(rf_51$g2, 3 * rf_17$g2, tolerance = 1e-12)

  # A&F Ex. 7.9 (HIV: 10, 18; 1, 22): hipergeométrica assimétrica
  rf_79 <- comparar_fisher_qui2(10, 18, 1, 22, alt = "maior", alpha = 0.05)
  testthat::expect_equal(round(rf_79$min_esp, 2), 4.96)
  testthat::expect_equal(round(rf_79$p_fisher, 4), 0.0068)
  testthat::expect_equal(round(rf_79$p_fisher_bilat, 4), 0.0075)
  testthat::expect_false(isTRUE(all.equal(rf_79$p_fisher_bilat, 2 * rf_79$p_fisher)))
  testthat::expect_equal(sum(rf_79$hiper_df$prob[rf_79$hiper_df$na_cauda]), rf_79$p_fisher, tolerance = 1e-12)

  # Dama do chá (3, 1; 1, 3) e acerto perfeito (4, 0; 0, 4) com Haldane-Anscombe
  rf_cha3 <- comparar_fisher_qui2(3, 1, 1, 3, alt = "maior")
  rf_cha4 <- comparar_fisher_qui2(4, 0, 0, 4, alt = "maior")
  testthat::expect_equal(rf_cha3$p_fisher, 17 / 70, tolerance = 1e-12)
  testthat::expect_equal(rf_cha4$p_fisher, 1 / 70, tolerance = 1e-12)
  testthat::expect_true(rf_cha4$or_haldane)
  testthat::expect_true(all(is.finite(rf_cha4$ic_or)))
})

testthat::test_that("mod_aderencia_server funciona em presets, simulação e duas visões preservando amostra", {
  shiny::testServer(mod_aderencia_server, args = list(modo = shiny::reactiveVal("light")), {
    session$setInputs(preset_ad = "mb_14_1", n_lanc = 120, n_par_est = 0, alpha_ad = 0.05, vis_ad = "barras", sortear = 0)
    testthat::expect_equal(res()$chi2, 8.96, tolerance = 1e-12)
    testthat::expect_no_error(output$vb_chi2_ad)
    testthat::expect_no_error(output$grafico_ad)
    testthat::expect_no_error(output$tabela_ad)
    testthat::expect_no_error(output$leitura_ad)

    # Trocar visualização para curva e preset mb_14_5
    session$setInputs(preset_ad = "mb_14_5", n_par_est = 1, vis_ad = "curva")
    session$flushReact()
    testthat::expect_equal(res()$gl, 9L)
    testthat::expect_no_error(output$grafico_ad)
    session$setInputs(n_par_est = 0)
    testthat::expect_equal(res()$gl, 10L)

    # Modo simulado preserva contagens ao variar m ou alpha
    session$setInputs(preset_ad = "sim_honesto", n_lanc = 90)
    session$elapse(250)
    o_antes <- res()$o
    session$setInputs(n_par_est = 1, alpha_ad = 0.01, vis_ad = "barras")
    testthat::expect_identical(res()$o, o_antes)
    # Sem parâmetro estimado em p0, o m do controle é ignorado
    testthat::expect_equal(res()$gl, 5L)
    testthat::expect_no_error(output$grafico_ad)
  })
})

testthat::test_that("mod_contingencia_server funciona em tabelas nominais, ordinais, simulação e 3 gráficos", {
  modo_rv <- shiny::reactiveVal("dark")
  shiny::testServer(mod_contingencia_server, args = list(modo = modo_rv), {
    session$setInputs(
      preset_ct = "af_8_1", desenho_tab = "indep", forca_assoc = 0.5, n_tab = 180,
      sortear_ct = 0, vis_ct = "stdres", alpha_ct = 0.05
    )
    testthat::expect_equal(res()$gl, 2L)
    testthat::expect_no_error(output$vb_chi2_ct)
    testthat::expect_no_error(output$grafico_ct)
    testthat::expect_no_error(output$tabela_ct)

    # Ordinal e visões contrib / cond
    session$setInputs(preset_ct = "af_8_7", vis_ct = "cond")
    testthat::expect_true(res()$ordinal)
    testthat::expect_equal(res()$gamma$c_pares, 2784)
    testthat::expect_no_error(output$grafico_ct)
    testthat::expect_no_error(output$tabela_ct)

    session$setInputs(preset_ct = "sim_3x3", desenho_tab = "homog", vis_ct = "contrib")
    session$elapse(250)
    m_antes <- res()$mat
    testthat::expect_equal(rowSums(m_antes), c(60, 60, 60))
    session$setInputs(alpha_ct = 0.01, vis_ct = "stdres")
    testthat::expect_identical(res()$mat, m_antes)
    testthat::expect_no_error(output$grafico_ct)
  })
})

testthat::test_that("mod_ks_corr_server funciona em presets, Q-Q, resumo de Fisher e preserva base simulada", {
  shiny::testServer(mod_ks_corr_server, args = list(modo = shiny::reactiveVal("light")), {
    session$setInputs(
      preset_ks = "mb_14_6", n_ks = 40, sim_ks = 0, vis_ks = "ecdf", alpha_ks = 0.05,
      preset_corr = "mb_14_9", rho_c = 0.35, n_c = 30, sim_c = 0, rho0_c = 0, alpha_c = 0.05
    )
    testthat::expect_equal(ks_res()$n, 30L)
    testthat::expect_equal(corr_res()$r, 0.95, tolerance = 1e-12)
    testthat::expect_no_error(output$grafico_ks)
    testthat::expect_no_error(output$grafico_corr)
    testthat::expect_no_error(output$tabela_ks)
    testthat::expect_no_error(output$tabela_corr)

    # Q-Q e resumo de Fisher (Ex. 14.8 seção 14.5)
    session$setInputs(vis_ks = "qq", preset_corr = "mb_14_8_corr", rho0_c = 0.50)
    session$flushReact()
    testthat::expect_false(corr_res()$usa_t)
    testthat::expect_no_error(output$grafico_ks)
    testthat::expect_no_error(output$grafico_corr)

    # Estender n_ks e n_c preserva o prefixo sorteado
    session$setInputs(preset_ks = "sim_assim", n_ks = 30, preset_corr = "sim_biv", n_c = 25)
    session$elapse(250)
    b_ks_1 <- base_ks()
    b_cr_1 <- base_corr()$z1
    session$setInputs(n_ks = 60, n_c = 50, rho_c = 0.60)
    session$elapse(250)
    testthat::expect_identical(base_ks(), b_ks_1)
    testthat::expect_identical(base_corr()$z1, b_cr_1)
    testthat::expect_no_error(output$grafico_ks)
    testthat::expect_no_error(output$grafico_corr)
  })
})

testthat::test_that("mod_alem_qui2_server funciona em presets, multiplicação × 3 e valida margens nulas", {
  shiny::testServer(mod_alem_qui2_server, args = list(modo = shiny::reactiveVal("dark")), {
    session$setInputs(
      preset_2x2 = "fronteira_17", c_a = 2, c_b = 7, c_c = 6, c_d = 2,
      mult3 = 0, restaurar_2x2 = 0, alt_2x2 = "bilateral", alpha_2x2 = 0.05
    )
    testthat::expect_true(res()$rej_qui2)
    testthat::expect_false(res()$rej_fisher)
    testthat::expect_no_error(output$vb_fisher_2x2)
    testthat::expect_no_error(output$grafico_hiper)
    testthat::expect_no_error(output$tabela_fisher)
    testthat::expect_no_error(output$alerta_fisher)

    # Preset HIV Ex. 7.9
    session$setInputs(preset_2x2 = "af_7_9", c_a = 10, c_b = 18, c_c = 1, c_d = 22, alt_2x2 = "maior")
    session$flushReact()
    testthat::expect_equal(round(res()$p_fisher, 4), 0.0068)
    testthat::expect_no_error(output$grafico_hiper)

    # Validação silenciosa quando uma linha é zero
    session$setInputs(c_a = 0, c_b = 0)
    testthat::expect_error(res(), class = "shiny.silent.error")
  })
})

testthat::test_that("app.R e _data/apps.yml carregam sem vazamento de idioma", {
  temas <- yaml::read_yaml(here::here("_data", "apps.yml"))
  entrada <- purrr::detect(temas, \(x) identical(x$slug, "qui-quadrado"))
  testthat::expect_false(is.null(entrada))
  testthat::expect_null(entrada$revisao)
  testthat::expect_identical(entrada$slug_en, "chi-squared")
  testthat::expect_identical(entrada$atualizado, "2026-12-08")
  testthat::expect_true(file.exists(here::here("apps", "qui-quadrado", "index.html")))
  testthat::expect_true(file.exists(here::here("apps", "en", "chi-squared", "index.html")))

  amb <- new.env(parent = globalenv())
  app_obj <- withr::with_dir(pasta_app, source("app.R", local = amb)$value)
  testthat::expect_s3_class(app_obj, "shiny.appobj")
})


testthat::test_that("v0.3: notas recalculadas, valor-p sem '= <', gráfico t na correlação e IC traduzido", {
  # Notas da Aba 4 (valores-p exatos dos presets de fronteira)
  f17 <- comparar_fisher_qui2(2, 7, 6, 2, alt = "bilateral")
  testthat::expect_equal(round(c(f17$p_qui2, f17$p_fisher, f17$p_yates), 4), c(0.0295, 0.0567, 0.0912))
  f16 <- comparar_fisher_qui2(1, 7, 6, 2, alt = "bilateral")
  testthat::expect_equal(round(c(f16$p_qui2, f16$p_fisher, f16$p_yates), 4), c(0.0117, 0.0406, 0.0438))
  testthat::expect_true(grepl(fmt_num(0.0295, 4), presets_2x2()$fronteira_17$nota, fixed = TRUE))

  # IC de Fisher do Ex. 14.8 (seção 14.5) e valor-p unilateral do livro
  c148 <- calcular_corr_resumo(0.65, 28L, rho0 = 0.5)
  testthat::expect_equal(round(c148$ic_fisher, 3), c(0.366, 0.823))
  testthat::expect_equal(round(c148$valor_p_xi / 2, 4), 0.1292)

  # sprintf_p evita "valor-p = < 0,0001"
  txt <- sprintf_p(tr("valor-p = %s", "p-value = %s"), fmt_p_app(1e-8))
  testthat::expect_false(grepl("= <", txt, fixed = TRUE))
  testthat::expect_true(grepl("< 0", txt, fixed = TRUE))
  testthat::expect_identical(sprintf_p("p = %s", fmt_p_app(0.5)), sprintf("p = %s", fmt_p_app(0.5)))

  # Correlação em modo resumo: com rho0 = 0 a decisão e o gráfico usam o T exato
  shiny::testServer(mod_ks_corr_server, args = list(modo = shiny::reactiveVal("light")), {
    session$setInputs(preset_ks = "mb_14_6", vis_ks = "ecdf", alpha_ks = 0.05, preset_corr = "mb_14_8_corr", rho0_c = 0, alpha_c = 0.05)
    session$elapse(250)
    testthat::expect_true(corr_res()$usa_t)
    testthat::expect_no_error(output$grafico_corr)
    session$setInputs(rho0_c = 0.5)
    testthat::expect_false(corr_res()$usa_t)
    testthat::expect_no_error(output$grafico_corr)
  })

  # IC da razão de chances com nível e tradução
  shiny::testServer(mod_alem_qui2_server, args = list(modo = shiny::reactiveVal("light")), {
    session$setInputs(preset_2x2 = "af_7_9", c_a = 10, c_b = 18, c_c = 1, c_d = 22, alt_2x2 = "maior", alpha_2x2 = 0.05, mult3 = 0, restaurar_2x2 = 0)
    testthat::expect_true(startsWith(output$vb_or_2x2_sub, tr("IC 95%", "95% CI")))
  })

  # Português vazando no HTML em inglês (o detector precisa achar os marcadores em pt)
  marcadores <- c("valor-p", "Decisão", "Atenção", " não ", "Rejeitar", "Exemplo", "ção ", "IC ")
  html <- paste(
    as.character(mod_aderencia_ui("a")), as.character(mod_contingencia_ui("b")),
    as.character(mod_ks_corr_ui("c")), as.character(mod_alem_qui2_ui("d")),
    unlist(purrr::map(presets_aderencia(), "nota")), unlist(purrr::map(presets_contingencia(), "nota")),
    unlist(purrr::map(presets_ks(), "nota")), unlist(purrr::map(presets_correlacao(), "nota")),
    unlist(purrr::map(presets_2x2(), "nota")),
    collapse = " "
  )
  achados <- marcadores[purrr::map_lgl(marcadores, \(m) grepl(m, html, fixed = TRUE))]
  if (identical(idioma, "en")) {
    testthat::expect_identical(achados, character(0))
  } else {
    testthat::expect_true(length(achados) >= 5L)
  }
})
