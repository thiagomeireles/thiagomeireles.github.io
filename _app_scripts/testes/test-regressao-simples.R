# =============================================================================
# Script:  test-regressao-simples.R (testes do app Regressão linear simples)
# Autor:  Thiago Meireles
# Atualizado: 2026-12-18
#
# Entrada:
#   - _app_scripts/apps/comum/utilitarios.R
#   - _app_scripts/apps/regressao-simples/modulos/*.R
# Saída:
#   - resultado dos testes no console (testthat)
#
# Uso: Rscript _app_scripts/testes/test-regressao-simples.R [pt|en]
# Fica fora da pasta do app porque montar_apps.R copia a pasta inteira para o Space.
# =============================================================================

pacman::p_load(testthat, here, shiny, purrr, withr, yaml, htmltools)

args <- commandArgs(trailingOnly = TRUE)
Sys.setenv(APP_IDIOMA = if (length(args) > 0) args[1] else "pt")

pasta_app <- here::here("_app_scripts", "apps", "regressao-simples")
modulos <- sort(list.files(file.path(pasta_app, "modulos"), pattern = "\\.R$", full.names = TRUE))
modulos <- c(modulos[basename(modulos) == "dados.R"], modulos[basename(modulos) != "dados.R"])
c(list.files(here::here("_app_scripts", "apps", "comum"), pattern = "\\.R$", full.names = TRUE), modulos) |>
  purrr::walk(source)

testthat::test_that("Abas 1 e 2: calcular_mqo_completo e faixas reproduzem Morettin e Bussab Cap. 16", {
  pr1 <- presets_mqo()
  pr2 <- presets_inferencia()

  # Exs. 16.1–16.7 (pp. 455–468, n = 20): tempo de reação x idade
  r_mb <- calcular_mqo_completo(pr1$mb_16_1_reacao$df, alpha = 0.05)
  testthat::expect_equal(r_mb$n, 20L)
  testthat::expect_equal(r_mb$x_bar, 30, tolerance = 1e-12)
  testthat::expect_equal(r_mb$y_bar, 107.5, tolerance = 1e-12)
  testthat::expect_equal(r_mb$sxx, 1000, tolerance = 1e-12)
  testthat::expect_equal(r_mb$sxy, 900, tolerance = 1e-12)
  testthat::expect_equal(r_mb$syy, 1373, tolerance = 1e-12)
  testthat::expect_equal(r_mb$alpha_hat, 80.50, tolerance = 1e-12)
  testthat::expect_equal(r_mb$beta_hat, 0.90, tolerance = 1e-12)
  testthat::expect_equal(r_mb$sq_reg, 810, tolerance = 1e-12)
  testthat::expect_equal(r_mb$sq_res, 563, tolerance = 1e-12)
  testthat::expect_equal(r_mb$sq_tot, 1373, tolerance = 1e-12)
  testthat::expect_equal(round(r_mb$qm_res, 2), 31.28)
  testthat::expect_equal(round(r_mb$s_e, 2), 5.59)
  testthat::expect_equal(round(r_mb$s_y, 2), 8.50)
  testthat::expect_equal(round(r_mb$r2, 4), 0.5899)
  testthat::expect_equal(round(r_mb$f_val, 2), 25.90)
  testthat::expect_equal(round(r_mb$t_beta0, 2), 5.09)
  testthat::expect_equal(round(r_mb$t_alpha, 2), 14.77)
  testthat::expect_equal(r_mb$t_beta0^2, r_mb$f_val, tolerance = 1e-11)
  testthat::expect_equal(r_mb$t_corr, r_mb$t_beta0, tolerance = 1e-11)
  testthat::expect_equal(r_mb$soma_res, 0, tolerance = 1e-12)
  testthat::expect_equal(r_mb$soma_x_res, 0, tolerance = 1e-12)
  testthat::expect_equal(sum(r_mb$df$h_ii), 2, tolerance = 1e-12)
  testthat::expect_equal(round(r_mb$ic_alpha, 2), c(69.05, 91.95))
  # Ex. 16.4 (p. 464): cálculo exato 0,90 +/- 2,1009 * 5,5927 / sqrt(1000) = [0,53; 1,27]
  testthat::expect_equal(round(r_mb$ic_beta, 2), c(0.53, 1.27))
  testthat::expect_equal(round(r_mb$t_crit * r_mb$ep_beta, 4), 0.3716)

  # Ex. 16.7 Tabela 16.4 (p. 468): 8.ª linha (25 anos, Y = 101) tem sinal negativo
  testthat::expect_equal(round(r_mb$df$residuo[8L], 1), -2.0)
  testthat::expect_equal(round(r_mb$df$z_pad[8L], 2), -0.36)
  testthat::expect_equal(round(r_mb$df$r_stud[8L], 2), -0.37)
  # Ex. 16.7 (p. 470): Shapiro-Wilk não rejeita a normalidade com n = 20
  testthat::expect_equal(round(stats::shapiro.test(r_mb$df$residuo)$p.value, 2), 0.22)

  # Ex. 16.11 (pp. 480–481): mesmos grupos do livro (7, 6, 7), mas y_D = 113 (o livro imprime 112 e a0 = 88,3)
  rr_mb <- reta_resistente_mb(pr1$mb_16_1_reacao$df$x, pr1$mb_16_1_reacao$df$y)
  testthat::expect_equal(rr_mb$b0, 0.65, tolerance = 1e-12)
  testthat::expect_equal(rr_mb$a0, 262 / 3, tolerance = 1e-12)

  # Ex. 16.6 (p. 466) e Prob. 16.37 (p. 535): estimação e predição em z = 28 anos
  fx_28 <- calcular_faixas_inferencia(r_mb, z_pred = 28, alpha = 0.05)
  testthat::expect_false(fx_28$extrapolado)
  testthat::expect_equal(fx_28$y_hat_z, 105.70, tolerance = 1e-12)
  testthat::expect_equal(round(fx_28$ic_z, 2), c(102.97, 108.43))
  testthat::expect_equal(round(fx_28$ip_z, 2), c(93.64, 117.76))

  # Ex. 16.8 (p. 471, Draper e Smith, n = 25): vapor x temperatura
  r_168 <- calcular_mqo_completo(pr1$mb_16_8_vapor$df)
  testthat::expect_equal(round(r_168$x_bar, 2), 52.60)
  testthat::expect_equal(round(r_168$y_bar, 3), 9.424)
  testthat::expect_equal(round(r_168$alpha_hat, 3), 13.623)
  testthat::expect_equal(round(r_168$beta_hat, 4), -0.0798)
  testthat::expect_equal(round(r_168$r2, 4), 0.7144)

  # Ex. 16.9 (p. 474, dosagem sanguínea pela origem, n = 9)
  r_169 <- calcular_mqo_completo(pr1$mb_16_9_sangue$df)
  testthat::expect_equal(sum(pr1$mb_16_9_sangue$df$x * pr1$mb_16_9_sangue$df$y), 396933)
  testthat::expect_equal(sum(pr1$mb_16_9_sangue$df$x^2), 411436)
  testthat::expect_equal(round(r_169$beta_orig, 4), 0.9648)
  testthat::expect_equal(round(r_169$se_orig^2, 4), 10.8467)
  # Ajuste com intercepto citado na nota do preset (calculado dos dados, não do livro)
  testthat::expect_equal(round(c(r_169$alpha_hat, r_169$beta_hat), 3), c(3.558, 0.949))
  testthat::expect_equal(round(r_169$ic_alpha, 2), c(-7.55, 14.67))

  # Prob. 16.23 (p. 487, ervilhas de Galton, n = 7)
  r_gal <- calcular_mqo_completo(pr1$mb_p23_galton$df)
  testthat::expect_equal(round(r_gal$alpha_hat, 3), 10.607)
  testthat::expect_equal(round(r_gal$beta_hat, 3), 0.318)
  testthat::expect_lt(r_gal$beta_hat, 1)
  testthat::expect_equal(round(r_gal$r2, 4), 0.9981)

  # Prob. 16.25 (p. 488, resposta p. 535, calibração H0: beta = 1, n = 20)
  r_p25 <- calcular_mqo_completo(pr2$mb_p25_calibracao$df, alpha = 0.05, beta0_h0 = 1)
  testthat::expect_equal(round(r_p25$alpha_hat, 3), 0.159)
  testthat::expect_equal(round(r_p25$beta_hat, 3), 1.228)
  testthat::expect_equal(round(r_p25$t_beta_h0, 2), 4.84)
  testthat::expect_true(r_p25$rejeita_h0)
  testthat::expect_equal(round(r_p25$f_val, 2), 681.55)
})

testthat::test_that("Abas 1, 2 e 3: reproduzem Casella e Berger Caps. 11 e 12 e Agresti e Finlay Cap. 14", {
  pr1 <- presets_mqo()
  pr3 <- presets_residuos()

  # Casella e Berger Exs. 11.3.1 e 11.3.4 (safra de uvas, n = 12)
  r_uv <- calcular_mqo_completo(pr1$cb_11_3_uvas$df)
  testthat::expect_equal(round(r_uv$alpha_hat, 3), -1.028)
  testthat::expect_equal(round(r_uv$beta_hat, 4), 0.0514)
  testthat::expect_equal(round(r_uv$sq_reg, 2), 6.66)
  testthat::expect_equal(round(r_uv$sq_res, 2), 1.33)
  testthat::expect_equal(round(r_uv$qm_res, 3), 0.133)
  testthat::expect_equal(round(r_uv$f_val, 2), 50.23)

  # Casella e Berger Tabela 11.3.1 e Fig. 11.3.3 (n = 24, Y em X vs. X em Y e banda de Scheffé)
  r_tb <- calcular_mqo_completo(pr1$cb_11_3_tab$df, alpha = 0.10)
  testthat::expect_equal(round(r_tb$alpha_hat, 2), 1.86)
  testthat::expect_equal(round(r_tb$beta_hat, 2), 0.68)
  testthat::expect_equal(round(r_tb$alpha_inv_y, 2), -2.31)
  testthat::expect_equal(round(r_tb$beta_inv_y, 2), 2.82)
  testthat::expect_equal(r_tb$beta_hat * r_tb$b_xy, r_tb$r2, tolerance = 1e-12)
  testthat::expect_equal(round(r_tb$r2, 4), 0.2408)

  # Fig. 11.3.3: o livro usa Bonferroni em m = 2 pontos, ainda mais estreito que Scheffé
  testthat::expect_identical(presets_inferencia()$cb_11_3_bandas$m_bonf, 2L)
  fx_tb2 <- calcular_faixas_inferencia(r_tb, z_pred = 3.5, alpha = 0.10, m_bonf = 2L)
  testthat::expect_equal(round(fx_tb2$t_bonf, 3), 2.074)
  testthat::expect_lt(fx_tb2$t_bonf, fx_tb2$m_scheffe)

  fx_tb <- calcular_faixas_inferencia(r_tb, z_pred = 3.5, alpha = 0.10, m_bonf = 3L)
  testthat::expect_equal(round(fx_tb$m_scheffe, 3), 2.263)
  testthat::expect_equal(round(fx_tb$t_bonf, 3), 2.270)
  testthat::expect_identical(fx_tb$m_cruzamento, 3L)
  testthat::expect_gt(fx_tb$t_bonf, fx_tb$m_scheffe)

  # Agresti e Finlay Exs. 14.6–14.9 (Tabela 14.6, fecundidade x PIB, n = 39)
  r_af <- calcular_mqo_completo(pr1$af_14_6_fecund$df)
  testthat::expect_equal(r_af$n, 39L)
  testthat::expect_equal(round(r_af$alpha_hat, 3), 3.042)
  testthat::expect_equal(round(r_af$beta_hat, 3), -0.415)
  testthat::expect_equal(round(r_af$r_corr, 3), -0.564)
  testthat::expect_equal(round(r_af$r2, 3), 0.318)
  # A reta prevê fecundidade negativa acima de US$ 73,2 mil
  testthat::expect_equal(round(-r_af$alpha_hat / r_af$beta_hat, 3), 7.324)

  ff_ll <- aplicar_forma_funcional(pr1$af_14_6_fecund$df, "log_log")
  testthat::expect_true(ff_ll$valido)
  r_af_ll <- calcular_mqo_completo(ff_ll$df[, c("x", "y")])
  testthat::expect_equal(round(r_af_ll$r2, 3), 0.505)

  # Morettin e Bussab Ex. 16.10 e Prob. 16.36 (inflação 1961–1979, n = 10)
  ff_inv <- aplicar_forma_funcional(pr3$mb_16_10_inflacao$df, "nivel_log")
  testthat::expect_false(ff_inv$valido)
  ff_inf <- aplicar_forma_funcional(pr3$mb_16_10_inflacao$df, "log_nivel")
  testthat::expect_true(ff_inf$valido)
  r_inf <- calcular_mqo_completo(ff_inf$df[, c("x", "y")], alpha = 0.05)
  testthat::expect_equal(round(r_inf$alpha_hat, 2), 5.27)
  testthat::expect_equal(round(r_inf$beta_hat, 2), 0.28)
  testthat::expect_equal(round(r_inf$ic_alpha, 2), c(5.03, 5.51))
  testthat::expect_equal(round(r_inf$ic_beta, 2), c(0.24, 0.32))
  testthat::expect_equal(round(exp(r_inf$ic_alpha), 2), c(153.40, 247.54))

  # Morettin e Bussab Ex. 16.13 (vento na Filadélfia, n = 15, reta resistente de 3 grupos)
  r_vt <- calcular_mqo_completo(pr3$mb_16_13_vento$df)
  testthat::expect_equal(round(r_vt$alpha_hat, 3), 30.034)
  testthat::expect_equal(round(r_vt$beta_hat, 3), -1.454)
  testthat::expect_equal(round(r_vt$resistente$a0, 2), 21.56)
  testthat::expect_equal(round(r_vt$resistente$b0, 2), -0.92)

  # Casella e Berger Exs. 12.4.2 e 12.4.4 (potoroos limpos vs. com erro O2 = 18 -> 10)
  r_pl <- calcular_mqo_completo(pr3$cb_12_4_poto_limpo$df, sigma_huber = pr3$cb_12_4_poto_limpo$sigma_huber)
  testthat::expect_equal(round(c(r_pl$alpha_hat, r_pl$beta_hat), 2), c(18.67, -0.89))
  testthat::expect_equal(round(c(r_pl$lad$a, r_pl$lad$b), 2), c(18.59, -0.89))
  testthat::expect_equal(round(c(r_pl$huber$a, r_pl$huber$b), 2), c(18.50, -0.89))

  r_pe <- calcular_mqo_completo(pr3$cb_12_4_poto_erro$df, sigma_huber = pr3$cb_12_4_poto_erro$sigma_huber)
  testthat::expect_equal(which.max(r_pe$df$cook_d), 15L)
  testthat::expect_equal(round(r_pe$df$h_ii[15L], 3), 0.787)
  testthat::expect_equal(round(r_pe$df$cook_d[15L], 2), 35.10)
  testthat::expect_equal(round(c(r_pe$alpha_hat, r_pe$beta_hat), 2), c(6.41, -0.23))
  testthat::expect_equal(round(c(r_pe$lad$a, r_pe$lad$b), 2), c(15.95, -0.75))
  testthat::expect_equal(round(c(r_pe$huber$a, r_pe$huber$b), 2), c(14.67, -0.68))
})

testthat::test_that("Aba 4: cobertura Monte Carlo HC0–HC3, identidade exata de OVB e atenuação de EIV", {
  withr::with_seed(20261217L, {
    mc_fun <- simular_cobertura_hc("funil_heteroced", n = 50L, escala_erro = 6, k_rep = 1200L, alpha = 0.05)
    cob_ols <- mc_fun$tabela$cobertura[mc_fun$tabela$codigo == "ols"]
    cob_hc2 <- mc_fun$tabela$cobertura[mc_fun$tabela$codigo == "hc2"]
    cob_max <- mc_fun$tabela$cobertura[mc_fun$tabela$codigo == "max_ap"]
    testthat::expect_lt(cob_ols, 0.90)
    testthat::expect_gt(cob_hc2, cob_ols + 0.04)
    testthat::expect_gt(cob_max, 0.92)

    mc_alv <- simular_cobertura_hc("alavancagem_assimetrica", n = 25L, escala_erro = 5, k_rep = 1200L, alpha = 0.05)
    cob_hc0 <- mc_alv$tabela$cobertura[mc_alv$tabela$codigo == "hc0"]
    cob_hc3 <- mc_alv$tabela$cobertura[mc_alv$tabela$codigo == "hc3"]
    cob_max_alv <- mc_alv$tabela$cobertura[mc_alv$tabela$codigo == "max_ap"]
    testthat::expect_gt(cob_hc3, cob_hc0)
    testthat::expect_gte(cob_max_alv, cob_hc0)
    # "Experimente": com n = 25, HC2 também subcobre; HC3 e a regra máx chegam perto de 95%
    cob_hc2_alv <- mc_alv$tabela$cobertura[mc_alv$tabela$codigo == "hc2"]
    testthat::expect_lt(cob_hc2_alv, 0.92)
    testthat::expect_gt(cob_hc3, cob_hc2_alv)
    testthat::expect_gt(cob_max_alv, 0.92)

    # "Experimente": na CEF côncava, White acusa a curvatura com escala 1, mas não com a escala padrão 5
    rej_white <- function(escala) {
      mean(purrr::map_lgl(seq_len(60L), \(s) {
        withr::with_seed(s, montar_amostra_alem(gerar_base_alem(), "cef_concava", 45L, escala)$reg$p_lm_wh < 0.05)
      }))
    }
    testthat::expect_gt(rej_white(1), 0.75)
    testthat::expect_lt(rej_white(5), 0.30)

    base_a <- gerar_base_alem(240L)
    # OVB com reversão de sinal (paradoxo de Simpson: rho = 1,5 > 0, mas plim curto = -0,5 < 0)
    ovb <- calcular_ovb_eiv(base_a, modo_vies = "ovb", n = 180L, rho_causal = 1.5, gamma_omit = -2.5, delta_ax = 0.8)
    testthat::expect_equal(ovb$identidade_ovb, 0, tolerance = 1e-12)
    testthat::expect_equal(ovb$alvo_plim_curto, -0.5, tolerance = 1e-12)
    testthat::expect_lt(ovb$beta_curto, 0)
    # Com gamma positivo não há reversão: o viés só infla a inclinação
    ovb_pos <- calcular_ovb_eiv(base_a, modo_vies = "ovb", n = 180L, rho_causal = 1.5, gamma_omit = 2.5, delta_ax = 0.8)
    testthat::expect_equal(ovb_pos$alvo_plim_curto, 3.5, tolerance = 1e-12)
    testthat::expect_gt(ovb$beta_corrigido, 1.0)

    # EIV: sem erro de medida (sigma_delta = 0) não há atenuação; com erro, atenua rumo a zero e EMV corrige
    eiv0 <- calcular_ovb_eiv(base_a, modo_vies = "eiv", n = 200L, rho_causal = 2.0, sigma_delta = 0)
    testthat::expect_equal(eiv0$fator_atenuacao, 1, tolerance = 1e-12)
    testthat::expect_equal(eiv0$beta_curto, eiv0$beta_latente, tolerance = 1e-12)

    eiv1 <- calcular_ovb_eiv(base_a, modo_vies = "eiv", n = 240L, rho_causal = 2.0, sigma_delta = 2.2)
    testthat::expect_lt(eiv1$fator_atenuacao, 0.65)
    testthat::expect_lt(abs(eiv1$beta_curto), abs(eiv1$beta_latente))
    testthat::expect_lt(abs(eiv1$beta_corrigido - 2.0), abs(eiv1$beta_curto - 2.0))
  })
})

testthat::test_that("mod_mqo_server e mod_inferencia_pred_server sincronizam reg_reativa e preservam sorteio", {
  modo_rv <- shiny::reactiveVal("light")
  reg_rv <- shiny::reactiveVal(NULL)

  shiny::testServer(mod_mqo_server, args = list(modo = modo_rv, reg_reativa = reg_rv), {
    session$setInputs(
      preset_mqo = "mb_16_1_reacao", n_sim = 40, b0_sim = 10, b1_sim = 1.5, se_sim = 3.5,
      comp_mqo = "manual", a_man = 90, b_man = 0.55, mostrar_seg = TRUE
    )
    session$elapse(250)
    testthat::expect_false(is.null(reg_rv()))
    testthat::expect_equal(reg_rv()$beta_hat, 0.90, tolerance = 1e-12)
    testthat::expect_equal(reg_rv()$z_padrao, 28)
    testthat::expect_gt(comp_ativa()$excesso, 0)
    testthat::expect_no_error(output$vb_eq_mqo)
    testthat::expect_no_error(output$grafico_mqo)
    testthat::expect_no_error(output$tabela_comp_mqo)

    session$setInputs(comp_mqo = "inversa", preset_mqo = "cb_11_3_tab")
    session$elapse(250)
    testthat::expect_no_error(output$grafico_mqo)
    testthat::expect_no_error(output$nota_extra_comp)

    session$setInputs(comp_mqo = "origem", preset_mqo = "mb_16_9_sangue")
    session$elapse(250)
    # O z padrão do preset segue para a Aba 2 (antes só o Ex. 16.1 tinha z próprio)
    testthat::expect_equal(reg_rv()$z_padrao, 210)
    testthat::expect_no_error(output$grafico_mqo)
    testthat::expect_no_error(output$nota_extra_comp)

    # Simulação preserva base_z ao alternar modo claro/escuro
    session$setInputs(preset_mqo = "sim_linear", comp_mqo = "media")
    session$elapse(250)
    b_antes <- res()$beta_hat
    modo_rv("dark")
    session$flushReact()
    testthat::expect_identical(res()$beta_hat, b_antes)
    testthat::expect_no_error(output$grafico_mqo)
  })

  # Resetar reg_rv para Ex. 16.1 antes de testar Aba 2
  reg_rv(calcular_mqo_completo(presets_mqo()$mb_16_1_reacao$df, rotulo_curto = presets_mqo()$mb_16_1_reacao$curto))

  shiny::testServer(mod_inferencia_pred_server, args = list(modo = modo_rv, reg_reativa = reg_rv), {
    session$setInputs(
      fonte_inf = "aba1", n_inf = 35, se_inf = 4, alpha_inf = 0.05,
      beta0_inf = 0, z_pred = 28, vis_inf = "ic_ip", m_bonf = 3
    )
    session$elapse(250)
    testthat::expect_equal(faixas_inf()$y_hat_z, 105.70, tolerance = 1e-12)
    testthat::expect_no_error(output$vb_beta_inf)
    testthat::expect_no_error(output$grafico_inf)
    testthat::expect_no_error(output$tabela_anova_inf)
    testthat::expect_no_error(output$tabela_bandas_z)

    session$setInputs(fonte_inf = "cb_11_3_bandas", alpha_inf = 0.10, z_pred = 3.5, vis_inf = "scheffe_bonf", m_bonf = 3)
    session$elapse(250)
    testthat::expect_identical(faixas_inf()$m_cruzamento, 3L)
    testthat::expect_no_error(output$grafico_inf)

    session$setInputs(fonte_inf = "mb_p25_calibracao", alpha_inf = 0.05, beta0_inf = 1, z_pred = 8, vis_inf = "curva_t")
    session$elapse(250)
    testthat::expect_equal(round(reg_inf()$t_beta_h0, 2), 4.84)
    testthat::expect_no_error(output$grafico_inf)

    # Validação amigável quando beta0_inf é apagado (NA)
    session$setInputs(beta0_inf = NA_real_)
    session$elapse(250)
    testthat::expect_error(reg_inf(), class = "shiny.silent.error")
  })
})

testthat::test_that("mod_residuos_server e mod_alem_reg_server renderizam todos os modos em light e dark", {
  modo_rv <- shiny::reactiveVal("light")
  reg_rv <- shiny::reactiveVal(calcular_mqo_completo(presets_mqo()$mb_16_1_reacao$df))

  shiny::testServer(mod_residuos_server, args = list(modo = modo_rv, reg_reativa = reg_rv), {
    session$setInputs(
      fonte_res = "aba1", forma_func = "nivel_nivel", tipo_res = "estudentizado",
      vis_dir_res = "qq", mostrar_robustas = TRUE
    )
    session$flushReact()
    testthat::expect_no_error(output$grafico_res_ajust)
    testthat::expect_no_error(output$grafico_dir_res)
    testthat::expect_no_error(output$tabela_robustas_res)

    session$setInputs(fonte_res = "cb_12_4_poto_erro", vis_dir_res = "influencia")
    session$flushReact()
    testthat::expect_no_error(output$grafico_dir_res)

    session$setInputs(vis_dir_res = "dispersao_rob")
    session$flushReact()
    testthat::expect_no_error(output$grafico_dir_res)

    session$setInputs(fonte_res = "mb_16_10_inflacao", forma_func = "log_nivel", vis_dir_res = "qq")
    session$flushReact()
    testthat::expect_no_error(output$nota_log_res)
    testthat::expect_no_error(output$grafico_res_ajust)

    # Forma inválida em dados com t <= 0 gera shiny.silent.error amigável
    session$setInputs(forma_func = "nivel_log")
    session$flushReact()
    testthat::expect_error(estado_res(), class = "shiny.silent.error")
  })

  shiny::testServer(mod_alem_reg_server, args = list(modo = modo_rv), {
    session$setInputs(
      modo_alem = "cef_hc", cenario_hc = "cef_concava", n_hc = 50, se_hc = 5,
      vis_hc = "dispersao_cef", tipo_vies = "ovb", n_vies = 120, rho_vies = 1.5,
      gamma_ovb = -2.5, delta_ovb = 0.8, mostrar_faixas_a = TRUE, sigma_delta = 1.8
    )
    session$elapse(250)
    testthat::expect_no_error(output$grafico_alem)
    testthat::expect_no_error(output$tabela_principal_alem)
    testthat::expect_no_error(output$bloco_secundario_alem)

    session$setInputs(vis_hc = "monte_carlo")
    session$flushReact()
    cob_antes <- mc_hc()$tabela$cobertura
    modo_rv("dark")
    session$flushReact()
    testthat::expect_identical(mc_hc()$tabela$cobertura, cob_antes)
    testthat::expect_no_error(output$grafico_alem)

    session$setInputs(modo_alem = "ovb_eiv", tipo_vies = "ovb")
    session$elapse(250)
    testthat::expect_no_error(output$grafico_alem)
    testthat::expect_no_error(output$tabela_principal_alem)

    session$setInputs(tipo_vies = "eiv")
    session$elapse(250)
    testthat::expect_no_error(output$grafico_alem)
    testthat::expect_no_error(output$tabela_principal_alem)
  })
})

testthat::test_that("app.R, _data/apps.yml, páginas de tela cheia e HTML em inglês estão íntegros e sem vazamento", {
  temas <- yaml::read_yaml(here::here("_data", "apps.yml"))
  entrada <- purrr::detect(temas, \(x) identical(x$slug, "regressao-simples"))
  testthat::expect_false(is.null(entrada))
  testthat::expect_null(entrada$revisao)
  testthat::expect_identical(entrada$slug_en, "simple-regression")
  testthat::expect_identical(entrada$atualizado, "2026-12-17")
  testthat::expect_true(file.exists(here::here("apps", "regressao-simples", "index.html")))
  testthat::expect_true(file.exists(here::here("apps", "en", "simple-regression", "index.html")))

  withr::local_options(list(sass.cache = FALSE))
  amb <- new.env(parent = globalenv())
  app_obj <- withr::with_dir(pasta_app, source("app.R", local = amb)$value)
  testthat::expect_s3_class(app_obj, "shiny.appobj")

  html_bruto <- paste(
    htmltools::renderTags(amb$ui)$html,
    unlist(purrr::map(presets_mqo(), "nota")),
    unlist(purrr::map(presets_inferencia(), "nota")),
    unlist(purrr::map(presets_residuos(), "nota")),
    unlist(purrr::map(cenarios_alem_reg(), "nota")),
    collapse = " "
  )
  html_limpo <- gsub("Estatística [Bb]ásica", "", html_bruto)
  html_limpo <- gsub("Abrir este app em português", "", html_limpo, fixed = TRUE)
  html_limpo <- gsub("Português", "", html_limpo, fixed = TRUE)
  html_sem_script <- gsub("<script[^>]*>[\\s\\S]*?</script>", " ", html_limpo, perl = TRUE)
  html_sem_script <- gsub("<style[^>]*>[\\s\\S]*?</style>", " ", html_sem_script, perl = TRUE)
  texto_vis <- gsub("<[^>]+>", " ", html_sem_script)

  marcadores <- c(
    "Mínimos quadrados", "Inferência", "Diagnóstico", "Para ir além",
    "Exemplo dos livros", "Tamanho da amostra", "Inclinação", "Intercepto",
    "Entenda", "Cuidados", "valor-p", " não ", "ção "
  )
  achados <- marcadores[purrr::map_lgl(marcadores, \(m) grepl(m, texto_vis, fixed = TRUE))]
  if (identical(idioma, "en")) {
    testthat::expect_identical(achados, character(0))
  } else {
    testthat::expect_true(length(achados) >= 10L)
  }
})
