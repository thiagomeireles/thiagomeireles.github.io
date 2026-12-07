# =============================================================================
# Script:  test-duas-populacoes.R (testes do app Comparação de duas populações)
# Autor:  Thiago Meireles
# Atualizado: 2026-12-07
#
# Entrada:
#   - _app_scripts/apps/comum/utilitarios.R
#   - _app_scripts/apps/duas-populacoes/modulos/*.R
# Saída:
#   - resultado dos testes no console (testthat)
#
# Uso: Rscript _app_scripts/testes/test-duas-populacoes.R [pt|en]
# Fica fora da pasta do app porque montar_apps.R copia a pasta inteira para o Space.
# =============================================================================

pacman::p_load(testthat, here, shiny, purrr, withr)

args <- commandArgs(trailingOnly = TRUE)
Sys.setenv(APP_IDIOMA = if (length(args) > 0) args[1] else "pt")

pasta_app <- here::here("_app_scripts", "apps", "duas-populacoes")
modulos <- sort(list.files(file.path(pasta_app, "modulos"), pattern = "\\.R$", full.names = TRUE))
modulos <- c(modulos[basename(modulos) == "dados.R"], modulos[basename(modulos) != "dados.R"])
c(list.files(here::here("_app_scripts", "apps", "comum"), pattern = "\\.R$", full.names = TRUE), modulos) |>
  purrr::walk(source)

testthat::test_that("Aba 1: funções puras reproduzem Agresti & Finlay Exs. 7.3–7.4, 7.7 e 7.10 e gl de M&B", {
  # Ex. 7.7: anorexia CB (n1 = 29) vs. Controle (n2 = 26), Tabelas 7.5, 7.6 e 12.21
  ano <- dados_anorexia_af()
  testthat::expect_length(ano$cb, 29L)
  testthat::expect_length(ano$controle, 26L)
  r77 <- calcular_indep_amostras(ano$cb, ano$controle, alt = "bilateral", alpha = 0.05)
  testthat::expect_equal(round(r77$m1, 2), 3.01)
  testthat::expect_equal(round(r77$s1, 2), 7.31)
  testthat::expect_equal(round(r77$m2, 2), -0.45)
  testthat::expect_equal(round(r77$s2, 2), 7.99)
  testthat::expect_equal(round(r77$s_p, 2), 7.64)
  testthat::expect_equal(round(r77$ep_eq, 2), 2.06)
  testthat::expect_equal(round(r77$t_eq, 2), 1.68)
  testthat::expect_equal(r77$gl_eq, 53L)
  testthat::expect_equal(round(r77$p_eq, 4), 0.0996)
  testthat::expect_equal(round(r77$ic_eq, 2), c(-0.68, 7.59))
  testthat::expect_equal(round(r77$ep_we, 2), 2.07)
  testthat::expect_equal(round(r77$t_we, 2), 1.67)
  testthat::expect_equal(round(r77$gl_we, 2), 50.97)
  testthat::expect_equal(r77$gl_we_mb, 51L)
  testthat::expect_equal(round(r77$p_we, 4), 0.1015)
  testthat::expect_equal(round(r77$ic_we, 2), c(-0.70, 7.62))
  testthat::expect_equal(round(r77$d_cohen, 2), 0.45)
  testthat::expect_equal(round(r77$p_sup, 3), 0.626)
  testthat::expect_equal(round(r77$p_wilcox, 4), 0.1111)
  testthat::expect_equal(round(r77$ic_wilcox, 2), c(-0.60, 8.10))

  # Exs. 7.3–7.4: trabalho doméstico mulheres (n1 = 733, m1 = 37, s1 = 16) vs. homens (n2 = 1219, m2 = 23, s2 = 32)
  r73 <- calcular_indep_resumos(37, 16, 733L, 23, 32, 1219L, alt = "bilateral", alpha = 0.05)
  testthat::expect_equal(r73$dif, 14)
  testthat::expect_equal(round(r73$ep_we, 2), 1.09)
  testthat::expect_equal(round(r73$t_we, 2), 12.84)
  testthat::expect_equal(round(r73$gl_we, 1), 1896.0)
  testthat::expect_equal(round(r73$ic_we, 2), c(11.86, 16.14))
  testthat::expect_equal(round(r73$s_p, 2), 27.12)
  testthat::expect_equal(round(r73$ep_eq, 2), 1.27)
  testthat::expect_equal(round(r73$t_eq, 2), 11.04)
  testthat::expect_true(r73$alerta_dp)

  # Com n1 == n2, t combinado e t de Welch coincidem exatamente (Agresti & Finlay, p. 199)
  r_bal <- calcular_indep_resumos(53, 12, 25L, 50, 3, 25L)
  testthat::expect_equal(r_bal$t_eq, r_bal$t_we, tolerance = 1e-12)

  # Ex. 7.10: álcool e malformação (escores vs. midranks, Tabela 7.9)
  alc <- dados_alcool_af()
  testthat::expect_equal(alc$midranks, c(8557.5, 24365.5, 32013, 32473, 32555.5))
  testthat::expect_equal(round(alc$media_aus, 2), 0.28)
  testthat::expect_equal(round(alc$media_pres, 2), 0.40)
  testthat::expect_equal(round(alc$t_escores, 2), 2.56)
  testthat::expect_equal(round(alc$p_t_escores, 4), 0.0104)
  testthat::expect_equal(round(alc$p_wilcox_midranks, 4), 0.5533)
})

testthat::test_that("Aba 2: funções puras reproduzem Agresti & Finlay Exs. 7.5–7.6 e identidade da variância", {
  cel <- dados_celular_af()
  testthat::expect_length(cel$com_celular, 32L)
  testthat::expect_equal(cel$dif[28], 146)

  r75 <- calcular_pareado(cel$com_celular, cel$sem_celular, alt = "bilateral", alpha = 0.05)
  testthat::expect_equal(round(r75$m_y, 2), 534.56)
  testthat::expect_equal(round(r75$sd_y, 2), 66.45)
  testthat::expect_equal(round(r75$m_x, 2), 585.19)
  testthat::expect_equal(round(r75$sd_x, 2), 89.65)
  testthat::expect_equal(round(r75$m_d, 2), 50.62)
  testthat::expect_equal(round(r75$sd_d, 2), 52.49)
  testthat::expect_equal(round(r75$r_cor, 2), 0.81)
  testthat::expect_equal(round(r75$ep_par, 2), 9.28)
  testthat::expect_equal(round(r75$ep_ind, 2), 19.73)
  testthat::expect_equal(round(r75$ep_ind, 1), 19.7)
  testthat::expect_equal(round(r75$t_par_stat, 2), 5.46)
  testthat::expect_equal(r75$gl_par, 31L)
  testthat::expect_equal(round(r75$ic_par, 2), c(31.70, 69.55))
  testthat::expect_equal(r75$w_stat, 490)

  # Identidade exata da variância: S_D^2 = S_X^2 + S_Y^2 - 2 * Cov(X, Y)
  testthat::expect_equal(
    r75$sd_d^2,
    r75$sd_x^2 + r75$sd_y^2 - 2 * stats::cov(cel$com_celular, cel$sem_celular),
    tolerance = 1e-10
  )

  # Efeito fixo extremo somado a ambos os membros do par cancela-se exatamente em D_i
  bz <- withr::with_seed(2026, gerar_base_pareada(30L))
  p_sem <- construir_pares_sim(bz, n = 25L, diff_mu = 2.5, corr_pares = 0.75, sd_par = 5, outlier_comum = FALSE)
  p_com <- construir_pares_sim(bz, n = 25L, diff_mu = 2.5, corr_pares = 0.75, sd_par = 5, outlier_comum = TRUE)
  res_sem <- calcular_pareado(p_sem$x, p_sem$y)
  res_com <- calcular_pareado(p_com$x, p_com$y)
  testthat::expect_equal(res_sem$d, res_com$d, tolerance = 1e-12)
  testthat::expect_equal(res_sem$t_par_stat, res_com$t_par_stat, tolerance = 1e-12)
  testthat::expect_gt(res_com$ep_ind, res_sem$ep_ind)
})

testthat::test_that("Aba 3: duas proporções reproduzem Exs. 7.1–7.2, 7.8, 7.9 e risco relativo de eventos raros", {
  # Exs. 7.1–7.2: oração (304/597 vs. 315/604)
  p71 <- calcular_duas_prop_indep(304L, 597L, 315L, 604L, alt = "bilateral", alpha = 0.05)
  testthat::expect_true(p71$regra_ic_10)
  testthat::expect_false(p71$usa_fisher)
  testthat::expect_equal(round(p71$dif, 4), -0.0123)
  testthat::expect_equal(round(p71$p_comb, 4), 0.5154)
  testthat::expect_equal(round(p71$ep_h0, 4), 0.0288)
  testthat::expect_equal(round(p71$ep_ic, 4), 0.0288)
  testthat::expect_equal(round(p71$z, 2), -0.43)
  testthat::expect_equal(round(p71$valor_p_z, 4), 0.6695)
  testthat::expect_equal(round(p71$ic, 3), c(-0.069, 0.044))
  testthat::expect_false(p71$rejeita)

  # Ex. 7.9: HIV e tentativa de suicídio (10/28 vs. 1/23, unilateral >)
  p79 <- calcular_duas_prop_indep(10L, 28L, 1L, 23L, alt = "maior", alpha = 0.05)
  testthat::expect_true(p79$usa_fisher)
  testthat::expect_equal(round(p79$valor_p_fisher, 4), 0.0068)
  testthat::expect_equal(round(p79$valor_p_fisher_bi, 4), 0.0075)
  testthat::expect_equal(round(p79$p1_aj, 3), 0.367)
  testthat::expect_equal(round(p79$p2_aj, 3), 0.080)
  testthat::expect_equal(round(p79$ep_aj, 4), 0.1034)
  testthat::expect_equal(round(p79$ic_aj, 3), c(0.084, 0.489))
  testthat::expect_true(p79$rejeita)

  # Seção 7.1: homicídios por arma EUA vs. Reino Unido (62,4 vs. 1,3 por milhão -> RR = 48)
  p_rr <- calcular_duas_prop_indep(624L, 10000000L, 13L, 10000000L)
  testthat::expect_equal(p_rr$rr, 48)
  testthat::expect_equal(round(p_rr$dif, 7), 0.0000611)

  # Ex. 7.8: McNemar reconhecimento de fala (1921, 58, 16, 5; N = 2000)
  mc78 <- calcular_duas_prop_mcnemar(1921L, 58L, 16L, 5L, alt = "bilateral", alpha = 0.05)
  testthat::expect_false(mc78$usa_binom)
  testthat::expect_equal(mc78$p1, 0.9895)
  testthat::expect_equal(mc78$p2, 0.9685)
  testthat::expect_equal(mc78$dif, 0.021)
  testthat::expect_equal(mc78$m_disc, 74)
  testthat::expect_equal(round(mc78$z, 2), 4.88)
  testthat::expect_equal(round(mc78$qui2, 2), 23.84)
  testthat::expect_equal(round(mc78$ep_dep, 4), 0.0043)
  testthat::expect_equal(round(mc78$ic, 3), c(0.013, 0.029))
  testthat::expect_true(mc78$rejeita)
})

testthat::test_that("Aba 4 e dualidade: permutação exata em Cunningham Tabela 3.8, poder sob assimetria e limites unilaterais", {
  # Cunningham Tabela 3.8: C(8, 4) = 70 partições exatas
  tcc <- dados_tcc_cunningham()
  perm_med <- avaliar_permutacao(tcc$tratados, tcc$controles, estat = "media", exato_se_pequeno = TRUE)
  perm_mdn <- avaliar_permutacao(tcc$tratados, tcc$controles, estat = "mediana", exato_se_pequeno = TRUE)
  perm_rnk <- avaliar_permutacao(tcc$tratados, tcc$controles, estat = "postos", exato_se_pequeno = TRUE)
  testthat::expect_true(perm_med$exato)
  testthat::expect_equal(perm_med$n_particoes, 70L)
  testthat::expect_equal(perm_med$diff_obs, 1)
  testthat::expect_equal(perm_med$p_perm, 60 / 70)
  testthat::expect_equal(perm_mdn$diff_obs, 0)
  testthat::expect_equal(perm_mdn$p_perm, 1)
  testthat::expect_equal(perm_rnk$diff_obs, 0)
  testthat::expect_equal(perm_rnk$p_perm, 1)

  # Sob exponencial deslocada e mistura contaminada, Wilcoxon supera o poder do teste t
  b_exp <- withr::with_seed(2026, gerar_base_poder_mc("exponencial", r_estudos = 400L, n_max = 60L))
  pod_exp <- withr::with_seed(2026, avaliar_poder_mc(b_exp, n1 = 20L, n2 = 20L, delta = 5, sd1 = 8, sd2 = 8, alpha = 0.05))
  testthat::expect_gt(pod_exp$taxa_wilcox, pod_exp$taxa_welch)

  b_cnt <- withr::with_seed(2026, gerar_base_poder_mc("contaminada", r_estudos = 400L, n_max = 60L))
  pod_cnt <- withr::with_seed(2026, avaliar_poder_mc(b_cnt, n1 = 20L, n2 = 20L, delta = 3.5, sd1 = 5, sd2 = 5, alpha = 0.05))
  testthat::expect_gt(pod_cnt$taxa_wilcox, pod_cnt$taxa_welch)

  # Sob heterocedasticidade desbalanceada e H0: delta = 0, t combinado e permutação ingênua excedem Welch em Erro Tipo I
  b_het <- withr::with_seed(2026, gerar_base_poder_mc("normal", r_estudos = 400L, n_max = 60L))
  tam_het <- withr::with_seed(2026, avaliar_poder_mc(b_het, n1 = 10L, n2 = 40L, delta = 0, sd1 = 12, sd2 = 3, alpha = 0.05))
  testthat::expect_true(tam_het$sob_h0)
  testthat::expect_gt(tam_het$taxa_pooled, 0.15)
  testthat::expect_gt(tam_het$taxa_perm_media, tam_het$taxa_welch)
  testthat::expect_lte(tam_het$taxa_welch, 0.08)

  # Dualidade teste unilateral de Welch <=> 0 fora do limite unilateral em 250 casos sorteados
  dual_ok <- withr::with_seed(2026, purrr::map_lgl(seq_len(250), \(i) {
    alt <- sample(c("maior", "menor"), 1)
    r <- calcular_indep_resumos(
      m1 = stats::rnorm(1, 50, 4), s1 = stats::runif(1, 2, 15), n1 = sample(5:60, 1),
      m2 = 50, s2 = stats::runif(1, 2, 15), n2 = sample(5:60, 1),
      alt = alt, alpha = 0.05
    )
    fora <- 0 < r$lim_we[1] || 0 > r$lim_we[2]
    identical(fora, r$re_welch)
  }))
  testthat::expect_true(all(dual_ok))
})

testthat::test_that("Revisão v0.3: F bilateral, Fisher com n grande, medianas por linha e permutação da mediana", {
  # O F de variâncias não herda a alternativa escolhida para μ1 − μ2
  f_bi <- calcular_indep_resumos(37, 16, 733L, 23, 32, 1219L, alt = "bilateral")$p_f
  testthat::expect_equal(calcular_indep_resumos(37, 16, 733L, 23, 32, 1219L, alt = "maior")$p_f, f_bi)
  testthat::expect_equal(calcular_indep_resumos(37, 16, 733L, 23, 32, 1219L, alt = "menor")$p_f, f_bi)

  # Fisher exato de verdade mesmo com n = 2 × 10⁷ (antes caía no valor-p do Z com rótulo de Fisher)
  p_rr <- calcular_duas_prop_indep(624L, 10000000L, 13L, 10000000L)
  tab_rr <- matrix(c(624, 13, 10000000 - 624, 10000000 - 13), nrow = 2)
  testthat::expect_equal(p_rr$valor_p_fisher, stats::fisher.test(tab_rr)$p.value)

  # Mediana por linha igual à de apply(), com número par e ímpar de colunas
  m <- withr::with_seed(7, matrix(stats::rnorm(600), nrow = 30))
  testthat::expect_equal(medianas_linhas(m), apply(m, 1, stats::median))
  testthat::expect_equal(medianas_linhas(m[, 1:19]), apply(m[, 1:19], 1, stats::median))

  # Permutação da mediana entra no estudo de poder e supera o t sob contaminação
  b_cnt <- withr::with_seed(2026, gerar_base_poder_mc("contaminada", r_estudos = 400L, n_max = 60L))
  pod_cnt <- withr::with_seed(2026, avaliar_poder_mc(b_cnt, n1 = 20L, n2 = 20L, delta = 3.5, sd1 = 5, sd2 = 5, alpha = 0.05))
  testthat::expect_true(pod_cnt$taxa_perm_mediana >= 0 && pod_cnt$taxa_perm_mediana <= 1)
  testthat::expect_gt(pod_cnt$taxa_perm_mediana, pod_cnt$taxa_welch)

  # Números citados nas notas: C(55, 29) ≈ 3,6 × 10¹⁵ e Wilcoxon também falha no cenário heterocedástico
  testthat::expect_equal(round(choose(55, 29) / 1e15, 1), 3.6)
  b_het <- withr::with_seed(2026, gerar_base_poder_mc("normal", r_estudos = 400L, n_max = 60L))
  tam_het <- withr::with_seed(2026, avaliar_poder_mc(b_het, n1 = 10L, n2 = 40L, delta = 0, sd1 = 12, sd2 = 3, alpha = 0.05))
  testthat::expect_gt(tam_het$taxa_wilcox, 0.08)
})

testthat::test_that("Revisão v0.3: rótulos U e T⁺, valor-p exato separado de Z e limite unilateral pareado", {
  shiny::testServer(mod_independentes_server, args = list(modo = shiny::reactiveVal("light")), {
    session$setInputs(preset_ind = "af_7_7", fonte_ind = "anorexia", alt_ind = "bilateral", alpha_ind = 0.05, sortear = 0)
    testthat::expect_match(as.character(output$tabela_ind$html), "U = ", fixed = TRUE)
  })
  shiny::testServer(mod_pareadas_server, args = list(modo = shiny::reactiveVal("light")), {
    session$setInputs(preset_par = "af_7_5", fonte_par = "celular", visao_par = "pares", alt_par = "maior", alpha_par = 0.05, sortear = 0)
    testthat::expect_match(as.character(output$tabela_par$html), "T⁺ = ", fixed = TRUE)
    testthat::expect_match(as.character(output$leitura_par$html), "μ_D ≥", fixed = TRUE)
  })
  shiny::testServer(mod_proporcoes_2_server, args = list(modo = shiny::reactiveVal("light")), {
    session$setInputs(
      preset_p2 = "af_7_9", desenho_p2 = "indep", alt_p2 = "maior", alpha_p2 = 0.05,
      k1_p = 10, n1_p = 28, k2_p = 1, n2_p = 23, n11_m = 1921, n12_m = 58, n21_m = 16, n22_m = 5
    )
    testthat::expect_match(output$vb_stat_p2, "^Fisher: p = 0[.,]0068")
    testthat::expect_match(output$vb_stat_p2_sub, "^Z = ")
    session$setInputs(desenho_p2 = "mcnemar", n11_m = 30, n12_m = 9, n21_m = 2, n22_m = 40)
    testthat::expect_true(res()$usa_binom)
    testthat::expect_match(output$vb_stat_p2, "^Binomial: p")
  })
})

testthat::test_that("mod_independentes_server funciona nos três modos, preserva sorteio e valida entradas", {
  shiny::testServer(mod_independentes_server, args = list(modo = shiny::reactiveVal("light")), {
    session$setInputs(
      preset_ind = "af_7_7", fonte_ind = "anorexia", alt_ind = "bilateral", alpha_ind = 0.05,
      forma_ind = "normal", diff_mu = 3, sd1 = 5, sd2 = 5, n1_ind = 25, n2_ind = 25, sortear = 0,
      m1_res = 37, s1_res = 16, n1_res = 733, m2_res = 23, s2_res = 32, n2_res = 1219
    )
    testthat::expect_true(res()$tem_brutos)
    testthat::expect_no_error(output$vb_dif_ind)
    testthat::expect_no_error(output$vb_welch_val)
    testthat::expect_no_error(output$grafico_ind)
    testthat::expect_no_error(output$tabela_ind)
    testthat::expect_no_error(output$leitura_ind)

    # Modo resumo
    session$setInputs(fonte_ind = "resumo")
    testthat::expect_false(res()$tem_brutos)
    testthat::expect_equal(res()$dif, 14)
    testthat::expect_no_error(output$grafico_ind)
    testthat::expect_no_error(output$tabela_ind)

    # Modo simulação: mudar diff_mu não altera base_sim()
    session$setInputs(fonte_ind = "sim", diff_mu = 3)
    z_antes <- base_sim()$z1
    session$setInputs(diff_mu = 5)
    testthat::expect_identical(base_sim()$z1, z_antes)
    session$setInputs(sortear = 1)
    testthat::expect_false(identical(base_sim()$z1, z_antes))

    # Validação silenciosa
    session$setInputs(sd1 = -1)
    testthat::expect_error(res(), class = "shiny.silent.error")
  })
})

testthat::test_that("mod_pareadas_server funciona em dados reais, simulação, duas visões e validações", {
  shiny::testServer(mod_pareadas_server, args = list(modo = shiny::reactiveVal("dark")), {
    session$setInputs(
      preset_par = "af_7_5", fonte_par = "celular", visao_par = "pares",
      alt_par = "bilateral", alpha_par = 0.05,
      diff_par = 2.5, corr_par = 0.80, sd_par = 6, n_par = 25, outlier_comum = FALSE, sortear = 0
    )
    testthat::expect_equal(res()$n, 32L)
    testthat::expect_no_error(output$vb_dbar)
    testthat::expect_no_error(output$vb_ep_par)
    testthat::expect_no_error(output$grafico_par)
    testthat::expect_no_error(output$tabela_par)

    session$setInputs(visao_par = "diferencas", fonte_par = "sim")
    z_par1 <- base_par()$z1
    session$setInputs(corr_par = 0.20)
    testthat::expect_identical(base_par()$z1, z_par1)
    testthat::expect_no_error(output$grafico_par)

    session$setInputs(sd_par = 0)
    testthat::expect_error(res(), class = "shiny.silent.error")
  })
})

testthat::test_that("mod_proporcoes_2_server funciona em amostras independentes, Fisher exato e McNemar", {
  shiny::testServer(mod_proporcoes_2_server, args = list(modo = shiny::reactiveVal("light")), {
    session$setInputs(
      preset_p2 = "af_7_1", desenho_p2 = "indep", alt_p2 = "bilateral", alpha_p2 = 0.05,
      k1_p = 304, n1_p = 597, k2_p = 315, n2_p = 604,
      n11_m = 1921, n12_m = 58, n21_m = 16, n22_m = 5
    )
    testthat::expect_false(res()$usa_fisher)
    testthat::expect_no_error(output$vb_dif_p2)
    testthat::expect_no_error(output$grafico_p2)
    testthat::expect_no_error(output$tabela_p2)

    # Amostra pequena aciona Fisher exato
    session$setInputs(k1_p = 10, n1_p = 28, k2_p = 1, n2_p = 23, alt_p2 = "maior")
    testthat::expect_true(res()$usa_fisher)
    testthat::expect_identical(output$vb_dec_p2, tr("Rejeitar H₀", "Reject H₀"))
    testthat::expect_no_error(output$grafico_p2)

    # Modo McNemar
    session$setInputs(desenho_p2 = "mcnemar", alt_p2 = "bilateral")
    testthat::expect_equal(res()$m_disc, 74)
    testthat::expect_no_error(output$grafico_p2)
    testthat::expect_no_error(output$tabela_p2)

    # Validação k1 > n1
    session$setInputs(desenho_p2 = "indep", k1_p = 50, n1_p = 20)
    testthat::expect_error(res(), class = "shiny.silent.error")
  })
})

testthat::test_that("mod_alem_duas_pop_server funciona em enumeração exata, Monte Carlo e estudo de poder", {
  shiny::testServer(mod_alem_duas_pop_server, args = list(modo = shiny::reactiveVal("dark")), {
    session$setInputs(
      preset_perm = "cunningham_tcc", fonte_perm = "tcc", estat_perm = "media",
      cenario_perm = "normal", delta_perm = 3, n1_perm = 20, n2_perm = 20,
      sd1_perm = 5, sd2_perm = 5, b_perm = "1000", alpha_perm = 0.05, rodar_perm = 0
    )
    testthat::expect_true(sim()$exato)
    testthat::expect_null(poder_mc())
    testthat::expect_no_error(output$vb_obs_perm)
    testthat::expect_no_error(output$grafico_perm)
    testthat::expect_no_error(output$tabela_perm)
    testthat::expect_no_error(output$bloco_poder_mc)

    # Modo simulado com debounce e reuso das permutações ao trocar estatística T
    session$setInputs(fonte_perm = "sim", cenario_perm = "exponencial", delta_perm = 5, sd1_perm = 8, sd2_perm = 8)
    session$elapse(250)
    idx1 <- indices_atuais()
    testthat::expect_false(sim()$exato)
    testthat::expect_false(is.null(poder_mc()))
    session$setInputs(estat_perm = "mediana")
    testthat::expect_identical(indices_atuais(), idx1)
    testthat::expect_no_error(output$grafico_perm)
    testthat::expect_no_error(output$bloco_poder_mc)
    bloco <- as.character(output$bloco_poder_mc$html)
    testthat::expect_match(bloco, tr("Permutação (mediana)", "Permutation (median)"), fixed = TRUE)
    testthat::expect_match(bloco, tr("t de Welch", "Welch's t"), fixed = TRUE)
  })
})
