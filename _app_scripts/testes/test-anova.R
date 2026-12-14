# =============================================================================
# Script:  test-anova.R (testes do app Análise de variância - ANOVA)
# Autor:  Thiago Meireles
# Atualizado: 2026-12-14
#
# Entrada:
#   - _app_scripts/apps/comum/utilitarios.R
#   - _app_scripts/apps/anova/modulos/*.R
# Saída:
#   - resultado dos testes no console (testthat)
#
# Uso: Rscript _app_scripts/testes/test-anova.R [pt|en]
# Fica fora da pasta do app porque montar_apps.R copia a pasta inteira para o Space.
# =============================================================================

pacman::p_load(testthat, here, shiny, purrr, withr)

args <- commandArgs(trailingOnly = TRUE)
Sys.setenv(APP_IDIOMA = if (length(args) > 0) args[1] else "pt")

pasta_app <- here::here("_app_scripts", "apps", "anova")
modulos <- sort(list.files(file.path(pasta_app, "modulos"), pattern = "\\.R$", full.names = TRUE))
modulos <- c(modulos[basename(modulos) == "dados.R"], modulos[basename(modulos) != "dados.R"])
c(list.files(here::here("_app_scripts", "apps", "comum"), pattern = "\\.R$", full.names = TRUE), modulos) |>
  purrr::walk(source)

testthat::test_that("Aba 1: calcular_anova_um_fator reproduz Morettin & Bussab Exs. 15.1, 15.2, 15.3 e Prob. 15.25/15.27", {
  pr <- presets_anova()

  # Ex. 15.1 — Fator idade (I = 5, n = 20, Tabela 15.7 p. 437 e Quadro 15.1 p. 443)
  r_id <- calcular_anova_um_fator(pr$mb_15_1_idade$df, alpha = 0.05)
  testthat::expect_equal(r_id$k, 5L)
  testthat::expect_equal(r_id$n_tot, 20L)
  testthat::expect_true(r_id$balanceado)
  testthat::expect_equal(r_id$medias_g, c(98.50, 103.25, 107.75, 110.75, 117.25), tolerance = 1e-12)
  testthat::expect_equal(r_id$media_geral, 107.50, tolerance = 1e-12)
  testthat::expect_equal(r_id$sq_ent, 819.00, tolerance = 1e-12)
  testthat::expect_equal(r_id$sq_den, 554.00, tolerance = 1e-12)
  testthat::expect_equal(r_id$sq_tot, 1373.00, tolerance = 1e-12)
  testthat::expect_equal(r_id$gl_ent, 4L)
  testthat::expect_equal(r_id$gl_den, 15L)
  testthat::expect_equal(r_id$qm_ent, 204.75, tolerance = 1e-12)
  testthat::expect_equal(round(r_id$qm_den, 2), 36.93)
  testthat::expect_equal(round(r_id$se, 2), 6.08)
  testthat::expect_equal(round(r_id$s_tot, 2), 8.50)
  testthat::expect_equal(round(r_id$f_val, 2), 5.54)
  testthat::expect_equal(round(r_id$p_val, 4), 0.0061)
  testthat::expect_equal(round(r_id$r2, 4), 0.5965)
  # Prob. 15.27: equivalência com R^2 = 1 - var_barra / var do Cap. 4 (eq. 4.13)
  testthat::expect_equal(r_id$r2, 1 - r_id$var_dentro_n / r_id$var_total_n, tolerance = 1e-12)
  testthat::expect_true(r_id$rejeita)

  # Prob. 15.25 (p. 448, resposta p. 535): IC(mu_40; 0,95) = ]110,77; 123,73[ e IP(Y_40; 0,95) = ]102,77; 131,73[
  g40 <- r_id$resumo_grupos[5, ]
  testthat::expect_equal(round(c(g40$ic_inf, g40$ic_sup), 2), c(110.77, 123.73))
  testthat::expect_equal(round(c(g40$ip_inf, g40$ip_sup), 2), c(102.77, 131.73))

  # Ex. 15.1 — Fator sexo (I = 2, n = 20, Tabela 15.6 p. 433 e eq. 15.36: F = T^2)
  r_sx <- calcular_anova_um_fator(pr$mb_15_1_sexo$df, alpha = 0.05)
  t_sx <- stats::t.test(y ~ grupo, data = pr$mb_15_1_sexo$df, var.equal = TRUE)
  testthat::expect_equal(r_sx$k, 2L)
  testthat::expect_equal(r_sx$medias_g, c(110.1, 104.9), tolerance = 1e-12)
  testthat::expect_equal(r_sx$sq_ent, 135.20, tolerance = 1e-12)
  testthat::expect_equal(r_sx$sq_den, 1237.80, tolerance = 1e-12)
  testthat::expect_equal(round(r_sx$f_val, 2), 1.97)
  testthat::expect_equal(round(r_sx$t_dois, 2), 1.40)
  testthat::expect_equal(r_sx$t_dois^2, r_sx$f_val, tolerance = 1e-12)
  testthat::expect_equal(r_sx$p_val, t_sx$p.value, tolerance = 1e-12)
  testthat::expect_false(r_sx$rejeita)

  # Ex. 15.2 — Período do curso (desbalanceado n = 7, 6, 8; Prob. 15.1–15.2 p. 535)
  r_152 <- calcular_anova_um_fator(pr$mb_15_2_periodo$df, alpha = 0.05)
  testthat::expect_false(r_152$balanceado)
  testthat::expect_equal(round(r_152$media_geral, 2), 3.16)
  testthat::expect_equal(round(r_152$alpha_hat, 2), c(0.22, -0.93, 0.50))
  testthat::expect_equal(sum(r_152$ns_g * r_152$alpha_hat), 0, tolerance = 1e-12)
  testthat::expect_equal(round(r_152$f_val, 2), 11.97)
  testthat::expect_equal(round(r_152$p_val, 4), 0.0005)

  # Ex. 15.3 — Regimes para emagrecer (n = 6, 6, 6; Prob. 15.2 p. 535)
  r_153 <- calcular_anova_um_fator(pr$mb_15_3_regimes$df, alpha = 0.05)
  testthat::expect_equal(r_153$media_geral, 10.70, tolerance = 1e-12)
  testthat::expect_equal(round(r_153$alpha_hat, 2), c(1.63, -2.67, 1.03))
  testthat::expect_equal(round(r_153$sq_ent, 2), 65.08)
  testthat::expect_equal(round(r_153$sq_den, 2), 32.22)
  testthat::expect_equal(round(r_153$f_val, 2), 15.15)
})

testthat::test_that("Aba 1 e 2: reproduzem Agresti & Finlay Cap. 12, Casella & Berger Cap. 11, Bartlett, Welch e K-W", {
  pr <- presets_anova()

  # Agresti & Finlay Exs. 12.1–12.4 e 12.6 (GSS, N = 276, Tabelas 12.1–12.2 e seção 12.3)
  r_af <- calcular_anova_um_fator(pr$af_12_1_ideologia$df, alpha = 0.05)
  testthat::expect_equal(r_af$n_tot, 276L)
  testthat::expect_equal(r_af$ns_g, c(91, 111, 74))
  testthat::expect_equal(round(r_af$medias_g, 2), c(3.23, 3.90, 4.70))
  testthat::expect_equal(round(r_af$sds_g, 2), c(1.28, 1.43, 1.09))
  testthat::expect_equal(round(r_af$sq_ent, 2), 88.43)
  testthat::expect_equal(round(r_af$sq_den, 2), 459.52)
  testthat::expect_equal(round(r_af$qm_den, 2), 1.68)
  testthat::expect_equal(round(r_af$se, 2), 1.30)
  testthat::expect_equal(round(r_af$f_val, 2), 26.27)
  testthat::expect_equal(round(r_af$f_val, 1), 26.3)
  # Regressão com última categoria (Republican) como referência
  testthat::expect_equal(round(r_af$reg_intercepto, 2), 4.70)
  testthat::expect_equal(round(r_af$reg_betas, 2), c(-1.47, -0.80))

  # Casella & Berger Exs. 11.2.1 e 11.2.12 (Trutas, k = 4, N = 19)
  r_cb <- calcular_anova_um_fator(pr$cb_11_2_trutas$df, alpha = 0.05)
  testthat::expect_equal(r_cb$k, 4L)
  testthat::expect_equal(r_cb$n_tot, 19L)
  testthat::expect_equal(round(r_cb$sq_ent, 2), 995.90)
  testthat::expect_equal(round(r_cb$sq_den, 2), 190.83)
  testthat::expect_equal(round(r_cb$qm_den, 2), 12.72)
  testthat::expect_equal(round(r_cb$f_val, 2), 26.09)

  # Bartlett M / C idêntico a stats::bartlett.test, Welch a stats::oneway.test e K-W a stats::kruskal.test
  r_id <- calcular_anova_um_fator(pr$mb_15_1_idade$df, alpha = 0.05)
  bt_id <- stats::bartlett.test(y ~ grupo, data = pr$mb_15_1_idade$df)
  ow_id <- stats::oneway.test(y ~ grupo, data = pr$mb_15_1_idade$df, var.equal = FALSE)
  kw_id <- stats::kruskal.test(y ~ grupo, data = pr$mb_15_1_idade$df)
  testthat::expect_equal(r_id$bart_k2, unname(bt_id$statistic), tolerance = 1e-12)
  testthat::expect_equal(r_id$bart_p, bt_id$p.value, tolerance = 1e-12)
  testthat::expect_equal(r_id$bart_c, 17 / 15, tolerance = 1e-12)
  testthat::expect_equal(r_id$welch_f, unname(ow_id$statistic), tolerance = 1e-12)
  testthat::expect_equal(r_id$welch_p, ow_id$p.value, tolerance = 1e-12)
  testthat::expect_equal(r_id$kw_h, unname(kw_id$statistic), tolerance = 1e-12)
  testthat::expect_equal(r_id$kw_p, kw_id$p.value, tolerance = 1e-12)

  # Prob. 15.22 (Ex. 15.3): a fórmula da seção 15.5 dá K² = 1,31 (p = 0,520); a resposta da p. 535 (2,01) não se reproduz
  r_153 <- calcular_anova_um_fator(pr$mb_15_3_regimes$df, alpha = 0.05)
  testthat::expect_equal(round(r_153$bart_k2, 2), 1.31)
  testthat::expect_equal(round(r_153$bart_p, 3), 0.520)
  testthat::expect_equal(r_153$bart_k2, unname(stats::bartlett.test(y ~ grupo, data = pr$mb_15_3_regimes$df)$statistic), tolerance = 1e-12)
})

testthat::test_that("Aba 3: comparacoes_multiplas_anova e contrastes batem com TukeyHSD, A&F Tab. 12.3, M&B 15.5–15.6 e Teo. 11.2.8", {
  pr <- presets_anova()

  # Ex. 15.1 (Idade): separação entre Tukey, Bonferroni e Scheffé no par 40 vs. 25 anos (dif = 14,00)
  r_id <- calcular_anova_um_fator(pr$mb_15_1_idade$df, alpha = 0.05)
  cm_id <- comparacoes_multiplas_anova(r_id, alpha = 0.05)
  tuk_r <- stats::TukeyHSD(stats::aov(y ~ grupo, data = pr$mb_15_1_idade$df))$grupo
  testthat::expect_equal(cm_id$c_pares, 10L)
  testthat::expect_equal(round(cm_id$fwer_exata_bal, 4), 0.2576)
  testthat::expect_equal(round(c(cm_id$mult_sem, cm_id$mult_tukey, cm_id$mult_bonf, cm_id$mult_scheffe), 2), c(2.13, 3.09, 3.29, 3.50))
  testthat::expect_equal(cm_id$tabela$diff, unname(tuk_r[, "diff"]), tolerance = 1e-10)
  testthat::expect_equal(cm_id$tabela$tukey_inf, unname(tuk_r[, "lwr"]), tolerance = 1e-10)
  testthat::expect_equal(cm_id$tabela$tukey_sup, unname(tuk_r[, "upr"]), tolerance = 1e-10)
  testthat::expect_equal(cm_id$tabela$p_tukey, unname(tuk_r[, "p adj"]), tolerance = 1e-10)

  # Par 40 anos - 25 anos (diff = 14): significativo em Tukey, não significativo em Bonferroni e Scheffé
  idx_40_25 <- which(abs(cm_id$tabela$diff - 14) < 1e-9)
  testthat::expect_length(idx_40_25, 1L)
  testthat::expect_true(cm_id$tabela$sig_sem[idx_40_25])
  testthat::expect_true(cm_id$tabela$sig_tukey[idx_40_25])
  testthat::expect_false(cm_id$tabela$sig_bonf[idx_40_25])
  testthat::expect_false(cm_id$tabela$sig_scheffe[idx_40_25])
  testthat::expect_equal(round(c(cm_id$tabela$tukey_inf[idx_40_25], cm_id$tabela$tukey_sup[idx_40_25]), 2), c(0.73, 27.27))
  testthat::expect_equal(round(c(cm_id$tabela$bonf_inf[idx_40_25], cm_id$tabela$bonf_sup[idx_40_25]), 2), c(-0.12, 28.12))
  testthat::expect_equal(round(c(cm_id$tabela$scheffe_inf[idx_40_25], cm_id$tabela$scheffe_sup[idx_40_25]), 2), c(-1.02, 29.02))

  # Agresti & Finlay Tabela 12.3 (p. 378, desbalanceado n = 91, 111, 74)
  r_af <- calcular_anova_um_fator(pr$af_12_1_ideologia$df, alpha = 0.05)
  cm_af <- comparacoes_multiplas_anova(r_af, alpha = 0.05)
  tuk_af <- stats::TukeyHSD(stats::aov(y ~ grupo, data = pr$af_12_1_ideologia$df))$grupo
  testthat::expect_equal(cm_af$tabela$tukey_inf, unname(tuk_af[, "lwr"]), tolerance = 1e-10)
  testthat::expect_equal(cm_af$tabela$tukey_sup, unname(tuk_af[, "upr"]), tolerance = 1e-10)
  testthat::expect_equal(round(cm_af$tabela$bonf_inf, 2), c(0.23, 0.98, 0.33))
  testthat::expect_equal(round(cm_af$tabela$bonf_sup, 2), c(1.11, 1.96, 1.27))
  testthat::expect_equal(round(cm_af$tabela$tukey_inf, 2), c(0.24, 0.99, 0.34))
  testthat::expect_equal(round(cm_af$tabela$tukey_sup, 2), c(1.10, 1.95, 1.26))

  # Casella & Berger: contraste Controle vs. média das 3 toxinas e contraste maximal de Cauchy-Schwarz (Teo. 11.2.8)
  r_cb <- calcular_anova_um_fator(pr$cb_11_2_trutas$df, alpha = 0.05)
  cfg_u <- construir_pesos_contraste(r_cb, "ultimo_vs_demais")
  ct_u <- avaliar_contraste_linear(r_cb, cfg_u$pesos, cfg_u$rotulo, alpha = 0.05)
  testthat::expect_equal(sum(cfg_u$pesos), 0, tolerance = 1e-12)
  testthat::expect_equal(round(ct_u$est, 2), -12.61)
  testthat::expect_equal(round(ct_u$ep, 4), 2.0130)
  testthat::expect_equal(round(ct_u$ic_t, 2), c(-16.90, -8.32))
  testthat::expect_equal(round(ct_u$ic_scheffe, 2), c(-18.93, -6.29))

  # Contraste maximal de Cauchy-Schwarz recupera exatamente SQEntre, F e valor-p global da ANOVA!
  cfg_max <- construir_pesos_contraste(r_cb, "otimo_scheffe")
  ct_max <- avaliar_contraste_linear(r_cb, cfg_max$pesos, cfg_max$rotulo, alpha = 0.05)
  testthat::expect_equal(ct_max$sq_contraste, r_cb$sq_ent, tolerance = 1e-10)
  testthat::expect_equal(ct_max$f_equiv, r_cb$f_val, tolerance = 1e-10)
  testthat::expect_equal(ct_max$p_scheffe, r_cb$p_val, tolerance = 1e-10)
})

testthat::test_that("Aba 4: calcular_hierarquico_normal reproduz Gelman et al. Cap. 5 (8 escolas, cruzamento de C e 3 escolas)", {
  pr_h <- presets_hierarquico()

  # Oito escolas com priori uniforme em tau (Tabelas 5.2–5.3 e Figs. 5.5–5.6, pp. 119–123)
  p8 <- pr_h$gelman_8_escolas
  r8 <- calcular_hierarquico_normal(
    y = p8$y, sigma = p8$sigma, nomes = p8$nomes, nomes_curtos = p8$nomes_curtos,
    modo_tau = "bayes", priori = "uniforme", escala_hc = p8$escala_hc, tau_max = p8$tau_max,
    corte_destaque = p8$corte_destaque
  )
  testthat::expect_equal(round(r8$mu_pool, 2), 7.69)
  testthat::expect_equal(round(r8$se_pool, 2), 4.07)
  testthat::expect_equal(round(r8$chi2_homog, 2), 4.71)
  testthat::expect_lt(r8$tau2_anova_bruto, 0)
  testthat::expect_equal(r8$tau_moda, 0)
  # Escola A: mediana 10,2 e intervalo [-2,1; 31,6] na grade (Tabela 5.3 traz 10 e [-2; 31] de 200 simulações);
  # P(theta_A > 28 | y) < 10% (4,4%)
  testthat::expect_equal(round(r8$tabela$mediana_parcial[1], 1), 10.2)
  testthat::expect_equal(round(r8$tabela$parcial_inf[1], 1), -2.1)
  testthat::expect_equal(round(r8$tabela$parcial_sup[1], 1), 31.6)
  testthat::expect_lt(r8$tabela$prob_acima[1], 0.10)
  testthat::expect_equal(round(r8$tabela$prob_acima[1], 3), 0.044)

  # Figura 5.6 (p. 122): E(theta_C | tau, y) fica acima de E e F para tau pequeno e abaixo para tau grande
  c_peq <- r8$curvas_tau[r8$curvas_tau$tau == min(r8$curvas_tau$tau), ]
  c_grd <- r8$curvas_tau[r8$curvas_tau$tau == max(r8$curvas_tau$tau), ]
  testthat::expect_true(c_peq$esperanca[c_peq$grupo == "C"] >= c_peq$esperanca[c_peq$grupo == "E"])
  testthat::expect_true(c_grd$esperanca[c_grd$grupo == "C"] < c_grd$esperanca[c_grd$grupo == "E"])
  testthat::expect_true(c_grd$esperanca[c_grd$grupo == "C"] < c_grd$esperanca[c_grd$grupo == "F"])

  # Três escolas (Seção 5.7, Fig. 5.10, p. 132): Half-Cauchy(25) reduz drasticamente a cauda direita de tau
  p3 <- pr_h$gelman_3_escolas
  r3_u <- calcular_hierarquico_normal(
    y = p3$y, sigma = p3$sigma, nomes = p3$nomes, nomes_curtos = p3$nomes_curtos,
    modo_tau = "bayes", priori = "uniforme", escala_hc = 25, tau_max = p3$tau_max
  )
  r3_hc <- calcular_hierarquico_normal(
    y = p3$y, sigma = p3$sigma, nomes = p3$nomes, nomes_curtos = p3$nomes_curtos,
    modo_tau = "bayes", priori = "half_cauchy", escala_hc = 25, tau_max = p3$tau_max
  )
  testthat::expect_lt(r3_hc$tau_mediana, r3_u$tau_mediana)
  testthat::expect_lt(r3_hc$tau_ic[2], r3_u$tau_ic[2])

  # A grade não trunca a cauda de p(tau | y) na janela do gráfico: com J = 3 e priori uniforme,
  # cerca de 12% da massa fica acima de tau = 120; quantis conferidos com stats::integrate()
  lp_tau <- function(t) {
    w <- 1 / (p3$sigma^2 + t^2)
    v <- 1 / sum(w)
    m <- sum(w * p3$y) * v
    0.5 * log(v) - 0.5 * sum(log(p3$sigma^2 + t^2)) - 0.5 * sum(w * (p3$y - m)^2)
  }
  dens_tau <- Vectorize(\(t) exp(lp_tau(t) - lp_tau(0)))
  z_tau <- stats::integrate(dens_tau, 0, Inf)$value
  cdf_tau <- \(q) stats::integrate(dens_tau, 0, q)$value / z_tau
  q975_exato <- stats::uniroot(\(q) cdf_tau(q) - 0.975, c(100, 5000))$root
  med_exata <- stats::uniroot(\(q) cdf_tau(q) - 0.5, c(1, 100))$root
  testthat::expect_gt(1 - cdf_tau(p3$tau_max), 0.10)
  testthat::expect_gt(r3_u$tau_ic[2], 500)
  testthat::expect_equal(r3_u$tau_ic[2], q975_exato, tolerance = 0.01)
  testthat::expect_equal(r3_u$tau_mediana, med_exata, tolerance = 0.005)
  testthat::expect_gt(r3_u$tau_ic[2], r3_u$tau_vis)
  r3_largo <- calcular_hierarquico_normal(
    y = p3$y, sigma = p3$sigma, nomes = p3$nomes, nomes_curtos = p3$nomes_curtos,
    modo_tau = "bayes", priori = "uniforme", escala_hc = 25, tau_max = 2000
  )
  testthat::expect_equal(r3_largo$tau_ic[2], r3_u$tau_ic[2], tolerance = 0.005)
  testthat::expect_equal(r3_largo$tau_mediana, r3_u$tau_mediana, tolerance = 0.005)
  testthat::expect_true(all(r3_u$grade_tau$tau <= r3_u$tau_vis))

  # No modo fixo, tau -> 0 converge para mu_pool e grupos menores têm maior peso B_j
  bh <- withr::with_seed(2026, gerar_base_hierarquica())
  sim5 <- montar_dados_sim_hier(bh, mu_verdadeiro = 50, tau_real = 6, sigma_y = 8)
  r5_fixo <- calcular_hierarquico_normal(
    y = sim5$y, sigma = sim5$sigma, nomes = pr_h$sim_5_grupos$nomes,
    nomes_curtos = pr_h$sim_5_grupos$nomes_curtos, n_grupos = sim5$n,
    modo_tau = "fixo", tau_fixo = 4
  )
  testthat::expect_true(all(diff(r5_fixo$tabela$peso_b) < 0))
})

testthat::test_that("mod_decomposicao_anova_server sincroniza anova_reativa, 3 gráficos e preserva sorteio base", {
  an_rv <- shiny::reactiveVal(NULL)
  modo_rv <- shiny::reactiveVal("light")

  shiny::testServer(mod_decomposicao_anova_server, args = list(modo = modo_rv, anova_reativa = an_rv), {
    session$setInputs(
      preset_an = "mb_15_1_idade", k_grp = 3, sep_m = 3, sd_d = 4, n_grp = 15,
      sortear = 0, alpha_an = 0.05, vis_an = "grupos"
    )
    session$elapse(250)
    testthat::expect_equal(res()$sq_ent, 819, tolerance = 1e-12)
    testthat::expect_equal(an_rv()$sq_ent, 819, tolerance = 1e-12)
    testthat::expect_no_error(output$vb_f_an)
    testthat::expect_no_error(output$grafico_anova)
    testthat::expect_no_error(output$tabela_anova)
    testthat::expect_no_error(output$tabela_grupos)
    testthat::expect_no_error(output$resumo_r2)

    # Demais visões e modo escuro
    modo_rv("dark")
    session$setInputs(vis_an = "ics")
    testthat::expect_no_error(output$grafico_anova)
    session$setInputs(vis_an = "curva_f", preset_an = "af_12_1_ideologia")
    session$elapse(250)
    testthat::expect_equal(res()$n_tot, 276L)
    testthat::expect_no_error(output$grafico_anova)

    # Simulação preserva matriz padronizada ao mover sep_m e sd_d
    session$setInputs(preset_an = "sim_normal", k_grp = 3, n_grp = 12, sep_m = 2, sd_d = 4)
    session$elapse(250)
    z_antes <- base_z()
    session$setInputs(sep_m = 5, sd_d = 3, vis_an = "grupos")
    session$elapse(250)
    testthat::expect_identical(base_z(), z_antes)
    testthat::expect_no_error(output$grafico_anova)
  })
})

testthat::test_that("mod_pressupostos_anova_server opera sobre Aba 1, cenários de diagnóstico e log(Y)", {
  pr <- presets_anova()
  an_rv <- shiny::reactiveVal(calcular_anova_um_fator(pr$mb_15_1_idade$df, rotulo_curto = pr$mb_15_1_idade$curto))

  shiny::testServer(mod_pressupostos_anova_server, args = list(modo = shiny::reactiveVal("light"), anova_reativa = an_rv), {
    session$setInputs(fonte_pr = "aba1", sortear_pr = 0, usar_log = FALSE, alpha_pr = 0.05)
    session$elapse(250)
    testthat::expect_equal(round(an_diag()$bart_k2, 3), 0.299)
    testthat::expect_no_error(output$vb_bart)
    testthat::expect_no_error(output$grafico_res)
    testthat::expect_no_error(output$grafico_qq)
    testthat::expect_no_error(output$tabela_testes_pr)
    sub_razao <- output$vb_razao_dp_sub
    if (identical(idioma, "en")) {
      testthat::expect_false(grepl("mín|máx", sub_razao))
    } else {
      testthat::expect_true(grepl("mín", sub_razao, fixed = TRUE))
    }

    # Cenário log-normal com e sem log(Y)
    session$setInputs(fonte_pr = "sim_lognormal", usar_log = FALSE)
    session$elapse(250)
    df_ln <- dados_brutos()$df
    session$setInputs(usar_log = TRUE)
    session$flushReact()
    testthat::expect_true(log_aplicado())
    testthat::expect_identical(dados_brutos()$df, df_ln)
    testthat::expect_no_error(output$grafico_res)
    testthat::expect_no_error(output$grafico_qq)
  })
})

testthat::test_that("mod_comparacoes_anova_server renderiza os 4 métodos e contrastes lineares", {
  pr <- presets_anova()
  an_rv <- shiny::reactiveVal(calcular_anova_um_fator(pr$cb_11_2_trutas$df, rotulo_curto = pr$cb_11_2_trutas$curto))

  shiny::testServer(mod_comparacoes_anova_server, args = list(modo = shiny::reactiveVal("dark"), anova_reativa = an_rv), {
    session$setInputs(alpha_comp = 0.05, metodo_ic = "todos", tipo_contraste = "ultimo_vs_demais")
    session$elapse(250)
    testthat::expect_equal(comp_res()$c_pares, 6L)
    testthat::expect_equal(round(contraste_res()$est, 2), -12.61)
    testthat::expect_no_error(output$vb_pares)
    testthat::expect_no_error(output$vb_mult)
    testthat::expect_no_error(output$grafico_comp)
    testthat::expect_no_error(output$tabela_comp)
    testthat::expect_no_error(output$bloco_contraste)

    session$setInputs(metodo_ic = "tukey", tipo_contraste = "otimo_scheffe")
    session$flushReact()
    testthat::expect_equal(contraste_res()$f_equiv, an_rv()$f_val, tolerance = 1e-10)
    testthat::expect_no_error(output$grafico_comp)

    # Com I = 2 (fator sexo) há um único par e os quatro intervalos coincidem
    an_rv(calcular_anova_um_fator(pr$mb_15_1_sexo$df, rotulo_curto = pr$mb_15_1_sexo$curto))
    session$setInputs(metodo_ic = "todos")
    session$flushReact()
    testthat::expect_equal(comp_res()$c_pares, 1L)
    testthat::expect_equal(comp_res()$mult_tukey, comp_res()$mult_scheffe, tolerance = 1e-10)
    testthat::expect_no_error(output$grafico_comp)
  })
})

testthat::test_that("mod_alem_anova_server renderiza oito escolas, 3 visões e preserva base simulada ao variar tau", {
  shiny::testServer(mod_alem_anova_server, args = list(modo = shiny::reactiveVal("light")), {
    session$setInputs(
      preset_pp = "gelman_8_escolas", tau_real = 5, sigma_ind = 8, sim_pp = 0,
      modo_tau = "bayes", priori_tau = "uniforme", tau_pp = 5, vis_pp = "intervalos"
    )
    session$elapse(250)
    testthat::expect_equal(round(res_pp()$mu_pool, 2), 7.69)
    testthat::expect_no_error(output$vb_pool)
    testthat::expect_no_error(output$vb_tau)
    testthat::expect_no_error(output$vb_enc)
    testthat::expect_no_error(output$grafico_pp)
    testthat::expect_no_error(output$tabela_pp)

    session$setInputs(vis_pp = "curvas_tau")
    testthat::expect_no_error(output$grafico_pp)
    session$setInputs(preset_pp = "gelman_3_escolas", priori_tau = "half_cauchy", vis_pp = "post_tau")
    session$flushReact()
    testthat::expect_no_error(output$grafico_pp)
    # Uniforme com J = 3: limite superior de tau além da janela (subtítulo do gráfico)
    session$setInputs(priori_tau = "uniforme")
    session$flushReact()
    testthat::expect_gt(res_pp()$tau_ic[2], res_pp()$tau_vis)
    testthat::expect_no_error(output$grafico_pp)
    testthat::expect_no_error(output$vb_tau_sub)

    # Simulação de 5 grupos preserva sorteio ao mover tau_pp no modo fixo!
    session$setInputs(preset_pp = "sim_5_grupos", modo_tau = "fixo", tau_pp = 3, vis_pp = "intervalos")
    session$elapse(250)
    y_antes <- res_pp()$tabela$sem_pooling
    session$setInputs(tau_pp = 12)
    session$elapse(250)
    testthat::expect_identical(res_pp()$tabela$sem_pooling, y_antes)
    testthat::expect_no_error(output$grafico_pp)
    testthat::expect_no_error(output$tabela_pp)
  })
})

testthat::test_that("app.R, _data/apps.yml e HTML em inglês carregam sem vazamento de português", {
  temas <- yaml::read_yaml(here::here("_data", "apps.yml"))
  entrada <- purrr::detect(temas, \(x) identical(x$slug, "anova"))
  testthat::expect_false(is.null(entrada))
  testthat::expect_null(entrada$revisao)
  testthat::expect_identical(entrada$slug_en, "anova")
  testthat::expect_identical(entrada$atualizado, "2026-12-14")
  testthat::expect_true(file.exists(here::here("apps", "anova", "index.html")))
  testthat::expect_true(file.exists(here::here("apps", "en", "anova", "index.html")))

  amb <- new.env(parent = globalenv())
  app_obj <- withr::with_dir(pasta_app, source("app.R", local = amb)$value)
  testthat::expect_s3_class(app_obj, "shiny.appobj")

  # Detector de vazamento de português (validado encontrando >= 6 marcadores em pt e 0 em en)
  marcadores <- c("valor-p", "Decisão", "Não rejeitar", "Rejeitar", " não ", "Exemplo", "ção ", "Variação", "Cuidados")
  html <- paste(
    as.character(mod_decomposicao_anova_ui("a")),
    as.character(mod_pressupostos_anova_ui("b")),
    as.character(mod_comparacoes_anova_ui("c")),
    as.character(mod_alem_anova_ui("d")),
    unlist(purrr::map(presets_anova(), "nota")),
    unlist(purrr::map(cenarios_pressupostos(), "nota")),
    unlist(purrr::map(presets_hierarquico(), "nota")),
    collapse = " "
  )
  achados <- marcadores[purrr::map_lgl(marcadores, \(m) grepl(m, html, fixed = TRUE))]
  if (identical(idioma, "en")) {
    testthat::expect_identical(achados, character(0))
  } else {
    testthat::expect_true(length(achados) >= 6L)
  }
})
