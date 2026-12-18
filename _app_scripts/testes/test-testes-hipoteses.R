# =============================================================================
# Script:  test-testes-hipoteses.R (testes do app Testes de hipóteses)
# Autor:  Thiago Meireles
# Atualizado: 2026-12-03
#
# Entrada:
#   - _app_scripts/apps/comum/utilitarios.R
#   - _app_scripts/apps/testes-hipoteses/modulos/*.R
# Saída:
#   - resultado dos testes no console (testthat)
#
# Uso: Rscript _app_scripts/testes/test-testes-hipoteses.R [pt|en]
# Fica fora da pasta do app porque montar_apps.R copia a pasta inteira para o Space.
# =============================================================================

pacman::p_load(testthat, here, shiny, purrr, withr)

args <- commandArgs(trailingOnly = TRUE)
Sys.setenv(APP_IDIOMA = if (length(args) > 0) args[1] else "pt")

pasta_app <- here::here("_app_scripts", "apps", "testes-hipoteses")
modulos <- sort(list.files(file.path(pasta_app, "modulos"), pattern = "\\.R$", full.names = TRUE))
modulos <- c(modulos[basename(modulos) == "dados.R"], modulos[basename(modulos) != "dados.R"])
c(list.files(here::here("_app_scripts", "apps", "comum"), pattern = "\\.R$", full.names = TRUE), modulos) |>
  purrr::walk(source)

testthat::test_that("Aba 1: funções puras reproduzem os exemplos de Morettin & Bussab e Agresti & Finlay", {
  # M&B Ex. 12.2: café, Z bilateral, n = 16, sigma = 20, mu0 = 500, xbar = 492, alpha = 1%
  mb122 <- calcular_teste_hipotese("media_z", est_obs = 492, h0_val = 500, disp = 20, n = 16, alt = "bilateral", alpha = 0.01)
  testthat::expect_equal(mb122$ep, 5)
  testthat::expect_equal(mb122$stat, -1.6)
  testthat::expect_equal(round(mb122$crit_orig, 2), c(487.12, 512.88))
  testthat::expect_equal(round(mb122$valor_p, 4), 0.1096)
  testthat::expect_false(mb122$rejeita)
  testthat::expect_true(mb122$ic_bilateral[1] <= 500 && 500 <= mb122$ic_bilateral[2])

  # M&B Ex. 12.10: cigarros, t unilateral >, n = 25, xbar = 31.5, mu0 = 30, s = 3, alpha = 5%
  mb1210 <- calcular_teste_hipotese("media_t", est_obs = 31.5, h0_val = 30, disp = 3, n = 25, alt = "maior", alpha = 0.05)
  testthat::expect_equal(mb1210$gl, 24L)
  testthat::expect_equal(mb1210$ep, 0.6)
  testthat::expect_equal(mb1210$stat, 2.5)
  testthat::expect_equal(round(mb1210$crit[2], 3), 1.711)
  testthat::expect_equal(round(mb1210$valor_p, 4), 0.0098)
  testthat::expect_true(mb1210$rejeita)
  testthat::expect_equal(round(mb1210$ic_bilateral, 2), c(30.26, 32.74))

  # A&F Ex. 6.4: anorexia (resumo SPSS: ybar = 3.007, s = 7.309, n = 29, mu0 = 0)
  af64 <- calcular_teste_hipotese("media_t", est_obs = 3.007, h0_val = 0, disp = 7.309, n = 29, alt = "maior", alpha = 0.05)
  testthat::expect_equal(round(af64$stat, 2), 2.22)
  testthat::expect_equal(round(af64$valor_p, 4), 0.0175)
  testthat::expect_equal(round(af64$ic_bilateral, 3), c(0.227, 5.787))

  # A&F Exs. 6.2 vs. 6.7: ideologia GSS (n = 186 vs. n = 1331)
  af62 <- calcular_teste_hipotese("media_t", est_obs = 4.075, h0_val = 4.0, disp = 1.512, n = 186, alt = "bilateral", alpha = 0.05)
  testthat::expect_equal(round(af62$stat, 2), 0.68)
  testthat::expect_equal(round(af62$valor_p, 4), 0.4996)
  testthat::expect_equal(round(af62$ic_bilateral, 3), c(3.856, 4.294))
  testthat::expect_false(af62$rejeita)

  af67 <- calcular_teste_hipotese("media_t", est_obs = 4.12, h0_val = 4.0, disp = 1.38, n = 1331, alt = "bilateral", alpha = 0.05)
  testthat::expect_equal(round(af67$stat, 2), 3.17)
  testthat::expect_equal(round(af67$valor_p, 4), 0.0015)
  testthat::expect_equal(round(af67$ic_bilateral, 3), c(4.046, 4.194))
  testthat::expect_true(af67$rejeita)

  # M&B Exs. 12.3 e 12.5: audiência de TV (y = 104 em n = 200, p0 = 0.60, <)
  mb123 <- calcular_teste_hipotese("prop", est_obs = 0.52, h0_val = 0.60, n = 200, alt = "menor", alpha = 0.05, y_prop = 104L)
  testthat::expect_true(mb123$regra_10)
  testthat::expect_equal(round(mb123$ep, 4), 0.0346)
  testthat::expect_equal(round(mb123$crit_orig[1], 3), 0.543)
  testthat::expect_equal(round(mb123$stat, 2), -2.31)
  testthat::expect_equal(round(mb123$valor_p, 4), 0.0105)
  testthat::expect_equal(round(mb123$valor_p_binom, 4), 0.0131)

  # A&F Ex. 6.6: Florida Poll (n = 1200 vs. n = 4800 com p_hat = 0.52)
  af66_a <- calcular_teste_hipotese("prop", est_obs = 0.52, h0_val = 0.50, n = 1200, alt = "bilateral", alpha = 0.05, y_prop = 624L)
  af66_b <- calcular_teste_hipotese("prop", est_obs = 0.52, h0_val = 0.50, n = 4800, alt = "bilateral", alpha = 0.05, y_prop = 2496L)
  testthat::expect_equal(round(af66_a$stat, 2), 1.39)
  testthat::expect_equal(round(af66_a$valor_p, 4), 0.1659)
  testthat::expect_false(af66_a$rejeita)
  testthat::expect_equal(round(af66_b$stat, 2), 2.77)
  testthat::expect_equal(round(af66_b$valor_p, 4), 0.0056)
  testthat::expect_true(af66_b$rejeita)

  # A&F Ex. 6.10: n = 10 pequeno (y = 1, p0 = 0.50)
  af610 <- calcular_teste_hipotese("prop", est_obs = 0.10, h0_val = 0.50, n = 10, alt = "menor", alpha = 0.05, y_prop = 1L)
  testthat::expect_false(af610$regra_10)
  testthat::expect_equal(af610$valor_p_binom, 11 / 1024)
  testthat::expect_equal(round(af610$valor_p, 4), 0.0057)
  af610_bi <- calcular_teste_hipotese("prop", est_obs = 0.10, h0_val = 0.50, n = 10, alt = "bilateral", alpha = 0.05, y_prop = 1L)
  testthat::expect_equal(af610_bi$valor_p_binom, 22 / 1024)

  # M&B Ex. 12.8: variância normal (n = 16, s2 = 169, sigma0^2 = 100, alpha = 5%)
  mb128 <- calcular_teste_hipotese("var_qui2", est_obs = 169, h0_val = 100, n = 16, alt = "bilateral", alpha = 0.05)
  testthat::expect_equal(mb128$gl, 15L)
  testthat::expect_equal(mb128$stat, 25.35)
  testthat::expect_equal(round(mb128$crit, 3), c(6.262, 27.488))
  testthat::expect_equal(round(mb128$valor_p, 4), 0.0909)
  testthat::expect_equal(round(mb128$ic_bilateral, 2), c(92.22, 404.81))
  testthat::expect_false(mb128$rejeita)
})

testthat::test_that("v0.3: decisão única com binomial exato e limite unilateral como dual do teste", {
  # A&F Ex. 6.10 com alpha = 1%: o Z normal (0,0057) rejeitaria, o binomial exato (0,0107) não
  af610_01 <- calcular_teste_hipotese("prop", est_obs = 0.10, h0_val = 0.50, n = 10, alt = "menor", alpha = 0.01, y_prop = 1L)
  testthat::expect_true(af610_01$usa_binom)
  testthat::expect_true(af610_01$rejeita_normal)
  testthat::expect_false(af610_01$rejeita)
  testthat::expect_equal(af610_01$valor_p_decisao, 11 / 1024)
  testthat::expect_equal(round(af610_01$valor_p_binom - af610_01$valor_p, 4), 0.0050)

  # Limites unilaterais: M&B Ex. 12.10 (mu >= 30,473), A&F Ex. 6.4 (mu >= 0,698), M&B Ex. 12.3 (p <= 0,577)
  mb1210 <- calcular_teste_hipotese("media_t", est_obs = 31.5, h0_val = 30, disp = 3, n = 25, alt = "maior", alpha = 0.05)
  testthat::expect_equal(round(mb1210$limite_unilateral[1], 3), 30.473)
  af64 <- calcular_teste_hipotese("media_t", est_obs = 3.007, h0_val = 0, disp = 7.309, n = 29, alt = "maior", alpha = 0.05)
  testthat::expect_equal(round(af64$limite_unilateral[1], 3), 0.698)
  mb123 <- calcular_teste_hipotese("prop", est_obs = 0.52, h0_val = 0.60, n = 200, alt = "menor", alpha = 0.05, y_prop = 104L)
  testthat::expect_equal(round(mb123$limite_unilateral[2], 3), 0.577)
  testthat::expect_null(calcular_teste_hipotese("media_z", 492, 500, 20, 16, "bilateral", 0.01)$limite_unilateral)

  # Dualidade em 400 casos sorteados: rejeitar H0 <=> valor nulo fora do limite unilateral
  dual_ok <- withr::with_seed(2026, purrr::map_lgl(seq_len(400), \(i) {
    tipo <- sample(c("media_z", "media_t", "var_qui2"), 1)
    alt <- sample(c("maior", "menor"), 1)
    r <- if (identical(tipo, "var_qui2")) {
      calcular_teste_hipotese(tipo, est_obs = stats::runif(1, 20, 300), h0_val = 100, n = sample(5:60, 1), alt = alt, alpha = 0.05)
    } else {
      calcular_teste_hipotese(tipo, est_obs = stats::rnorm(1, 50, 3), h0_val = 50, disp = 6, n = sample(5:80, 1), alt = alt, alpha = 0.05)
    }
    fora <- r$h0_val < r$limite_unilateral[1] || r$h0_val > r$limite_unilateral[2]
    identical(fora, r$rejeita)
  }))
  testthat::expect_true(all(dual_ok))

  # Aba 2: M&B Tabela 12.1 com os cortes arredondados do livro (487,1 e 512,9)
  mus <- c(500, 515, 520, 525)
  pod_livro <- 1 - (stats::pnorm(512.9, mus, 5) - stats::pnorm(487.1, mus, 5))
  testthat::expect_equal(round(100 * pod_livro, 1), c(1.0, 66.3, 92.2, 99.2))
  testthat::expect_equal(round(100 * (1 - pod_livro[2:4]), 1), c(33.7, 7.8, 0.8))

  # Aba 3: com sigma estimado (t) os rótulos não falam em UMP; com Z, falam
  testthat::expect_false(any(grepl("UMP", levels(comparar_ump_bilateral(50, 6, 25L, 0.05, "t")$teste), fixed = TRUE)))
  testthat::expect_true(all(grepl("UMP", levels(comparar_ump_bilateral(50, 6, 25L, 0.05, "z")$teste), fixed = TRUE)))

  # Notas: erros que a v0.3 corrigiu não voltam
  notas <- paste(unlist(purrr::map(c(presets_passos_teste(), presets_erros_poder(), presets_multiplos_testes()), "nota")), collapse = " ")
  testthat::expect_false(grepl("subestima a cauda em", notas, fixed = TRUE))
  testthat::expect_false(grepl("seções 6.1 e 6.7", notas, fixed = TRUE))
  testthat::expect_false(grepl(tr("100 testes independentes sem efeito", "100 independent tests with no real effect"), notas, fixed = TRUE))
  testthat::expect_true(grepl(tr("π(513) e β(513)", "π(513) and β(513)"), notas, fixed = TRUE))
})

testthat::test_that("Abas 2, 3 e 4: poder, tamanhos amostrais, ordenação de fatores e múltiplos testes", {
  # Aba 2: M&B Tabela 12.1 (mu0 = 500, mu1 = 515, sigma = 20, n = 16, alpha = 1% bilateral)
  ep_mb <- calcular_erros_poder("media", theta0 = 500, theta1 = 515, sigma = 20, n = 16, alpha = 0.01, alt = "bilateral")
  testthat::expect_true(is.finite(ep_mb$xc_inf) && is.finite(ep_mb$xc_sup))
  testthat::expect_equal(round(ep_mb$poder, 3), 0.664)
  testthat::expect_equal(round(ep_mb$beta, 3), 0.336)

  # Aba 2: C&B Ex. 8.3.4 (n = 5, alpha = 0.10, deslocamento 1 sigma)
  ep_cb <- calcular_erros_poder("media", theta0 = 50, theta1 = 56, sigma = 6, n = 5, alpha = 0.10, alt = "maior")
  testthat::expect_equal(round(ep_cb$poder, 3), 0.830)

  # Aba 2: A&F Ex. 6.9 (astrologia: p0 = 1/3, n = 116, ep0 != ep1)
  ep_af50 <- calcular_erros_poder("prop", theta0 = 0.3333, theta1 = 0.50, n = 116, alpha = 0.05, alt = "maior")
  ep_af40 <- calcular_erros_poder("prop", theta0 = 0.3333, theta1 = 0.40, n = 116, alpha = 0.05, alt = "maior")
  ep_af01 <- calcular_erros_poder("prop", theta0 = 0.3333, theta1 = 0.50, n = 116, alpha = 0.01, alt = "maior")
  testthat::expect_equal(round(ep_af50$ep0, 4), 0.0438)
  testthat::expect_equal(round(ep_af50$ep1, 4), 0.0464)
  testthat::expect_equal(round(ep_af50$xc_sup, 4), 0.4053)
  testthat::expect_equal(round(ep_af50$beta, 3), 0.021)
  testthat::expect_equal(round(ep_af50$poder, 3), 0.979)
  testthat::expect_equal(round(ep_af40$beta, 3), 0.547)
  testthat::expect_equal(round(ep_af01$beta, 3), 0.081)

  # Aba 3: níveis do fator n_rot nunca trocam para ordem alfabética ("n = 120" depois de "n = 60")
  cv60 <- curva_poder_n(mu0 = 50, sigma = 6, n = 60L, alpha = 0.05, alt = "bilateral", dist = "z")
  testthat::expect_identical(levels(cv60$n_rot), c("n = 30", "n = 60", "n = 120"))

  # Aba 3: poder t não central < poder Z em amostra pequena (n = 10), coincidindo em mu = mu0 = alpha
  p_z10 <- poder_vetor_media(c(50, 54), mu0 = 50, sigma = 6, n = 10L, alpha = 0.05, alt = "bilateral", dist = "z")
  p_t10 <- poder_vetor_media(c(50, 54), mu0 = 50, sigma = 6, n = 10L, alpha = 0.05, alt = "bilateral", dist = "t")
  testthat::expect_equal(p_z10[1], 0.05, tolerance = 1e-12)
  testthat::expect_equal(p_t10[1], 0.05, tolerance = 1e-12)
  testthat::expect_lt(p_t10[2], p_z10[2])

  # Aba 3: Fig. 8.3.3 de Casella & Berger (unilateral > vence bilateral em mu > 50, mas cai < alpha em mu < 50)
  ump_df <- comparar_ump_bilateral(50, 6, n = 25L, alpha = 0.05, dist = "z")
  p_dir_pos <- poder_vetor_media(53, 50, 6, 25L, 0.05, "maior", "z")
  p_bi_pos <- poder_vetor_media(53, 50, 6, 25L, 0.05, "bilateral", "z")
  p_dir_neg <- poder_vetor_media(47, 50, 6, 25L, 0.05, "maior", "z")
  testthat::expect_equal(length(levels(ump_df$teste)), 3L)
  testthat::expect_gt(p_dir_pos, p_bi_pos)
  testthat::expect_lt(p_dir_neg, 0.05)

  # Aba 3: planejamento de n (C&B Ex. 8.3.4 dá n = 5; M&B Prob. 12.30 escala equivalente dá n = 35)
  pl_cb <- planejar_n_poder(delta = 6, sigma = 6, alpha = 0.10, poder_alvo = 0.80, alt = "maior", dist = "z")
  testthat::expect_equal(pl_cb$n_min, 5L)
  pl_mb <- planejar_n_poder(delta = 3, sigma = 6, alpha = 0.05, poder_alvo = 0.90, alt = "maior", dist = "z")
  testthat::expect_equal(pl_mb$n_min, 35L)

  # Aba 4: FWER, Benjamini-Hochberg >= Bonferroni em rejeições e Ex. 6.8 (45 / 95 = 47,4%)
  b_mult <- withr::with_seed(2026, gerar_base_multiplos_testes(100L))
  av20 <- avaliar_multiplos_testes(b_mult, m = 20L, alpha = 0.05, prop_h1 = 0, delta_z = 2.0)
  testthat::expect_equal(round(av20$fwer_sem_teo, 3), 0.642)
  testthat::expect_equal(av20$fwer_bonf_boole, 0.05)

  av50 <- avaliar_multiplos_testes(b_mult, m = 50L, alpha = 0.05, prop_h1 = 0.20, delta_z = 2.8)
  testthat::expect_gte(av50$bh["rejeicoes"], av50$bonferroni["rejeicoes"])
  testthat::expect_lte(av50$bonferroni["rejeicoes"], av50$sem_correcao["rejeicoes"])

  dec68 <- decomposicao_falsas_descobertas(1000L, prop_h1 = 0.10, alpha = 0.05, poder = 0.50)
  testthat::expect_equal(dec68$verd_pos, 50)
  testthat::expect_equal(dec68$falso_pos, 45)
  testthat::expect_equal(round(dec68$prop_falsos_sig, 3), 0.474)
})

testthat::test_that("mod_passos_valor_p_server funciona nas 4 famílias, presets e validações", {
  shiny::testServer(mod_passos_valor_p_server, args = list(modo = shiny::reactiveVal("light")), {
    session$setInputs(
      preset_t = "mb_12_2", tipo_t = "media_z", alt = "bilateral", alpha_t = 0.01,
      xbar_obs = 492, mu0_val = 500, disp_val = 20, n_media = 16,
      y_prop = 104, n_prop = 200, p0_val = 0.60,
      s2_obs = 169, sigma2_0 = 100, n_var = 16
    )
    testthat::expect_no_error(output$vb_stat)
    testthat::expect_no_error(output$vb_pval)
    testthat::expect_no_error(output$vb_dec)
    testthat::expect_no_error(output$grafico_h0)
    testthat::expect_no_error(output$tabela_teste)
    testthat::expect_no_error(output$decisao_teste)

    # Alternar para proporção (sem NaN mesmo mantendo xbar_obs = 492 e mu0_val = 500)
    session$setInputs(tipo_t = "prop", alt = "menor", alpha_t = 0.05, y_prop = 1, n_prop = 10, p0_val = 0.50)
    testthat::expect_false(res()$regra_10)
    testthat::expect_no_error(output$grafico_h0)
    testthat::expect_no_error(output$tabela_teste)

    # Com alpha = 1%, caixa de decisão e texto seguem o binomial exato (não rejeitar)
    session$setInputs(alpha_t = 0.01)
    testthat::expect_identical(output$vb_dec, tr("Não rejeitar H₀", "Do not reject H₀"))
    testthat::expect_match(output$decisao_teste$html, tr("binomial exato", "exact binomial"), fixed = TRUE)
    testthat::expect_match(output$tabela_teste$html, "6b.", fixed = TRUE)
    testthat::expect_match(output$tabela_teste$html, tr("5. Decisão", "5. Decision"), fixed = TRUE)

    # Alternar para qui-quadrado de variância
    session$setInputs(tipo_t = "var_qui2", alt = "bilateral", alpha_t = 0.05)
    testthat::expect_equal(res()$stat, 25.35)
    testthat::expect_no_error(output$grafico_h0)

    # Validação silenciosa quando p0 inválido
    session$setInputs(tipo_t = "prop", p0_val = 1.2)
    testthat::expect_error(res(), class = "shiny.silent.error")
  })
})

testthat::test_that("mod_erros_poder_server cobre média, proporção, bilateral e entradas inválidas", {
  shiny::testServer(mod_erros_poder_server, args = list(modo = shiny::reactiveVal("dark")), {
    session$setInputs(
      preset_ep = "padrao", modelo_ep = "media", alt_ep = "bilateral", alpha_ep = 0.05,
      mu0_ep = 50, mu1_ep = 52.5, sigma_ep = 6, n_ep = 25,
      p0_ep = 0.3333, p1_ep = 0.50, n_ep_p = 116
    )
    testthat::expect_true(is.finite(res()$xc_inf) && is.finite(res()$xc_sup))
    testthat::expect_no_error(output$vb_poder)
    testthat::expect_no_error(output$grafico_ep)
    testthat::expect_no_error(output$tabela_ep)

    session$setInputs(modelo_ep = "prop", alt_ep = "maior")
    testthat::expect_no_error(output$grafico_ep)
    testthat::expect_no_error(output$tabela_ep)

    # Direção fora de H1 aciona aviso sem quebrar
    session$setInputs(modelo_ep = "media", alt_ep = "maior", mu0_ep = 50, mu1_ep = 48)
    testthat::expect_false(res()$em_h1)
    testthat::expect_no_error(output$nota_direcao_ep)

    session$setInputs(sigma_ep = -2)
    testthat::expect_error(res(), class = "shiny.silent.error")
  })
})

testthat::test_that("mod_curva_poder_server funciona para Z, t não central e modo UMP", {
  shiny::testServer(mod_curva_poder_server, args = list(modo = shiny::reactiveVal("light")), {
    session$setInputs(
      n_pod = 60, alpha_pod = 0.05, alt_pod = "bilateral", dist_pod = "z",
      mostrar_ump = FALSE, delta_alvo = 3.0, poder_alvo = 0.80
    )
    session$elapse(250)
    testthat::expect_identical(ns_atuais(), c(30L, 60L, 120L))
    testthat::expect_no_error(output$vb_pod_atual)
    testthat::expect_no_error(output$vb_n_plan)
    testthat::expect_no_error(output$grafico_curva_poder)
    testthat::expect_no_error(output$tabela_curva_poder)

    session$setInputs(dist_pod = "t", mostrar_ump = TRUE)
    session$elapse(250)
    testthat::expect_no_error(output$grafico_curva_poder)
    testthat::expect_no_error(output$tabela_curva_poder)
  })
})

testthat::test_that("mod_alem_testes_server preserva lote ao mudar α e m, e re-sorteia no botão", {
  shiny::testServer(mod_alem_testes_server, args = list(modo = shiny::reactiveVal("dark")), {
    session$setInputs(
      preset_mult = "nulas_20", m_testes = 20, alpha_mult = 0.05,
      prop_h1 = 0, delta_z = 2.0, sim_mult = 0
    )
    session$elapse(250)
    b1 <- base_estudos()$z0
    ps1 <- sim()$ps
    testthat::expect_no_error(output$vb_fwer)
    testthat::expect_no_error(output$vb_rej_lote)
    testthat::expect_no_error(output$vb_fdp_teo)
    testthat::expect_no_error(output$grafico_mult)
    testthat::expect_no_error(output$tabela_mult)
    testthat::expect_no_error(output$tabela_af68)

    # Mudar alpha não altera os valores-p simulados
    session$setInputs(alpha_mult = 0.01)
    session$elapse(250)
    testthat::expect_identical(base_estudos()$z0, b1)
    testthat::expect_equal(sim()$ps, ps1)

    # Ativar efeitos reais (H1) funciona sem erro
    session$setInputs(m_testes = 50, prop_h1 = 0.20, delta_z = 2.8)
    session$elapse(250)
    testthat::expect_identical(base_estudos()$z0, b1)
    testthat::expect_equal(sim()$m1, 10L)
    testthat::expect_no_error(output$grafico_mult)

    # Clicar em sim_mult gera novo lote
    session$setInputs(sim_mult = 1)
    testthat::expect_false(identical(base_estudos()$z0, b1))
  })
})
