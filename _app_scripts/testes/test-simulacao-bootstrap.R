# =============================================================================
# Script:  test-simulacao-bootstrap.R (testes do app Simulação e bootstrap)
# Autor:  Thiago Meireles
# Atualizado: 2026-12-02
#
# Entrada:
#   - _app_scripts/apps/comum/utilitarios.R
#   - _app_scripts/apps/simulacao-bootstrap/modulos/*.R
# Saída:
#   - resultado dos testes no console (testthat)
#
# Uso: Rscript _app_scripts/testes/test-simulacao-bootstrap.R [pt|en]
# Fica fora da pasta do app porque montar_apps.R copia a pasta inteira para o Space.
# =============================================================================

pacman::p_load(testthat, here, shiny, purrr, withr)

args <- commandArgs(trailingOnly = TRUE)
Sys.setenv(APP_IDIOMA = if (length(args) > 0) args[1] else "pt")

pasta_app <- here::here("_app_scripts", "apps", "simulacao-bootstrap")
modulos <- sort(list.files(file.path(pasta_app, "modulos"), pattern = "\\.R$", full.names = TRUE))
modulos <- c(modulos[basename(modulos) == "dados.R"], modulos[basename(modulos) != "dados.R"])
c(list.files(here::here("_app_scripts", "apps", "comum"), pattern = "\\.R$", full.names = TRUE), modulos) |>
  purrr::walk(source)

testthat::test_that("dados dos livros e funções puras de dados.R batem com as fontes primárias", {
  # Morettin e Bussab Tabela 2.1 (n = 36)
  testthat::expect_length(salarios_mb, 36L)

  # Agresti e Finlay Ex. 5.9 (n = 54, mediana = 17, média ~ 22,59, IC por postos = [11; 19])
  testthat::expect_length(livros_af, 54L)
  testthat::expect_equal(stats::median(livros_af), 17)
  testthat::expect_equal(round(mean(livros_af), 2), 22.59)
  ic_af <- ic_mediana_postos_af(livros_af)
  testthat::expect_equal(ic_af$pos, c(20L, 35L))
  testthat::expect_equal(c(ic_af$inf, ic_af$sup), c(11, 19))

  # Casella e Berger Exs. 1.2.20 e 10.1.19: 4^4 = 256 reamostras, média 6,75 e Var* = 3,94
  ex_cb <- enumerar_exato_cb1019("media")
  testthat::expect_length(ex_cb$valores, 256L)
  testthat::expect_equal(ex_cb$media_exata, 6.75)
  testthat::expect_equal(round(ex_cb$var_exata, 2), 3.94)

  # Casella e Berger Ex. 10.1.22: n = 9, x̄ = 2,71, s² = 4,82, plug-in normal 2*s^4/8 = 5,81
  testthat::expect_length(ex_cb_1022, 9L)
  testthat::expect_equal(round(mean(ex_cb_1022), 2), 2.71)
  testthat::expect_equal(round(stats::var(ex_cb_1022), 2), 4.82)
  testthat::expect_equal(round(2 * stats::var(ex_cb_1022)^2 / 8, 2), 5.81)

  # Gerador congruencial linear: não altera .Random.seed e respeita ciclo curto m = 16
  withr::with_seed(99, {
    semente_antes <- .Random.seed
    s_curto <- gerar_congruencial(200, semente = 7, a = 5, c_inc = 3, m = 16)
    testthat::expect_identical(.Random.seed, semente_antes)
    testthat::expect_equal(s_curto$distintos, 16L)
    s_longo <- gerar_congruencial(500, semente = 123, a = 16807, c_inc = 0, m = 2147483647)
    testthat::expect_equal(s_longo$distintos, 500L)
  })

  # Histograma em janela divide pelo total completo, não pelo subconjunto recortado
  vals_teste <- c(rep(0, 80), rep(-10, 20))
  h <- histograma_janela(vals_teste, inf = -6, sup = 5, classes = 22L)
  larg <- h$sup[1] - h$inf[1]
  testthat::expect_equal(sum(h$densidade * larg), 0.80)

  # Formatação de intervalo segue convenção do idioma (; em pt, , em en)
  txt_iv <- fmt_intervalo(1.5, 3.5, 1)
  if (identical(idioma, "en")) {
    testthat::expect_identical(txt_iv, "[1.5, 3.5]")
  } else {
    testthat::expect_identical(txt_iv, "[1,5; 3,5]")
  }

  # Método Delta vs. Bootstrap em p = 1/2 (n = 24): Delta 1ª ordem zera, 2ª ordem = 1/4608
  d_bern <- withr::with_seed(42, simular_delta_boot_bernoulli(n = 24L, p_obs_sucessos = 12L, b_rep = 2000L))
  testthat::expect_equal(d_bern$var_delta1, 0)
  testthat::expect_equal(d_bern$var_delta2, 2 * (0.25 / 24)^2)
  testthat::expect_gt(d_bern$var_verdadeira, 0.00020)

  # Tabela 10.1.1 de Casella e Berger: variância binomial exata de p̂(1 − p̂) com n = 24
  testthat::expect_equal(
    round(purrr::map_dbl(c(1 / 4, 1 / 2, 2 / 3), \(p) var_exata_p1mp(24L, p)), 5),
    c(0.00191, 0.00021, 0.00111)
  )

  # Multiplicador do gerador longo = 7^5 (Morettin e Bussab, seção 9.1, Prob. 2)
  testthat::expect_equal(presets_lcg$longo$a, 7^5)

  # IC da mediana por postos só a partir de n = 20 (Agresti e Finlay, seção 5.5)
  testthat::expect_null(ic_mediana_postos_af(1:19))

  # Cobertura de referência do IC t sob Exp, n = 12: confere com simulação nova (EP ~0,00066)
  cob <- withr::with_seed(2026, {
    n_t <- 12L
    x <- matrix(stats::rexp(200000L * n_t), ncol = n_t)
    m <- rowMeans(x)
    s <- sqrt((rowSums(x^2) - n_t * m^2) / (n_t - 1L))
    mean(abs(m - 1) <= stats::qt(0.975, n_t - 1L) * s / sqrt(n_t))
  })
  testthat::expect_lt(abs(cob - cobertura_t_exp_n12), 0.003)
})

testthat::test_that("Aba 1 (PRNG e inversa): presets, modelos discretos/contínuos e gráficos funcionam", {
  shiny::testServer(mod_prng_inversa_server, args = list(modo = shiny::reactiveVal("light")), {
    session$setInputs(preset = "longo", semente = 123, n_sim = 400, modelo = "exp", param_exp = 2.0)
    session$elapse(300)
    testthat::expect_equal(seq_u()$distintos, 400L)
    testthat::expect_false(sim_inv()$discreta)
    testthat::expect_no_error(output$grafico_pares)
    testthat::expect_no_error(output$grafico_fda)
    testthat::expect_no_error(output$grafico_amostra)

    session$setInputs(preset = "curto", modelo = "poisson", param_poisson = 2.5)
    session$elapse(300)
    testthat::expect_equal(seq_u()$distintos, 16L)
    testthat::expect_true(sim_inv()$discreta)
    testthat::expect_no_error(output$grafico_fda)
    testthat::expect_no_error(output$grafico_amostra)
  })
})

testthat::test_that("Aba 2 (Box-Müller e MC): mudar M estende as mesmas trajetórias; três cenários renderizam", {
  shiny::testServer(mod_box_muller_mc_server, args = list(modo = shiny::reactiveVal("dark")), {
    session$setInputs(cenario = "cobertura_t", beta_exp = 2, m_rep = 300, n_traj = 3, rodar = 0)
    session$elapse(300)
    s1 <- sim()
    trj1 <- s1$trajetorias[s1$trajetorias$trajetoria == "1", "estimativa"]

    # Subir M e n_traj deve estender exatamente os primeiros 300 passos da trajetória 1
    session$setInputs(m_rep = 1200, n_traj = 6)
    session$elapse(300)
    s2 <- sim()
    trj2 <- s2$trajetorias[s2$trajetorias$trajetoria == "1", "estimativa"]
    testthat::expect_identical(trj1, trj2[1:300])
    testthat::expect_no_error(output$grafico_mecanismo)
    testthat::expect_no_error(output$grafico_convergencia)

    # Pivô t sob Exp(beta) é invariante em beta sobre os mesmos sorteios-base
    session$setInputs(beta_exp = 4.5)
    session$elapse(300)
    testthat::expect_identical(s2$est1, sim()$est1)

    # Demais cenários
    session$setInputs(cenario = "box_muller", mu = 1, sigma = 2, corte = 2)
    session$elapse(300)
    testthat::expect_no_error(output$grafico_mecanismo)

    session$setInputs(cenario = "pi_circulo")
    session$elapse(300)
    testthat::expect_equal(sim()$alvo, pi)
    testthat::expect_no_error(output$grafico_mecanismo)
  })
})

testthat::test_that("Aba 3 (Bootstrap): mudar gama ou estatística preserva a matriz de reamostras", {
  shiny::testServer(mod_bootstrap_server, args = list(modo = shiny::reactiveVal("light")), {
    session$setInputs(conjunto = "livros", estat = "mediana", b_rep = 500, gama = "0.95", idx_ver = 1, reamostrar = 0)
    session$elapse(300)
    r95 <- boot_res()
    testthat::expect_equal(r95$theta_hat, 17)

    # Mudar o nível de confiança γ não pode ressortear índices nem mudar EP*_B
    session$setInputs(gama = "0.99")
    session$elapse(300)
    r99 <- boot_res()
    testthat::expect_identical(r95$est_boot, r99$est_boot)
    testthat::expect_gt(diff(r99$ic_perc), diff(r95$ic_perc))

    # Subir B estende as estimativas iniciais na mesma amostra
    session$setInputs(b_rep = 1500)
    session$elapse(300)
    r1500 <- boot_res()
    testthat::expect_identical(r99$est_boot, r1500$est_boot[1:500])
    testthat::expect_no_error(output$grafico_reamostra)
    testthat::expect_no_error(output$grafico_dist_boot)
    testthat::expect_no_error(output$vb_ic)

    # Amostra exata {2, 4, 9, 12}
    session$setInputs(conjunto = "cb1019", estat = "media")
    session$elapse(300)
    testthat::expect_equal(exato_cb()$media_exata, 6.75)
    testthat::expect_no_error(output$tabela_comp)
  })
})

testthat::test_that("Aba 4 (Para ir além): três estudos rodam e amostra observada fica fixa ao variar B", {
  shiny::testServer(mod_alem_bootstrap_server, args = list(modo = shiny::reactiveVal("dark")), {
    session$setInputs(estudo = "delta", n_bern = 24, y_bern = 12, b_rep = 600, simular = 0)
    session$elapse(300)
    testthat::expect_equal(res_alem()$dados$var_delta1, 0)
    testthat::expect_no_error(output$grafico_alem)
    testthat::expect_no_error(output$tabela_alem)

    session$setInputs(estudo = "parametrico", fonte_s2 = "t5", n_s2 = 18, b_rep = 500)
    session$elapse(300)
    x_s2_ini <- res_alem()$dados$x
    session$setInputs(b_rep = 1200)
    session$elapse(300)
    testthat::expect_identical(x_s2_ini, res_alem()$dados$x)
    testthat::expect_no_error(output$grafico_alem)

    session$setInputs(estudo = "uniforme", theta_unif = 10, n_unif = 25, b_rep = 800)
    session$elapse(300)
    x_unif_ini <- res_alem()$dados$x
    session$setInputs(b_rep = 1500)
    session$elapse(300)
    testthat::expect_identical(x_unif_ini, res_alem()$dados$x)
    testthat::expect_lt(res_alem()$dados$ic_perc_np[2], 10)
    testthat::expect_no_error(output$grafico_alem)
  })
})
