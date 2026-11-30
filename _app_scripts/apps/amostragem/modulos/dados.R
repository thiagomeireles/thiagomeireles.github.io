# =============================================================================
# Script:  dados.R (cálculos puros de Amostragem)
# Autor:  Thiago Meireles
# Atualizado: 2026-11-30
#
# Entrada:
#   - Parâmetros fornecidos pelos módulos de interface
# Saída:
#   - Funções puras para AAS com/sem reposição (enumeração exata do livro e
#     simulação em população finita), desenhos amostrais (AAS, sistemática,
#     estratificada e conglomerados), dimensionamento de n (com presets da
#     bibliografia) e mecanismos de coleta ignoráveis dado X vs. não ignoráveis
# =============================================================================

limpar_zero <- function(x, tol = 1e-12) {
  ifelse(abs(x) < tol, 0, x)
}

cartao_cuidados <- function(titulo, itens) {
  bslib::card(
    bslib::card_header(titulo),
    bslib::card_body(
      shiny::tags$ul(
        class = "mb-0",
        purrr::imap(itens, \(texto, nome) shiny::tags$li(shiny::strong(paste0(nome, ": ")), texto))
      )
    )
  )
}

# Aba 1: População pequena exata {1, 3, 5, 5, 7} (Morettin e Bussab, Exs. 10.7,
# 10.9, 10.10 e Problema 10.36) e população finita determinística geral
criar_populacao_livro <- function() {
  y <- c(1, 3, 5, 5, 7)
  mu <- mean(y)
  sigma2_pop <- mean((y - mu)^2)
  s2_finita <- stats::var(y)
  list(y = y, pop_n = length(y), mu = mu, sigma2_pop = sigma2_pop, s2_finita = s2_finita)
}

criar_populacao_finita <- function(pop_n = 80L) {
  pop_n <- max(10L, as.integer(pop_n))
  i <- seq_len(pop_n)
  y <- 30 + 25 * (i / pop_n)^1.5 + 8 * sin(i / 3)
  mu <- mean(y)
  sigma2_pop <- mean((y - mu)^2)
  s2_finita <- stats::var(y)
  list(y = y, pop_n = pop_n, mu = mu, sigma2_pop = sigma2_pop, s2_finita = s2_finita)
}

enumerar_aas_livro <- function(n_amostra = 2L) {
  pop <- criar_populacao_livro()
  n_am <- min(max(2L, as.integer(n_amostra)), pop$pop_n)

  grade_idx <- do.call(expand.grid, replicate(n_am, seq_len(pop$pop_n), simplify = FALSE))
  mat_com <- matrix(pop$y[as.matrix(grade_idx)], nrow = nrow(grade_idx), ncol = n_am)
  medias_com <- rowMeans(mat_com)

  mat_sem <- utils::combn(pop$y, n_am)
  medias_sem <- colMeans(mat_sem)

  fpc <- (pop$pop_n - n_am) / (pop$pop_n - 1L)
  var_teo_com <- pop$sigma2_pop / n_am
  var_teo_sem <- var_teo_com * fpc
  cov_par_sem <- -pop$sigma2_pop / (pop$pop_n - 1L)

  n_arranjos_sem <- prod(seq.int(pop$pop_n, pop$pop_n - n_am + 1L))

  list(
    modo_pop = "livro",
    pop = pop,
    n_am = n_am,
    medias_com = medias_com,
    medias_sem = medias_sem,
    n_amostras_com = nrow(mat_com),
    n_amostras_sem = n_arranjos_sem,
    n_comb_sem = ncol(mat_sem),
    fpc = limpar_zero(fpc),
    cov_par_sem = cov_par_sem,
    var_teo_com = limpar_zero(var_teo_com),
    var_teo_sem = limpar_zero(var_teo_sem),
    var_emp_com = limpar_zero(mean((medias_com - pop$mu)^2)),
    var_emp_sem = limpar_zero(mean((medias_sem - pop$mu)^2))
  )
}

simular_aas_fpc <- function(pop_n = 80L, n_amostra = 25L, n_rep = 500L) {
  pop <- criar_populacao_finita(pop_n)
  n_am <- min(max(2L, as.integer(n_amostra)), pop$pop_n)
  n_rep <- as.integer(n_rep)

  medias_com <- purrr::map_dbl(seq_len(n_rep), \(i) mean(sample(pop$y, n_am, replace = TRUE)))
  medias_sem <- if (n_am >= pop$pop_n) {
    rep(pop$mu, n_rep)
  } else {
    purrr::map_dbl(seq_len(n_rep), \(i) mean(sample(pop$y, n_am, replace = FALSE)))
  }

  fpc <- if (pop$pop_n > 1L) (pop$pop_n - n_am) / (pop$pop_n - 1L) else 0
  var_teo_com <- pop$sigma2_pop / n_am
  var_teo_sem <- var_teo_com * fpc
  cov_par_sem <- if (pop$pop_n > 1L) -pop$sigma2_pop / (pop$pop_n - 1L) else 0

  list(
    modo_pop = "finita",
    pop = pop,
    n_am = n_am,
    medias_com = medias_com,
    medias_sem = medias_sem,
    n_amostras_com = n_rep,
    n_amostras_sem = n_rep,
    fpc = limpar_zero(fpc),
    cov_par_sem = cov_par_sem,
    var_teo_com = limpar_zero(var_teo_com),
    var_teo_sem = limpar_zero(var_teo_sem),
    var_emp_com = limpar_zero(stats::var(medias_com)),
    var_emp_sem = if (n_am >= pop$pop_n) 0 else limpar_zero(stats::var(medias_sem))
  )
}

# Aba 2: População estruturada N = 720 (3 estratos de 240, 48 conglomerados de 15).
# Para n em {60, 120, 180, 240}, os quatro desenhos têm exatamente o mesmo n.
rotulos_estrutura_desenhos <- function() {
  stats::setNames(
    c("padrao", "congl_mistos", "ciclo_periodico"),
    c(
      tr(
        "Estratos distintos e conglomerados homogêneos (cenário típico)",
        "Distinct strata and homogeneous clusters (typical field setting)"
      ),
      tr(
        "Conglomerados diversos por dentro (grupos misturados)",
        "Internally diverse clusters (mixed groups)"
      ),
      tr(
        "Cadastro com ciclo periódico (risco da sistemática)",
        "Frame with periodic cycle (systematic sampling trap)"
      )
    )
  )
}

criar_pop_desenhos <- function(estrutura = c("padrao", "congl_mistos", "ciclo_periodico")) {
  estrutura <- match.arg(estrutura)
  n_tot <- 720L
  idx <- seq_len(n_tot)
  estrato <- rep(c("E1", "E2", "E3"), each = 240L)
  congl <- if (estrutura == "congl_mistos") {
    rep(rep(seq_len(48L), each = 5L), times = 3L)
  } else {
    rep(seq_len(48L), each = 15L)
  }

  ruido_fino <- 3.2 * sin(idx * 1.7) + 2.1 * cos(idx * 2.9)

  y <- switch(estrutura,
    padrao = {
      efeito_est <- c(E1 = 30, E2 = 50, E3 = 70)[estrato]
      desv_congl <- rep(seq(-8, 8, length.out = 16L), times = 3L)[congl]
      ciclo_leve <- 3.6 * cos(2 * pi * (idx - 1L) / 6)
      unname(efeito_est) + desv_congl + ciclo_leve + ruido_fino
    },
    congl_mistos = {
      efeito_est <- c(E1 = 30, E2 = 50, E3 = 70)[estrato]
      desv_congl <- 1.5 * sin(congl * 1.3)
      unname(efeito_est) + desv_congl + ruido_fino
    },
    ciclo_periodico = {
      efeito_est <- c(E1 = 44, E2 = 50, E3 = 56)[estrato]
      onda_12 <- ifelse(idx %% 12L == 1L, 26, -26 / 11) + 9 * cos(2 * pi * (idx - 1L) / 12)
      unname(efeito_est) + onda_12 + ruido_fino
    }
  )

  data.frame(
    id = idx,
    estrato = estrato,
    congl = congl,
    y = y,
    stringsAsFactors = FALSE
  )
}

simular_desenhos <- function(pop, n_amostra = 120L, n_rep = 400L) {
  n_tot <- nrow(pop)
  n_am <- min(max(60L, as.integer(n_amostra)), 240L)
  n_rep <- as.integer(n_rep)

  estratos <- c("E1", "E2", "E3")
  idx_por_est <- purrr::map(estratos, \(e) which(pop$estrato == e))
  n_por_est <- rep(as.integer(round(n_am / 3L)), 3L)

  tam_congl <- 15L
  n_congl_pop <- n_tot %/% tam_congl
  m_congl <- max(2L, as.integer(round(n_am / tam_congl)))
  medias_por_congl <- purrr::map_dbl(seq_len(n_congl_pop), \(g) mean(pop$y[pop$congl == g]))

  k_salto <- max(2L, as.integer(round(n_tot / n_am)))
  medias_possiveis_sist <- purrr::map_dbl(seq_len(k_salto), \(r) {
    pos <- seq.int(from = r, by = k_salto, length.out = n_am)
    mean(pop$y[pos])
  })

  medias_aas <- purrr::map_dbl(seq_len(n_rep), \(i) {
    mean(pop$y[sample.int(n_tot, n_am, replace = FALSE)])
  })

  medias_sist <- medias_possiveis_sist[sample.int(k_salto, n_rep, replace = TRUE)]

  medias_est <- purrr::map_dbl(seq_len(n_rep), \(i) {
    amostra_e <- purrr::map2(idx_por_est, n_por_est, \(idx_e, nk) {
      pop$y[sample(idx_e, nk, replace = FALSE)]
    })
    mean(unlist(amostra_e, use.names = FALSE))
  })

  medias_congl <- purrr::map_dbl(seq_len(n_rep), \(i) {
    mean(medias_por_congl[sample.int(n_congl_pop, m_congl, replace = FALSE)])
  })

  mu <- mean(pop$y)
  sigma2_pop <- mean((pop$y - mu)^2)
  var_teo_aas <- (sigma2_pop / n_am) * ((n_tot - n_am) / (n_tot - 1L))

  list(
    mu = mu,
    n_am = n_am,
    k_salto = k_salto,
    m_congl = m_congl,
    n_congl_pop = n_congl_pop,
    var_teo_aas = var_teo_aas,
    aas = medias_aas,
    sistematica = medias_sist,
    estratificada = medias_est,
    conglomerados = medias_congl
  )
}

# Aba 3: Dimensionamento de n para média e proporção + exemplos dos livros
rotulos_presets_n <- function() {
  stats::setNames(
    c("bussab_10_13", "bussab_10_14", "agresti_5_6", "agresti_5_7", "livre"),
    c(
      tr(
        "Ex. 10.13 (Morettin e Bussab): média com piloto σ = 4, ε = 0,5",
        "Ex. 10.13 (Morettin & Bussab): mean with pilot σ = 4, ε = 0.5"
      ),
      tr(
        "Ex. 10.14 (Morettin e Bussab): proporção com p ≥ 0,60, ε = 0,03",
        "Ex. 10.14 (Morettin & Bussab): proportion with p ≥ 0.60, ε = 0.03"
      ),
      tr(
        "Ex. 5.6 (Agresti e Finlay): proporção conservadora p = 0,50, ε = 0,04",
        "Ex. 5.6 (Agresti & Finlay): conservative proportion p = 0.50, ε = 0.04"
      ),
      tr(
        "Ex. 5.7 (Agresti e Finlay): escolaridade média γ = 0,99, σ = 2,5, ε = 1",
        "Ex. 5.7 (Agresti & Finlay): mean schooling γ = 0.99, σ = 2.5, ε = 1"
      ),
      tr("Personalizado (ajuste livre)", "Custom (free parameters)")
    )
  )
}

parametros_preset_n <- function(caso = c("bussab_10_13", "bussab_10_14", "agresti_5_6", "agresti_5_7")) {
  caso <- match.arg(caso)
  switch(caso,
    bussab_10_13 = list(
      tipo = "media", gama = 0.95, eps_media = 0.50, eps_prop = 0.03,
      sigma = 4.0, p_esp = 0.50, pop_finita = 0,
      nota = tr(
        "Amostra piloto de n = 10 fornece S = 4; busca-se margem ε = 0,5 com γ = 95% (eq. 10.6, seção 10.11). A fórmula contínua dá 245,85 (245,86 usando z = 1,96; o livro imprime ≈ 245, mas arredondando para cima adota-se n = 246).",
        "A pilot sample of n = 10 gives S = 4; we target margin ε = 0.5 at γ = 95% (eq. 10.6, section 10.11). The continuous formula gives 245.85 (245.86 with z = 1.96; the book prints ≈ 245, whereas rounding up yields n = 246)."
      )
    ),
    bussab_10_14 = list(
      tipo = "proporcao", gama = 0.95, eps_media = 0.50, eps_prop = 0.03,
      sigma = 4.0, p_esp = 0.60, pop_finita = 0,
      nota = tr(
        "Fabricante sabe que p ≥ 0,60 e deseja ε = 0,03 com γ = 95% (Ex. 10.14 e Problemas 10.19–10.20). Como p(1 − p) decresce em [0,5; 1], o pior caso na faixa é p = 0,60: obtém-se 1.024,39 → n = 1.025 (o livro imprime 1.024), poupando 43 entrevistas frente ao chute conservador p = 0,50 (n = 1.068).",
        "A manufacturer knows p ≥ 0.60 and wants ε = 0.03 at γ = 95% (Ex. 10.14 and Problems 10.19–10.20). Because p(1 − p) decreases on [0.5, 1], the worst case in range is p = 0.60: 1,024.39 → n = 1,025 (the book prints 1,024), saving 43 interviews relative to conservative p = 0.50 (n = 1,068)."
      )
    ),
    agresti_5_6 = list(
      tipo = "proporcao", gama = 0.95, eps_media = 0.50, eps_prop = 0.04,
      sigma = 4.0, p_esp = 0.50, pop_finita = 0,
      nota = tr(
        "Sem estimativa prévia de proporção (π na notação de Agresti e Finlay; p em Morettin e Bussab), usa-se 0,50 para garantir ε ≤ 0,04 com γ = 95% (seção 5.4, Ex. 5.6): 600,23 → n = 601 (600 com z = 1,96). Dobrando ε para 0,08, n cai a um quarto (151).",
        "Without a prior proportion estimate (π in Agresti & Finlay; p in Morettin & Bussab), setting 0.50 guarantees ε ≤ 0.04 at γ = 95% (section 5.4, Ex. 5.6): 600.23 → n = 601 (600 using z = 1.96). Doubling ε to 0.08 cuts n to one quarter (151)."
      )
    ),
    agresti_5_7 = list(
      tipo = "media", gama = 0.99, eps_media = 1.00, eps_prop = 0.04,
      sigma = 2.5, p_esp = 0.50, pop_finita = 0,
      nota = tr(
        "Para estimar a escolaridade média com margem ε = 1 ano e γ = 99%, aproximar σ pela amplitude dividida por 6 (15 / 6 = 2,5 anos) leva a 41,47 → n = 42 (seção 5.4, Ex. 5.7). Se o grupo for menos homogêneo (σ = 3,75), n sobe para 94.",
        "To estimate mean schooling within ε = 1 year at γ = 99%, approximating σ as range divided by 6 (15 / 6 = 2.5 years) yields 41.47 → n = 42 (section 5.4, Ex. 5.7). Under greater dispersion (σ = 3.75), n rises to 94."
      )
    )
  )
}

calcular_n_amostra <- function(tipo = c("media", "proporcao"), gama = 0.95, eps = 0.5, sigma = 4, p_esp = 0.5, pop_n = Inf) {
  tipo <- match.arg(tipo)
  z <- stats::qnorm((1 + gama) / 2)
  variancia_unit <- if (tipo == "media") sigma^2 else p_esp * (1 - p_esp)
  n0 <- variancia_unit * (z^2) / (eps^2)
  n_inf <- max(1L, as.integer(ceiling(n0)))

  if (is.finite(pop_n) && pop_n > 1) {
    pop_int <- as.integer(round(pop_n))
    n0_fpc <- (n0 * pop_int) / (pop_int - 1 + n0)
    n_fin <- min(pop_int, n_inf, max(1L, as.integer(ceiling(n0_fpc))))
  } else {
    n0_fpc <- n0
    n_fin <- n_inf
  }

  n0_cons <- if (tipo == "proporcao") 0.25 * (z^2) / (eps^2) else NA_real_
  n_fin_cons <- if (tipo == "proporcao") {
    if (is.finite(pop_n) && pop_n > 1) {
      pop_int <- as.integer(round(pop_n))
      min(pop_int, as.integer(ceiling(n0_cons)), max(1L, as.integer(ceiling((n0_cons * pop_int) / (pop_int - 1 + n0_cons)))))
    } else {
      max(1L, as.integer(ceiling(n0_cons)))
    }
  } else {
    NA_integer_
  }

  list(
    z = z,
    n0 = n0,
    n0_fpc = n0_fpc,
    n_inf = n_inf,
    n_fin = n_fin,
    n0_cons = n0_cons,
    n_fin_cons = n_fin_cons
  )
}

# Aba 4: Coleta ignorável dado X (MAR) vs. não ignorável dependente de Y (Gelman et al., Cap. 8)
criar_pop_coleta <- function() {
  n_grupo <- 1000L
  q_grid <- stats::qnorm((seq_len(n_grupo) - 0.5) / n_grupo)
  grupo <- rep(c("G1", "G2"), each = n_grupo)
  y <- c(40 + 9 * q_grid, 60 + 9 * q_grid)
  data.frame(grupo = grupo, y = y, stringsAsFactors = FALSE)
}

simular_coleta_ignorabilidade <- function(
  mecanismo = c("mnar", "mar"),
  n_amostra = 300L,
  vies_nr = 0.65,
  n_rep = 300L
) {
  mecanismo <- match.arg(mecanismo)
  pop <- criar_pop_coleta()
  n_tot <- nrow(pop)
  n_am <- min(max(60L, as.integer(n_amostra)), 800L)
  n_rep <- as.integer(n_rep)
  mu <- mean(pop$y)

  prob_resp <- if (mecanismo == "mnar") {
    ifelse(pop$y > 55, 1 - vies_nr, 0.95)
  } else {
    ifelse(pop$grupo == "G2", 1 - vies_nr, 0.95)
  }

  res <- purrr::map(seq_len(n_rep), \(i) {
    idx <- sample.int(n_tot, n_am, replace = FALSE)
    y_s <- pop$y[idx]
    g_s <- pop$grupo[idx]
    media_aas <- mean(y_s)

    resp <- stats::rbinom(n_am, size = 1L, prob = prob_resp[idx]) == 1L
    taxa_r <- mean(resp)

    if (!any(resp)) {
      return(c(aas = media_aas, bruta = media_aas, pos = media_aas, taxa = 0))
    }

    y_obs <- y_s[resp]
    g_obs <- g_s[resp]
    media_bruta <- mean(y_obs)

    m_g1 <- if (any(g_obs == "G1")) mean(y_obs[g_obs == "G1"]) else media_bruta
    m_g2 <- if (any(g_obs == "G2")) mean(y_obs[g_obs == "G2"]) else media_bruta
    media_pos <- 0.5 * m_g1 + 0.5 * m_g2

    c(aas = media_aas, bruta = media_bruta, pos = media_pos, taxa = taxa_r)
  })

  mat <- do.call(rbind, res)

  list(
    mecanismo = mecanismo,
    mu = mu,
    taxa_media_resp = mean(mat[, "taxa"]),
    medias_aas = unname(mat[, "aas"]),
    medias_bruta = unname(mat[, "bruta"]),
    medias_pos = unname(mat[, "pos"])
  )
}
