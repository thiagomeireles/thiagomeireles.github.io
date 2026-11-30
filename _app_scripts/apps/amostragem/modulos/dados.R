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

# Quantis normais em ordem embaralhada fixa: ruído reprodutível que não depende
# nem altera o gerador aleatório da sessão
quantis_permutados <- function(n, semente) {
  q <- stats::qnorm((seq_len(n) - 0.5) / n)
  perm <- withr::with_seed(
    semente,
    sample.int(n),
    .rng_kind = "Mersenne-Twister",
    .rng_normal_kind = "Inversion",
    .rng_sample_kind = "Rejection"
  )
  q[perm]
}

# A semente 2123 deixa a sistemática perto da AAS nos dois cenários sem ciclo
# (DEFF exato entre 0,7 e 1,3), como se espera de um cadastro em ordem arbitrária
criar_pop_desenhos <- function(estrutura = c("padrao", "congl_mistos", "ciclo_periodico"), semente = 2123L) {
  estrutura <- match.arg(estrutura)
  n_tot <- 720L
  idx <- seq_len(n_tot)
  estrato <- rep(c("E1", "E2", "E3"), each = 240L)
  congl <- if (estrutura == "congl_mistos") {
    rep(rep(seq_len(48L), each = 5L), times = 3L)
  } else {
    rep(seq_len(48L), each = 15L)
  }

  z_ind <- quantis_permutados(n_tot, semente)
  z_congl <- quantis_permutados(48L, semente + 1L)

  y <- switch(estrutura,
    padrao = c(E1 = 42, E2 = 50, E3 = 58)[estrato] + 3 * z_congl[congl] + 8 * z_ind,
    congl_mistos = c(E1 = 42, E2 = 50, E3 = 58)[estrato] + 1 * z_congl[congl] + 8 * z_ind,
    ciclo_periodico = c(E1 = 44, E2 = 50, E3 = 56)[estrato] +
      ifelse(idx %% 12L == 1L, 26, -26 / 11) + 6 * z_ind
  )

  # Posição de cada unidade no cadastro usado pela sistemática: ordem arbitrária
  # (sem relação com y), exceto no cenário periódico, em que a lista segue idx
  posicao_lista <- if (estrutura == "ciclo_periodico") {
    idx
  } else {
    quantis_permutados(n_tot, semente + 2L) |> order() |> order()
  }

  data.frame(
    id = idx,
    estrato = estrato,
    congl = congl,
    posicao_lista = posicao_lista,
    y = unname(y),
    stringsAsFactors = FALSE
  )
}

# n válido: múltiplo de 60 entre 60 e 240, para que n divida N = 720 e se reparta
# igualmente entre 3 estratos e em conglomerados inteiros de 15
n_valido_desenhos <- function(n_amostra) {
  60L * min(4L, max(1L, as.integer(round(n_amostra / 60))))
}

# Variâncias exatas de X̄ (σ² com divisor N), sem Monte Carlo:
#   AAS: (σ²/n)(N − n)/(N − 1)
#   sistemática: média de (ȳ_r − μ)² sobre os k inícios (Bolfarine e Bussab, seção 7.8)
#   estratificada proporcional: Σ W_h² (σ_h²/n_h)(N_h − n_h)/(N_h − 1) (Teorema 4.1)
#   conglomerados em 1 estágio: (σ²_ec/a)(A − a)/(A − 1) (Teorema 7.1)
variancias_exatas_desenhos <- function(pop, n_amostra) {
  n_tot <- nrow(pop)
  n_am <- n_valido_desenhos(n_amostra)
  mu <- mean(pop$y)
  sigma2 <- mean((pop$y - mu)^2)
  v_aas <- (sigma2 / n_am) * (n_tot - n_am) / (n_tot - 1)

  k_salto <- n_tot %/% n_am
  y_lista <- pop$y[order(pop$posicao_lista)]
  medias_sist <- purrr::map_dbl(seq_len(k_salto), \(r) mean(y_lista[seq.int(r, by = k_salto, length.out = n_am)]))
  v_sist <- mean((medias_sist - mu)^2)

  v_est <- split(pop$y, pop$estrato) |>
    purrr::map_dbl(\(y_h) {
      n_h_pop <- length(y_h)
      w_h <- n_h_pop / n_tot
      n_h <- n_am * w_h
      w_h^2 * (mean((y_h - mean(y_h))^2) / n_h) * (n_h_pop - n_h) / (n_h_pop - 1)
    }) |>
    sum()

  medias_congl <- split(pop$y, pop$congl) |> purrr::map_dbl(mean)
  a_pop <- length(medias_congl)
  a_am <- n_am / (n_tot / a_pop)
  v_congl <- (mean((medias_congl - mu)^2) / a_am) * (a_pop - a_am) / (a_pop - 1)

  v <- c(aas = v_aas, sistematica = v_sist, estratificada = v_est, conglomerados = v_congl)
  list(
    var_exata = v,
    deff = v / v_aas,
    # n* tal que a AAS sem reposição com n* tenha a mesma variância: nunca passa de N
    n_efetivo = n_tot * sigma2 / (v * (n_tot - 1) + sigma2),
    sigma2 = sigma2,
    medias_sist = medias_sist
  )
}

simular_desenhos <- function(pop, n_amostra = 120L, n_rep = 400L) {
  n_tot <- nrow(pop)
  n_am <- n_valido_desenhos(n_amostra)
  n_rep <- as.integer(n_rep)
  exato <- variancias_exatas_desenhos(pop, n_am)

  idx_por_est <- split(seq_len(n_tot), pop$estrato)
  n_por_est <- n_am %/% length(idx_por_est)

  tam_congl <- n_tot %/% length(unique(pop$congl))
  n_congl_pop <- n_tot %/% tam_congl
  m_congl <- n_am %/% tam_congl
  medias_por_congl <- split(pop$y, pop$congl) |> purrr::map_dbl(mean)

  k_salto <- n_tot %/% n_am

  medias_aas <- purrr::map_dbl(seq_len(n_rep), \(i) {
    mean(pop$y[sample.int(n_tot, n_am, replace = FALSE)])
  })

  medias_sist <- exato$medias_sist[sample.int(k_salto, n_rep, replace = TRUE)]

  medias_est <- purrr::map_dbl(seq_len(n_rep), \(i) {
    idx_por_est |>
      purrr::map(\(idx_e) pop$y[idx_e[sample.int(length(idx_e), n_por_est)]]) |>
      unlist(use.names = FALSE) |>
      mean()
  })

  medias_congl <- purrr::map_dbl(seq_len(n_rep), \(i) {
    mean(medias_por_congl[sample.int(n_congl_pop, m_congl, replace = FALSE)])
  })

  list(
    mu = mean(pop$y),
    n_tot = n_tot,
    n_am = n_am,
    k_salto = k_salto,
    m_congl = m_congl,
    n_congl_pop = n_congl_pop,
    exato = exato,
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
        "Ex. 10.13 (Morettin e Bussab): média com piloto S = 4, ε = 0,5",
        "Ex. 10.13 (Morettin & Bussab): mean with pilot S = 4, ε = 0.5"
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
        "Uma amostra piloto de n = 10 fornece X̄ = 15 e S² = 16 (S = 4); busca-se margem ε = 0,5 com γ = 95% (Ex. 10.13, seção 10.11, eq. 10.6). A fórmula dá 245,85 (245,86 com z = 1,96). O livro imprime ≈ 245; arredondando para cima, n = 246.",
        "A pilot sample of n = 10 gives X̄ = 15 and S² = 16 (S = 4); the target is margin ε = 0.5 at γ = 95% (Ex. 10.13, section 10.11, eq. 10.6). The formula gives 245.85 (245.86 with z = 1.96). The book prints ≈ 245; rounding up gives n = 246."
      )
    ),
    bussab_10_14 = list(
      tipo = "proporcao", gama = 0.95, eps_media = 0.50, eps_prop = 0.03,
      sigma = 4.0, p_esp = 0.60, pop_finita = 0,
      nota = tr(
        "Pesquisas anteriores indicam que no mínimo 60% preferirão a marca A (p ≥ 0,60); deseja-se ε = 0,03 com γ = 95% (Ex. 10.14; Problemas 10.19, 10.20 e 10.41). Como p(1 − p) decresce em [0,5; 1], o pior caso na faixa é p = 0,60: obtém-se 1.024,39 → n = 1.025 (o livro imprime 1.024), poupando 43 entrevistas frente ao valor conservador p = 0,50 (n = 1.068).",
        "Previous surveys indicate that at least 60% will prefer brand A (p ≥ 0.60); the target is ε = 0.03 at γ = 95% (Ex. 10.14; Problems 10.19, 10.20, and 10.41). Because p(1 − p) decreases on [0.5, 1], the worst case in range is p = 0.60: 1,024.39 → n = 1,025 (the book prints 1,024), saving 43 interviews relative to conservative p = 0.50 (n = 1,068)."
      )
    ),
    agresti_5_6 = list(
      tipo = "proporcao", gama = 0.95, eps_media = 0.50, eps_prop = 0.04,
      sigma = 4.0, p_esp = 0.50, pop_finita = 0,
      nota = tr(
        "Para estimar a proporção de crianças das escolas de Boston que vivem com só um dos pais, sem estimativa prévia (π em Agresti e Finlay, p em Morettin e Bussab), usa-se 0,50 para garantir ε ≤ 0,04 com γ = 95% (seção 5.4, Ex. 5.6, p. 125). A fórmula dá 600,23 (600,25 com z = 1,96), e arredondando para cima n = 601; o livro imprime n = 600. Dobrando ε para 0,08, n cai a um quarto: 151 (o livro imprime 150).",
        "To estimate the proportion of Boston schoolchildren living with only one parent, with no prior estimate (π in Agresti & Finlay, p in Morettin & Bussab), setting 0.50 guarantees ε ≤ 0.04 at γ = 95% (section 5.4, Ex. 5.6, p. 125). The formula gives 600.23 (600.25 with z = 1.96), and rounding up gives n = 601; the book prints n = 600. Doubling ε to 0.08 cuts n to one quarter: 151 (the book prints 150)."
      )
    ),
    agresti_5_7 = list(
      tipo = "media", gama = 0.99, eps_media = 1.00, eps_prop = 0.04,
      sigma = 2.5, p_esp = 0.50, pop_finita = 0,
      nota = tr(
        "Para estimar a escolaridade média de indígenas norte-americanos idosos com margem ε = 1 ano e γ = 99%, aproxima-se σ pela amplitude dividida por 6 (15 / 6 = 2,5 anos): a fórmula dá 41,47 (41,60 com z = 2,58, como no livro), e n = 42 (seção 5.4, Ex. 5.7, p. 127). Supondo, com mais cautela, que a faixa de 15 anos cubra só ~95% dos valores (σ = 15 / 4 = 3,75), n sobe para 94.",
        "To estimate mean schooling of elderly Native Americans within ε = 1 year at γ = 99%, σ is approximated as the range divided by 6 (15 / 6 = 2.5 years): the formula gives 41.47 (41.60 with z = 2.58, as in the book), so n = 42 (section 5.4, Ex. 5.7, p. 127). If, more cautiously, the 15-year range covers only ~95% of values (σ = 15 / 4 = 3.75), n rises to 94."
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
