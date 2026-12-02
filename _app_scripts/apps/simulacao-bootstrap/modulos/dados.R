# =============================================================================
# Script:  dados.R (geradores, transformação inversa, Monte Carlo e bootstrap
#          do tópico Simulação e bootstrap)
# Autor:  Thiago Meireles
# Atualizado: 2026-12-02
#
# Entrada:
#   - nenhuma (carregado por _app_scripts/apps/simulacao-bootstrap/app.R antes
#     dos módulos)
# Saída:
#   - objetos e funções puras: salarios_mb, livros_af, ex_cb_1019, ex_cb_1022,
#     presets_lcg, modelos_inversa, conjuntos_bootstrap, cartao_cuidados(),
#     formatar_inteiro(), fmt_intervalo(), histograma_janela(),
#     gerar_congruencial(), transformar_inversa(), gerar_box_muller(),
#     gerar_base_monte_carlo(), avaliar_monte_carlo(), simular_monte_carlo(),
#     enumerar_exato_cb1019(), sortear_indices_bootstrap(),
#     executar_bootstrap_np(), simular_delta_boot_bernoulli(),
#     sortear_amostra_s2(), simular_boot_parametrico_s2(),
#     simular_falha_uniforme()
# =============================================================================

# Salários da Companhia MB (Morettin e Bussab, Tabela 2.1, n = 36, em salários mínimos)
salarios_mb <- c(
  4.00, 4.56, 5.25, 5.73, 6.26, 6.66, 6.86, 7.39, 7.44, 7.59, 8.12, 8.46,
  8.74, 8.95, 9.13, 9.35, 9.77, 9.80, 10.53, 10.76, 11.06, 11.59, 12.00, 12.79,
  13.23, 13.60, 13.85, 14.69, 14.71, 15.99, 16.22, 16.61, 17.26, 18.75, 19.40, 23.30
)

# Tempo desde a publicação de 54 livros (Agresti e Finlay, Exemplo 5.9, Tabela 5.2, em anos).
# O 53.º valor (98) é ilegível no PDF e foi reconstruído pela média 22,6 do livro; a mediana (17)
# e o IC por postos (11; 19) não dependem dele.
livros_af <- c(
  3, 3, 4, 4, 4, 5, 5, 5, 5, 6, 7, 7, 8, 9, 10, 10, 10, 10,
  11, 11, 11, 12, 13, 13, 14, 15, 17, 17, 17, 17, 18, 18, 18,
  19, 19, 19, 19, 19, 19, 19, 20, 20, 21, 22, 30, 43, 44, 47,
  48, 54, 71, 92, 98, 140
)

# Amostra n = 4 de Casella e Berger (Exs. 1.2.20 e 10.1.19): 4^4 = 256 reamostras ordenadas
ex_cb_1019 <- c(2, 4, 9, 12)

# Amostra n = 9 de Casella e Berger (Ex. 10.1.22): gerada de N(mu, 4), x̄ = 2,71 e s² = 4,82
ex_cb_1022 <- c(-1.81, 0.63, 2.22, 2.41, 2.95, 4.16, 4.24, 4.53, 5.09)

# Cobertura real do IC t de 95% sob Exp(β) com n = 12 (Monte Carlo, ver avaliar_monte_carlo())
cobertura_t_exp_n12 <- 0.906

formatar_inteiro <- function(x) {
  purrr::map_chr(x, \(v) {
    if (!is.finite(v)) return("∞")
    if (abs(v) < 1e15 && abs(v - round(v)) < 1e-6) {
      formatC(round(v), format = "f", digits = 0, big.mark = sep_milhar(), decimal.mark = tr(",", "."))
    } else {
      expo <- floor(log10(abs(v)))
      mant <- v / (10^expo)
      paste0(fmt_num(mant, 2), " × 10^", expo)
    }
  })
}

# Intervalo [inf; sup] em pt e [inf, sup] em en
fmt_intervalo <- function(inf, sup, digitos = 2) {
  sprintf(tr("[%s; %s]", "[%s, %s]"), fmt_num(inf, digitos), fmt_num(sup, digitos))
}

# Histograma restrito a [inf, sup] cuja densidade divide pelo total completo
# length(valores), evitando inflar as barras quando caudas escapam da janela
histograma_janela <- function(valores, inf = -6, sup = 5, classes = 30L) {
  quebras <- seq(inf, sup, length.out = as.integer(classes) + 1L)
  largura <- quebras[2] - quebras[1]
  dentro <- valores[valores >= inf & valores <= sup]
  contagens <- graphics::hist(dentro, breaks = quebras, plot = FALSE)$counts
  data.frame(
    inf = utils::head(quebras, -1L),
    sup = quebras[-1L],
    densidade = contagens / (length(valores) * largura)
  )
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

# Presets do gerador congruencial linear: x_{k+1} = (a x_k + c) mod m, u_k = x_k / m
presets_lcg <- list(
  longo = list(
    rotulo = tr(
      "Período longo (a = 7⁵ = 16.807, c = 0, m = 2³¹ − 1)",
      "Long period (a = 7⁵ = 16,807, c = 0, m = 2³¹ − 1)"
    ),
    a = 16807, c_inc = 0, m = 2147483647,
    nota = tr(
      "Multiplicador a = 7⁵, o sugerido por Morettin e Bussab (seção 9.1, Prob. 2). Com m = 2³¹ − 1 (primo), o período chega a 2³¹ − 2 ≈ 2,15 × 10⁹ valores antes de repetir e os pares não formam faixas visíveis no quadrado unitário.",
      "Multiplier a = 7⁵, the one suggested by Morettin and Bussab (section 9.1, Prob. 2). With m = 2³¹ − 1 (a prime), the period reaches 2³¹ − 2 ≈ 2.15 × 10⁹ values before repeating and the pairs show no visible stripes on the unit square."
    )
  ),
  retas = list(
    rotulo = tr(
      "Retas paralelas (a = 65, c = 1, m = 2.048)",
      "Parallel lines (a = 65, c = 1, m = 2,048)"
    ),
    a = 65, c_inc = 1, m = 2048,
    nota = tr(
      "O histograma marginal em [0, 1) parece uniforme, mas os pares consecutivos colapsam em poucas retas paralelas (Marsaglia, 1968).",
      "The marginal histogram on [0, 1) looks uniform, yet consecutive pairs collapse onto a few parallel lines (Marsaglia, 1968)."
    )
  ),
  curto = list(
    rotulo = tr(
      "Ciclo curto (a = 5, c = 3, m = 16)",
      "Short cycle (a = 5, c = 3, m = 16)"
    ),
    a = 5, c_inc = 3, m = 16,
    nota = tr(
      "Com m = 16, a sequência repete os mesmos 16 números em ciclo e deforma qualquer distribuição gerada por inversão.",
      "With m = 16, the sequence repeats the exact same 16 numbers in a cycle and distorts any distribution generated by inversion."
    )
  )
)

# Gerador congruencial linear puro (sem tocar no .Random.seed global da sessão)
gerar_congruencial <- function(n, semente = 2026, a = 16807, c_inc = 0, m = 2147483647) {
  n <- max(2L, as.integer(n))
  x0 <- abs(round(semente)) %% m
  if (x0 == 0 && c_inc == 0) x0 <- 1
  xs <- purrr::accumulate(seq_len(n), \(x, ...) (a * x + c_inc) %% m, .init = x0)[-1]
  u <- xs / m
  list(x = xs, u = u, distintos = length(unique(xs)))
}

# Catálogo de modelos para transformação inversa (Morettin e Bussab 9.2, 9.3 e 9.5; Casella e Berger 2.1 e 5.6)
modelos_inversa <- list(
  exp = list(
    rotulo = tr("Exponencial Exp(β), média β (contínua)", "Exponential Exp(β), mean β (continuous)"),
    discreta = FALSE,
    param_rotulo = tr("Média / escala β", "Mean / scale β"),
    min = 0.5, max = 5.0, padrao = 2.0, passo = 0.25,
    formula = "X = −β ln(1 − U)",
    fonte = tr(
      "Morettin e Bussab, seções 7.4.3 e 9.3 (Ex. 9.10); Casella e Berger, Teo. 2.1.10, seção 3.3 e Ex. 5.6.3",
      "Morettin and Bussab, sections 7.4.3 and 9.3 (Ex. 9.10); Casella and Berger, Thm. 2.1.10, section 3.3 and Ex. 5.6.3"
    )
  ),
  poisson = list(
    rotulo = tr("Poisson(λ) (discreta em escada)", "Poisson(λ) (step discrete)"),
    discreta = TRUE,
    param_rotulo = tr("Taxa média λ", "Mean rate λ"),
    min = 0.5, max = 6.0, padrao = 2.5, passo = 0.25,
    formula = "X = inf{k : F(k) ≥ U}",
    fonte = tr(
      "Morettin e Bussab, seções 9.2 (eq. 9.2) e 9.5 (Prob. 20); Casella e Berger, eqs. 2.1.13 e 5.6.7",
      "Morettin and Bussab, sections 9.2 (eq. 9.2) and 9.5 (Prob. 20); Casella and Berger, eqs. 2.1.13 and 5.6.7"
    )
  ),
  binomial = list(
    rotulo = tr("Binomial(10, p) (discreta finita)", "Binomial(10, p) (finite discrete)"),
    discreta = TRUE,
    param_rotulo = tr("Probabilidade de sucesso p", "Success probability p"),
    min = 0.10, max = 0.90, padrao = 0.40, passo = 0.05,
    formula = "X = inf{k ∈ {0,…,10} : F(k) ≥ U}",
    fonte = tr(
      "Morettin e Bussab, seções 9.2 (eq. 9.2) e 9.5 (Prob. 19); Casella e Berger, eqs. 2.1.13 e 5.6.7",
      "Morettin and Bussab, sections 9.2 (eq. 9.2) and 9.5 (Prob. 19); Casella and Berger, eqs. 2.1.13 and 5.6.7"
    )
  )
)

transformar_inversa <- function(u, chave = "exp", param = 2.0) {
  u_seguro <- pmin(pmax(u, 0), 1 - 1e-12)
  if (identical(chave, "exp")) {
    x <- -param * log(1 - u_seguro)
    lim_x <- max(stats::qexp(0.992, rate = 1 / param), max(x) * 1.02)
    grade <- seq(0, lim_x, length.out = 300L)
    curva_fda <- data.frame(x = grade, fda = 1 - exp(-grade / param))
    curva_mod <- data.frame(x = grade, y = (1 / param) * exp(-grade / param))
    return(list(
      x = x, discreta = FALSE, media_teo = param, var_teo = param^2,
      curva_fda = curva_fda, curva_mod = curva_mod
    ))
  }
  if (identical(chave, "poisson")) {
    x <- stats::qpois(u_seguro, lambda = param)
    k_max <- max(12L, as.integer(stats::qpois(0.999, lambda = param)), max(x) + 1L)
    ks <- 0:k_max
    curva_fda <- data.frame(x = ks, fda = stats::ppois(ks, lambda = param))
    curva_mod <- data.frame(x = ks, y = stats::dpois(ks, lambda = param))
    return(list(
      x = x, discreta = TRUE, media_teo = param, var_teo = param,
      curva_fda = curva_fda, curva_mod = curva_mod
    ))
  }
  x <- stats::qbinom(u_seguro, size = 10L, prob = param)
  ks <- 0:10
  curva_fda <- data.frame(x = ks, fda = stats::pbinom(ks, size = 10L, prob = param))
  curva_mod <- data.frame(x = ks, y = stats::dbinom(ks, size = 10L, prob = param))
  list(
    x = x, discreta = TRUE, media_teo = 10 * param, var_teo = 10 * param * (1 - param),
    curva_fda = curva_fda, curva_mod = curva_mod
  )
}

# Transformação de Box-Müller (Box e Muller, 1958; Morettin e Bussab, seção 9.3 e Prob. 9.22; Casella e Berger, Ex. 5.6.4)
gerar_box_muller <- function(m_rep = 1000L) {
  m_rep <- max(10L, as.integer(m_rep))
  u1 <- pmax(stats::runif(m_rep), 1e-12)
  u2 <- stats::runif(m_rep)
  raio <- sqrt(-2 * log(u1))
  ang <- 2 * pi * u2
  list(u1 = u1, u2 = u2, z1 = raio * cos(ang), z2 = raio * sin(ang))
}

# Sorteia a matriz máxima de variáveis-base para que mudar M ou o número de
# trajetórias estenda exatamente os mesmos caminhos já exibidos na tela
gerar_base_monte_carlo <- function(
  cenario = c("box_muller", "pi_circulo", "cobertura_t"),
  m_max = 5000L, n_traj_max = 8L, n_t = 12L
) {
  cenario <- match.arg(cenario)
  m_max <- max(50L, as.integer(m_max))
  n_traj_max <- max(1L, as.integer(n_traj_max))
  n_t <- max(2L, as.integer(n_t))

  if (identical(cenario, "box_muller")) {
    bm_lista <- purrr::map(seq_len(n_traj_max), \(j) gerar_box_muller(m_max))
    return(list(cenario = cenario, m_max = m_max, n_traj_max = n_traj_max, bm_lista = bm_lista))
  }
  if (identical(cenario, "pi_circulo")) {
    u1_mat <- matrix(stats::runif(n_traj_max * m_max), nrow = n_traj_max, ncol = m_max)
    u2_mat <- matrix(stats::runif(n_traj_max * m_max), nrow = n_traj_max, ncol = m_max)
    return(list(cenario = cenario, m_max = m_max, n_traj_max = n_traj_max, u1_mat = u1_mat, u2_mat = u2_mat))
  }
  # Sob Exp(beta), a estatística pivotal T = (X̄ - beta)/(S/√n) é invariante em beta;
  # guardar a exponencial padrão E_i = -ln(U_i) evita alocar matrizes desnecessárias ao mover beta
  padrao_lista <- purrr::map(seq_len(n_traj_max), \(j) {
    u_mat <- matrix(pmax(stats::runif(m_max * n_t), 1e-12), nrow = m_max, ncol = n_t)
    e_mat <- -log(u_mat)
    meds <- rowMeans(e_mat)
    dps <- sqrt(pmax(1e-12, (rowSums(e_mat^2) - n_t * meds^2) / (n_t - 1L)))
    (meds - 1) / (dps / sqrt(n_t))
  })
  list(cenario = cenario, m_max = m_max, n_traj_max = n_traj_max, n_t = n_t, estat_t_lista = padrao_lista)
}

avaliar_monte_carlo <- function(
  base, m_rep = 1000L, n_traj = 5L,
  mu = 0, sigma = 1, corte = 1.5, beta_exp = 2
) {
  cenario <- base$cenario
  m_rep <- min(max(50L, as.integer(m_rep)), base$m_max)
  n_traj <- min(max(1L, as.integer(n_traj)), base$n_traj_max)
  passos <- seq_len(m_rep)

  if (identical(cenario, "box_muller")) {
    alvo <- 1 - stats::pnorm(corte, mean = mu, sd = sigma)
    dp_unitario <- sqrt(alvo * (1 - alvo))
    bm_sub <- base$bm_lista[seq_len(n_traj)]
    traj_df <- purrr::imap(bm_sub, \(bm, j) {
      z1_sub <- bm$z1[passos]
      ind <- as.numeric((mu + sigma * z1_sub) > corte)
      data.frame(
        passo = passos,
        estimativa = cumsum(ind) / passos,
        trajetoria = as.character(j),
        stringsAsFactors = FALSE
      )
    }) |>
      purrr::list_rbind()
    bm1 <- bm_sub[[1]]
    x1 <- mu + sigma * bm1$z1[passos]
    z2_1 <- bm1$z2[passos]
    ind1 <- as.numeric(x1 > corte)
    est1 <- mean(ind1)
    ep_mc <- stats::sd(ind1) / sqrt(m_rep)
    detalhe <- list(z1 = bm1$z1[passos], z2 = z2_1, x = x1, mu = mu, sigma = sigma, corte = corte)
  } else if (identical(cenario, "pi_circulo")) {
    alvo <- pi
    p_teo <- pi / 4
    dp_unitario <- 4 * sqrt(p_teo * (1 - p_teo))
    u1_sub <- base$u1_mat[seq_len(n_traj), passos, drop = FALSE]
    u2_sub <- base$u2_mat[seq_len(n_traj), passos, drop = FALSE]
    dentro_mat <- 4 * ((u1_sub^2 + u2_sub^2) <= 1)
    traj_df <- purrr::map(seq_len(n_traj), \(j) {
      data.frame(
        passo = passos,
        estimativa = cumsum(dentro_mat[j, ]) / passos,
        trajetoria = as.character(j),
        stringsAsFactors = FALSE
      )
    }) |>
      purrr::list_rbind()
    est1 <- mean(dentro_mat[1, ])
    ep_mc <- stats::sd(dentro_mat[1, ]) / sqrt(m_rep)
    detalhe <- list(u1 = u1_sub[1, ], u2 = u2_sub[1, ], dentro = dentro_mat[1, ] > 0)
  } else {
    n_t <- base$n_t
    t_crit <- stats::qt(0.975, df = n_t - 1L)
    # Cobertura real de X̄ ± t_{0,975; 11} S/√12 sob Exp(beta) (invariante na escala beta > 0):
    # 0,906, conferida em 2026-12-02 com 3 sementes de 2-3 milhões de réplicas (0,9057-0,9058; EP ~0,0002)
    alvo <- if (n_t == 12L) cobertura_t_exp_n12 else {
      u_ref <- matrix(pmax(stats::runif(25000L * n_t), 1e-12), nrow = 25000L, ncol = n_t)
      x_ref <- -beta_exp * log(u_ref)
      m_ref <- rowMeans(x_ref)
      s_ref <- sqrt(pmax(0, (rowSums(x_ref^2) - n_t * m_ref^2) / (n_t - 1L)))
      mean(abs(m_ref - beta_exp) <= t_crit * s_ref / sqrt(n_t))
    }
    dp_unitario <- sqrt(alvo * (1 - alvo))
    t_sub <- base$estat_t_lista[seq_len(n_traj)]
    traj_df <- purrr::imap(t_sub, \(tv, j) {
      cobriu <- as.numeric(abs(tv[passos]) <= t_crit)
      data.frame(
        passo = passos,
        estimativa = cumsum(cobriu) / passos,
        trajetoria = as.character(j),
        stringsAsFactors = FALSE
      )
    }) |>
      purrr::list_rbind()
    estat_t1 <- t_sub[[1]][passos]
    cob1 <- as.numeric(abs(estat_t1) <= t_crit)
    est1 <- mean(cob1)
    ep_mc <- stats::sd(cob1) / sqrt(m_rep)
    detalhe <- list(estat_t = estat_t1, t_crit = t_crit, n_t = n_t, beta_exp = beta_exp)
  }

  envelope <- data.frame(
    passo = passos,
    inf = alvo - 1.96 * dp_unitario / sqrt(passos),
    sup = alvo + 1.96 * dp_unitario / sqrt(passos)
  )

  list(
    cenario = cenario, alvo = alvo, est1 = est1, ep_mc = ep_mc,
    dp_unitario = dp_unitario, trajetorias = traj_df,
    envelope = envelope, detalhe = detalhe
  )
}

# Simulação de Monte Carlo com envelope teórico 1/√m (Casella e Berger, seções 5.5 e 5.6)
simular_monte_carlo <- function(
  cenario = c("box_muller", "pi_circulo", "cobertura_t"),
  m_rep = 1000L, n_traj = 5L,
  mu = 0, sigma = 1, corte = 1.5, beta_exp = 2, n_t = 12L
) {
  cenario <- match.arg(cenario)
  m_rep <- max(50L, as.integer(m_rep))
  n_traj <- max(1L, as.integer(n_traj))
  base <- gerar_base_monte_carlo(cenario = cenario, m_max = m_rep, n_traj_max = n_traj, n_t = n_t)
  avaliar_monte_carlo(
    base = base, m_rep = m_rep, n_traj = n_traj,
    mu = mu, sigma = sigma, corte = corte, beta_exp = beta_exp
  )
}

# Conjuntos de dados para a Aba 3 (Bootstrap não paramétrico)
conjuntos_bootstrap <- list(
  cb1019 = list(
    rotulo = tr(
      "Amostra exata {2, 4, 9, 12} (n = 4, Casella e Berger Ex. 10.1.19)",
      "Exact sample {2, 4, 9, 12} (n = 4, Casella and Berger Ex. 10.1.19)"
    ),
    fixo = TRUE, digitos = 2, unidade = tr("unidades", "units"),
    fonte = tr(
      "Casella e Berger, Exs. 1.2.20 e 10.1.19",
      "Casella and Berger, Exs. 1.2.20 and 10.1.19"
    ),
    gerar = function(n) ex_cb_1019,
    param_verdadeiro = NULL
  ),
  salarios = list(
    rotulo = tr(
      "Salários da Cia. MB (n = 36, Morettin e Bussab Tabela 2.1)",
      "MB Co. salaries (n = 36, Morettin and Bussab Table 2.1)"
    ),
    fixo = TRUE, digitos = 2, unidade = tr("salários mínimos", "minimum wages"),
    fonte = tr("Morettin e Bussab, Tabela 2.1 (n = 36)", "Morettin and Bussab, Table 2.1 (n = 36)"),
    gerar = function(n) salarios_mb,
    param_verdadeiro = NULL
  ),
  livros = list(
    rotulo = tr(
      "Tempo de estante na biblioteca (n = 54, Agresti e Finlay Ex. 5.9)",
      "Library shelf time (n = 54, Agresti and Finlay Ex. 5.9)"
    ),
    fixo = TRUE, digitos = 1, unidade = tr("anos", "years"),
    fonte = tr("Agresti e Finlay, Exemplo 5.9 e seção 5.5", "Agresti and Finlay, Example 5.9 and section 5.5"),
    gerar = function(n) livros_af,
    param_verdadeiro = NULL
  ),
  sim_lognormal = list(
    rotulo = tr(
      "Renda simulada assimétrica (log-normal, n ajustável)",
      "Simulated right-skewed income (log-normal, adjustable n)"
    ),
    fixo = FALSE, digitos = 2, unidade = tr("R$ mil", "R$ thousand"),
    fonte = tr("dados simulados: log-normal(ln 3, 0,65²)", "simulated data: log-normal(ln 3, 0.65²)"),
    gerar = function(n) round(stats::rlnorm(n, meanlog = log(3), sdlog = 0.65), 2),
    param_verdadeiro = function(estat) {
      mu_ln <- log(3); sd_ln <- 0.65
      media_v <- exp(mu_ln + sd_ln^2 / 2)
      dp_v <- sqrt((exp(sd_ln^2) - 1) * exp(2 * mu_ln + sd_ln^2))
      switch(estat, media = media_v, mediana = exp(mu_ln), dp = dp_v, cv = dp_v / media_v)
    }
  ),
  sim_normal = list(
    rotulo = tr(
      "Medição simétrica simulada (N(50, 10²), n ajustável)",
      "Simulated symmetric measurement (N(50, 10²), adjustable n)"
    ),
    fixo = FALSE, digitos = 2, unidade = tr("unidades", "units"),
    fonte = tr("dados simulados: N(50, 10²)", "simulated data: N(50, 10²)"),
    gerar = function(n) round(stats::rnorm(n, mean = 50, sd = 10), 2),
    param_verdadeiro = function(estat) {
      switch(estat, media = 50, mediana = 50, dp = 10, cv = 10 / 50)
    }
  )
)

calcular_estatistica_boot <- function(x, estat = "mediana") {
  switch(estat,
    media   = mean(x),
    mediana = stats::median(x),
    dp      = stats::sd(x),
    cv      = stats::sd(x) / mean(x)
  )
}

calcular_estat_matriz <- function(mat, estat = "mediana") {
  n_col <- ncol(mat)
  if (identical(estat, "media")) return(rowMeans(mat))
  if (identical(estat, "dp")) {
    meds <- rowMeans(mat)
    return(sqrt(pmax(0, (rowSums(mat^2) - n_col * meds^2) / (n_col - 1L))))
  }
  if (identical(estat, "cv")) {
    meds <- rowMeans(mat)
    dps <- sqrt(pmax(0, (rowSums(mat^2) - n_col * meds^2) / (n_col - 1L)))
    return(dps / meds)
  }
  purrr::map_dbl(seq_len(nrow(mat)), \(i) stats::median(mat[i, ]))
}

# Enumeração exata das 4^4 = 256 reamostras ordenadas de {2, 4, 9, 12} (Casella e Berger Ex. 10.1.19, eq. 10.1.9)
enumerar_exato_cb1019 <- function(estat = "media") {
  grade <- as.matrix(expand.grid(ex_cb_1019, ex_cb_1019, ex_cb_1019, ex_cb_1019))
  vals <- calcular_estat_matriz(grade, estat)
  list(
    valores = vals,
    media_exata = mean(vals),
    var_exata = stats::var(vals),
    ep_exato = stats::sd(vals)
  )
}

# Intervalo por postos de Agresti e Finlay (seção 5.5) para a mediana: 95%, postos (n + 1)/2 ± √n,
# válido para n de pelo menos 20 a 30. Arredonda para fora (piso e teto), como no Ex. 5.9 (20,2 e 34,8 → 20 e 35)
ic_mediana_postos_af <- function(x) {
  n <- length(x)
  if (n < 20L) return(NULL)
  ord <- sort(x)
  idx <- (n + 1) / 2 + c(-1, 1) * sqrt(n)
  pos_inf <- max(1L, floor(idx[1]))
  pos_sup <- min(n, ceiling(idx[2]))
  list(inf = ord[pos_inf], sup = ord[pos_sup], pos = c(pos_inf, pos_sup))
}

sortear_indices_bootstrap <- function(n, b_max = 4000L) {
  n <- max(2L, as.integer(n))
  b_max <- max(50L, as.integer(b_max))
  matrix(sample.int(n, size = b_max * n, replace = TRUE), nrow = b_max, ncol = n)
}

executar_bootstrap_np <- function(x, estat = "mediana", b_rep = 1000L, gama = 0.95, idx_mat = NULL) {
  n <- length(x)
  b_rep <- max(50L, as.integer(b_rep))
  if (is.null(idx_mat) || ncol(idx_mat) != n || nrow(idx_mat) < b_rep) {
    idx_sub <- sortear_indices_bootstrap(n, b_max = b_rep)
  } else {
    idx_sub <- idx_mat[seq_len(b_rep), , drop = FALSE]
  }
  val_mat <- matrix(x[idx_sub], nrow = b_rep, ncol = n)

  est_boot <- calcular_estat_matriz(val_mat, estat)
  theta_hat <- calcular_estatistica_boot(x, estat)
  ep_boot <- stats::sd(est_boot)
  var_boot <- stats::var(est_boot)
  vies_boot <- mean(est_boot) - theta_hat

  alfa <- 1 - gama
  ic_perc <- stats::quantile(est_boot, probs = c(alfa / 2, 1 - alfa / 2), names = FALSE)
  z_crit <- stats::qnorm(1 - alfa / 2)
  ic_norm <- theta_hat + c(-1, 1) * z_crit * ep_boot

  # Intervalo clássico analítico quando existir fórmula padrão nos livros-base
  ic_classico <- if (identical(estat, "media") && n >= 2L) {
    ep_m <- stats::sd(x) / sqrt(n)
    t_crit <- stats::qt(1 - alfa / 2, df = n - 1L)
    list(
      metodo = tr("Clássico t: x̄ ± t · s/√n", "Classical t: x̄ ± t · s/√n"),
      ep = ep_m,
      inf = theta_hat - t_crit * ep_m,
      sup = theta_hat + t_crit * ep_m
    )
  } else if (identical(estat, "mediana") && abs(gama - 0.95) < 1e-6 && n >= 20L) {
    postos <- ic_mediana_postos_af(x)
    list(
      metodo = sprintf(
        tr("Postos (Agresti e Finlay 5.5): x_(%d) a x_(%d)", "Order ranks (Agresti and Finlay 5.5): x_(%d) to x_(%d)"),
        postos$pos[1], postos$pos[2]
      ),
      ep = NA_real_,
      inf = postos$inf,
      sup = postos$sup
    )
  } else {
    NULL
  }

  # Guarda as primeiras 20 reamostras (índices) para inspeção individual na UI
  n_guardar <- min(20L, b_rep)
  idx_guardados <- idx_sub[seq_len(n_guardar), , drop = FALSE]

  list(
    x = x, n = n, b_rep = b_rep, gama = gama, estat = estat,
    theta_hat = theta_hat, est_boot = est_boot,
    ep_boot = ep_boot, var_boot = var_boot, vies_boot = vies_boot,
    ic_perc = ic_perc, ic_norm = ic_norm, ic_classico = ic_classico,
    idx_guardados = idx_guardados,
    prop_fora_teo = (1 - 1 / n)^n
  )
}

# Aba 4 — Caso 1: Bootstrap vs. Método Delta para p(1 - p) (Casella e Berger Exs. 10.1.15, 10.1.20 e 10.1.21)
var_exata_p1mp <- function(n, p) {
  ks <- 0:n
  probs <- stats::dbinom(ks, size = n, prob = p)
  ph <- ks / n
  tau_hat <- ph * (1 - ph)
  media_tau <- sum(probs * tau_hat)
  sum(probs * (tau_hat - media_tau)^2)
}

simular_delta_boot_bernoulli <- function(n = 24L, p_obs_sucessos = 12L, b_rep = 1000L) {
  n <- max(6L, as.integer(n))
  y <- min(max(0L, as.integer(p_obs_sucessos)), n)
  phat <- y / n

  # Reamostras de uma Bernoulli(phat) equivalem a K* ~ Binomial(n, phat)
  k_star <- stats::rbinom(b_rep, size = n, prob = phat)
  ph_star <- k_star / n
  tau_star <- ph_star * (1 - ph_star)

  var_boot <- stats::var(tau_star)
  var_boot_exata <- var_exata_p1mp(n, phat)
  var_delta1 <- phat * (1 - phat) * (1 - 2 * phat)^2 / n
  var_delta2 <- 2 * (phat * (1 - phat) / n)^2
  var_verdadeira <- var_boot_exata

  grade_p <- seq(0.02, 0.98, by = 0.02)
  curva <- data.frame(
    p = grade_p,
    verdadeira = purrr::map_dbl(grade_p, \(pr) var_exata_p1mp(n, pr)),
    delta1 = grade_p * (1 - grade_p) * (1 - 2 * grade_p)^2 / n,
    boot_esperada = purrr::map_dbl(grade_p, \(pr) {
      # E_p[Var*(tau_hat)] exata sobre todos os k = 0..n, usando Var*(tau_hat | phat = k/n)
      ks <- 0:n
      pesos <- stats::dbinom(ks, size = n, prob = pr)
      vars_cond <- purrr::map_dbl(ks / n, \(pk) var_exata_p1mp(n, pk))
      sum(pesos * vars_cond)
    })
  )

  list(
    n = n, y = y, phat = phat, tau_hat = phat * (1 - phat),
    tau_star = tau_star, var_boot = var_boot, var_boot_exata = var_boot_exata,
    var_delta1 = var_delta1, var_delta2 = var_delta2,
    var_verdadeira = var_verdadeira, curva = curva
  )
}

# Aba 4 — Caso 2: Bootstrap paramétrico vs. não paramétrico para S² (Casella e Berger Ex. 10.1.22)
sortear_amostra_s2 <- function(fonte = c("cb1022", "normal", "t5"), n = 15L) {
  fonte <- match.arg(fonte)
  if (identical(fonte, "cb1022")) return(ex_cb_1022)
  n_ef <- max(6L, as.integer(n))
  if (identical(fonte, "normal")) return(stats::rnorm(n_ef, mean = 3, sd = 2))
  3 + stats::rt(n_ef, df = 5) * sqrt(4 * 3 / 5)
}

simular_boot_parametrico_s2 <- function(fonte = c("cb1022", "normal", "t5"), n = 15L, b_rep = 1000L, x_amostra = NULL) {
  fonte <- match.arg(fonte)
  x <- if (!is.null(x_amostra)) x_amostra else sortear_amostra_s2(fonte = fonte, n = n)
  n_ef <- length(x)
  if (identical(fonte, "t5")) {
    # t com 5 gl reescalada para Var(X) = 4: curtose em excesso gama2 = 6/(5-4) = 6
    # Var(S²) = (1/n) * [mu_4 - ((n - 3)/(n - 1)) * sigma^4], com mu_4 = (3 + 6) * 16 = 144
    sigma2 <- 4
    mu4 <- 9 * (sigma2^2)
    var_real_s2 <- (mu4 - ((n_ef - 3) / (n_ef - 1)) * (sigma2^2)) / n_ef
  } else {
    var_real_s2 <- 2 * (4^2) / (n_ef - 1L)
  }

  xbar <- mean(x)
  s2 <- stats::var(x)

  # Bootstrap paramétrico sob suposição normal: X*_i ~ N(x̄, s²)
  mat_param <- matrix(stats::rnorm(b_rep * n_ef, mean = xbar, sd = sqrt(s2)), nrow = b_rep, ncol = n_ef)
  s2_param <- calcular_estat_matriz(mat_param, "dp")^2

  # Bootstrap não paramétrico: reamostra de x com reposição
  idx_np <- matrix(sample.int(n_ef, size = b_rep * n_ef, replace = TRUE), nrow = b_rep, ncol = n_ef)
  mat_np <- matrix(x[idx_np], nrow = b_rep, ncol = n_ef)
  s2_np <- calcular_estat_matriz(mat_np, "dp")^2

  # Estimativa analítica normal por plug-in: 2 * (s²)² / (n - 1) (Ex. 10.1.22 usa s² como plug-in)
  var_formula_normal <- 2 * (s2^2) / (n_ef - 1L)

  list(
    fonte = fonte, x = x, n = n_ef, xbar = xbar, s2 = s2,
    s2_param = s2_param, s2_np = s2_np,
    var_param = stats::var(s2_param),
    var_np = stats::var(s2_np),
    var_formula_normal = var_formula_normal,
    var_real_s2 = var_real_s2
  )
}

# Aba 4 — Caso 3: Falha na fronteira U(0, θ) com θ̂ = X_(n)
# (Casella e Berger Ex. 7.3.13, seções 10.1.4, 10.6.2, 10.6.3 e 10.6.5; Efron e Tibshirani, 1993, seção 7.4)
simular_falha_uniforme <- function(n = 25L, theta = 10, b_rep = 1500L, x_amostra = NULL) {
  n <- max(5L, as.integer(n))
  x <- if (!is.null(x_amostra) && length(x_amostra) == n) x_amostra else stats::runif(n, min = 0, max = theta)
  x_max <- max(x)

  # Reamostras não paramétricas
  idx_np <- matrix(sample.int(n, size = b_rep * n, replace = TRUE), nrow = b_rep, ncol = n)
  mat_np <- matrix(x[idx_np], nrow = b_rep, ncol = n)
  max_np <- purrr::map_dbl(seq_len(b_rep), \(i) max(mat_np[i, ]))

  # Reamostras paramétricas plug-in: X*_i ~ U(0, θ̂)
  max_param <- x_max * (stats::runif(b_rep)^(1 / n))

  # Amostras verdadeiras da população U(0, θ) para comparação direta
  max_real <- theta * (stats::runif(b_rep)^(1 / n))

  massa_atomo_teo <- 1 - (1 - 1 / n)^n
  massa_atomo_emp <- mean(abs(max_np - x_max) < 1e-12)
  ep_real <- theta * sqrt(n / ((n + 2) * (n + 1)^2))

  list(
    n = n, theta = theta, x = x, x_max = x_max,
    max_np = max_np, max_param = max_param, max_real = max_real,
    massa_atomo_teo = massa_atomo_teo,
    massa_atomo_emp = massa_atomo_emp,
    ic_perc_np = stats::quantile(max_np, probs = c(0.025, 0.975), names = FALSE),
    ep_np = stats::sd(max_np),
    ep_param = stats::sd(max_param),
    ep_real = ep_real
  )
}
