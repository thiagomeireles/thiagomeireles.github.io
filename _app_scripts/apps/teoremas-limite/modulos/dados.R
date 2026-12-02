# =============================================================================
# Script:  dados.R (cálculos puros de Teoremas limite)
# Autor:  Thiago Meireles
# Atualizado: 2026-11-30
#
# Entrada:
#   - Parâmetros fornecidos pelos módulos de interface
# Saída:
#   - Definições de experimentos (LGN), populações (TCL), regimes de cauda
#     (normal, t(2), Cauchy), simulação de trajetórias e densidade sem truncamento
# =============================================================================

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

experimentos_lgn <- list(
  moeda = list(
    rotulo = tr("Moeda honesta (proporção de caras)", "Fair coin (proportion of heads)"),
    gerar  = \(n) stats::rbinom(n, size = 1, prob = 0.5),
    media  = 0.5,
    dp     = 0.5
  ),
  moeda_viciada = list(
    rotulo = tr("Moeda viciada, p = 0,7 (proporção de caras)", "Biased coin, p = 0.7 (proportion of heads)"),
    gerar  = \(n) stats::rbinom(n, size = 1, prob = 0.7),
    media  = 0.7,
    dp     = sqrt(0.7 * 0.3)
  ),
  dado = list(
    rotulo = tr("Dado de seis faces (média das faces)", "Six-sided die (mean of the faces)"),
    gerar  = \(n) sample(1:6, n, replace = TRUE),
    media  = 3.5,
    dp     = sqrt(35 / 12)
  ),
  exponencial = list(
    rotulo = tr("Tempo de espera exponencial (média = 1)", "Exponential waiting time (mean = 1)"),
    gerar  = \(n) stats::rexp(n, rate = 1),
    media  = 1,
    dp     = 1
  )
)

pontos_grafico <- function(n_max, escala_log) {
  pontos <- if (escala_log) exp(seq(0, log(n_max), length.out = 600)) else seq(1, n_max, length.out = 600)
  unique(round(pontos))
}

gerar_medias_acumuladas <- function(experimento, n_max, n_traj) {
  purrr::map(seq_len(n_traj), \(j) cumsum(experimento$gerar(n_max)) / seq_len(n_max))
}

extrair_trajetorias <- function(medias_lista, pontos) {
  purrr::imap(medias_lista, \(medias, j) {
    data.frame(
      trajetoria = factor(j),
      n = pontos,
      media = medias[pontos],
      stringsAsFactors = FALSE
    )
  }) |>
    purrr::list_rbind()
}

populacoes_tcl <- list(
  uniforme = list(
    rotulo = tr("Uniforme (0, 1)", "Uniform (0, 1)"),
    gerar  = \(n) stats::runif(n),
    media  = 0.5,
    dp     = sqrt(1 / 12)
  ),
  exponencial = list(
    rotulo = tr("Exponencial (média = 1), assimétrica", "Exponential (mean = 1), skewed"),
    gerar  = \(n) stats::rexp(n, rate = 1),
    media  = 1,
    dp     = 1
  ),
  bimodal = list(
    rotulo = tr("Bimodal (mistura de duas normais)", "Bimodal (mixture of two normals)"),
    gerar  = \(n) stats::rnorm(n, mean = sample(c(-2, 2), n, replace = TRUE), sd = 0.7),
    media  = 0,
    dp     = sqrt(0.7^2 + 4)
  ),
  lognormal = list(
    rotulo = tr("Log-normal, muito assimétrica", "Log-normal, highly skewed"),
    gerar  = \(n) stats::rlnorm(n, meanlog = 0, sdlog = 0.75),
    media  = exp(0.75^2 / 2),
    dp     = sqrt((exp(0.75^2) - 1) * exp(0.75^2))
  )
)

medias_amostrais <- function(pop, n, k) {
  matrix(pop$gerar(n * k), nrow = k) |> rowMeans()
}

regimes_cauda <- list(
  normal = list(
    rotulo = tr("Normal padrão N(0, 1): E|X| < ∞ e Var(X) = 1", "Standard normal N(0, 1): E|X| < ∞ and Var(X) = 1"),
    lgn = tr("Vale (X̄ₙ → 0)", "Holds (X̄ₙ → 0)"),
    tcl = tr("Vale (√n X̄ₙ → N(0, 1))", "Holds (√n X̄ₙ → N(0, 1))"),
    gerar = function(n) stats::rnorm(n)
  ),
  t2 = list(
    rotulo = tr("t de Student com 2 gl: E(X) = 0, mas Var(X) = ∞", "Student's t with 2 df: E(X) = 0, but Var(X) = ∞"),
    lgn = tr("Vale (X̄ₙ → 0, mais devagar)", "Holds (X̄ₙ → 0, more slowly)"),
    tcl = tr("Falha na escala √n (dispersão cresce como √log n)", "Fails at √n scale (spread grows like √log n)"),
    gerar = function(n) stats::rt(n, df = 2)
  ),
  cauchy = list(
    rotulo = tr("Cauchy padrão (t com 1 gl): sem esperança nem variância", "Standard Cauchy (t with 1 df): no mean and no variance"),
    lgn = tr("Falha: X̄ₙ tem a mesma distribuição de X₁", "Fails: X̄ₙ has the same distribution as X₁"),
    tcl = tr("Falha: √n X̄ₙ explode", "Fails: √n X̄ₙ blows up"),
    gerar = function(n) stats::rcauchy(n)
  )
)

# Cor da mediana acumulada: a de destaque da paleta viridis, para se distinguir da média
# (cor de referência) nos dois modos; a de apoio ficaria parecida com ela no modo claro.
cor_mediana <- function(modo = "light") paleta_modo(modo)$destaque

# Calcula densidade sobre toda a amostra x, avaliada na janela [-lim, lim],
# sem renormalizar a massa restante para 1 dentro da janela.
densidade_em_janela <- function(x, lim, grupo) {
  x_vis <- x[abs(x) <= lim * 1.25]
  bw <- if (length(x_vis) >= 10L) stats::bw.nrd0(x_vis) else 0.35
  bw <- max(0.08, min(1.2, bw))
  d <- stats::density(x, bw = bw, from = -lim, to = lim, n = 360L)
  data.frame(x = d$x, y = d$y, grupo = grupo, stringsAsFactors = FALSE)
}
