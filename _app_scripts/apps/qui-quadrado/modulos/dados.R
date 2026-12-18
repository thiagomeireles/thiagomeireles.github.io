# =============================================================================
# Script:  dados.R (cálculos puros de Qui-quadrado de aderência e independência)
# Autor:  Thiago Meireles
# Atualizado: 2026-12-08
#
# Entrada:
#   - Parâmetros e contagens fornecidos pelos módulos de interface
# Saída:
#   - Presets verificados dos livros, funções puras para aderência, tabelas de
#     contingência (nominais e ordinais com gamma), K-S, correlação linear (t e
#     transformação ξ de Fisher), comparação 2 × 2 com hipergeométrica exata e
#     textos bilíngues (Entenda e Cuidados)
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

limpar_zero <- function(x, tol = 1e-12) {
  ifelse(abs(x) < tol, 0, x)
}

fmt_ic <- function(inf, sup, digitos = 3) {
  sep <- tr("; ", ", ")
  paste0("[", fmt_num(inf, digitos), sep, fmt_num(sup, digitos), "]")
}

# sprintf() que evita "valor-p = < 0,0001" quando fmt_p_app() devolve "< 0,0001"
sprintf_p <- function(...) {
  gsub("= <", "<", sprintf(...), fixed = TRUE)
}

fmt_p_app <- function(p) {
  purrr::map_chr(p, \(val) {
    if (!is.finite(val)) return("—")
    if (val < 0.0001) tr("< 0,0001", "< 0.0001") else fmt_num(val, 4)
  })
}

prob_dado <- function(cenario = c("honesto", "viciado")) {
  cenario <- match.arg(cenario)
  if (identical(cenario, "honesto")) rep(1 / 6, 6L) else c(0.12, 0.12, 0.12, 0.12, 0.17, 0.35)
}

sortear_aderencia_dado <- function(n, cenario = c("honesto", "viciado")) {
  cenario <- match.arg(cenario)
  as.numeric(stats::rmultinom(1L, size = as.integer(n), prob = prob_dado(cenario)))
}

presets_aderencia <- function() {
  lam_rg <- 10094 / 2608
  p_rg <- c(stats::dpois(0:9, lambda = lam_rg), stats::ppois(9, lambda = lam_rg, lower.tail = FALSE))

  list(
    mb_14_1 = list(
      rotulo = tr(
        "Morettin e Bussab, Ex. 14.1: dado lançado 300 vezes",
        "Morettin & Bussab, Ex. 14.1: die rolled 300 times"
      ),
      simulado = FALSE,
      categorias = as.character(1:6),
      eixo_x = tr("Face do dado", "Die face"),
      o = c(43, 49, 56, 45, 66, 41),
      p0 = rep(1 / 6, 6L),
      n_par_est = 0L,
      alpha = 0.05,
      nota = tr(
        paste(
          "Tabela 14.1 (p. 400): n = 300 e Eᵢ = 50 em cada face. A soma exata dos quadrados dos desvios é 448,",
          "resultando em χ² = 448/50 = 8,96 (gl = 5, valor-p = 0,1107). Na p. 402 o texto imprime \"376/50 = 8,56\", conta que",
          "não fecha (376/50 = 7,52); a seção de Respostas (p. 534, Cap. 14, Prob. 1) registra o valor correto, 8,96."
        ),
        paste(
          "Table 14.1 (p. 400): n = 300 and Eᵢ = 50 per face. The exact sum of squared deviations is 448, giving",
          "χ² = 448/50 = 8.96 (df = 5, p-value = 0.1107). Page 402 prints \"376/50 = 8.56\", which does not add up",
          "(376/50 = 7.52); the Answers section (p. 534, Ch. 14, Prob. 1) reports the correct 8.96."
        )
      )
    ),
    mb_14_4 = list(
      rotulo = tr(
        "Morettin e Bussab, Ex. 14.4: acidentes nos dias úteis (n = 150)",
        "Morettin & Bussab, Ex. 14.4: weekday accidents (n = 150)"
      ),
      simulado = FALSE,
      categorias = c(tr("Seg", "Mon"), tr("Ter", "Tue"), tr("Qua", "Wed"), tr("Qui", "Thu"), tr("Sex", "Fri")),
      eixo_x = tr("Dia útil", "Weekday"),
      o = c(32, 40, 20, 25, 33),
      p0 = rep(1 / 5, 5L),
      n_par_est = 0L,
      alpha = 0.05,
      nota = tr(
        paste(
          "Tabela 14.5 (p. 404): 150 acidentes distribuídos entre segunda e sexta-feira sob H₀ uniforme (Eᵢ = 30).",
          "Obtém-se χ² = 7,933 (gl = 4, valor-p = 0,0941): não se rejeita H₀ a 5%, mas a decisão muda a α = 10%. O livro imprime 7,932, somando parcelas arredondadas, e valor-p ≈ 0,0955, que não confere."
        ),
        paste(
          "Table 14.5 (p. 404): 150 accidents across Monday–Friday under a uniform H₀ (Eᵢ = 30). One gets χ² = 7.933",
          "(df = 4, p-value = 0.0941): H₀ is not rejected at 5%, though the decision flips at α = 10%. The book prints 7.932, from rounded terms, and p ≈ 0.0955, which does not check out."
        )
      )
    ),
    mb_14_5 = list(
      rotulo = tr(
        "Morettin e Bussab, Exs. 6.17 e 14.5: partículas α de Rutherford e Geiger (Poisson)",
        "Morettin & Bussab, Exs. 6.17 & 14.5: Rutherford & Geiger α-particles (Poisson)"
      ),
      simulado = FALSE,
      categorias = c(as.character(0:9), "≥10"),
      eixo_x = tr("Partículas por intervalo de 7,5 s", "Particles per 7.5 s interval"),
      o = c(57, 203, 383, 525, 532, 408, 273, 139, 45, 27, 16),
      p0 = p_rg,
      n_par_est = 1L,
      m_livre = TRUE,
      alpha = 0.05,
      nota = tr(
        paste(
          "Tabela 6.13 (p. 150) e Ex. 14.5 (p. 404): n = 2.608 intervalos e 10.094 partículas, com λ̂ = 10.094/2.608 =",
          "3,8704 estimado da amostra (k = 11 classes, agrupando ≥ 10). Com o desconto m = 1 de Fisher (1922, 1924) e Casella",
          "e Berger (Teo. 10.3.3), gl = 11 − 1 − 1 = 9 (χ² = 12,88, valor-p = 0,1680); na p. 404, Morettin e Bussab",
          "usam λ̂ = 3,87 e gl = 10, sem descontar λ̂; com os Eᵢ da própria Tabela 6.13 a conta dá 12,885, mas o texto imprime 12,875 (mude m para 0 e compare)."
        ),
        paste(
          "Table 6.13 (p. 150) and Ex. 14.5 (p. 404): n = 2,608 intervals and 10,094 particles, with λ̂ = 10,094/2,608 =",
          "3.8704 estimated from the sample (k = 11 cells, pooling ≥ 10). Subtracting m = 1 under Fisher (1922, 1924) and",
          "Casella and Berger (Thm. 10.3.3) gives df = 11 − 1 − 1 = 9 (χ² = 12.88, p-value = 0.1680); on p. 404,",
          "Morettin and Bussab use λ̂ = 3.87 and df = 10 without subtracting λ̂; their own Table 6.13 expected counts give 12.885, although the text prints 12.875 (set m = 0 to compare)."
        )
      )
    ),
    sim_honesto = list(
      rotulo = tr(
        "Simulação: dado honesto (pᵢ = 1/6, H₀ verdadeira)",
        "Simulation: fair die (pᵢ = 1/6, H₀ true)"
      ),
      simulado = TRUE,
      cenario = "honesto",
      categorias = as.character(1:6),
      eixo_x = tr("Face do dado", "Die face"),
      p0 = rep(1 / 6, 6L),
      n_default = 120L,
      n_par_est = 0L,
      alpha = 0.05,
      nota = tr(
        "Sorteio multinomial sob H₀ verdadeira (pᵢ = 1/6). Reduza n para 18 para ver Eᵢ = 3 < 5 violar a condição assintótica.",
        "Multinomial draw under a true H₀ (pᵢ = 1/6). Lower n to 18 to watch Eᵢ = 3 < 5 violate the large-sample rule."
      )
    ),
    sim_viciado = list(
      rotulo = tr(
        "Simulação: dado viciado na face 6 (p₆ = 0,35 contra H₀ uniforme)",
        "Simulation: loaded die on face 6 (p₆ = 0.35 vs. uniform H₀)"
      ),
      simulado = TRUE,
      cenario = "viciado",
      categorias = as.character(1:6),
      eixo_x = tr("Face do dado", "Die face"),
      p0 = rep(1 / 6, 6L),
      n_default = 120L,
      n_par_est = 0L,
      alpha = 0.05,
      nota = tr(
        "População real p = (0,12; 0,12; 0,12; 0,12; 0,17; 0,35) testada contra H₀ uniforme (1/6 cada).",
        "True population p = (0.12, 0.12, 0.12, 0.12, 0.17, 0.35) tested against a uniform H₀ (1/6 each)."
      )
    )
  )
}

calcular_aderencia <- function(o_vec, p0_vec, n_par_est = 0L, alpha = 0.05, categorias = NULL) {
  o_num <- as.numeric(o_vec)
  p0_norm <- as.numeric(p0_vec) / sum(p0_vec)
  k <- length(o_num)
  if (is.null(categorias)) categorias <- as.character(seq_len(k))
  n_tot <- sum(o_num)
  e_vec <- n_tot * p0_norm
  dif <- limpar_zero(o_num - e_vec)
  res_pearson <- limpar_zero(dif / sqrt(e_vec))
  contrib <- limpar_zero((dif^2) / e_vec)
  chi2 <- sum(contrib)
  termos_g2 <- ifelse(o_num > 0, 2 * o_num * log(o_num / e_vec), 0)
  g2 <- limpar_zero(sum(termos_g2))

  gl_bruto <- k - 1L - as.integer(n_par_est)
  gl <- max(1L, gl_bruto)
  crit <- stats::qchisq(1 - alpha, df = gl)
  valor_p <- stats::pchisq(chi2, df = gl, lower.tail = FALSE)
  valor_p_g2 <- stats::pchisq(g2, df = gl, lower.tail = FALSE)

  list(
    categorias = categorias,
    n = n_tot,
    k = k,
    n_par_est = as.integer(n_par_est),
    o = o_num,
    p0 = p0_norm,
    e = e_vec,
    dif = dif,
    res_pearson = res_pearson,
    contrib = contrib,
    chi2 = chi2,
    g2 = g2,
    gl = gl,
    gl_bruto = gl_bruto,
    crit = crit,
    valor_p = valor_p,
    valor_p_g2 = valor_p_g2,
    min_e = min(e_vec),
    n_menor_5 = sum(e_vec < 5),
    rejeita = valor_p <= alpha
  )
}

probs_tabela <- function(forca) {
  p_base <- matrix(1 / 9, nrow = 3L, ncol = 3L)
  p_diag <- matrix(0.25 / 6, nrow = 3L, ncol = 3L)
  diag(p_diag) <- 0.25
  (1 - forca) * p_base + forca * p_diag
}

sortear_tabela <- function(n, forca, desenho = c("indep", "homog")) {
  desenho <- match.arg(desenho)
  p <- probs_tabela(forca)
  if (identical(desenho, "indep")) {
    return(matrix(as.numeric(stats::rmultinom(1L, size = as.integer(n), prob = as.numeric(p))), nrow = 3L, ncol = 3L))
  }
  n_base <- as.integer(floor(n / 3))
  resto <- as.integer(n) - 3L * n_base
  n_linhas <- n_base + c(resto >= 1L, resto >= 2L, FALSE)
  purrr::map(1:3, \(i) as.numeric(stats::rmultinom(1L, size = n_linhas[i], prob = p[i, ] / sum(p[i, ])))) |>
    do.call(what = rbind)
}


calcular_gamma_ordinal <- function(mat, alpha = 0.05) {
  m <- matrix(as.numeric(mat), nrow = nrow(mat), ncol = ncol(mat))
  r <- nrow(m)
  s <- ncol(m)
  u_r <- outer(seq_len(r), seq_len(r), "<") * 1
  l_r <- t(u_r)
  u_s <- outer(seq_len(s), seq_len(s), "<") * 1
  l_s <- t(u_s)

  # Em (A %*% m %*% B)[i, j] = sum_{k, l} A[i, k] * m[k, l] * B[l, j],
  # k > i corresponde a u_r[i, k] = 1 e l > j corresponde a l_s[l, j] = 1.
  c_ij <- (u_r %*% m %*% l_s) + (l_r %*% m %*% u_s)
  d_ij <- (u_r %*% m %*% u_s) + (l_r %*% m %*% l_s)

  c_tot <- sum(m * c_ij) / 2
  d_tot <- sum(m * d_ij) / 2
  pares_uteis <- c_tot + d_tot

  if (pares_uteis <= 0) {
    return(list(
      c_pares = 0, d_pares = 0, gamma = NA_real_, ep = NA_real_,
      z_stat = NA_real_, valor_p = NA_real_, ic = c(NA_real_, NA_real_)
    ))
  }

  gam <- limpar_zero((c_tot - d_tot) / pares_uteis)
  # Erro padrão assintótico (não nulo) de Goodman e Kruskal (1963), pelo método delta; usado também no z de H0: gamma = 0
  psi <- 2 * (d_tot * c_ij - c_tot * d_ij) / (pares_uteis^2)
  ep <- sqrt(max(0, sum(m * (psi^2))))
  z_stat <- if (ep > 0) gam / ep else NA_real_
  valor_p <- if (is.finite(z_stat)) 2 * stats::pnorm(-abs(z_stat)) else NA_real_
  z_crit <- stats::qnorm(1 - alpha / 2)
  ic <- if (ep > 0) c(max(-1, gam - z_crit * ep), min(1, gam + z_crit * ep)) else c(NA_real_, NA_real_)

  list(
    c_pares = c_tot,
    d_pares = d_tot,
    gamma = gam,
    ep = ep,
    z_stat = z_stat,
    valor_p = valor_p,
    ic = ic
  )
}

presets_contingencia <- function() {
  list(
    af_8_1 = list(
      rotulo = tr(
        "Agresti e Finlay, Exs. 8.1, 8.3 e 8.4: sexo × partido (GSS, 2 × 3, n = 2.771)",
        "Agresti & Finlay, Exs. 8.1, 8.3 & 8.4: gender × party ID (GSS, 2 × 3, n = 2,771)"
      ),
      simulado = FALSE,
      desenho = "indep",
      ordinal = FALSE,
      mat = matrix(c(573, 516, 422, 386, 475, 399), nrow = 2L, byrow = TRUE),
      linhas = c(tr("Feminino", "Female"), tr("Masculino", "Male")),
      colunas = c(tr("Democrata", "Democrat"), tr("Independente", "Independent"), tr("Republicano", "Republican")),
      rot_linha = tr("Sexo", "Gender"),
      rot_coluna = tr("Identificação partidária", "Political party ID"),
      nota = tr(
        paste(
          "Tabelas 8.1, 8.6 e 8.8 (pp. 221–231, General Social Survey 2004): χ² = 16,20 e G² = 16,27 (gl = 2,",
          "valor-p = 0,0003). Os resíduos padronizados localizam o excesso de mulheres democratas (z = +4,02; o livro",
          "imprime +4,0 com uma casa) e o déficit simétrico entre homens (z = −4,02); com 2 linhas, cada coluna tem z₂ⱼ = −z₁ⱼ."
        ),
        paste(
          "Tables 8.1, 8.6 and 8.8 (pp. 221–231, 2004 General Social Survey): χ² = 16.20 and G² = 16.27 (df = 2,",
          "p-value = 0.0003). Standardized residuals pinpoint the excess of female Democrats (z = +4.02; printed as +4.0",
          "to one decimal) and mirror deficit among men (z = −4.02); in any 2-row table, each column has z₂ⱼ = −z₁ⱼ."
        )
      )
    ),
    af_8_5 = list(
      rotulo = tr(
        "Agresti e Finlay, Ex. 8.5: papéis de gênero em 1977 vs. 2006 (2 × 2, χ² = z²)",
        "Agresti & Finlay, Ex. 8.5: gender roles in 1977 vs. 2006 (2 × 2, χ² = z²)"
      ),
      simulado = FALSE,
      desenho = "homog",
      ordinal = FALSE,
      mat = matrix(c(989, 514, 704, 1264), nrow = 2L, byrow = TRUE),
      linhas = c("1977", "2006"),
      colunas = c(tr("Concorda", "Agree"), tr("Discorda", "Disagree")),
      rot_linha = tr("Ano do levantamento", "Survey year"),
      rot_coluna = tr("Papel tradicional (FEFAM)", "Traditional role (FEFAM)"),
      nota = tr(
        paste(
          "Tabela 8.10 (p. 232): a concordância caiu de 65,8% (1977) para 35,8% (2006). Em toda tabela 2 × 2, cada",
          "resíduo padronizado tem módulo |z| = 17,54 igual à estatística Z de duas proporções, e χ² = z² = 307,57 (gl = 1; o livro arredonda a 307,6)."
        ),
        paste(
          "Table 8.10 (p. 232): agreement dropped from 65.8% (1977) to 35.8% (2006). In every 2 × 2 table, each",
          "standardized residual satisfies |z| = 17.54, matching the two-proportion Z statistic, and χ² = z² = 307.57 (df = 1; rounded to 307.6 in the book)."
        )
      )
    ),
    mb_14_2 = list(
      rotulo = tr(
        "Morettin e Bussab, Ex. 14.2 (seção 14.3): área × conceito em Estatística (2 × 5, homogeneidade)",
        "Morettin & Bussab, Ex. 14.2 (sec. 14.3): field × Statistics grade (2 × 5, homogeneity)"
      ),
      simulado = FALSE,
      desenho = "homog",
      ordinal = FALSE,
      mat = matrix(c(15, 20, 30, 20, 15, 8, 23, 18, 34, 17), nrow = 2L, byrow = TRUE),
      linhas = c(tr("C. Humanas", "Humanities"), tr("C. Biológicas", "Biological Sci.")),
      colunas = c("A", "B", "C", "D", "E"),
      rot_linha = tr("Área", "Academic field"),
      rot_coluna = tr("Conceito", "Letter grade"),
      nota = tr(
        paste(
          "Tabelas 14.2 e 14.7 (pp. 400 e 407): duas amostras independentes fixadas em 100 alunos cada (desenho de",
          "homogeneidade). Obtém-se χ² = 9,094 (o livro imprime 9,09) < χ²₄;₀,₉₅ = 9,488 (valor-p = 0,0588), perto da fronteira de 5%."
        ),
        paste(
          "Tables 14.2 and 14.7 (pp. 400 and 407): two independent samples fixed at 100 students each (homogeneity",
          "design). One obtains χ² = 9.094 (printed as 9.09) < χ²₄,₀.₉₅ = 9.488 (p-value = 0.0588), right near the 5% boundary."
        )
      )
    ),
    mb_14_8 = list(
      rotulo = tr(
        "Morettin e Bussab, Exs. 4.3 e 14.8: estado × tipo de cooperativa (3 × 4, n = 1.551)",
        "Morettin & Bussab, Exs. 4.3 & 14.8: state × cooperative type (3 × 4, n = 1,551)"
      ),
      simulado = FALSE,
      desenho = "indep",
      ordinal = FALSE,
      mat = matrix(c(214, 237, 78, 119, 51, 102, 126, 22, 111, 304, 139, 48), nrow = 3L, byrow = TRUE),
      linhas = c("São Paulo", "Paraná", "Rio G. do Sul"),
      colunas = c(tr("Consumidor", "Consumer"), tr("Produtor", "Producer"), tr("Escola", "School"), tr("Outras", "Other")),
      rot_linha = tr("Estado", "State"),
      rot_coluna = tr("Tipo de cooperativa", "Cooperative type"),
      nota = tr(
        paste(
          "Tabelas 4.8 e 14.11 (pp. 76–79 e 410): sem arredondar Eᵢⱼ, χ² = 173,38 (gl = 6, C = 0,317, T = 0,136 e",
          "V = 0,236). Na Tabela 4.9 (p. 76) o livro arredonda cada Eᵢⱼ ao inteiro e, em Paraná–Produtor, imprime 124 em vez de 125 (124,79); com esses valores chega a χ² = 171,76 (p. 77), com C = 0,32 e T = 0,14 (p. 79)."
        ),
        paste(
          "Tables 4.8 and 14.11 (pp. 76–79 and 410): without rounding Eᵢⱼ, χ² = 173.38 (df = 6, C = 0.317, T = 0.136",
          "and V = 0.236). In Table 4.9 (p. 76) the book rounds each Eᵢⱼ to an integer and prints 124 instead of 125 (124.79) for Paraná–Producer; with these values it gets χ² = 171.76 (p. 77), with C = 0.32 and T = 0.14 (p. 79)."
        )
      )
    ),
    af_8_7 = list(
      rotulo = tr(
        "Agresti e Finlay, Exs. 8.7–8.9: renda × felicidade (3 × 3 ordinal, χ² vs. gamma)",
        "Agresti & Finlay, Exs. 8.7–8.9: income × happiness (3 × 3 ordinal, χ² vs. gamma)"
      ),
      simulado = FALSE,
      desenho = "indep",
      ordinal = TRUE,
      mat = matrix(c(16, 36, 15, 11, 36, 21, 2, 12, 8), nrow = 3L, byrow = TRUE),
      linhas = c(tr("Abaixo da média", "Below average"), tr("Na média", "Average"), tr("Acima da média", "Above average")),
      colunas = c(tr("Não muito feliz", "Not too happy"), tr("Razoavelmente feliz", "Pretty happy"), tr("Muito feliz", "Very happy")),
      rot_linha = tr("Renda familiar relativa", "Relative family income"),
      rot_coluna = tr("Felicidade geral", "General happiness"),
      nota = tr(
        paste(
          "Tabelas 8.15–8.18 (pp. 239–244, n = 157): tratando as categorias como nominais, o qui-quadrado dilui o sinal",
          "em 4 gl e não rejeita H₀ (χ² = 3,82, valor-p = 0,4315). Usando a ordem (C = 2.784 pares concordantes e",
          "D = 1.749 discordantes), γ̂ = +0,228 (ep = 0,114, z = 2,01, valor-p bilateral = 0,0449) detecta a tendência positiva. O livro arredonda γ̂ e ep antes de dividir e imprime z = 2,00 e P = 0,046 (p. 244); a saída do SPSS na Tabela 8.18 dá P = 0,050 porque usa o erro padrão calculado sob H₀, enquanto o app, como o texto do livro, usa o erro padrão não nulo."
        ),
        paste(
          "Tables 8.15–8.18 (pp. 239–244, n = 157): treating categories as nominal spreads the signal across 4 df and",
          "fails to reject H₀ (χ² = 3.82, p-value = 0.4315). Using the ordering (C = 2,784 concordant and D = 1,749",
          "discordant pairs), γ̂ = +0.228 (se = 0.114, z = 2.01, two-sided p-value = 0.0449) detects the positive trend. The book rounds γ̂ and se before dividing and prints z = 2.00 and P = 0.046 (p. 244); the SPSS output in Table 8.18 shows P = 0.050 because it uses the standard error computed under H₀, whereas the app, like the book's text, uses the non-null standard error."
        )
      )
    ),
    af_8_19 = list(
      rotulo = tr(
        "Agresti e Finlay, Tabela 8.19: dependência sem tendência única (2 × 4, γ̂ = 0)",
        "Agresti & Finlay, Table 8.19: non-monotone dependence (2 × 4, γ̂ = 0)"
      ),
      simulado = FALSE,
      desenho = "indep",
      ordinal = TRUE,
      mat = matrix(c(25, 0, 0, 25, 0, 25, 25, 0), nrow = 2L, byrow = TRUE),
      linhas = c(tr("Baixo", "Low"), tr("Alto", "High")),
      colunas = c(tr("Muito baixo", "Very low"), tr("Baixo", "Low"), tr("Alto", "High"), tr("Muito alto", "Very high")),
      rot_linha = tr("Nível de X", "X level"),
      rot_coluna = tr("Nível de Y", "Y level"),
      nota = tr(
        paste(
          "Tabela 8.19 (p. 245, n = 100): exemplo de que independência implica γ = 0, mas a recíproca é falsa.",
          "Aqui C = D = 1.250 produz γ̂ = 0 porque a relação inverte de direção, enquanto χ² = 100 (gl = 3) capta a forte dependência."
        ),
        paste(
          "Table 8.19 (p. 245, n = 100): counterexample showing independence implies γ = 0, whereas the converse fails.",
          "Here C = D = 1,250 yields γ̂ = 0 because the trend reverses direction, while χ² = 100 (df = 3) captures the strong dependence."
        )
      )
    ),
    sim_3x3 = list(
      rotulo = tr(
        "Simulação 3 × 3 interativa (independência vs. homogeneidade)",
        "Interactive 3 × 3 simulation (independence vs. homogeneity)"
      ),
      simulado = TRUE,
      desenho = "indep",
      ordinal = FALSE,
      linhas = c(tr("Grupo 1", "Group 1"), tr("Grupo 2", "Group 2"), tr("Grupo 3", "Group 3")),
      colunas = c("C1", "C2", "C3"),
      rot_linha = tr("Variável de linha", "Row variable"),
      rot_coluna = tr("Variável de coluna", "Column variable"),
      nota = tr(
        "No sorteio de independência só n é fixo (margens aleatórias); no de homogeneidade cada linha tem total fixado em n/3.",
        "Under independence only n is fixed (random margins); under homogeneity each row total is fixed at n/3."
      )
    )
  )
}

calcular_contingencia <- function(mat, linhas, colunas, ordinal = FALSE, alpha = 0.05) {
  m <- matrix(as.numeric(mat), nrow = nrow(mat), ncol = ncol(mat))
  res <- suppressWarnings(stats::chisq.test(m, correct = FALSE))
  n_tot <- sum(m)
  r <- nrow(m)
  s <- ncol(m)
  chi2 <- limpar_zero(unname(res$statistic))
  gl <- as.integer(unname(res$parameter))
  esp_mat <- res$expected
  termos_g2 <- ifelse(m > 0, 2 * m * log(m / esp_mat), 0)
  g2 <- limpar_zero(sum(termos_g2))

  min_dim <- min(r - 1L, s - 1L)
  k_min <- min(r, s)
  tot_linhas <- rowSums(m)
  prop_linha_mat <- sweep(m, 1L, ifelse(tot_linhas > 0, tot_linhas, 1), "/")

  grade <- expand.grid(i = seq_len(r), j = seq_len(s))
  grade$linha <- linhas[grade$i]
  grade$coluna <- colunas[grade$j]
  grade$obs <- as.numeric(m)
  grade$esp <- as.numeric(esp_mat)
  grade$prop_linha <- as.numeric(prop_linha_mat)
  grade$contrib <- limpar_zero(((grade$obs - grade$esp)^2) / grade$esp)
  grade$stdres <- limpar_zero(as.numeric(res$stdres))

  or_2x2 <- if (r == 2L && s == 2L) {
    if (all(m > 0)) (m[1, 1] * m[2, 2]) / (m[1, 2] * m[2, 1]) else ((m[1, 1] + 0.5) * (m[2, 2] + 0.5)) / ((m[1, 2] + 0.5) * (m[2, 1] + 0.5))
  } else {
    NA_real_
  }

  gamma_res <- if (isTRUE(ordinal)) calcular_gamma_ordinal(m, alpha = alpha) else NULL

  list(
    mat = m,
    esp_mat = esp_mat,
    prop_linha_mat = prop_linha_mat,
    n = n_tot,
    r = r,
    s = s,
    chi2 = chi2,
    g2 = g2,
    gl = gl,
    crit = stats::qchisq(1 - alpha, df = gl),
    valor_p = res$p.value,
    valor_p_g2 = stats::pchisq(g2, df = gl, lower.tail = FALSE),
    rejeita = res$p.value <= alpha,
    cramer_v = sqrt(chi2 / (n_tot * min_dim)),
    coef_c = sqrt(chi2 / (chi2 + n_tot)),
    c_max = sqrt((k_min - 1) / k_min),
    coef_t = sqrt((chi2 / n_tot) / ((r - 1L) * (s - 1L))),
    t_max = sqrt(min_dim / ((r - 1L) * (s - 1L))),
    min_esp = min(esp_mat),
    n_esp_menor_5 = sum(esp_mat < 5),
    max_stdres = max(abs(grade$stdres)),
    or_2x2 = or_2x2,
    ordinal = isTRUE(ordinal),
    gamma = gamma_res,
    grade = grade
  )
}

dados_mb_14_6 <- function() {
  c(
    1.04, 1.73, 3.93, 4.44, 6.37, 6.51,
    7.61, 7.64, 8.18, 8.48, 8.57, 8.65, 9.71, 9.87, 9.95,
    10.01, 10.52, 10.69, 11.72, 12.17, 12.61, 12.98, 13.03,
    13.16, 14.11, 14.60, 14.64, 14.75, 16.68, 22.14
  )
}

presets_ks <- function() {
  list(
    mb_14_6 = list(
      rotulo = tr(
        "Morettin e Bussab, Ex. 14.6: 30 valores contra N(10, 5²)",
        "Morettin & Bussab, Ex. 14.6: 30 values vs. N(10, 5²)"
      ),
      simulado = FALSE,
      x = dados_mb_14_6(),
      media0 = 10,
      dp0 = 5,
      nota = tr(
        paste(
          "Tabela 14.13 e Fig. 14.4 (pp. 416–417): n = 30 contra F₀ = N(10, 25). Olhando os dois lados de cada salto,",
          "D = sup |Fₑ(x) − F₀(x)| = 0,1163 (valor-p = 0,7690). Na Tabela 14.13 o livro avalia só o topo i/n do degrau",
          "(eq. 14.10) e obtém max |F₀(x₍ᵢ₎) − i/n| = 0,1044 em x = 14,75 (< D_crit = 0,242 da Tabela X)."
        ),
        paste(
          "Table 14.13 and Fig. 14.4 (pp. 416–417): n = 30 against F₀ = N(10, 25). Checking both sides of each step,",
          "D = sup |Fₑ(x) − F₀(x)| = 0.1163 (p-value = 0.7690). In Table 14.13 the book checks only the top i/n of",
          "each jump (eq. 14.10) and reports max |F₀(x₍ᵢ₎) − i/n| = 0.1044 at x = 14.75 (< D_crit = 0.242 in Table X)."
        )
      )
    ),
    sim_normal = list(
      rotulo = tr("Simulação: Normal padrão N(0, 1) (H₀ verdadeira)", "Simulation: standard normal N(0, 1) (H₀ true)"),
      simulado = TRUE, dist = "normal", media0 = 0, dp0 = 1,
      nota = tr("Amostra gerada de N(0, 1) testada contra F₀ = N(0, 1).", "Sample drawn from N(0, 1) tested against F₀ = N(0, 1).")
    ),
    sim_assim = list(
      rotulo = tr("Simulação: Assimétrica Exp(1) − 1 (média 0, var. 1)", "Simulation: skewed Exp(1) − 1 (mean 0, var. 1)"),
      simulado = TRUE, dist = "assim", media0 = 0, dp0 = 1,
      nota = tr("Mesma média 0 e variância 1 de N(0, 1), mas forte assimetria positiva.", "Same mean 0 and variance 1 as N(0, 1), but strong right skewness.")
    ),
    sim_unif = list(
      rotulo = tr("Simulação: Uniforme em (−√3, √3) (média 0, var. 1)", "Simulation: uniform on (−√3, √3) (mean 0, var. 1)"),
      simulado = TRUE, dist = "unif", media0 = 0, dp0 = 1,
      nota = tr("Suporte limitado sem caudas: veja a curvatura em S no gráfico Q-Q.", "Bounded support without tails: note the S-shape in the Q-Q plot.")
    ),
    sim_t3 = list(
      rotulo = tr("Simulação: Caudas pesadas t(3)/√3 (média 0, var. 1)", "Simulation: heavy-tailed t(3)/√3 (mean 0, var. 1)"),
      simulado = TRUE, dist = "t3", media0 = 0, dp0 = 1,
      nota = tr("Simétrica com variância 1, mas caudas muito mais pesadas que a normal.", "Symmetric with unit variance, but much heavier tails than the normal.")
    )
  )
}

gerar_base_ks <- function(n_max = 120L, dist_real = c("normal", "assim", "unif", "t3")) {
  dist_real <- match.arg(dist_real)
  n_int <- as.integer(n_max)
  switch(
    dist_real,
    normal = stats::rnorm(n_int, mean = 0, sd = 1),
    assim = stats::rexp(n_int, rate = 1) - 1,
    unif = stats::runif(n_int, min = -sqrt(3), max = sqrt(3)),
    t3 = stats::rt(n_int, df = 3) / sqrt(3)
  )
}

critico_ks_aprox <- function(n, alpha = 0.05) {
  c_alpha <- sqrt(-0.5 * log(alpha / 2))
  c_alpha / (sqrt(n) + 0.12 + 0.11 / sqrt(n))
}

calcular_ks_amostra <- function(x, media0 = 0, dp0 = 1, alpha = 0.05) {
  x_num <- as.numeric(x)
  n <- length(x_num)
  ks <- suppressWarnings(stats::ks.test(x_num, "pnorm", mean = media0, sd = dp0))
  xs_ord <- sort(x_num)
  fe <- seq_len(n) / n
  fe_antes <- (seq_len(n) - 1L) / n
  f0 <- stats::pnorm(xs_ord, mean = media0, sd = dp0)

  d_mais <- fe - f0
  d_menos <- f0 - fe_antes
  d_max <- max(d_mais, d_menos)
  d_mb <- max(abs(f0 - fe))
  idx_mb <- which.max(abs(f0 - fe))

  lado_mais <- max(d_mais) >= max(d_menos)
  idx <- if (lado_mais) which.max(d_mais) else which.max(d_menos)

  p_emp <- (seq_len(n) - 0.5) / n
  q_teo <- stats::qnorm(p_emp, mean = media0, sd = dp0)

  list(
    n = n,
    media0 = media0,
    dp0 = dp0,
    df = data.frame(x = xs_ord, fe = fe, fe_antes = fe_antes, f0 = f0, stringsAsFactors = FALSE),
    qq_df = data.frame(q_teo = q_teo, x_ord = xs_ord, stringsAsFactors = FALSE),
    d_stat = unname(ks$statistic),
    d_calc = d_max,
    d_mb = d_mb,
    x_mb = xs_ord[idx_mb],
    d_crit = critico_ks_aprox(n, alpha = alpha),
    valor_p = ks$p.value,
    rejeita = ks$p.value <= alpha,
    x_max = xs_ord[idx],
    y_ini = f0[idx],
    y_fim = if (lado_mais) fe[idx] else fe_antes[idx]
  )
}


presets_correlacao <- function() {
  list(
    mb_14_9 = list(
      rotulo = tr(
        "Morettin e Bussab, Ex. 14.9: 5 agentes de seguros (r = 0,950)",
        "Morettin & Bussab, Ex. 14.9: 5 insurance agents (r = 0.950)"
      ),
      tipo = "dados",
      x = c(2, 4, 5, 6, 8),
      y = c(48, 56, 64, 60, 72),
      rho0 = 0,
      rot_x = tr("Tempo de serviço (anos)", "Years of service"),
      rot_y = tr("Número de clientes", "Number of clients"),
      nota = tr(
        paste(
          "Tabela 14.12 (pp. 412–414, outra amostra, de n = 5 agentes): r = 0,9500 e T = 5,270 com gl = 3 (valor-p = 0,0133;",
          "o livro imprime T = 5,254, valor que não se reproduz). Pela transformação ξ de Fisher (eqs. 14.7 e 14.8),",
          "ξ₀ = 1,8318 e o IC 95% para ρ é [0,419; 0,997]; com as contas arredondadas, o livro chega a (0,420; 0,997)."
        ),
        paste(
          "Table 14.12 (pp. 412–414, a separate sample of n = 5 agents): r = 0.9500 and T = 5.270 with df = 3 (p-value = 0.0133;",
          "the book prints T = 5.254, which cannot be reproduced). Via Fisher's ξ transform (eqs. 14.7 and 14.8),",
          "ξ₀ = 1.8318 and the 95% CI for ρ is [0.419, 0.997]; with rounded arithmetic, the book reaches (0.420, 0.997)."
        )
      )
    ),
    mb_4_4 = list(
      rotulo = tr(
        "Morettin e Bussab, Exs. 4.4 e 4.7: 10 agentes de seguros (r = 0,877)",
        "Morettin & Bussab, Exs. 4.4 & 4.7: 10 insurance agents (r = 0.877)"
      ),
      tipo = "dados",
      x = c(2, 3, 4, 5, 4, 6, 7, 8, 8, 10),
      y = c(48, 50, 56, 52, 43, 60, 62, 58, 64, 72),
      rho0 = 0,
      rot_x = tr("Tempo de serviço (anos)", "Years of service"),
      rot_y = tr("Número de clientes", "Number of clients"),
      nota = tr(
        paste(
          "Tabelas 4.12 e 4.15 (pp. 80–84, n = 10 agentes): r = 0,8768 (0,877 no livro, p. 84). Aplicando a seção 14.5, T = 5,157",
          "(gl = 8, valor-p = 0,0009) e IC 95% de Fisher [0,552; 0,971], bem mais estreito que na amostra de n = 5 do Ex. 14.9."
        ),
        paste(
          "Tables 4.12 and 4.15 (pp. 80–84, n = 10 agents): r = 0.8768 (0.877 in the book, p. 84). Applying sec. 14.5, T = 5.157",
          "(df = 8, p-value = 0.0009) and Fisher's 95% CI [0.552, 0.971], much narrower than in Ex. 14.9's n = 5 sample."
        )
      )
    ),
    mb_14_8_corr = list(
      rotulo = tr(
        "Morettin e Bussab, Ex. 14.8 (seção 14.5): n = 28, r = 0,65 e H₀: ρ = 0,50",
        "Morettin & Bussab, Ex. 14.8 (sec. 14.5): n = 28, r = 0.65 and H₀: ρ = 0.50"
      ),
      tipo = "resumo",
      r = 0.65,
      n = 28L,
      rho0 = 0.50,
      nota = tr(
        paste(
          "Seção 14.5 (pp. 411–412; o livro repete a numeração 'Exemplo 14.8'): quando H₀: ρ = ρ₀ ≠ 0, a estatística T",
          "não se aplica; usa-se ξ = (1/2) ln[(1 + r)/(1 − r)] = 0,7753 contra μ_ξ = 0,5493, com ep = 1/√25 = 0,20,",
          "resultando em Z = 1,130 e valor-p bilateral = 0,2585 (IC 95% [0,366; 0,823]). O livro testa a alternativa unilateral H₁: ρ > 0,50 (valor-p = 0,1292) e não rejeita H₀, uma vez que ξ₀ = 0,774 fica abaixo do corte 0,878."
        ),
        paste(
          "Section 14.5 (pp. 411–412; the book reuses the label 'Example 14.8'): when H₀: ρ = ρ₀ ≠ 0, the T statistic",
          "does not apply; Fisher's ξ = (1/2) ln[(1 + r)/(1 − r)] = 0.7753 vs. μ_ξ = 0.5493 with se = 1/√25 = 0.20",
          "gives Z = 1.130 and two-sided p-value = 0.2585 (95% CI [0.366, 0.823]). The book tests the one-sided alternative H₁: ρ > 0.50 (p-value = 0.1292) and does not reject H₀, since ξ₀ = 0.774 falls below the 0.878 cutoff."
        )
      )
    ),
    sim_biv = list(
      rotulo = tr("Simulação: Normal bivariada com correlação ρ", "Simulation: bivariate normal with correlation ρ"),
      tipo = "sim",
      cenario = "linear",
      rho0 = 0,
      rot_x = "X",
      rot_y = "Y",
      nota = tr(
        "Par (X, Y) normal bivariado: sob ρ = 0, T segue exatamente t(n − 2) e coincide com o teste t da inclinação de MQO.",
        "Bivariate normal pair (X, Y): under ρ = 0, T follows t(n − 2) exactly and matches the OLS slope t test."
      )
    ),
    sim_parabola = list(
      rotulo = tr("Simulação: Parábola Y = X² − 1 + ε (ρ = 0 sem independência)", "Simulation: parabola Y = X² − 1 + ε (ρ = 0 without independence)"),
      tipo = "sim",
      cenario = "parabola",
      rho0 = 0,
      rot_x = "X",
      rot_y = "Y",
      nota = tr(
        "X ~ U(−√3, √3) e Y = X² − 1 + ε: a relação funcional é nítida, mas ρ = 0 por simetria e o teste linear não rejeita H₀.",
        "X ~ U(−√3, √3) and Y = X² − 1 + ε: the functional curve is clear, yet ρ = 0 by symmetry and the linear test fails to reject H₀."
      )
    )
  )
}

gerar_base_corr <- function(n_max = 120L) {
  n_int <- as.integer(n_max)
  list(
    z1 = stats::rnorm(n_int),
    z2 = stats::rnorm(n_int),
    u = stats::runif(n_int, min = -sqrt(3), max = sqrt(3))
  )
}

construir_amostra_corr <- function(base, n = 30L, rho_real = 0.35, cenario = c("linear", "parabola")) {
  cenario <- match.arg(cenario)
  idx <- seq_len(as.integer(n))
  if (identical(cenario, "parabola")) {
    x <- base$u[idx]
    y <- (x^2 - 1) + 0.35 * base$z2[idx]
    return(list(x = x, y = y))
  }
  x <- base$z1[idx]
  y <- rho_real * x + sqrt(max(0, 1 - rho_real^2)) * base$z2[idx]
  list(x = x, y = y)
}

calcular_corr_resumo <- function(r, n, rho0 = 0, alpha = 0.05) {
  r_lim <- max(-0.999999, min(0.999999, as.numeric(r)))
  n_int <- as.integer(n)
  gl <- n_int - 2L
  t_stat <- limpar_zero(r_lim * sqrt(gl) / sqrt(1 - r_lim^2))
  valor_p_t <- 2 * stats::pt(-abs(t_stat), df = gl)
  t_crit <- stats::qt(1 - alpha / 2, df = gl)

  tem_fisher <- n_int > 3L
  xi <- if (tem_fisher) 0.5 * log((1 + r_lim) / (1 - r_lim)) else NA_real_
  rho0_lim <- max(-0.99, min(0.99, as.numeric(rho0)))
  xi0 <- if (tem_fisher) 0.5 * log((1 + rho0_lim) / (1 - rho0_lim)) else NA_real_
  ep_xi <- if (tem_fisher) 1 / sqrt(n_int - 3L) else NA_real_
  z_xi <- if (tem_fisher) limpar_zero((xi - xi0) / ep_xi) else NA_real_
  valor_p_xi <- if (tem_fisher) 2 * stats::pnorm(-abs(z_xi)) else NA_real_
  z_crit <- stats::qnorm(1 - alpha / 2)
  ic_fisher <- if (tem_fisher) tanh(xi + c(-1, 1) * z_crit * ep_xi) else c(NA_real_, NA_real_)

  usa_t <- abs(rho0_lim) < 1e-12
  valor_p_ativo <- if (usa_t) valor_p_t else valor_p_xi

  list(
    r = limpar_zero(as.numeric(r)),
    n = n_int,
    rho0 = rho0_lim,
    gl = gl,
    t_stat = t_stat,
    t_crit = t_crit,
    valor_p = valor_p_t,
    xi = xi,
    xi0 = xi0,
    ep_xi = ep_xi,
    z_xi = z_xi,
    valor_p_xi = valor_p_xi,
    ic_fisher = ic_fisher,
    usa_t = usa_t,
    valor_p_ativo = valor_p_ativo,
    rejeita = is.finite(valor_p_ativo) && valor_p_ativo <= alpha
  )
}

calcular_corr_teste <- function(x, y, rho0 = 0, alpha = 0.05) {
  x_num <- as.numeric(x)
  y_num <- as.numeric(y)
  r_val <- stats::cor(x_num, y_num)
  res <- calcular_corr_resumo(r = r_val, n = length(x_num), rho0 = rho0, alpha = alpha)
  res$x <- x_num
  res$y <- y_num
  res
}


presets_2x2 <- function() {
  list(
    fronteira_17 = list(
      rotulo = tr(
        "Fronteira de decisão a 5%: (2, 7; 6, 2), n = 17 e menor Eᵢⱼ = 3,76",
        "5% decision boundary: (2, 7; 6, 2), n = 17 and min Eᵢⱼ = 3.76"
      ),
      a = 2L, b = 7L, c_val = 6L, d = 2L, alt = "bilateral", alpha = 0.05,
      nota = tr(
        paste(
          "Com n = 17 e todas as frequências esperadas entre 3,76 e 4,76 (< 5), o χ² sem correção rejeita H₀ a 5%",
          "(valor-p = 0,0295), ao passo que o teste exato de Fisher (0,0567) e o χ² com correção de Yates (0,0912) não rejeitam."
        ),
        paste(
          "With n = 17 and all expected counts between 3.76 and 4.76 (< 5), uncorrected χ² rejects H₀ at 5%",
          "(p-value = 0.0295), whereas Fisher's exact test (0.0567) and Yates-corrected χ² (0.0912) do not."
        )
      )
    ),
    fronteira_16 = list(
      rotulo = tr(
        "Tabela pequena: (1, 7; 6, 2), n = 16 e menor Eᵢⱼ = 3,50",
        "Small table: (1, 7; 6, 2), n = 16 and min Eᵢⱼ = 3.50"
      ),
      a = 1L, b = 7L, c_val = 6L, d = 2L, alt = "bilateral", alpha = 0.05,
      nota = tr(
        "Com Eᵢⱼ entre 3,50 e 4,50, o valor-p salta de 0,0117 no χ² sem correção para 0,0406 no Fisher exato e 0,0438 no Yates.",
        "With Eᵢⱼ between 3.50 and 4.50, the p-value jumps from 0.0117 under uncorrected χ² to 0.0406 under Fisher and 0.0438 under Yates."
      )
    ),
    af_7_9 = list(
      rotulo = tr(
        "Agresti e Finlay, Ex. 7.9: HIV e tentativa de suicídio (10, 18; 1, 22)",
        "Agresti & Finlay, Ex. 7.9: HIV and suicide attempt (10, 18; 1, 22)"
      ),
      a = 10L, b = 18L, c_val = 1L, d = 22L, alt = "maior", alpha = 0.05,
      nota = tr(
        paste(
          "Tabela 7.8 (seção 7.6, pp. 203–204, n = 51 e menor Eᵢⱼ = 4,96): como nem as linhas (28, 23) nem as colunas (11, 40)",
          "são balanceadas, a hipergeométrica é assimétrica; o valor-p unilateral à direita é 0,0068 e o bilateral é 0,0075 (e não 2 × 0,0068 = 0,0136)."
        ),
        paste(
          "Table 7.8 (section 7.6, pp. 203–204, n = 51 and min Eᵢⱼ = 4.96): since neither the row (28, 23) nor the column",
          "(11, 40) totals are balanced, the hypergeometric is asymmetric; the right-tailed p-value is 0.0068 and the two-sided p-value is 0.0075 (not 2 × 0.0068 = 0.0136)."
        )
      )
    ),
    fisher_cha = list(
      rotulo = tr(
        "Fisher (1935): experimento da dama do chá (3, 1; 1, 3), n = 8",
        "Fisher (1935): lady tasting tea experiment (3, 1; 1, 3), n = 8"
      ),
      a = 3L, b = 1L, c_val = 1L, d = 3L, alt = "maior", alpha = 0.05,
      nota = tr(
        paste(
          "Oito xícaras (4 com leite antes, 4 com chá antes; Eᵢⱼ = 2): acertar 3 de 4 dá P(N₁₁ ≥ 3) = 16/70 + 1/70 =",
          "17/70 = 0,2429; só 4 acertos em 4 (a = 4) alcança 1/70 = 0,0143 < 5%."
        ),
        paste(
          "Eight cups (4 milk-first, 4 tea-first; Eᵢⱼ = 2): guessing 3 out of 4 gives P(N₁₁ ≥ 3) = 16/70 + 1/70 =",
          "17/70 = 0.2429; only all 4 right (a = 4) reaches 1/70 = 0.0143 < 5%."
        )
      )
    )
  )
}

comparar_fisher_qui2 <- function(a, b, c_val, d, alt = c("bilateral", "maior", "menor"), alpha = 0.05) {
  alt <- match.arg(alt)
  alt_r <- switch(alt, bilateral = "two.sided", maior = "greater", menor = "less")
  a_n <- as.numeric(a)
  b_n <- as.numeric(b)
  c_n <- as.numeric(c_val)
  d_n <- as.numeric(d)

  mat <- matrix(c(a_n, b_n, c_n, d_n), nrow = 2L, byrow = TRUE)
  n1 <- a_n + b_n
  n2 <- c_n + d_n
  s1 <- a_n + c_n
  s2 <- b_n + d_n
  n_tot <- n1 + n2

  p1 <- a_n / n1
  p2 <- c_n / n2
  dif_p <- limpar_zero(p1 - p2)
  p_pool <- s1 / n_tot
  ep0 <- sqrt(p_pool * (1 - p_pool) * (1 / n1 + 1 / n2))
  z_stat <- if (ep0 > 0) limpar_zero(dif_p / ep0) else 0

  q_sem <- suppressWarnings(stats::chisq.test(mat, correct = FALSE))
  q_yates <- suppressWarnings(stats::chisq.test(mat, correct = TRUE))
  esp_mat <- q_sem$expected
  termos_g2 <- ifelse(mat > 0, 2 * mat * log(mat / esp_mat), 0)
  g2 <- limpar_zero(sum(termos_g2))

  p_z <- switch(
    alt,
    bilateral = q_sem$p.value,
    maior = stats::pnorm(z_stat, lower.tail = FALSE),
    menor = stats::pnorm(z_stat, lower.tail = TRUE)
  )

  # Correção de continuidade unilateral/bilateral coerente com prop.test()
  cc <- 0.5 * (1 / n1 + 1 / n2)
  z_yates_uni <- if (ep0 > 0) {
    if (identical(alt, "maior")) max(0, dif_p - cc) / ep0 else min(0, dif_p + cc) / ep0
  } else {
    0
  }
  p_yates <- switch(
    alt,
    bilateral = q_yates$p.value,
    maior = if (dif_p > 0) stats::pnorm(z_yates_uni, lower.tail = FALSE) else 1 - 0.5 * q_yates$p.value,
    menor = if (dif_p < 0) stats::pnorm(z_yates_uni, lower.tail = TRUE) else 1 - 0.5 * q_yates$p.value
  )

  p_g2 <- switch(
    alt,
    bilateral = stats::pchisq(g2, df = 1L, lower.tail = FALSE),
    maior = stats::pnorm(sign(z_stat) * sqrt(g2), lower.tail = FALSE),
    menor = stats::pnorm(sign(z_stat) * sqrt(g2), lower.tail = TRUE)
  )

  fis_ativo <- stats::fisher.test(mat, alternative = alt_r)
  fis_bilat <- stats::fisher.test(mat, alternative = "two.sided")
  fis_maior <- stats::fisher.test(mat, alternative = "greater")
  fis_menor <- stats::fisher.test(mat, alternative = "less")

  k_min <- as.integer(max(0, s1 - n2))
  k_max <- as.integer(min(n1, s1))
  k_seq <- seq.int(k_min, k_max)
  probs_h <- stats::dhyper(k_seq, m = as.integer(n1), n = as.integer(n2), k = as.integer(s1))
  prob_obs <- stats::dhyper(as.integer(a_n), m = as.integer(n1), n = as.integer(n2), k = as.integer(s1))
  na_cauda <- switch(
    alt,
    bilateral = probs_h <= (prob_obs * (1 + 1e-7)),
    maior = k_seq >= as.integer(a_n),
    menor = k_seq <= as.integer(a_n)
  )

  tem_zero <- any(mat == 0)
  a_or <- if (tem_zero) a_n + 0.5 else a_n
  b_or <- if (tem_zero) b_n + 0.5 else b_n
  c_or <- if (tem_zero) c_n + 0.5 else c_n
  d_or <- if (tem_zero) d_n + 0.5 else d_n
  or_est <- (a_or * d_or) / (b_or * c_or)
  ep_log_or <- sqrt(1 / a_or + 1 / b_or + 1 / c_or + 1 / d_or)
  z_crit <- stats::qnorm(1 - alpha / 2)
  ic_or <- exp(log(or_est) + c(-1, 1) * z_crit * ep_log_or)

  list(
    mat = mat,
    esp_mat = esp_mat,
    n = n_tot,
    n1 = n1,
    n2 = n2,
    s1 = s1,
    s2 = s2,
    p1 = p1,
    p2 = p2,
    dif_p = dif_p,
    z_stat = z_stat,
    chi2 = limpar_zero(unname(q_sem$statistic)),
    chi2_yates = limpar_zero(unname(q_yates$statistic)),
    g2 = g2,
    min_esp = min(esp_mat),
    p_qui2 = p_z,
    p_yates = p_yates,
    p_g2 = p_g2,
    p_fisher = fis_ativo$p.value,
    p_fisher_bilat = fis_bilat$p.value,
    p_fisher_maior = fis_maior$p.value,
    p_fisher_menor = fis_menor$p.value,
    rej_qui2 = p_z <= alpha,
    rej_yates = p_yates <= alpha,
    rej_g2 = p_g2 <= alpha,
    rej_fisher = fis_ativo$p.value <= alpha,
    or_est = or_est,
    or_haldane = tem_zero,
    ic_or = ic_or,
    hiper_df = data.frame(
      k = k_seq,
      prob = probs_h,
      observado = k_seq == as.integer(a_n),
      na_cauda = na_cauda,
      stringsAsFactors = FALSE
    )
  )
}

texto_aderencia <- function() {
  tr(
    shiny::withMathJax(
      shiny::p(
        "Avaliar se uma distribuição de contagens acompanha um modelo probabilístico exige medir a distância global entre o",
        "que saiu na amostra e o que a hipótese nula prevê em cada categoria. Morettin e Bussab (seção 14.2, pp. 402–406)",
        "comparam as frequências observadas \\(O_i\\) com as esperadas \\(E_i = n p_{0i}\\) pela estatística de Pearson",
        "\\(\\chi^2 = \\sum_{i=1}^{k} (O_i - E_i)^2 / E_i\\), ao passo que Casella e Berger (seção 10.3.1, Exemplo 10.3.4,",
        "eq. 10.3.2) chegam à estatística da razão de verossimilhanças \\(G^2 = -2 \\ln \\lambda = 2 \\sum_{i=1}^{k} O_i \\ln(O_i / E_i)\\).",
        "Em amostras grandes sob \\(H_0\\), as duas convergem para a mesma distribuição qui-quadrado, cujo valor-p corresponde",
        "à área na cauda direita acima do valor observado (Agresti e Finlay, seção 8.2, pp. 225–227)."
      ),
      shiny::p(
        "Os graus de liberdade refletem quantas probabilidades celulares ficam livres depois de fixado o total \\(\\sum O_i = n\\)",
        "e eventuais parâmetros estimados sob \\(H_0\\). Quando \\(p_{01}, \\dots, p_{0k}\\) são inteiramente especificados",
        "de antemão, restam \\(k - 1\\) graus de liberdade; no entanto, quando \\(m\\) parâmetros do modelo nulo são",
        "estimados por máxima verossimilhança a partir das próprias frequências celulares, Fisher (1922, 1924) e Casella e",
        "Berger (Teorema 10.3.3 e a regra \\(\\nu = q - p\\) que o acompanha, aqui com \\(q = k - 1\\) e \\(p = m\\))",
        "reduzem a referência de \\(G^2\\) para \\(k - 1 - m\\) graus de liberdade; o \\(\\chi^2\\) de Pearson herda o mesmo",
        "gl por ser assintoticamente equivalente a \\(G^2\\)."
      ),
      shiny::p(
        class = "mb-0",
        shiny::strong("Experimente: "),
        "abra o Exemplo 14.5 (partículas \\(\\alpha\\) de Rutherford e Geiger) e alterne \\(m\\) entre \\(1\\) (descontando",
        "\\(\\hat{\\lambda}\\)) e \\(0\\) (como impresso na p. 404 de Morettin e Bussab). Em seguida, passe para a simulação",
        "do dado honesto para observar o erro tipo I ocorrer em cerca de \\(\\alpha\\) dos sorteios, e troque para o dado",
        "viciado elevando \\(n\\) para ver o poder crescer."
      )
    ),
    shiny::withMathJax(
      shiny::p(
        "Checking whether observed counts match a probability model requires summarizing how far the sample departs from",
        "the null predictions across all categories. Morettin and Bussab (section 14.2, pp. 402–406) compare observed",
        "frequencies \\(O_i\\) against expected counts \\(E_i = n p_{0i}\\) via Pearson's statistic",
        "\\(\\chi^2 = \\sum_{i=1}^{k} (O_i - E_i)^2 / E_i\\), whereas Casella and Berger (section 10.3.1, Example 10.3.4,",
        "eq. 10.3.2) derive the likelihood-ratio statistic \\(G^2 = -2 \\ln \\lambda = 2 \\sum_{i=1}^{k} O_i \\ln(O_i / E_i)\\).",
        "In large samples under \\(H_0\\), both converge to the same chi-squared distribution, whose right-tail area above",
        "the observed statistic gives the p-value (Agresti and Finlay, section 8.2, pp. 225–227)."
      ),
      shiny::p(
        "Degrees of freedom count how many cell probabilities remain free once \\(\\sum O_i = n\\) and any parameters",
        "estimated under \\(H_0\\) are fixed. When \\(p_{01}, \\dots, p_{0k}\\) are fully specified in advance, \\(k - 1\\)",
        "degrees of freedom remain; however, when \\(m\\) null parameters are estimated by maximum likelihood from the",
        "grouped cell counts, Fisher (1922, 1924) and Casella and Berger (Theorem 10.3.3 and the accompanying rule",
        "\\(\\nu = q - p\\), here with \\(q = k - 1\\) and \\(p = m\\)) reduce the reference distribution of \\(G^2\\) to",
        "\\(k - 1 - m\\) degrees of freedom; Pearson's \\(\\chi^2\\) inherits the same df through its asymptotic equivalence to \\(G^2\\)."
      ),
      shiny::p(
        class = "mb-0",
        shiny::strong("Try this: "),
        "open Example 14.5 (Rutherford and Geiger's \\(\\alpha\\)-particles) and toggle \\(m\\) between \\(1\\) (discounting",
        "\\(\\hat{\\lambda}\\)) and \\(0\\) (as printed on p. 404 of Morettin and Bussab). Next, switch to the fair-die",
        "simulation to watch type I errors occur in roughly \\(\\alpha\\) of repeated draws, then select the loaded die and",
        "raise \\(n\\) to watch power increase."
      )
    )
  )
}

cuidados_aderencia <- function() {
  tr(
    list(
      "Desconto de parâmetros estimados no R e nos livros" = paste(
        "stats::chisq.test() usa sempre k − 1 graus de liberdade; quando m parâmetros são ajustados na amostra agrupada,",
        "é preciso calcular gl = k − 1 − m manualmente (Fisher, 1922, 1924; Casella e Berger, Teo. 10.3.3). O desconto supõe",
        "que o parâmetro foi estimado por MV a partir das contagens agrupadas. No exemplo de Rutherford e Geiger, λ̂ vem dos",
        "dados brutos e, nesse caso, a distribuição da estatística fica entre χ²(k − 1 − m) e χ²(k − 1) (Chernoff e Lehmann,",
        "1954). Com gl = k − 1 − m o teste fica liberal, ainda que pouco: por simulação, o erro tipo I nominal de 5% vira",
        "cerca de 6%, de acordo com o efeito pequeno que os autores encontram no ajuste da Poisson. Em Morettin e Bussab,",
        "a seção 14.2 não apresenta esse desconto e mantém gl = 10 no Exemplo 14.5."
      ),
      "Frequências esperadas pequenas" = paste(
        "a aproximação assintótica pela distribuição qui-quadrado pede Eᵢ ≥ 5 nas categorias (Morettin e Bussab, seção 14.4,",
        "p. 410; Agresti e Finlay, seção 8.2, pp. 227–228, Tabela 8.5; os dois livros enunciam a regra para o teste de independência); abaixo disso, convém agrupar caudas adjacentes,",
        "como na classe '≥ 10' de Rutherford e Geiger."
      ),
      "Não rejeitar H₀ não prova o modelo" = paste(
        "um valor-p alto indica que os dados são compatíveis com p₀ no tamanho amostral disponível, mas amostras pequenas",
        "têm baixo poder contra desvios moderados (Agresti e Finlay, seção 6.4, pp. 159 e 161, e seção 6.6, p. 169)."
      )
    ),
    list(
      "Discounting estimated parameters in R and textbooks" = paste(
        "stats::chisq.test() always uses k − 1 degrees of freedom; when m parameters are fitted from the cell counts,",
        "df = k − 1 − m must be applied manually (Fisher, 1922, 1924; Casella and Berger, Thm. 10.3.3). The discount assumes",
        "the parameter was estimated by ML from the grouped counts. In Rutherford and Geiger's example, λ̂ comes from the raw",
        "data, and the statistic's distribution then lies between χ²(k − 1 − m) and χ²(k − 1) (Chernoff and Lehmann, 1954).",
        "With df = k − 1 − m the test becomes liberal, although only slightly: by simulation, the nominal 5% type I error",
        "becomes about 6%, in line with the small effect the authors find when fitting a Poisson. Morettin and Bussab's",
        "section 14.2 omits this discount and keeps df = 10 in Example 14.5."
      ),
      "Small expected counts" = paste(
        "the chi-squared large-sample approximation requires Eᵢ ≥ 5 across categories (Morettin and Bussab, section 14.4,",
        "p. 410; Agresti and Finlay, section 8.2, pp. 227–228, Table 8.5; both state the rule for the test of independence); below that threshold, adjacent tail cells",
        "should be pooled, as in Rutherford and Geiger's '≥ 10' cell."
      ),
      "Not rejecting H₀ does not prove the model" = paste(
        "a large p-value indicates compatibility with p₀ at the current sample size, whereas small samples have low power",
        "against moderate departures (Agresti and Finlay, section 6.4, pp. 159 and 161, and section 6.6, p. 169)."
      )
    )
  )
}

texto_contingencia <- function() {
  tr(
    shiny::withMathJax(
      shiny::p(
        "Em tabelas de dupla entrada \\(r \\times s\\), uma mesma conta algébrica atende a dois desenhos amostrais distintos.",
        "Na independência, sorteia-se uma única amostra de tamanho \\(n\\) e observam-se duas variáveis em cada unidade;",
        "na homogeneidade, fixam-se os tamanhos \\(n_{i\\cdot}\\) de \\(r\\) subpopulações para comparar suas distribuições",
        "condicionais \\(P(Y = j \\mid X = i)\\) (Morettin e Bussab, seções 14.3 e 14.4, pp. 406–410). Agresti e Finlay",
        "(seção 8.2, p. 229) chamam o mesmo teste de homogeneidade quando há uma variável resposta. Nos dois casos, \\(E_{ij} = n_{i\\cdot} n_{\\cdot j} / n\\) leva a",
        "\\(\\chi^2 = \\sum_{i,j} (O_{ij} - E_{ij})^2 / E_{ij}\\) e \\(G^2 = 2 \\sum_{i,j} O_{ij} \\ln(O_{ij} / E_{ij})\\)",
        "com \\(\\text{gl} = (r - 1)(s - 1)\\)."
      ),
      shiny::p(
        "Rejeitar \\(H_0\\) informa que existe evidência global de associação, mas não diz onde nem com que intensidade.",
        "Agresti e Finlay (seção 8.3, pp. 230–232) inspecionam cada célula pelo resíduo padronizado",
        "\\(z_{ij} = (O_{ij} - E_{ij}) / \\sqrt{E_{ij}(1 - p_{i\\cdot})(1 - p_{\\cdot j})}\\), que sob \\(H_0\\) segue",
        "aproximadamente \\(N(0, 1)\\): \\(|z_{ij}| > 2\\) sugere desvio local e \\(|z_{ij}| > 3\\) é evidência forte (p. 230).",
        "Como cada célula tem cerca de 5% de chance de passar de 2 sob \\(H_0\\), numa tabela grande alguns desses desvios",
        "aparecem por acaso. Já",
        "quando ambas as variáveis são ordinais (seções 8.5 e 8.6, pp. 239–245), o coeficiente \\(\\hat{\\gamma} = (C - D)/(C + D)\\)",
        "de Goodman e Kruskal, calculado sobre os pares concordantes \\(C\\) e discordantes \\(D\\), resume a associação num",
        "único teste \\(z = \\hat{\\gamma}/\\text{ep}\\) (erro padrão assintótico de Goodman e Kruskal, 1963), em geral mais poderoso diante de tendências monótonas (pp. 244–245)."
      ),
      shiny::p(
        class = "mb-0",
        shiny::strong("Experimente: "),
        "compare o Exemplo 8.7 (renda \\(\\times\\) felicidade), em que o \\(\\chi^2\\) nominal não rejeita \\(H_0\\)",
        "(\\(p = 0{,}431\\)) enquanto \\(\\hat{\\gamma} = +0{,}228\\) detecta a tendência ordinal (\\(p = 0{,}045\\)), com a",
        "Tabela 8.19, em que a inversão de direção zera \\(\\hat{\\gamma} = 0\\) apesar de \\(\\chi^2 = 100\\). Depois,",
        "na simulação \\(3 \\times 3\\), mantenha a intensidade fixa e dobre \\(n\\) para ver \\(\\chi^2\\) crescer sem que",
        "\\(C\\), \\(T\\) e \\(V\\) mudem de patamar."
      )
    ),
    shiny::withMathJax(
      shiny::p(
        "In \\(r \\times s\\) two-way tables, the same algebraic formula serves two distinct sampling designs. Under",
        "independence, a single sample of size \\(n\\) is drawn and cross-classified on two variables; under homogeneity,",
        "fixed sample sizes \\(n_{i\\cdot}\\) are drawn from \\(r\\) subpopulations to compare their conditional",
        "distributions \\(P(Y = j \\mid X = i)\\) (Morettin and Bussab, sections 14.3 and 14.4, pp. 406–410). Agresti and",
        "Finlay (section 8.2, p. 229) call it a test of homogeneity when a response variable is identified. Either way, \\(E_{ij} = n_{i\\cdot} n_{\\cdot j} / n\\) yields",
        "\\(\\chi^2 = \\sum_{i,j} (O_{ij} - E_{ij})^2 / E_{ij}\\) and \\(G^2 = 2 \\sum_{i,j} O_{ij} \\ln(O_{ij} / E_{ij})\\)",
        "with \\(\\text{df} = (r - 1)(s - 1)\\)."
      ),
      shiny::p(
        "Rejecting \\(H_0\\) signals global evidence of association, without showing where it occurs or how strong it is.",
        "Agresti and Finlay (section 8.3, pp. 230–232) inspect cell-by-cell departures via the standardized residual",
        "\\(z_{ij} = (O_{ij} - E_{ij}) / \\sqrt{E_{ij}(1 - p_{i\\cdot})(1 - p_{\\cdot j})}\\), approximately \\(N(0, 1)\\)",
        "under \\(H_0\\): \\(|z_{ij}| > 2\\) flags a local departure and \\(|z_{ij}| > 3\\) gives strong evidence (p. 230).",
        "Since each cell has about a 5% chance of exceeding 2 under \\(H_0\\), a large table will show some of these by",
        "chance. When both",
        "variables are ordinal (sections 8.5 and 8.6, pp. 239–245), Goodman and Kruskal's \\(\\hat{\\gamma} = (C - D)/(C + D)\\)",
        "computed from concordant (\\(C\\)) and discordant (\\(D\\)) pairs, summarizes the association in a single",
        "\\(z = \\hat{\\gamma}/\\text{se}\\) test (Goodman and Kruskal's 1963 asymptotic standard error), usually more powerful for monotone trends (pp. 244–245)."
      ),
      shiny::p(
        class = "mb-0",
        shiny::strong("Try this: "),
        "contrast Example 8.7 (income \\(\\times\\) happiness), where nominal \\(\\chi^2\\) misses the association",
        "(\\(p = 0.431\\)) while \\(\\hat{\\gamma} = +0.228\\) captures the monotone trend (\\(p = 0.045\\)), against Table",
        "8.19, where a direction reversal forces \\(\\hat{\\gamma} = 0\\) despite \\(\\chi^2 = 100\\). Next, in the",
        "\\(3 \\times 3\\) simulation, hold association strength fixed and double \\(n\\) to see \\(\\chi^2\\) scale up while",
        "\\(C\\), \\(T\\) and \\(V\\) stay stable."
      )
    )
  )
}

cuidados_contingencia <- function() {
  tr(
    list(
      "χ² mede evidência, não força da associação" = paste(
        "para percentuais celulares fixos, χ² é diretamente proporcional a n (Agresti e Finlay, seção 8.4, Tabela 8.12,",
        "pp. 234–235). Morettin e Bussab (seção 4.4, eqs. 4.5 e 4.6, p. 79) resumem a magnitude com C = √[χ²/(χ² + n)] e",
        "T = √[(χ²/n)/((r − 1)(s − 1))]; o V de Cramér (1946) usa min(r − 1, s − 1) no denominador para atingir 1 em",
        "qualquer tabela r × s. Agresti e Finlay (pp. 238–239) acham essas medidas nominais difíceis de interpretar e não as",
        "apresentam: preferem percentuais condicionais, resíduos zᵢⱼ, razões de chances em subtabelas 2 × 2 e os modelos do Cap. 15."
      ),
      "Invariância à ordem vs. variáveis ordinais" = paste(
        "permutar linhas ou colunas não altera χ² nem G² (Agresti e Finlay, p. 229). Se houver ordem natural e tendência",
        "monótona, testes ordinais como o de γ̂ costumam ter mais poder; ainda assim, γ = 0 não equivale a independência",
        "quando a dependência muda de sinal (Tabela 8.19, p. 245)."
      ),
      "Associação estatística não implica causalidade" = paste(
        "mesmo um valor-p minúsculo indica apenas que as distribuições condicionais diferem entre os grupos observados,",
        "ainda que não seja possível estabelecer uma relação causal sem desenho experimental ou identificação para variáveis de confusão."
      )
    ),
    list(
      "χ² measures evidence, not strength of association" = paste(
        "for fixed cell percentages, χ² grows proportionally to n (Agresti and Finlay, section 8.4, Table 8.12, pp. 234–235).",
        "Morettin and Bussab (section 4.4, eqs. 4.5 and 4.6, p. 79) use C = √[χ²/(χ² + n)] and T = √[(χ²/n)/((r − 1)(s − 1))];",
        "Cramér's V (1946) divides by min(r − 1, s − 1) so the upper bound is 1 in any r × s table. Agresti and Finlay",
        "(pp. 238–239) find these nominal measures hard to interpret and leave them out, preferring conditional percentages,",
        "zᵢⱼ residuals, odds ratios in 2 × 2 subtables and the models of Ch. 15."
      ),
      "Order invariance vs. ordinal variables" = paste(
        "permuting rows or columns leaves χ² and G² unchanged (Agresti and Finlay, p. 229). When categories are ordered and",
        "follow a monotone trend, ordinal tests such as γ̂ are typically more powerful; even so, γ = 0 does not imply",
        "independence under non-monotone dependence (Table 8.19, p. 245)."
      ),
      "Statistical association does not establish causation" = paste(
        "even a tiny p-value only shows that conditional distributions differ across observed groups, although a causal",
        "relationship cannot be established without randomization or an identification strategy for confounders."
      )
    )
  )
}

texto_ks_corr <- function() {
  tr(
    shiny::withMathJax(
      shiny::p(
        "Quando a variável é contínua, agrupar observações em faixas arbitrárias para aplicar o qui-quadrado desperdiça",
        "informação nas caudas. O teste de Kolmogorov-Smirnov (Morettin e Bussab, seção 14.6, pp. 414–417) evita classes",
        "ao comparar diretamente a função de distribuição empírica \\(F_e(x)\\) com uma contínua \\(F_0(x)\\) totalmente",
        "especificada. O livro usa \\(D = \\max_i |F_0(x_{(i)}) - i/n|\\) (eq. 14.10), que olha só o topo de cada salto; o",
        "supremo \\(D = \\sup_x |F_e(x) - F_0(x)| = \\max(D^+, D^-)\\), que olha também a base \\((i - 1)/n\\), é o que stats::ks.test() calcula e o app usa."
      ),
      shiny::p(
        "Na associação entre duas variáveis quantitativas \\((X, Y)\\), Morettin e Bussab (seção 14.5, pp. 411–414) distinguem",
        "dois problemas sob normalidade bivariada: (1) para testar \\(H_0: \\rho = 0\\), a estatística",
        "\\(T = r\\sqrt{n - 2}/\\sqrt{1 - r^2}\\) segue exatamente a distribuição \\(t(n - 2)\\) (eq. 14.9, equivalente ao",
        "teste \\(t\\) da inclinação de MQO em Agresti e Finlay, seção 9.5, p. 282); e (2) para testar \\(H_0: \\rho = \\rho_0\\)",
        "com \\(\\rho_0 \\neq 0\\) ou construir intervalos de confiança, aplica-se a transformação de Fisher",
        "\\(\\xi = \\frac{1}{2}\\ln\\frac{1 + r}{1 - r}\\), aproximadamente normal com média",
        "\\(\\frac{1}{2}\\ln\\frac{1 + \\rho}{1 - \\rho}\\) e variância \\(1/(n - 3)\\) (eqs. 14.7 e 14.8)."
      ),
      shiny::p(
        class = "mb-0",
        shiny::strong("Experimente: "),
        "no K-S, abra o Exemplo 14.6 para comparar o supremo bilateral nos dois lados do degrau (\\(D = 0{,}1163\\)) com a",
        "avaliação só em \\(i/n\\) da Tabela 14.13 (\\(0{,}1044\\)) e alterne para o gráfico Q-Q da Figura 14.4. Na",
        "correlação, selecione a parábola simétrica para ver \\(r \\approx 0\\) mesmo sob dependência determinística mais ruído."
      )
    ),
    shiny::withMathJax(
      shiny::p(
        "For continuous data, binning observations into arbitrary intervals for a chi-squared test discards tail information.",
        "The Kolmogorov-Smirnov test (Morettin and Bussab, section 14.6, pp. 414–417) avoids binning by comparing the",
        "empirical distribution function \\(F_e(x)\\) directly against a fully specified continuous \\(F_0(x)\\). The book uses",
        "\\(D = \\max_i |F_0(x_{(i)}) - i/n|\\) (eq. 14.10), which checks only the top of each jump; the supremum",
        "\\(D = \\sup_x |F_e(x) - F_0(x)| = \\max(D^+, D^-)\\), which also checks the bottom \\((i - 1)/n\\), is what stats::ks.test() computes and the app uses."
      ),
      shiny::p(
        "For two quantitative variables \\((X, Y)\\), Morettin and Bussab (section 14.5, pp. 411–414) separate two problems",
        "under bivariate normality: (1) to test \\(H_0: \\rho = 0\\), \\(T = r\\sqrt{n - 2}/\\sqrt{1 - r^2}\\) follows",
        "\\(t(n - 2)\\) exactly (eq. 14.9, identical to the OLS slope \\(t\\) test in Agresti and Finlay, section 9.5,",
        "p. 282); and (2) to test \\(H_0: \\rho = \\rho_0\\) with \\(\\rho_0 \\neq 0\\) or build confidence intervals,",
        "Fisher's transform \\(\\xi = \\frac{1}{2}\\ln\\frac{1 + r}{1 - r}\\) is approximately normal with mean",
        "\\(\\frac{1}{2}\\ln\\frac{1 + \\rho}{1 - \\rho}\\) and variance \\(1/(n - 3)\\) (eqs. 14.7 and 14.8)."
      ),
      shiny::p(
        class = "mb-0",
        shiny::strong("Try this: "),
        "in K-S, select Example 14.6 to contrast the true two-sided step supremum (\\(D = 0.1163\\)) against Table 14.13's",
        "top-of-step formula (\\(0.1044\\)) and switch to Figure 14.4's Q-Q view. In correlation, pick the symmetric",
        "parabola to watch \\(r \\approx 0\\) under a clear nonlinear relationship."
      )
    )
  )
}

cuidados_ks_corr <- function() {
  tr(
    list(
      "Dois lados do degrau no K-S" = paste(
        "como Fₑ(x) salta de (i − 1)/n para i/n em x₍ᵢ₎, o supremo vertical pode ocorrer imediatamente antes do salto;",
        "a eq. 14.10 de Morettin e Bussab (p. 415) avalia apenas |F₀(x₍ᵢ₎) − i/n|, o que pode subestimar D em relação a stats::ks.test()."
      ),
      "Parâmetros estimados invalidam a tabela padrão do K-S" = paste(
        "F₀ precisa estar fixada antes de olhar os dados. Se μ e σ forem estimados pela média e desvio padrão da própria",
        "amostra, D encolhe e o K-S padrão fica conservador; usam-se então os valores críticos de Lilliefors (1967), obtidos por simulação."
      ),
      "Correlação nula não implica independência" = paste(
        "o coeficiente r mede apenas alinhamento linear: sob normalidade bivariada, ρ = 0 equivale a independência, mas",
        "em relações curvilíneas simétricas a dependência pode ser forte com ρ = 0. No Ex. 4.5.9 de Casella e Berger,",
        "X ~ U(−1, 1) e Y = X² + Z, com Z ~ U(0; 0,1), dão ρ = 0; a simulação do app usa Y = X² − 1 + ε. Agresti e Finlay",
        "(seção 9.6, p. 283) fazem o mesmo alerta para a inclinação: numa relação em U, β = 0 não corresponde a independência."
      )
    ),
    list(
      "Both sides of each ECDF jump in K-S" = paste(
        "because Fₑ(x) jumps from (i − 1)/n to i/n at x₍ᵢ₎, the vertical supremum can occur right before the jump;",
        "Morettin and Bussab's eq. 14.10 (p. 415) checks only |F₀(x₍ᵢ₎) − i/n|, which can slightly underestimate D relative to stats::ks.test()."
      ),
      "Estimated parameters invalidate the standard K-S table" = paste(
        "F₀ must be specified in advance. Plugging the sample mean and standard deviation into F₀ pulls the curve toward",
        "Fₑ and makes the usual K-S p-value overly conservative; Lilliefors's (1967) simulated critical values are needed instead."
      ),
      "Zero correlation does not imply independence" = paste(
        "Pearson's r captures linear alignment only: under bivariate normality ρ = 0 is equivalent to independence, whereas",
        "symmetric curved relationships can be strongly dependent with ρ = 0. In Casella and Berger's Ex. 4.5.9,",
        "X ~ U(−1, 1) and Y = X² + Z, with Z ~ U(0, 0.1), give ρ = 0; the app's simulation uses Y = X² − 1 + ε. Agresti and",
        "Finlay (section 9.6, p. 283) make the same point for the slope: in a U-shaped relationship, β = 0 need not mean independence."
      )
    )
  )
}

texto_alem_qui2 <- function() {
  tr(
    shiny::withMathJax(
      shiny::p(
        "Quando alguma célula esperada \\(E_{ij}\\) fica abaixo de \\(5\\) numa tabela \\(2 \\times 2\\), a distribuição",
        "discreta das contagens pode afastar-se bastante da curva contínua \\(\\chi^2_1\\). Em duas binomiais independentes",
        "\\(S_1 \\sim \\text{Binomial}(n_1, p_1)\\) e \\(S_2 \\sim \\text{Binomial}(n_2, p_2)\\), Casella e Berger (seção",
        "8.3.4, eq. 8.3.10 e Exemplo 8.3.30; ver também o Exercício 8.48) condicionam na soma suficiente sob",
        "\\(H_0: p_1 = p_2\\), \\(S = S_1 + S_2 = s\\), eliminando o parâmetro incômodo comum \\(p\\): \\(S_1 \\mid S = s\\)",
        "segue exatamente a distribuição \\(\\text{Hipergeométrica}(n_1 + n_2,\\, n_1,\\, s)\\), base do teste exato de Fisher",
        "(Fisher, 1934, 1935). O livro usa só a cauda direita, isto é, o teste unilateral; Agresti e Finlay (seção 7.6,",
        "pp. 203–204) trazem também o bilateral."
      ),
      shiny::p(
        "Além da inferência exata, tabelas \\(2 \\times 2\\) permitem separar significância e magnitude pela diferença de",
        "proporções \\(\\hat{p}_1 - \\hat{p}_2\\) e pela razão de chances \\(\\hat{\\theta} = (ad)/(bc)\\) (Agresti e",
        "Finlay, seção 8.4, pp. 235–238; Casella e Berger definem a razão de chances populacional no Exemplo 5.5.19, ao motivar o método delta). Ao multiplicar todas as quatro células por uma",
        "mesma constante \\(k\\), \\(\\hat{p}_1 - \\hat{p}_2\\) e \\(\\hat{\\theta}\\) permanecem idênticos, enquanto",
        "\\(\\chi^2\\) e \\(G^2\\) são multiplicados por \\(k\\) e os valores-p assintóticos convergem para o valor exato."
      ),
      shiny::p(
        class = "mb-0",
        shiny::strong("Experimente: "),
        "parta do preset \\((2, 7; 6, 2)\\) para ver os três métodos divergirem na decisão a \\(5\\%\\) e clique em",
        "multiplicar as células por \\(3\\) para observar \\(\\hat{\\theta} = 0{,}095\\) ficar imóvel enquanto os",
        "valores-p convergem. Depois abra o Exemplo 7.9 (HIV) para inspecionar no gráfico hipergeométrico por que o",
        "valor-p bilateral (\\(0{,}0075\\)) não é o dobro do unilateral (\\(0{,}0068\\))."
      )
    ),
    shiny::withMathJax(
      shiny::p(
        "Whenever an expected cell count \\(E_{ij}\\) drops below \\(5\\) in a \\(2 \\times 2\\) table, the discrete",
        "sampling distribution of the counts can depart noticeably from the continuous \\(\\chi^2_1\\) curve. For two",
        "independent binomials \\(S_1 \\sim \\text{Binomial}(n_1, p_1)\\) and \\(S_2 \\sim \\text{Binomial}(n_2, p_2)\\),",
        "Casella and Berger (section 8.3.4, eq. 8.3.10 and Example 8.3.30; see also Exercise 8.48) condition on the null",
        "sufficient statistic \\(S = S_1 + S_2 = s\\) under \\(H_0: p_1 = p_2\\), eliminating the nuisance parameter",
        "\\(p\\): \\(S_1 \\mid S = s\\) follows \\(\\text{Hypergeometric}(n_1 + n_2,\\, n_1,\\, s)\\) exactly, the basis of",
        "Fisher's exact test (Fisher, 1934, 1935). The book uses only the right tail, that is, the one-sided test; Agresti",
        "and Finlay (section 7.6, pp. 203–204) also give the two-sided version."
      ),
      shiny::p(
        "Alongside exact testing, \\(2 \\times 2\\) tables separate statistical evidence from effect magnitude through the",
        "proportion difference \\(\\hat{p}_1 - \\hat{p}_2\\) and the odds ratio \\(\\hat{\\theta} = (ad)/(bc)\\) (Agresti",
        "and Finlay, section 8.4, pp. 235–238; Casella and Berger define the population odds ratio in Example 5.5.19, when motivating the delta method). Multiplying all four cells by the same",
        "factor \\(k\\) leaves \\(\\hat{p}_1 - \\hat{p}_2\\) and \\(\\hat{\\theta}\\) unchanged while scaling \\(\\chi^2\\)",
        "and \\(G^2\\) by \\(k\\) and bringing the asymptotic and exact p-values together."
      ),
      shiny::p(
        class = "mb-0",
        shiny::strong("Try this: "),
        "start from \\((2, 7; 6, 2)\\) to see the methods disagree at \\(5\\%\\), then click multiply cells by \\(3\\) to",
        "watch \\(\\hat{\\theta} = 0.095\\) stay invariant while the p-values converge. Next, load Example 7.9 (HIV) to",
        "see on the hypergeometric bar plot why the two-sided p-value (\\(0.0075\\)) is not twice the one-sided one (\\(0.0068\\))."
      )
    )
  )
}

cuidados_alem_qui2 <- function() {
  tr(
    list(
      "Correção de Yates é o padrão do R, mas quebra χ² = z²" = paste(
        "em tabelas 2 × 2, stats::chisq.test() aplica por padrão a correção de continuidade de Yates (1934), |Oᵢⱼ − Eᵢⱼ| − 0,5,",
        "que aproxima o valor-p do teste exato de Fisher e tende a ser conservadora. A identidade",
        "χ² = z² (Agresti e Finlay, seção 8.3, p. 231) vale apenas sem correção; Morettin e Bussab usam o mesmo Z na seção 13.5 (eq. 13.36), sem enunciar a identidade."
      ),
      "Fisher bilateral soma probabilidades ≤ P(observado)" = paste(
        "quando n₁ ≠ n₂ e s₁ ≠ s₂, a distribuição hipergeométrica sob H₀ é assimétrica; stats::fisher.test() soma todas as",
        "tabelas compatíveis com as margens cuja probabilidade não excede a da tabela observada. Agresti e Finlay (seção 7.6, p. 204) só observam que, por essa assimetria, o bilateral não é o dobro do unilateral."
      ),
      "Razão de chances não é razão de probabilidades" = paste(
        "a razão de chances θ̂ = (ad)/(bc) divide duas chances, [p̂₁/(1 − p̂₁)] / [p̂₂/(1 − p̂₂)], e não duas probabilidades",
        "(Agresti e Finlay, seção 8.4, p. 237); p̂₁/p̂₂ é o risco relativo (seção 7.1), e as duas medidas só ficam próximas quando o desfecho é raro nos dois grupos."
      )
    ),
    list(
      "Yates's correction is R's default, but breaks χ² = z²" = paste(
        "in 2 × 2 tables, stats::chisq.test() applies Yates's (1934) continuity correction, |Oᵢⱼ − Eᵢⱼ| − 0.5, by default,",
        "which approximates Fisher's exact p-value and tends to be conservative. The identity",
        "χ² = z² (Agresti and Finlay, section 8.3, p. 231) holds only without correction; Morettin and Bussab use the same Z in section 13.5 (eq. 13.36) without stating the identity."
      ),
      "Two-sided Fisher sums probabilities ≤ P(observed)" = paste(
        "whenever n₁ ≠ n₂ and s₁ ≠ s₂, the null hypergeometric distribution is asymmetric; stats::fisher.test() sums all",
        "margin-compatible tables whose probability is less than or equal to the observed table's. Agresti and Finlay (section 7.6, p. 204) only note that, given this asymmetry, the two-sided P is not double the one-sided one."
      ),
      "Odds ratio is not a ratio of probabilities" = paste(
        "the odds ratio θ̂ = (ad)/(bc) divides two odds, [p̂₁/(1 − p̂₁)] / [p̂₂/(1 − p̂₂)], not two probabilities",
        "(Agresti and Finlay, section 8.4, p. 237); p̂₁/p̂₂ is the relative risk (section 7.1), and the two are close only when the outcome is rare in both groups."
      )
    )
  )
}
