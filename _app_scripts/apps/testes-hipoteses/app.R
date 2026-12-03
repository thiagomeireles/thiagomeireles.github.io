# =============================================================================
# Script:  app.R (tópico Testes de hipóteses)
# Autor:  Thiago Meireles
# Atualizado: 2026-12-03
#
# Entrada:
#   - _app_scripts/apps/comum/utilitarios.R
#   - _app_scripts/apps/testes-hipoteses/modulos/dados.R
#   - _app_scripts/apps/testes-hipoteses/modulos/mod_*.R
# Saída:
#   - aplicativo Shiny (publicado no Space do Hugging Face em /testes-hipoteses/
#     e, em inglês, em /en/hypothesis-testing/)
# =============================================================================

# Este arquivo roda no Shiny Server, montado por _app_scripts/hf-space/montar_apps.R. Não
# limpa a sessão nem usa here/pacman: os caminhos são relativos à pasta do app.
options(scipen = 999)

pasta_comum <- if (dir.exists("comum")) "comum" else file.path("..", "comum")

modulos <- sort(list.files("modulos", pattern = "\\.R$", full.names = TRUE))
modulos <- c(modulos[basename(modulos) == "dados.R"], modulos[basename(modulos) != "dados.R"])

c(list.files(pasta_comum, pattern = "\\.R$", full.names = TRUE), modulos) |>
  purrr::walk(source)

ui <- pagina_tema(
  titulo = tr("Testes de hipóteses", "Hypothesis testing"),
  versao = tr("0.3 (dezembro de 2026)", "0.3 (December 2026)"),
  descricao = tr(
    paste(
      "Como construir, avaliar e interpretar testes de significância para uma população: os cinco passos com região",
      "crítica, valor-p e dualidade com intervalos de confiança (média com Z e t, proporção com aproximação normal e",
      "teste binomial exato, e variância normal com qui-quadrado); o compromisso entre erro tipo I (α), erro tipo II",
      "(β) e poder (1 − β); e a função poder por tamanho amostral, planejamento de n e otimalidade de Neyman-Pearson e",
      "Karlin-Rubin. O menu \"Para ir além\" simula a inflação do erro familiar em múltiplos testes, contrastando",
      "Bonferroni (FWER) e Benjamini-Hochberg (FDR), além da proporção de falsas descobertas. O conteúdo segue Morettin",
      "e Bussab (Estatística Básica, cap. 12) e Agresti e Finlay (Statistical Methods for the Social Sciences, cap. 6),",
      "com Casella e Berger (Statistical Inference, caps. 1, 2, 8, 9 e 10), Wooldridge (Introductory Econometrics, cap. 4 e",
      "apêndice C.6), Berger e Sellke (1987) e Benjamini e Hochberg (1995) no aprofundamento."
    ),
    paste(
      "How to build, evaluate and interpret significance tests for a single population: the five-step procedure with",
      "critical region, p-value and confidence-interval duality (mean under Z and Student's t, proportion under normal",
      "approximation and exact binomial test, and normal variance under chi-squared); the trade-off between type I error",
      "(α), type II error (β) and power (1 − β); and the power function across sample sizes, sample-size planning and",
      "Neyman-Pearson and Karlin-Rubin optimality. The \"Going further\" menu simulates family-wise error inflation",
      "under multiple testing, contrasting Bonferroni (FWER) and Benjamini-Hochberg (FDR), alongside the false discovery",
      "proportion. Content follows Morettin and Bussab (Estatística Básica, ch. 12) and Agresti and Finlay (Statistical",
      "Methods for the Social Sciences, ch. 6), with Casella and Berger (Statistical Inference, chs. 1, 2, 8, 9 and 10),",
      "Wooldridge (Introductory Econometrics, ch. 4 and appendix C.6), Berger and Sellke (1987) and Benjamini and",
      "Hochberg (1995) in the advanced material."
    )
  ),
  referencias = list(
    referencia_livro("Agresti, A., & Finlay, B.", 2009, "Statistical methods for the social sciences", "Pearson Prentice Hall", edicao = 4),
    referencia_artigo(
      "Benjamini, Y., & Hochberg, Y.", 1995,
      "Controlling the false discovery rate: A practical and powerful approach to multiple testing",
      "Journal of the Royal Statistical Society: Series B (Methodological)", 57, "289–300", numero = 1,
      doi = "10.1111/j.2517-6161.1995.tb02031.x"
    ),
    referencia_artigo(
      "Berger, J. O., & Sellke, T.", 1987,
      "Testing a point null hypothesis: The irreconcilability of P values and evidence",
      "Journal of the American Statistical Association", 82, "112–122", numero = 397,
      doi = "10.1080/01621459.1987.10478397"
    ),
    referencia_livro("Casella, G., & Berger, R. L.", 2002, "Statistical inference", "Duxbury", edicao = 2),
    referencia_livro("Morettin, P. A., & Bussab, W. O.", 2010, "Estatística básica", "Saraiva", edicao = 6),
    referencia_livro("Wooldridge, J. M.", 2013, "Introductory econometrics: A modern approach", "Cengage Learning", edicao = 5)
  ),
  bslib::nav_panel(
    tr("Região crítica e valor-p", "Critical region and p-value"),
    value = "passos",
    shiny::tags$style(".tabela-app th { text-transform: none; }"),
    mod_passos_valor_p_ui("passos")
  ),
  bslib::nav_panel(tr("Erros α, β e Poder", "Errors α, β and Power"), value = "erros_poder", mod_erros_poder_ui("erros_poder")),
  bslib::nav_panel(tr("Função poder", "Power function"), value = "curva_poder", mod_curva_poder_ui("curva_poder")),
  bslib::nav_menu(
    tr("Para ir além", "Going further"),
    bslib::nav_panel(
      tr("Múltiplos testes e Bonferroni", "Multiple testing and Bonferroni"),
      value = "alem_testes",
      mod_alem_testes_ui("alem_testes")
    )
  )
)

server <- function(input, output, session) {
  modo <- modo_app(input)
  mod_passos_valor_p_server("passos", modo)
  mod_erros_poder_server("erros_poder", modo)
  mod_curva_poder_server("curva_poder", modo)
  mod_alem_testes_server("alem_testes", modo)
}

shiny::shinyApp(ui, server)
