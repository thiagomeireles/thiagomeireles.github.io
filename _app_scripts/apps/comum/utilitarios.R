# =============================================================================
# Script:  utilitarios.R (modelo comum a todos os apps de tema)
# Autor:  Thiago Meireles
# Atualizado: 2026-12-03
#
# Entrada:
#   - idioma.txt (opcional): "pt" ou "en", gravado por
#     _app_scripts/hf-space/montar_apps.R
#   - outro_idioma.txt (opcional): caminho da versão no outro idioma (ex.:
#     en/sampling), gravado pelo mesmo script
#   - parâmetro ?tema=dark|light na URL (opcional, enviado pela tela cheia do
#     site); sem ele, o app segue o tema do sistema
# Saída:
#   - objetos em memória: idioma, tr(), cores_viridis(), cor_texto_sobre(),
#     nome_cor(), com_cores(), tema_zephyr(), estilo_app(),
#     botao_idioma(), script_tema_inicial(), script_contagem(), texto_execucao(), pagina_tema(), item_em_breve(),
#     referencia_livro(), referencia_artigo(), lista_referencias(),
#     modo_app(), paleta_modo(), tema_grafico(), fmt_num(), fmt_pct(),
#     sep_milhar(), tabela_html()
# =============================================================================

# Fica em _app_scripts/apps/comum/. Na montagem do Space, esta pasta é copiada
# para dentro de cada app; rodando localmente, o app.R a procura em ../comum.
# Por ser carregado antes dos módulos, define o idioma usado por todos eles.

# Idioma do app: idioma.txt (montagem) ou variável APP_IDIOMA (teste local)
idioma_app <- function() {
  if (file.exists("idioma.txt")) return(trimws(readLines("idioma.txt", warn = FALSE))[1])
  Sys.getenv("APP_IDIOMA", "pt")
}

idioma <- idioma_app()

# Texto no idioma do app. Os dois textos ficam lado a lado no código, para a
# tradução nunca se perder do original. Funciona com vetores e listas.
tr <- function(pt, en) {
  if (identical(idioma, "en")) en else pt
}

url_temas <- tr("https://thiagomeireles.com.br/aplicativos/", "https://thiagomeireles.com.br/en/apps/")

# Endereço da tela cheia deste app no outro idioma (apps/<caminho>/ no site, o
# mesmo caminho do app no Space). O caminho vem de outro_idioma.txt, gravado na
# montagem; rodando localmente, sem o arquivo, o botão leva à lista de temas do
# outro idioma. A troca recarrega a página e o app volta aos valores iniciais.
url_outro_idioma <- function() {
  if (file.exists("outro_idioma.txt")) {
    caminho <- trimws(readLines("outro_idioma.txt", warn = FALSE))[1]
    return(paste0("https://thiagomeireles.com.br/apps/", caminho, "/"))
  }
  tr("https://thiagomeireles.com.br/en/apps/", "https://thiagomeireles.com.br/aplicativos/")
}

# Botão do topo que troca o idioma. target = "_top": o app roda num iframe da
# página de tela cheia, e o link precisa trocar a página inteira, não o iframe.
botao_idioma <- function() {
  shiny::tags$a(
    class    = "nav-link",
    href     = url_outro_idioma(),
    target   = "_top",
    hreflang = tr("en", "pt-BR"),
    lang     = tr("en", "pt-BR"),
    title    = tr("Open this app in English", "Abrir este app em português"),
    tr("English", "Português")
  )
}

# Definição única do tema. O Dockerfile compila este mesmo preset no build,
# e os apps reaproveitam o cache do sass.
tema_zephyr <- function() {
  bslib::bs_theme(preset = "zephyr")
}

# Ajustes que o tema não cobre: cores do slider, itens desabilitados do menu e
# tabelas. No modo escuro, o azul #3459e6 tem contraste 2,7 com o fundo: onde ele
# aparece como texto ou traço fino (barra do slider, botão de contorno, borda da
# caixa marcada), entra o tom claro do próprio tema (#859bf0, contraste 5,8). Onde
# é preenchimento com texto branco (botões, selos), fica o azul original (5,7).
estilo_app <- function() {
  shiny::tags$style(shiny::HTML("
    .irs.irs--shiny .irs-bar { background: #3459e6; border-top-color: #3459e6; border-bottom-color: #3459e6; }
    .irs.irs--shiny .irs-single, .irs.irs--shiny .irs-from, .irs.irs--shiny .irs-to { background-color: #3459e6; }
    [data-bs-theme='dark'] .irs.irs--shiny .irs-bar { background: var(--bs-primary-text-emphasis); border-top-color: var(--bs-primary-text-emphasis); border-bottom-color: var(--bs-primary-text-emphasis); }
    [data-bs-theme='dark'] .btn-outline-primary { --bs-btn-color: var(--bs-primary-text-emphasis); --bs-btn-border-color: var(--bs-primary-text-emphasis); --bs-btn-disabled-color: var(--bs-primary-text-emphasis); --bs-btn-disabled-border-color: var(--bs-primary-text-emphasis); }
    [data-bs-theme='dark'] .btn-outline-danger { --bs-btn-color: var(--bs-danger-text-emphasis); --bs-btn-border-color: var(--bs-danger-text-emphasis); }
    [data-bs-theme='dark'] .form-check-input:checked { border-color: var(--bs-primary-text-emphasis); }
    [data-bs-theme='dark'] .text-danger { color: var(--bs-danger-text-emphasis) !important; }
    .navbar .dropdown-item.disabled { color: var(--bs-secondary-color); }
    .navbar-brand { white-space: normal; line-height: 1.15; max-width: 13.5rem; font-size: 1.05rem; }
    @media (min-width: 992px) {
      .navbar-nav { flex-wrap: nowrap; align-items: center; }
      .navbar-nav .nav-link { white-space: nowrap; padding-left: 0.55rem; padding-right: 0.55rem; font-size: 0.92rem; }
    }
    .tabela-app { margin-bottom: 0; }
    .tabela-app td.num, .tabela-app th.num { text-align: right; font-variant-numeric: tabular-nums; }
    .tabela-app td.leitura { color: var(--bs-secondary-color); font-size: 0.92em; }
    .referencias-apa { list-style: none; padding-left: 0; }
    .referencias-apa li { padding-left: 2em; text-indent: -2em; margin-bottom: 0.4em; }
  "))
}

# Tema claro/escuro decidido antes da página aparecer, para não piscar branco.
# Vale o ?tema= da URL (escolha feita no site); sem ele, o tema do sistema. O
# botão do topo (input_dark_mode) segue o sistema sozinho, inclusive quando o
# sistema muda com o app aberto, mas só depois que o JavaScript do bslib carrega.
# No <head> só se grava "dark": o botão do bslib 0.12 não se inicializa quando
# encontra data-bs-theme="light" já no <html>. O claro entra no DOMContentLoaded,
# depois que o botão conectou, e ele acompanha a troca pelo próprio observador.
script_tema_inicial <- function() {
  shiny::tags$head(shiny::tags$script(shiny::HTML("
    (function () {
      var pedido = new URLSearchParams(window.location.search).get('tema');
      var sistema = window.matchMedia('(prefers-color-scheme: dark)').matches ? 'dark' : 'light';
      var tema = pedido === 'dark' || pedido === 'light' ? pedido : sistema;
      if (tema === 'dark') document.documentElement.setAttribute('data-bs-theme', 'dark');
      document.addEventListener('DOMContentLoaded', function () {
        document.documentElement.setAttribute('data-bs-theme', tema);
      });
    })();
  ")))
}

# Contagem anônima de abas abertas (GoatCounter, sem cookies). A abertura do app
# não é contada aqui (no_onload), porque a página de tela cheia do site já conta.
# Cada troca de aba vira o evento app/<caminho do app no Space>/<value da aba>,
# ex.: app/amostragem/sobre ou app/en/sampling/sobre. Em localhost nada é contado.
script_contagem <- function(codigo = "thiagomeireles") {
  shiny::tags$head(
    shiny::tags$script(shiny::HTML("window.goatcounter = { no_onload: true };")),
    shiny::tags$script(
      `data-goatcounter` = sprintf("https://%s.goatcounter.com/count", codigo),
      async = NA,
      src = "//gc.zgo.at/count.js"
    ),
    shiny::tags$script(shiny::HTML("
      document.addEventListener('shown.bs.tab', function (e) {
        var aba = e.target && e.target.getAttribute('data-value');
        if (!aba || !window.goatcounter || !window.goatcounter.count) return;
        var app = window.location.pathname.replace(/^\\/+|\\/+$/g, '') || 'app';
        window.goatcounter.count({ path: 'app/' + app + '/' + aba, title: e.target.textContent.trim(), event: true });
      });
    "))
  )
}

# Como o app roda (aba Sobre)
texto_execucao <- function() {
  tr(
    paste(
      "O aplicativo roda em R no servidor (Shiny Server, hospedado no Hugging Face). Os dados são",
      "simulados. Para saber quais tópicos são mais usados, o app conta quais abas são abertas, de forma",
      "anônima e sem cookies (GoatCounter); nada do que você escolhe nos controles é registrado e nenhum",
      "dado pessoal é coletado. Se o servidor estiver parado, a primeira abertura pode levar até um minuto."
    ),
    paste(
      "The app runs in R on a server (Shiny Server, hosted on Hugging Face). The data are simulated.",
      "To see which topics are used most, the app counts which tabs are opened, anonymously and without",
      "cookies (GoatCounter); nothing you choose in the controls is recorded, and no personal data are",
      "collected. If the server is asleep, the first load can take up to a minute."
    )
  )
}

# Referência de livro no padrão APA (7ª ed.): Autor, A. A., & Autor, B. B. (ano).
# Título em itálico (n.ª ed.). Editora. `edicao` é o número da edição; o
# ordinal sai no idioma do app (6ª ed. em pt, 6th ed. em en).
referencia_livro <- function(autores, ano, titulo, editora = NULL, edicao = NULL, url = NULL) {
  ordinal <- function(n) {
    if (identical(idioma, "en")) {
      sufixo <- if (n %% 100 %in% 11:13) "th" else c("th", "st", "nd", "rd", rep("th", 6))[n %% 10 + 1]
      paste0(n, sufixo, " ed.")
    } else {
      paste0(n, "ª ed.")
    }
  }
  # Uma string só: tags separadas ganhariam espaços antes do ponto
  esc <- htmltools::htmlEscape
  shiny::tags$li(shiny::HTML(paste0(
    esc(autores), " (", ano, "). <em>", esc(titulo), "</em>",
    if (!is.null(edicao)) paste0(" (", ordinal(edicao), ")"),
    ".",
    if (!is.null(editora)) paste0(" ", esc(editora), "."),
    # APA 7: livro on-line termina na URL, sem ponto final
    if (!is.null(url)) paste0(" ", esc(url))
  )))
}

# Artigo no padrão APA (7ª ed.): Autor, A. A. (ano). Título. *Periódico,
# volume*(número), páginas. https://doi.org/...
referencia_artigo <- function(autores, ano, titulo, periodico, volume, paginas, numero = NULL, doi = NULL) {
  esc <- htmltools::htmlEscape
  shiny::tags$li(shiny::HTML(paste0(
    esc(autores), " (", ano, "). ", esc(titulo), ". <em>", esc(periodico), ", ", volume, "</em>",
    if (!is.null(numero)) paste0("(", numero, ")"),
    ", ", paginas, ".",
    if (!is.null(doi)) paste0(" https://doi.org/", esc(doi))
  )))
}

# Lista de referências com recuo francês, como pede a APA. A lista é a mesma
# nos dois idiomas: só os rótulos (ed., n.d.) acompanham o idioma do app.
lista_referencias <- function(referencias) {
  shiny::tagList(
    shiny::h6(class = "mt-3", tr("Referências", "References")),
    shiny::tags$ul(class = "referencias-apa", referencias)
  )
}

pagina_sobre <- function(titulo, descricao, versao, referencias = NULL) {
  bslib::card(
    bslib::card_header(paste(tr("Sobre:", "About:"), titulo)),
    bslib::card_body(
      shiny::p(descricao),
      if (length(referencias) > 0) lista_referencias(referencias),
      shiny::p(texto_execucao()),
      shiny::p(sprintf(tr("Autor: Thiago Meireles | Versão %s", "Author: Thiago Meireles | Version %s"), versao)),
      shiny::p(
        shiny::a(tr("Ver todos os temas", "See all topics"), href = url_temas, target = "_top"),
        " | ",
        shiny::a("thiagomeireles.com.br", href = tr("https://thiagomeireles.com.br", "https://thiagomeireles.com.br/en/"), target = "_blank")
      )
    )
  )
}

# Tópico planejado: aparece no menu, desabilitado, até o módulo existir
item_em_breve <- function(rotulo) {
  bslib::nav_item(
    shiny::tags$span(
      class = "dropdown-item disabled",
      rotulo, shiny::tags$small(class = "text-muted ms-1", tr("(em breve)", "(coming soon)"))
    )
  )
}

# Página padrão de um tema: os tópicos (nav_panel/nav_menu) vão em `...`.
# Para trocar de aba pelo server: bslib::nav_select("abas", "<value do nav_panel>").
# fillable = FALSE: as abas têm várias linhas de cards e rolam como página comum.
# Todo app abre na aba "Sobre" (value = "sobre"), padrão de todos os temas.
# `referencias`: lista de referencia_livro() com os livros usados no app (APA).
pagina_tema <- function(titulo, ..., descricao, versao = tr("0.2 (novembro de 2026)", "0.2 (November 2026)"), referencias = NULL) {
  bslib::page_navbar(
    id           = "abas",
    selected     = "sobre",
    fillable     = FALSE,
    lang         = tr("pt-BR", "en"),
    title        = titulo,
    window_title = paste(titulo, tr("| Estatística na prática", "| Statistics in practice")),
    theme        = tema_zephyr(),
    header       = shiny::tagList(script_tema_inicial(), script_contagem(), estilo_app()),
    ...,
    bslib::nav_spacer(),
    bslib::nav_panel(tr("Sobre", "About"), value = "sobre", pagina_sobre(titulo, descricao, versao, referencias)),
    bslib::nav_item(shiny::tags$a(class = "nav-link", href = url_temas, target = "_top", tr("Outros temas", "Other topics"))),
    bslib::nav_item(botao_idioma()),
    bslib::nav_item(bslib::input_dark_mode(id = "modo"))
  )
}

# Títulos de cards repetidos em todos os módulos
rotulo_entenda <- function() tr("Entenda", "Key ideas")

# Chamar no início do server. O tema do ggplot2 é definido aqui, e não no topo
# do app.R, para o ggplot2 carregar depois que a interface já apareceu na tela.
# Devolve o modo claro/escuro escolhido no botão do topo, como reativo.
modo_app <- function(input) {
  ggplot2::theme_set(tema_grafico())
  shiny::reactive(if (identical(input$modo, "dark")) "dark" else "light")
}

# Cores dos gráficos conforme o modo (claro ou escuro) escolhido no app.
# destaque (dados, barras, pontos) e referencia (valor teórico, linha de comparação) vêm da
# viridis, segura para daltonismo. Nenhum par viridis serve aos dois fundos (o roxo some no
# escuro e o amarelo no claro), então as cores mudam com o modo: no claro, roxo e verde-azulado
# (contraste 10,9 e 3,3 com o branco); no escuro, verde e amarelo (7,6 e 12,2 com #212529).
# Como a cor muda, os textos descrevem o elemento (pontos, tracejado, faixa), não o nome da cor.
paleta_modo <- function(modo = "light") {
  if (identical(modo, "dark")) {
    list(
      fundo = "#212529", texto = "#dee2e6", secundario = "#adb5bd",
      grade = "#343a40", linha = "#f8f9fa", trajetorias = c(0.45, 1),
      neutro = "#6c757d", destaque = "#3ECC9B", referencia = "#FDE725",
      apoio = "#25848E"
    )
  } else {
    list(
      fundo = "#ffffff", texto = "#495057", secundario = "#6c757d",
      grade = "#e9ecef", linha = "#212529", trajetorias = c(0.1, 0.75),
      neutro = "#ced4da", destaque = "#472D7B", referencia = "#1F9E89",
      apoio = "#2F6C8E"
    )
  }
}
# apoio: terceira cor (linhas auxiliares). Rótulos sobre preenchimentos: cor_texto_sobre().

# Escala viridis discreta para gráficos com várias categorias, sem os trechos que somem
# no fundo: no claro, de 0 a 0,6 da escala (contraste mínimo 3,0 com o branco); no escuro,
# de 0,4 a 1 (mínimo 3,1 com #212529). viridisLite já vem como dependência de scales/ggplot2.
cores_viridis <- function(n, modo = "light") {
  faixa <- if (identical(modo, "dark")) c(0.4, 1) else c(0, 0.6)
  substr(viridisLite::viridis(n, begin = faixa[1], end = faixa[2]), 1, 7)
}

# Nome da cor de um papel (destaque, referencia, apoio) no modo atual, para legendas dos
# gráficos: "Linha %s" vira "Linha verde-azulada" no claro e "Linha amarela" no escuro.
# genero "m"/"f" e plural só afetam o português; maiuscula = TRUE para início de frase.
nome_cor <- function(papel, modo = "light", genero = "m", plural = FALSE, maiuscula = FALSE) {
  escuro <- identical(modo, "dark")
  pt <- switch(papel,
    destaque   = if (escuro) c("verde", "verde", "verdes", "verdes") else c("roxo", "roxa", "roxos", "roxas"),
    referencia = if (escuro) c("amarelo", "amarela", "amarelos", "amarelas") else c("verde-azulado", "verde-azulada", "verde-azulados", "verde-azuladas"),
    apoio      = if (escuro) rep("azul-petróleo", 4) else c("azul", "azul", "azuis", "azuis"),
    linha      = if (escuro) c("branco", "branca", "brancos", "brancas") else c("preto", "preta", "pretos", "pretas")
  )
  en <- switch(papel,
    destaque   = if (escuro) "green" else "purple",
    referencia = if (escuro) "yellow" else "teal",
    apoio      = if (escuro) "dark teal" else "blue",
    linha      = if (escuro) "white" else "black"
  )
  nome <- tr(pt[(if (identical(genero, "f")) 2 else 1) + if (plural) 2 else 0], en)
  if (maiuscula) paste0(toupper(substr(nome, 1, 1)), substr(nome, 2, nchar(nome))) else nome
}

# Troca marcadores de cor no texto pelo nome da cor no modo atual. Marcador:
# {papel[_f][_pl]}, com inicial maiúscula para começar a frase. Ex.:
# com_cores(tr("Linha {referencia_f}: μ", "{Referencia} line: μ"), modo())
com_cores <- function(texto, modo = "light") {
  padrao <- "\\{(destaque|referencia|apoio|linha|Destaque|Referencia|Apoio|Linha)(_f)?(_pl)?\\}"
  purrr::map_chr(texto, \(t) {
    achados <- regmatches(t, gregexpr(padrao, t))[[1]]
    nomes <- purrr::map_chr(achados, \(m) {
      partes <- regmatches(m, regexec(padrao, m))[[1]]
      nome_cor(
        tolower(partes[2]), modo,
        genero = if (nzchar(partes[3])) "f" else "m",
        plural = nzchar(partes[4]),
        maiuscula = partes[2] != tolower(partes[2])
      )
    })
    regmatches(t, gregexpr(padrao, t)) <- list(nomes)
    t
  })
}

# Rótulo sobre uma cor de preenchimento: branco ou quase preto, o que tiver mais contraste (WCAG)
cor_texto_sobre <- function(cores) {
  canais <- grDevices::col2rgb(cores) / 255
  canais <- ifelse(canais <= 0.03928, canais / 12.92, ((canais + 0.055) / 1.055)^2.4)
  lum <- colSums(canais * c(0.2126, 0.7152, 0.0722))
  ifelse((lum + 0.05)^2 < 1.05 * 0.0661, "#ffffff", "#212529")
}

# Título à esquerda, caption à direita (padrão do projeto)
tema_grafico <- function(modo = "light") {
  p <- paleta_modo(modo)

  ggplot2::theme_minimal(base_size = 14) +
    ggplot2::theme(
      text                  = ggplot2::element_text(colour = p$texto),
      plot.background       = ggplot2::element_rect(fill = p$fundo, colour = NA),
      panel.background      = ggplot2::element_rect(fill = p$fundo, colour = NA),
      panel.grid.major      = ggplot2::element_line(colour = p$grade),
      panel.grid.minor      = ggplot2::element_blank(),
      plot.title.position   = "plot",
      plot.caption.position = "plot",
      plot.title    = ggplot2::element_text(size = 20, face = "bold", hjust = 0),
      plot.subtitle = ggplot2::element_text(size = 14, hjust = 0, colour = p$secundario),
      plot.caption  = ggplot2::element_text(size = 11, hjust = 1, colour = p$secundario),
      axis.title    = ggplot2::element_text(size = 14),
      axis.text     = ggplot2::element_text(size = 12, colour = p$secundario),
      legend.position = "none"
    )
}

# Números no padrão do idioma: 1.234,5 (pt) ou 1,234.5 (en)
fmt_num <- function(x, digitos = 4) {
  formatC(x, format = "f", digits = digitos, decimal.mark = tr(",", "."), big.mark = tr(".", ","))
}

# Separador de milhar dos sliders e rótulos de eixo
sep_milhar <- function() tr(".", ",")

rotulos_eixo <- function() {
  scales::label_number(big.mark = tr(".", ","), decimal.mark = tr(",", "."))
}

fmt_pct <- function(x, digitos = 1) {
  paste0(fmt_num(100 * x, digitos), "%")
}

# Tabela HTML com as classes do Bootstrap (acompanha o modo claro/escuro).
# `classes` diz a classe CSS de cada coluna ("num", "leitura" ou "").
tabela_html <- function(dados, classes = rep("", ncol(dados))) {
  celulas <- function(valores, tag) {
    purrr::map2(valores, classes, \(v, cl) tag(class = cl, v))
  }
  linhas <- purrr::map(seq_len(nrow(dados)), \(i) {
    shiny::tags$tr(celulas(as.character(unlist(dados[i, ])), shiny::tags$td))
  })
  shiny::div(
    class = "table-responsive",
    shiny::tags$table(
      class = "table table-sm table-hover tabela-app",
      shiny::tags$thead(shiny::tags$tr(celulas(names(dados), shiny::tags$th))),
      shiny::tags$tbody(linhas)
    )
  )
}
