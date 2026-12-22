# =====================================================================
# PARTE 3 de 3 – PDF DA ANÁLISE COMPLETA
# Notificações de violência sexual (0 a 19 anos), São José dos Pinhais
# (PR), 2017–2025 – SINAN
#
# Entrada: resultados_analise.rds (parte 1) e pasta
#          "graficos" (parte 2), ambos em pasta_saidas
# Saída:   analise_SINAN_SJP_completa.pdf, também em pasta_saidas
#          metodologia + referências + Tabela 1 + gráficos, cada um
#          seguido da sua descrição
#
# Não precisa de Word nem de LaTeX: as páginas são desenhadas pelo R.
# =====================================================================

# install.packages(c("png", "qpdf"))
library(grid)     # já vem com o R
library(png)
library(qpdf)

# ---- 0. Configuração ------------------------------------------------
# pasta com os resultados das partes 1 e 2 e onde o PDF é salvo (a mesma de pasta_saidas na parte 1)
pasta_saidas  <- "C:/Users/vinic/OneDrive/Desktop/Sinan g/saídas"
pasta_saida  <- "C:/Users/vinic/OneDrive/Desktop/Sinan g"
arquivo_rds   <- file.path(pasta_saidas, "resultados_analise.rds")
arquivo_saida <- file.path(pasta_saida, "analise_SINAN_SJP_completa.pdf")
# gráficos que entram no PDF, um por página, nesta ordem
figuras <- file.path(pasta_saidas, "graficos", c("grafico_notificacoes_por_ano.png",
                                   "1_sexo_da_vitima.png",
                                   "grafico_estupro_assedio.png"))
fonte_txt <- "Times New Roman"

if (!file.exists(arquivo_rds))
  stop("Não encontrei ", arquivo_rds, ". Rode primeiro a parte 1.")
if (any(!file.exists(figuras)))
  stop("Faltam gráficos (rode a parte 2): ", paste(figuras[!file.exists(figuras)], collapse = ", "))
res <- readRDS(arquivo_rds)

# ---- 1. Textos ------------------------------------------------------
# Marcação: **negrito**, _itálico_
milhar <- function(x) format(x, big.mark = ".", decimal.mark = ",", scientific = FALSE)
B      <- milhar(res$B_mc)
versao <- function(pacote) as.character(packageVersion(pacote))

metodologia <- c(
  paste0("A análise foi conduzida no ambiente de programação estatística R (versão ", getRversion(),
    "), com os pacotes _readxl_, para leitura dos dados, e _openxlsx_, para organização dos resultados. ",
    "Cada variável da ficha de notificação foi estruturada em uma tabela de contingência, com as ",
    "categorias nas linhas e os anos de notificação nas colunas. As variáveis de resposta múltipla, ",
    "como tipo de violência, meio de agressão e vínculo com o autor, foram analisadas separadamente ",
    "como variáveis dicotômicas (Sim/Não), pois uma mesma notificação pode apresentar mais de uma ",
    "resposta."),
  paste0("Quanto ao tratamento dos dados, a categoria “Ignorado/em branco” foi considerada informação ",
    "ausente e excluída antes dos testes, e o número de registros excluídos foi informado para cada ",
    "variável. Na variável escolaridade, a categoria “Não se aplica” foi mantida, por corresponder às ",
    "vítimas fora da idade escolar. Linhas (categorias) e colunas (anos) com total igual a zero foram ",
    "removidas. Variáveis sem variação, isto é, com todos os casos concentrados em uma única ",
    "categoria, não foram submetidas a teste. A variável violência repetida não foi testada no ",
    "recorte Reincidência, por constituir o filtro desse recorte."),
  paste0("Para a caracterização descritiva, considerando que o total de notificações varia de um ano ",
    "para o outro, foram calculadas as frequências absolutas e as proporções por coluna (percentual ",
    "de cada categoria dentro de cada ano)."),
  paste0("Para avaliar se a distribuição das categorias de cada variável mudou ao longo dos anos, foi ",
    "aplicado o teste do Qui-Quadrado de homogeneidade (função _chisq.test_, sem correção de ",
    "continuidade). A adequação da aproximação assintótica foi verificada pela regra de Cochran ",
    "(1954): nenhuma frequência esperada menor que 1 e no máximo 20% das frequências esperadas ",
    "menores que 5. Quando a regra foi atendida, adotou-se o p-valor do teste assintótico. Quando não ",
    "foi atendida, devido a frequências esperadas baixas, o p-valor foi obtido pelo teste do ",
    "Qui-Quadrado com simulação de Monte Carlo (Hope, 1968), com ", B, " tabelas geradas ",
    "aleatoriamente com os mesmos totais marginais da tabela observada (argumento ",
    "_simulate.p.value_ = TRUE, B = ", B, "; semente ", res$semente, ")."),
  paste0("Os testes foram realizados de forma independente nos dois recortes, Perfil e Reincidência, e ",
    "as variáveis foram classificadas conforme apresentaram mudança significativa em ambos, em apenas ",
    "um ou em nenhum dos recortes. Os resultados foram organizados em tabelas com a estatística χ², ",
    "os graus de liberdade, o p-valor, a verificação da regra de Cochran e o tipo de teste adotado. ",
    "Nos casos em que o teste indicou significância estatística, a direção e os anos das principais ",
    "mudanças foram identificados por meio da exploração visual de gráficos de séries temporais das ",
    "proporções anuais. Não foi aplicada correção para comparações múltiplas, e os resultados com ",
    "p-valor próximo ao nível de significância devem ser interpretados com cautela."),
  "O nível de significância estatística adotado para todas as análises foi de α = 0,05.")

referencias <- c(
  paste0("COCHRAN, W. G. Some methods for strengthening the common χ² tests. **Biometrics**, v. 10, ",
    "n. 4, p. 417–451, 1954."),
  paste0("HOPE, A. C. A. A simplified Monte Carlo significance test procedure. **Journal of the Royal ",
    "Statistical Society: Series B**, v. 30, n. 3, p. 582–598, 1968."),
  paste0("R CORE TEAM. **R: A Language and Environment for Statistical Computing**. Vienna: R ",
    "Foundation for Statistical Computing, ", R.version$year, ". Disponível em: ",
    "https://www.R-project.org/."),
  paste0("SCHAUBERGER, P.; WALKER, A. **openxlsx: Read, Write and Edit xlsx Files**. R package ",
    "version ", versao("openxlsx"), "."),
  paste0("WICKHAM, H.; BRYAN, J. **readxl: Read Excel Files**. R package version ",
    versao("readxl"), "."))

# Descrição que aparece logo abaixo de cada gráfico. O nome é o do arquivo do
# gráfico; os textos podem ser editados livremente.
descricoes <- c(
  "grafico_notificacoes_por_ano.png" = paste0(
    "O gráfico apresenta o número anual de notificações de violência sexual e, entre elas, as de ",
    "violência de repetição. O total de notificações passou de 98 em 2017 para 51 em 2020 e em 2021, ",
    "os menores valores do período. Subiu para 89 em 2022 e 91 em 2023, caiu para 70 em 2024 e chegou ",
    "a 87 em 2025. As notificações de violência de repetição passaram de 32 em 2017 para 10 em 2021, ",
    "o menor valor da série, atingiram o maior valor em 2023, com 55 registros, e somaram 38 em 2025. ",
    "Em 2023, elas corresponderam a 60,4% das notificações do ano; em 2017, a 32,7%."),
  "1_sexo_da_vitima.png" = paste0(
    "O gráfico apresenta o número anual de notificações segundo o sexo da vítima, no Perfil (à ",
    "esquerda) e na Reincidência (à direita). O sexo feminino predominou em todos os anos nos dois ",
    "recortes. No Perfil, as notificações do sexo feminino variaram de 80 em 2017 a 43 em 2020 e foram ",
    "49 em 2025; as do sexo masculino variaram de 5 em 2021 a 38 em 2025, quando representaram 43,7% ",
    "do total, ante 18,4% em 2017. Na Reincidência, o sexo feminino teve o maior valor em 2023 (40) e ",
    "o menor em 2021 (8); o masculino passou de 5 em 2017 para 17 em 2025, o maior valor da série. A ",
    "distribuição por sexo mudou ao longo dos anos no Perfil (p\u00a0<\u00a00,0001) e na Reincidência (p\u00a0=\u00a00,031)."),
  "grafico_estupro_assedio.png" = paste0(
    "O gráfico apresenta o percentual anual de notificações com registro de estupro e de assédio ",
    "sexual, entre aquelas com o campo preenchido. De 2017 a 2021, o estupro teve percentuais maiores, ",
    "entre 68% e 86%, enquanto o assédio sexual variou de 16% a 43%. Em 2022, os valores ficaram ",
    "próximos: 54% para estupro e 51% para assédio sexual. A partir de 2023, o assédio sexual passou a ",
    "ter o maior percentual, com 67% em 2023, 71% em 2024 e 64% em 2025, e o estupro registrou 37%, ",
    "30% e 32% nos mesmos anos. A distribuição mudou ao longo dos anos nas duas variáveis (p\u00a0<\u00a00,0001)."))

# As descrições citam números: avisa se os dados não forem mais os descritos
sim <- function(v) unname(res$perfil[[v]]["Sim", ])
sexo <- function(t, s) unname(t[["Sexo da vítima"]][s, ])
if (!isTRUE(all.equal(
  c(sexo(res$perfil, "Feminino"), sexo(res$perfil, "Masculino"),
    sexo(res$reinc, "Feminino"), sexo(res$reinc, "Masculino"),
    sim("Estupro"), sim("Assédio sexual")),
  c(80, 70, 60, 43, 46, 69, 71, 48, 49,   18, 18, 8, 8, 5, 20, 20, 22, 38,
    27, 19, 14, 17, 8, 30, 40, 19, 21,    5, 2, 2, 2, 2, 9, 15, 9, 17,
    78, 57, 58, 33, 44, 46, 32, 20, 28,   26, 29, 17, 20, 8, 42, 57, 50, 56))))
  warning("Os dados mudaram: revise os textos de 'descricoes' antes de usar o PDF.")

# ---- 2. Funções de desenho ------------------------------------------
# Medidas em pontos (1/72 pol.), com y contado a partir do topo da página.
A4      <- c(595.28, 841.89)
esq     <- 91                       # margens do texto e da tabela
dir     <- 532.6
topo    <- 85
base    <- 775
y       <- topo                     # posição atual na página
alt_pag <- A4[2]                    # altura da página (muda nas páginas em paisagem)

pt <- function(x) unit(x, "bigpts")
nova_pagina <- function() { grid.newpage(); y <<- topo }

estilo <- function(tam, face = "plain", cor = "black")
  gpar(fontfamily = fonte_txt, fontsize = tam, fontface = face, col = cor)
escrever <- function(txt, x, y, gp, hjust = 0)
  grid.text(txt, pt(x), pt(alt_pag - y), hjust = hjust, vjust = 0, gp = gp)
largura <- function(txt, gp)
  convertWidth(grobWidth(textGrob(txt, gp = gp)), "bigpts", valueOnly = TRUE)
retangulo <- function(y1, y2, cor)
  grid.rect(pt(esq), pt(alt_pag - y2), pt(dir - esq), pt(y2 - y1), just = c("left", "bottom"),
            gp = gpar(fill = cor, col = NA))
linha_h <- function(y, cor, esp)
  grid.lines(pt(c(esq, dir)), pt(alt_pag - y), gp = gpar(col = cor, lwd = esp))

# separa o texto em palavras; cada palavra guarda seus trechos e estilos
separar <- function(txt, face) {
  pedacos <- regmatches(txt, gregexpr("\\*\\*[^*]+\\*\\*|_[^_]+_|[^*_]+", txt))[[1]]
  letras <- faces <- character(0)
  for (p in pedacos) {
    f <- if (startsWith(p, "**")) "bold" else if (startsWith(p, "_")) "italic" else face
    l <- strsplit(gsub("**", "", gsub("^_|_$", "", p), fixed = TRUE), "")[[1]]
    letras <- c(letras, l); faces <- c(faces, rep(f, length(l)))
  }
  id <- cumsum(letras == " ")
  ok <- letras != " "
  unname(lapply(split(which(ok), id[ok]), function(i) {
    r <- rle(faces[i]); fim <- cumsum(r$lengths); ini <- fim - r$lengths + 1
    list(txt = mapply(function(a, b) paste(letras[i][a:b], collapse = ""), ini, fim),
         face = r$values)
  }))
}

# parágrafo com quebra automática de linha e de página
paragrafo <- function(txt, tam = 12, entre = 18, depois = 6, recuo = 0, justificar = FALSE,
                      face = "plain", cor = "black") {
  pal <- separar(txt, face)
  lt  <- lapply(pal, function(p) mapply(function(t, f) largura(t, estilo(tam, f)), p$txt, p$face))
  lp  <- sapply(lt, sum)
  esp <- largura("a a", estilo(tam, face)) - largura("aa", estilo(tam, face))
  
  # distribui as palavras nas linhas
  linhas <- list(); atual <- integer(0); usado <- 0
  for (i in seq_along(pal)) {
    disp <- dir - esq - if (length(linhas) == 0) recuo else 0
    novo <- usado + lp[i] + if (length(atual) > 0) esp else 0
    if (length(atual) > 0 && novo > disp) {
      linhas[[length(linhas) + 1]] <- atual; atual <- i; usado <- lp[i]
    } else { atual <- c(atual, i); usado <- novo }
  }
  linhas[[length(linhas) + 1]] <- atual
  
  for (k in seq_along(linhas)) {
    if (y > base) nova_pagina()
    ids <- linhas[[k]]
    x   <- esq + if (k == 1) recuo else 0
    vao <- esp
    if (justificar && k < length(linhas) && length(ids) > 1)
      vao <- (dir - x - sum(lp[ids])) / (length(ids) - 1)
    for (i in ids) {
      for (j in seq_along(pal[[i]]$txt)) {
        escrever(pal[[i]]$txt[j], x, y, estilo(tam, pal[[i]]$face[j], cor))
        x <- x + lt[[i]][j]
      }
      x <- x + vao
    }
    y <<- y + entre
  }
  y <<- y + depois
}

# texto seguido de letra sobrescrita (chamada de nota)
com_nota <- function(txt, nota, x, y, gp) {
  escrever(txt, x, y, gp)
  if (nota != "") {
    peq <- gp; peq$fontsize <- gp$fontsize * 0.65
    escrever(nota, x + largura(txt, gp) + 2, y - gp$fontsize * 0.33, peq)
  }
}

# ---- 3. Páginas em retrato: metodologia, referências e Tabela 1 -----
pdf_retrato <- tempfile(fileext = ".pdf")
cairo_pdf(pdf_retrato, width = A4[1] / 72, height = A4[2] / 72, onefile = TRUE)

nova_pagina()
y <- 103
paragrafo("METODOLOGIA E ANÁLISE ESTATÍSTICA", face = "bold", depois = 12)
for (t in metodologia) paragrafo(t, recuo = 35.5, justificar = TRUE)
y <- y + 18
paragrafo("REFERÊNCIAS", face = "bold", depois = 12)
for (t in referencias) paragrafo(t, entre = 14, depois = 10)

# Tabela 1
tab    <- res$linhas_tabela
alt    <- c(secao = 17, variavel = 15, categoria = 15)[tab$tipo]
col_n  <- 445                       # borda direita da coluna n
col_p  <- dir - 3                   # borda direita da coluna %
azul   <- "#1F3864"
fmt_pct <- function(x) formatC(x, format = "f", digits = res$casas, decimal.mark = ",")

cabecalho <- function() {
  retangulo(y, y + 18, azul)
  escrever("Variável / categoria", esq + 3, y + 13, estilo(12, "bold", "white"))
  escrever("n", col_n, y + 13, estilo(12, "bold", "white"), hjust = 1)
  escrever("%", col_p, y + 13, estilo(12, "bold", "white"), hjust = 1)
  y <<- y + 18
}
# altura do bloco que começa na linha i: título + todas as suas categorias
altura_bloco <- function(i) {
  fim <- i
  while (tab$tipo[fim] != "categoria") fim <- fim + 1
  while (fim < nrow(tab) && tab$tipo[fim + 1] == "categoria") fim <- fim + 1
  sum(alt[i:fim])
}

nova_pagina()
paragrafo(res$titulo_tabela, tam = 12, entre = 14, depois = 0, face = "bold")
cabecalho()
for (i in seq_len(nrow(tab))) {
  # não separa uma variável das suas categorias na quebra de página
  if (tab$tipo[i] == "secao" || (tab$tipo[i] == "variavel" && tab$tipo[i - 1] != "secao")) {
    if (y + altura_bloco(i) > base) {
      nova_pagina()
      paragrafo("Tabela 1 (continuação)", tam = 12, entre = 14, depois = 0, face = "bold")
      cabecalho()
    }
  }
  b <- y + alt[i] - 4               # linha de base do texto
  if (tab$tipo[i] == "secao") {
    retangulo(y, y + alt[i], "#DCE6F1")
    escrever(tab$texto[i], esq + 3, b - 0.5, estilo(12, "bold", azul))
  } else if (tab$tipo[i] == "variavel") {
    com_nota(tab$texto[i], tab$nota[i], esq + 6, b, estilo(12, "bold"))
  } else {
    com_nota(tab$texto[i], tab$nota[i], esq + 17, b, estilo(12))
    escrever(tab$n[i], col_n, b, estilo(12), hjust = 1)
    escrever(fmt_pct(tab$pct[i]), col_p, b, estilo(12), hjust = 1)
    linha_h(y + alt[i], "#D9D9D9", 0.6)
  }
  y <- y + alt[i]
}
linha_h(y, azul, 1.8)

y <- y + 22
for (i in seq_along(res$notas_tabela)) {
  if (y > base - 10) nova_pagina()
  letra <- names(res$notas_tabela)[i]
  if (letra != "") escrever(letra, esq - 5, y - 3, estilo(6, "italic", "#595959"))
  paragrafo(res$notas_tabela[[i]], tam = 10, entre = 12, depois = 4, face = "italic", cor = "#595959")
}
invisible(dev.off())

# ---- 4. Páginas em paisagem: gráficos e descrições -------------------------------
pdf_paisagem <- tempfile(fileext = ".pdf")
cairo_pdf(pdf_paisagem, width = A4[2] / 72, height = A4[1] / 72, onefile = TRUE)
alt_pag <- A4[1]
esq  <- 56; dir <- A4[2] - 56       # margens da página em paisagem
topo <- 36; base <- 565
for (f in figuras) {
  img <- readPNG(f)
  nova_pagina()
  # gráfico no alto da página, sem deformar, deixando espaço para a descrição
  esc <- min((dir - esq) / ncol(img), 400 / nrow(img))
  grid.raster(img, x = pt((esq + dir) / 2), y = pt(alt_pag - y), just = c("centre", "top"),
              width = pt(ncol(img) * esc), height = pt(nrow(img) * esc))
  y <- y + nrow(img) * esc + 24
  texto <- descricoes[basename(f)]
  if (is.na(texto)) warning("Gráfico sem descrição: ", basename(f)) else
    paragrafo(texto, entre = 16, recuo = 35.5, justificar = TRUE)
}
invisible(dev.off())

# ---- 5. Juntar tudo -------------------------------------------------
pdf_combine(c(pdf_retrato, pdf_paisagem), arquivo_saida)
unlink(c(pdf_retrato, pdf_paisagem))
cat("PDF salvo:", normalizePath(arquivo_saida), "-", pdf_length(arquivo_saida), "páginas\n")

