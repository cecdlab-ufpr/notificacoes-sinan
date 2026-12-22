# =====================================================================
# PARTE 1 de 3 – DADOS E ANÁLISES
# Notificações de violência sexual (0 a 19 anos), São José dos Pinhais
# (PR), 2017–2025 – SINAN
#
# Entrada: tabelas_contingencia_SJP.xlsx (abas "Perfil (693)" e
#          "Reincidência (258)", extraídas do Tabnet), lida da pasta
#          indicada em pasta_dados, na configuração abaixo
#
# Saídas (salvas na pasta indicada em pasta_saidas):
#   tabela_perfil_notificacoes_formatada.xlsx  Tabela 1 (n e %)
#   analise_Sinan_R.xlsx                       dados + abas "Qui-quadrado"
#                                              e "Resumo do teste"
#   resultados_analise.rds                     resultados usados pelas
#                                              partes 2 e 3
#
# Ordem: parte 1 -> parte 2 (gráficos) -> parte 3 (PDF).
# =====================================================================

# install.packages(c("readxl", "openxlsx"))
library(readxl)
library(openxlsx)

# ---- 0. Configuração ------------------------------------------------
# pastas: no R, use / (e não \) no caminho
pasta_dados     <- "C:/Users/vinic/OneDrive/Desktop/Sinan g/Dados"    # onde está a planilha
pasta_saidas    <- "C:/Users/vinic/OneDrive/Desktop/Sinan g/saídas"   # onde salvar
arquivo_entrada <- file.path(pasta_dados, "tabelas_contingencia_SJP.xlsx")  # dados do Tabnet
arquivo_analise <- file.path(pasta_saidas, "analise_Sinan_R.xlsx")  # testes qui-quadrado
arquivo_tabela  <- file.path(pasta_saidas, "tabela_perfil_notificacoes_formatada.xlsx")
arquivo_rds     <- file.path(pasta_saidas, "resultados_analise.rds")  # lido pelas partes 2 e 3
aba_perfil      <- "Perfil (693)"
aba_reinc       <- "Reincidência (258)"
data_consulta   <- "20/10/2026"                     # consulta ao Tabnet
B_mc            <- 10000                            # réplicas de Monte Carlo
semente         <- 123
casas           <- 1                                # decimais do percentual

if (!file.exists(arquivo_entrada))
  stop("Não encontrei a planilha em: ", arquivo_entrada)
dir.create(pasta_saidas, showWarnings = FALSE, recursive = TRUE)   # cria se não existir

# ---- 1. Ler as tabelas de contingência ------------------------------
# Cada tabela começa numa linha com 2017 na coluna B e termina na linha
# "Total". A coluna A tem o nome da variável (cabeçalho) e as categorias.
ler_tabelas <- function(arquivo, aba) {
  d <- as.data.frame(read_excel(arquivo, sheet = aba, col_names = FALSE,
                                col_types = "text", .name_repair = "minimal"))
  col1 <- trimws(d[[1]])
  col2 <- suppressWarnings(as.numeric(d[[2]]))
  inicio <- which(col2 == 2017)
  tabelas <- list()
  for (i in inicio) {
    var <- col1[i]
    fim <- i + which(col1[(i + 1):nrow(d)] == "Total")[1]   # linha "Total"
    linhas <- (i + 1):(fim - 1)
    m <- sapply(2:10, function(j) suppressWarnings(as.numeric(d[linhas, j])))
    m <- matrix(m, nrow = length(linhas))
    m[is.na(m)] <- 0
    dimnames(m) <- list(categoria = col1[linhas], ano = 2017:2025)
    tabelas[[var]] <- m
  }
  tabelas
}

perfil <- ler_tabelas(arquivo_entrada, aba_perfil)
reinc  <- ler_tabelas(arquivo_entrada, aba_reinc)

# Segurança: numa versão da planilha o título de Local de ocorrência na
# aba Reincidência apareceu como "m~ça". Se isso acontecer, corrige o nome.
names(reinc)[names(reinc) == "m~ça"] <- "Local de ocorrência"

faltando <- setdiff(names(reinc), names(perfil))
if (length(faltando) > 0)
  warning("Variáveis da Reincidência sem par no Perfil: ",
          paste(faltando, collapse = "; "))

# ---- 2. Teste de uma tabela -----------------------------------------
testar <- function(tab) {
  if (is.null(tab)) return(list(status = "na"))       # não existe na aba
  
  ign_linha <- rownames(tab) == "Ignorado/em branco"
  ign <- sum(tab[ign_linha, , drop = FALSE])
  M <- tab[!ign_linha, , drop = FALSE]
  M <- M[rowSums(M) > 0, , drop = FALSE]               # tira linhas zeradas
  n <- sum(M)
  
  if (nrow(M) < 2) return(list(status = "sem", n = n, ign = ign))
  M <- M[, colSums(M) > 0, drop = FALSE]               # tira anos zerados
  if (ncol(M) < 2) return(list(status = "sem", n = n, ign = ign))
  
  # qui-quadrado comum (sem correção de Yates)
  teste <- suppressWarnings(chisq.test(M, correct = FALSE))
  esp   <- teste$expected
  p5    <- mean(esp < 5)
  minE  <- min(esp)
  
  # qui-quadrado por Monte Carlo
  teste_mc <- chisq.test(M, simulate.p.value = TRUE, B = B_mc)
  
  list(status  = "ok", n = n, ign = ign,
       chi     = unname(teste$statistic),
       gl      = unname(teste$parameter),
       p       = teste$p.value,
       p5      = p5, minE = minE,
       cochran = (p5 <= 0.20 & minE >= 1),
       p_mc    = teste_mc$p.value)
}

# a semente é fixada uma vez: a ordem das variáveis define os p-valores MC
set.seed(semente)
resultados <- lapply(names(perfil), function(v)
  list(var = v, perfil = testar(perfil[[v]]), reinc = testar(reinc[[v]])))

# ---- 3. Funções de texto --------------------------------------------
fmt_p <- function(x) if (x < 0.0001) "< 0,0001" else round(x, 4)

texto_cochran <- function(d) {
  if (d$cochran) return("Atende")
  gsub(".", ",", sprintf("Não atende (%.0f%% das esperadas < 5; menor = %.2f)",
                         100 * d$p5, d$minE), fixed = TRUE)
}

# tipo de teste, p-valor usado, situação e código do grupo
classificar <- function(d) {
  if (d$status == "na")
    return(list(tipo = "—", p = "—", sit = "Não se aplica (filtro da tabela)", cod = "na"))
  if (d$status == "sem")
    return(list(tipo = "—", p = "—", sit = "Sem variação: teste não realizado", cod = "sem"))
  if (d$cochran) {
    tipo <- "X² (atende Cochran)"; p <- d$p
  } else {
    tipo <- "X² – Monte Carlo (não atende Cochran)"; p <- d$p_mc
  }
  mudou <- p < 0.05
  list(tipo = tipo, p = fmt_p(p),
       sit  = if (mudou) "Houve mudança ao longo dos anos" else "Não houve mudança ao longo dos anos",
       cod  = if (mudou) "mud" else "nao")
}

comparar <- function(a, b) {
  if (a == "mud" && b == "mud") return("Mudou nos dois (Perfil e Reincidência)")
  if (a == "mud" && b == "nao") return("Mudou só no Perfil")
  if (a == "nao" && b == "mud") return("Mudou só na Reincidência")
  if (a == "nao" && b == "nao") return("Não mudou em nenhum dos dois")
  if (a == "mud") return("Mudou no Perfil; Reincidência não testável")
  if (a == "nao") return("Não mudou no Perfil; Reincidência não testável")
  "Não testável em nenhum dos dois"
}

# ---- 4. Estilos -----------------------------------------------------
st_cab   <- createStyle(fontName = "Arial", fontSize = 10, textDecoration = "bold",
                        fgFill = "#EAE6F2", border = "TopBottomLeftRight",
                        halign = "center", valign = "center", wrapText = TRUE)
st_tit   <- createStyle(fontName = "Arial", fontSize = 10, textDecoration = "bold")
st_txt   <- createStyle(fontName = "Arial", fontSize = 10)
st_cel   <- createStyle(fontName = "Arial", fontSize = 10, border = "TopBottomLeftRight")
st_centro<- createStyle(halign = "center", valign = "center", wrapText = TRUE)
st_esq   <- createStyle(halign = "left",   valign = "center", wrapText = TRUE)
st_p     <- createStyle(numFmt = "0.0000")
st_chi   <- createStyle(numFmt = "0.00")
st_verm  <- createStyle(fontColour = "#9C0006")
st_cinza <- createStyle(fontColour = "#808080")
st_azul  <- createStyle(fgFill = "#DDEBF7")
st_cfill <- createStyle(fgFill = "#F2F2F2")
st_total <- createStyle(fontName = "Arial", fontSize = 10, textDecoration = "bold",
                        fgFill = "#EAE6F2", border = "TopBottomLeftRight")

escreve <- function(wb, sh, valor, linha, coluna)
  writeData(wb, sh, valor, startCol = coluna, startRow = linha, colNames = FALSE)

# ---- 5. Arquivo de saída: cópia dos dados + abas da análise ---------
wb <- loadWorkbook(arquivo_entrada)
for (s in c("Qui-quadrado", "Resumo do teste"))
  if (s %in% names(wb)) removeWorksheet(wb, s)

# ---- 6. Aba "Qui-quadrado" ------------------------------------------
sh <- "Qui-quadrado"
addWorksheet(wb, sh)
escreve(wb, sh, "Teste qui-quadrado de cada variável × ano (2017–2025): Perfil (n = 693) e Reincidência (n = 258), sem os Ignorado/em branco", 1, 1)
addStyle(wb, sh, st_tit, rows = 1, cols = 1)

cab <- c("Variável", "Tabela", "n testado", "Ignorados excluídos", "χ²", "gl",
         "P-valor", "Problema de Cochran", "χ² – MC", "P-valor MC")
for (j in seq_along(cab)) escreve(wb, sh, cab[j], 3, j)
addStyle(wb, sh, st_cab, rows = 3, cols = 1:10, gridExpand = TRUE)

r <- 4
for (it in resultados) {
  for (k in 1:2) {
    lab <- c("Perfil", "Reincidência")[k]
    d   <- if (k == 1) it$perfil else it$reinc
    if (d$status == "na") {
      linha <- list(it$var, lab, "—", "—", "—", "—", "—",
                    "Não se aplica: a reincidência é o filtro Sim", "—", "—")
    } else if (d$status == "sem") {
      linha <- list(it$var, lab, d$n, d$ign, "—", "—", "—",
                    "Sem variação: não testada", "—", "—")
    } else {
      linha <- list(it$var, lab, d$n, d$ign, round(d$chi, 2), d$gl, fmt_p(d$p),
                    texto_cochran(d), round(d$chi, 2), fmt_p(d$p_mc))
    }
    for (j in 1:10) escreve(wb, sh, linha[[j]], r, j)
    addStyle(wb, sh, st_cel, rows = r, cols = 1:10, stack = TRUE)
    addStyle(wb, sh, st_centro, rows = r, cols = 3:10, stack = TRUE)
    for (j in c(7, 10)) if (is.numeric(linha[[j]])) addStyle(wb, sh, st_p,   rows = r, cols = j, stack = TRUE)
    for (j in c(5, 9))  if (is.numeric(linha[[j]])) addStyle(wb, sh, st_chi, rows = r, cols = j, stack = TRUE)
    if (d$status != "ok") {
      addStyle(wb, sh, st_cinza, rows = r, cols = 1:10, stack = TRUE)
    } else if (!d$cochran) {
      addStyle(wb, sh, st_verm, rows = r, cols = 8, stack = TRUE)
    }
    r <- r + 1
  }
  r <- r + 1                                           # linha em branco
}

notas_qui <- c(
  "Notas:",
  "Ignorado/em branco excluídos de cada variável antes do teste; linhas e colunas com total zero também foram removidas. Em Escolaridade, \"Não se aplica\" foi mantida como categoria.",
  "Regra de Cochran: nenhuma frequência esperada < 1 e no máximo 20% das esperadas < 5. Onde não é atendida, o p-valor do qui-quadrado comum não é confiável; use o P-valor MC.",
  "MC = simulação de Monte Carlo com 10.000 tabelas sorteadas com os mesmos totais de linha e coluna, equivalente a chisq.test(tab, simulate.p.value = TRUE, B = 10000) no R. O χ² é o mesmo do teste comum.",
  "O menor P-valor MC possível com 10.000 réplicas é cerca de 0,0001. O P-valor MC varia levemente a cada execução (semente 123).")
for (t in notas_qui) {
  escreve(wb, sh, t, r, 1)
  addStyle(wb, sh, if (t == "Notas:") st_tit else st_txt, rows = r, cols = 1)
  r <- r + 1
}
setColWidths(wb, sh, cols = 1:10, widths = c(34, 13, 9, 11, 9, 6, 11, 44, 9, 11))
setRowHeights(wb, sh, rows = 3, heights = 30)
freezePane(wb, sh, firstActiveRow = 4, firstActiveCol = 3)

# ---- 7. Aba "Resumo do teste" ---------------------------------------
sh <- "Resumo do teste"
addWorksheet(wb, sh)
escreve(wb, sh, "Resumo do teste qui-quadrado por variável × ano (2017–2025): Perfil (n = 693) e Reincidência (n = 258), sem os Ignorado/em branco", 1, 1)
addStyle(wb, sh, st_tit, rows = 1, cols = 1)

cab <- c("Variável", "Tabela", "Tipo de teste", "P-valor", "Situação",
         "Comparação entre Perfil x Reincidência")
for (j in seq_along(cab)) escreve(wb, sh, cab[j], 3, j)
addStyle(wb, sh, st_cab, rows = 3, cols = 1:6, gridExpand = TRUE)

contagem <- c()
r <- 4
for (it in resultados) {
  cp <- classificar(it$perfil)
  cr <- classificar(it$reinc)
  for (k in 0:1) {
    cl  <- if (k == 0) cp else cr
    lab <- c("Perfil", "Reincidência")[k + 1]
    vals <- list(it$var, lab, cl$tipo, cl$p, cl$sit)
    for (j in 1:5) escreve(wb, sh, vals[[j]], r + k, j)
    addStyle(wb, sh, st_cel, rows = r + k, cols = 1:6, stack = TRUE)
    addStyle(wb, sh, st_esq, rows = r + k, cols = 1, stack = TRUE)
    addStyle(wb, sh, st_centro, rows = r + k, cols = 2:6, stack = TRUE)
    if (is.numeric(cl$p)) addStyle(wb, sh, st_p, rows = r + k, cols = 4, stack = TRUE)
    if (cl$cod == "mud") addStyle(wb, sh, st_azul, rows = r + k, cols = 5, stack = TRUE)
    if (cl$cod %in% c("sem", "na")) {
      addStyle(wb, sh, st_cfill, rows = r + k, cols = 5, stack = TRUE)
      addStyle(wb, sh, st_cinza, rows = r + k, cols = 3:5, gridExpand = TRUE, stack = TRUE)
    }
  }
  comp <- comparar(cp$cod, cr$cod)
  contagem[comp] <- if (comp %in% names(contagem)) contagem[comp] + 1 else 1
  escreve(wb, sh, comp, r, 6)
  mergeCells(wb, sh, cols = 6, rows = r:(r + 1))
  r <- r + 3                                           # 2 linhas + 1 em branco
}
r <- r - 1

# quadro com a contagem de cada situação
escreve(wb, sh, "Resumo da comparação", r, 1); addStyle(wb, sh, st_tit, rows = r, cols = 1)
r <- r + 1
escreve(wb, sh, "Situação", r, 1); escreve(wb, sh, "Nº de variáveis", r, 2)
addStyle(wb, sh, st_cab, rows = r, cols = 1:2)
r <- r + 1
ordem <- c("Mudou nos dois (Perfil e Reincidência)", "Mudou só no Perfil",
           "Mudou só na Reincidência", "Não mudou em nenhum dos dois",
           "Mudou no Perfil; Reincidência não testável",
           "Não mudou no Perfil; Reincidência não testável",
           "Não testável em nenhum dos dois")
primeira <- r
for (t in ordem[ordem %in% names(contagem)]) {
  escreve(wb, sh, t, r, 1); escreve(wb, sh, unname(contagem[t]), r, 2)
  addStyle(wb, sh, st_cel, rows = r, cols = 1:2)
  addStyle(wb, sh, st_centro, rows = r, cols = 2, stack = TRUE)
  r <- r + 1
}
escreve(wb, sh, "Total", r, 1)
writeFormula(wb, sh, paste0("SUM(B", primeira, ":B", r - 1, ")"), startCol = 2, startRow = r)
addStyle(wb, sh, st_total, rows = r, cols = 1:2)
addStyle(wb, sh, st_centro, rows = r, cols = 2, stack = TRUE)
r <- r + 2

notas_res <- c(
  "Notas:",
  "Tipo de teste: X² comum quando a variável atende à regra de Cochran (nenhuma esperada < 1 e no máximo 20% das esperadas < 5); X² por simulação de Monte Carlo (10.000 réplicas) quando não atende.",
  "Situação: houve mudança se P-valor < 0,05. O P-valor mostrado é o do teste indicado na coluna Tipo de teste.",
  "Ignorado/em branco foram excluídos antes do teste. \"Sem variação\" = todos os casos numa única categoria, não há o que comparar.",
  "Violência repetida não tem teste na Reincidência porque é o filtro da tabela (todos os casos são \"Sim\"). Valores completos de cada teste na aba Qui-quadrado.")
for (t in notas_res) {
  escreve(wb, sh, t, r, 1)
  addStyle(wb, sh, if (t == "Notas:") st_tit else st_txt, rows = r, cols = 1)
  r <- r + 1
}
setColWidths(wb, sh, cols = 1:6, widths = c(36, 14, 34, 11, 36, 46))
setRowHeights(wb, sh, rows = 3, heights = 30)
freezePane(wb, sh, firstActiveRow = 4, firstActiveCol = 3)

# ---- 8. Ordem das abas e salvar -------------------------------------
# Perfil, Reincidência, Qui-quadrado, Resumo do teste e depois as demais
primeiras <- c(aba_perfil, aba_reinc, "Qui-quadrado", "Resumo do teste")
ordem_abas <- c(primeiras, setdiff(names(wb), primeiras))
worksheetOrder(wb) <- match(ordem_abas, names(wb))
saveWorkbook(wb, arquivo_analise, overwrite = TRUE)

# ---- 9. Tabela 1: perfil das notificações ---------------------------
# total de notificações no período (denominador de todos os percentuais)
n_total <- sum(perfil[["Sexo da vítima"]])

# n de uma variável: soma dos anos das categorias indicadas
contar <- function(variavel, categorias) {
  tab <- perfil[[variavel]]
  if (is.null(tab)) stop("Variável não encontrada na planilha: ", variavel)
  falta <- setdiff(categorias, rownames(tab))
  if (length(falta) > 0)
    stop("Categoria não encontrada em '", variavel, "': ", paste(falta, collapse = "; "))
  sum(tab[categorias, , drop = FALSE])
}

# Cada linha: categoria, variável, desdobramento (texto que aparece na
# tabela), variável da planilha e categoria(s) da planilha somadas.
linha <- function(cat, var, desd, var_planilha, cats_planilha)
  data.frame(Categoria = cat, Variavel = var, Desdobramento = desd,
             n = contar(var_planilha, cats_planilha))

ign <- "Ignorado/em branco"
ciclo <- "Ciclo de vida do autor da violência"
vinc  <- function(desd, var) linha("1. Perfil do agressor", "1.3 Vínculo com a vítima", desd, var, "Sim")

tabela <- rbind(
  # 1. Perfil do agressor
  linha("1. Perfil do agressor", "1.1 Ciclo de vida", "Idoso",       ciclo, "Idoso/a"),
  linha("1. Perfil do agressor", "1.1 Ciclo de vida", "Adulto",      ciclo, "Adulto/a"),
  linha("1. Perfil do agressor", "1.1 Ciclo de vida", "Jovem",       ciclo, "Jovem"),
  linha("1. Perfil do agressor", "1.1 Ciclo de vida", "Adolescente", ciclo, "Adolescente"),
  linha("1. Perfil do agressor", "1.1 Ciclo de vida", "Criança",     ciclo, "Criança"),
  linha("1. Perfil do agressor", "1.1 Ciclo de vida", ign,           ciclo, ign),
  linha("1. Perfil do agressor", "1.2 Suspeita de uso de álcool", "Sim", "Suspeita de uso de álcool", "Sim"),
  linha("1. Perfil do agressor", "1.2 Suspeita de uso de álcool", "Não", "Suspeita de uso de álcool", "Não"),
  linha("1. Perfil do agressor", "1.2 Suspeita de uso de álcool", ign,   "Suspeita de uso de álcool", ign),
  vinc("Pai",                              "Pai"),
  vinc("Padrasto",                         "Padrasto"),
  vinc("Mãe",                              "Mãe"),
  vinc("Namorado",                         "Namorado"),
  vinc("Irmão(a)",                         "Irmão/a"),
  vinc("Amigo/conhecido",                  "Amigo/conhecido"),
  vinc("Desconhecido(a)",                  "Desconhecido/a"),
  vinc("Cuidador(a)",                      "Cuidador/a"),
  vinc("Pessoa com relação institucional", "Pessoa com relação institucional"),
  vinc("Outros vínculos",                  "Outros vínculos"),
  
  # 2. Perfil da vítima
  linha("2. Perfil da vítima", "2.1 Sexo", "Feminino",  "Sexo da vítima", "Feminino"),
  linha("2. Perfil da vítima", "2.1 Sexo", "Masculino", "Sexo da vítima", "Masculino"),
  linha("2. Perfil da vítima", "2.2 Faixa etária", "<1 ano",     "Faixa etária da vítima (0-19 anos)", "<1 ano"),
  linha("2. Perfil da vítima", "2.2 Faixa etária", "1-4 anos",   "Faixa etária da vítima (0-19 anos)", "1-4 anos"),
  linha("2. Perfil da vítima", "2.2 Faixa etária", "5-9 anos",   "Faixa etária da vítima (0-19 anos)", "5-9 anos"),
  linha("2. Perfil da vítima", "2.2 Faixa etária", "10-14 anos", "Faixa etária da vítima (0-19 anos)", "10-14 anos"),
  linha("2. Perfil da vítima", "2.2 Faixa etária", "15-19 anos", "Faixa etária da vítima (0-19 anos)", "15-19 anos"),
  linha("2. Perfil da vítima", "2.3 Raça/cor", "Branca",   "Raça da vítima", "Branca"),
  linha("2. Perfil da vítima", "2.3 Raça/cor", "Parda",    "Raça da vítima", "Parda"),
  linha("2. Perfil da vítima", "2.3 Raça/cor", "Preta",    "Raça da vítima", "Preta"),
  linha("2. Perfil da vítima", "2.3 Raça/cor", "Indígena", "Raça da vítima", "Indígena"),
  linha("2. Perfil da vítima", "2.3 Raça/cor", ign,        "Raça da vítima", ign),
  
  # 3. Local de ocorrência
  # "Outros" inclui bar/similar, comércio/serviços e local de prática
  # esportiva, para os percentuais do local somarem 100%.
  linha("3. Local de ocorrência", "3.1 Tipo de local", "Residência",  "Local de ocorrência", "Residência"),
  linha("3. Local de ocorrência", "3.1 Tipo de local", "Escola",      "Local de ocorrência", "Escola"),
  linha("3. Local de ocorrência", "3.1 Tipo de local", "Via pública", "Local de ocorrência", "Via pública"),
  linha("3. Local de ocorrência", "3.1 Tipo de local", "Outros",      "Local de ocorrência",
        c("Outros", "Bar/similar", "Comércio/serviços", "Local de prática esportiva",
          "Habitação coletiva", "Indústrias/construção")),
  linha("3. Local de ocorrência", "3.1 Tipo de local", ign,           "Local de ocorrência", ign),
  
  # 4. Intersecção com outras violências (notificações com cada uma = Sim)
  linha("4. Intersecção com outras violências", "4.1 Filtros combinados (VS + outra modalidade)",
        "VS + Estupro",                "Estupro", "Sim"),
  linha("4. Intersecção com outras violências", "4.1 Filtros combinados (VS + outra modalidade)",
        "VS + Assédio sexual",         "Assédio sexual", "Sim"),
  linha("4. Intersecção com outras violências", "4.1 Filtros combinados (VS + outra modalidade)",
        "VS + Ameaça",                 "Ameaça", "Sim"),
  linha("4. Intersecção com outras violências", "4.1 Filtros combinados (VS + outra modalidade)",
        "VS + Força física/espancamento", "Força corporal/espancamento", "Sim"),
  
  # 5. Reincidência
  linha("5. Reincidência", "5.1 Violência repetida", "Sim", "Violência repetida", "Sim"),
  linha("5. Reincidência", "5.1 Violência repetida", "Não", "Violência repetida", "Não"),
  linha("5. Reincidência", "5.1 Violência repetida", ign,   "Violência repetida", ign),
  
  # 6. Acompanhamento do caso
  linha("6. Acompanhamento do caso", "6.1 Encaminhamento para setor de saúde", ign,
        "Encaminhamento para setor de saúde", ign),
  linha("6. Acompanhamento do caso", "6.2 Evolução do caso", ign, "Evolução do caso", ign)
)

tabela$pct <- 100 * tabela$n / n_total

# marcas de nota de rodapé: a = resposta múltipla, b = "Outros" agrupado
tabela$nota_var  <- ifelse(tabela$Variavel %in% c("1.3 Vínculo com a vítima",
                           "4.1 Filtros combinados (VS + outra modalidade)"), "a", "")
tabela$nota_desd <- ifelse(tabela$Categoria == "3. Local de ocorrência" &
                           tabela$Desdobramento == "Outros", "b", "")

titulo_tabela <- paste0("Tabela 1 – Perfil das notificações de violência sexual contra crianças ",
                        "e adolescentes (0 a 19 anos), São José dos Pinhais (PR), 2017–2025 ",
                        "(n = ", n_total, ")")
notas_tabela <- c(
  paste0("Fonte: Sinan Net/Tabnet-DATASUS (consulta em ", data_consulta, "). Percentuais ",
         "calculados sobre o total de notificações (n = ", n_total, ")."),
  a = paste("Resposta múltipla: uma notificação pode aparecer em mais de uma linha,",
            "e os percentuais podem somar mais de 100%."),
  b = "Inclui bar/similar, comércio/serviços e local de prática esportiva.")

# Linhas da tabela formatada: seção (1.), variável (1.1) e categoria
montar_linhas <- function(tab) {
  saida <- list()
  nova  <- function(tipo, texto, nota = "", n = NA, pct = NA)
    saida[[length(saida) + 1]] <<- data.frame(tipo, texto, nota, n, pct)
  for (i in seq_len(nrow(tab))) {
    t <- tab[i, ]
    if (i == 1 || t$Categoria != tab$Categoria[i - 1]) nova("secao", t$Categoria)
    if (i == 1 || t$Variavel  != tab$Variavel[i - 1])  nova("variavel", t$Variavel, t$nota_var)
    nova("categoria", t$Desdobramento, t$nota_desd, t$n, t$pct)
  }
  do.call(rbind, saida)
}
linhas_tabela <- montar_linhas(tabela)

# ---- 10. Salvar a tabela formatada ----------------------------------
sobrescrito <- c(a = " \u1d43", b = " \u1d47")          # letras a e b sobrescritas
com_nota <- function(texto, nota)
  ifelse(nota == "", texto, paste0(texto, sobrescrito[nota]))

estilo <- function(...) createStyle(fontName = "Times New Roman", ...)
wb <- createWorkbook()
sh <- "Tabela 1"
addWorksheet(wb, sh, gridLines = FALSE)

escreve(wb, sh, titulo_tabela, 1, 1)
mergeCells(wb, sh, cols = 1:3, rows = 1)
addStyle(wb, sh, estilo(fontSize = 11, textDecoration = "bold", wrapText = TRUE,
                        valign = "center"), rows = 1, cols = 1)
setRowHeights(wb, sh, rows = 1, heights = 34)

lin_cab <- 3
writeData(wb, sh, data.frame("Variável / categoria", "n", "%"),
          startRow = lin_cab, colNames = FALSE)
st_cab_t <- function(alinha) estilo(fontSize = 11, textDecoration = "bold",
  fontColour = "#FFFFFF", fgFill = "#1F3864", halign = alinha, valign = "center")
addStyle(wb, sh, st_cab_t("left"),  rows = lin_cab, cols = 1)
addStyle(wb, sh, st_cab_t("right"), rows = lin_cab, cols = 2:3)

prim <- lin_cab + 1
ult  <- lin_cab + nrow(linhas_tabela)
writeData(wb, sh, data.frame(com_nota(linhas_tabela$texto, linhas_tabela$nota),
                             linhas_tabela$n, linhas_tabela$pct),
          startRow = prim, colNames = FALSE)

lin <- function(tipo) lin_cab + which(linhas_tabela$tipo == tipo)
fmt_pct <- if (casas > 0) paste0("0.", strrep("0", casas)) else "0"
borda <- function(...) estilo(fontSize = 11, border = "Bottom", borderColour = "#D9D9D9", ...)
addStyle(wb, sh, estilo(fontSize = 11, textDecoration = "bold", fontColour = "#1F3864",
                        fgFill = "#DCE6F1"), rows = lin("secao"), cols = 1:3, gridExpand = TRUE)
addStyle(wb, sh, estilo(fontSize = 11, textDecoration = "bold", halign = "left",
                        indent = 1),
         rows = lin("variavel"), cols = 1)
addStyle(wb, sh, borda(halign = "left", indent = 2), rows = lin("categoria"), cols = 1)
addStyle(wb, sh, borda(numFmt = "0", halign = "right"), rows = lin("categoria"), cols = 2)
addStyle(wb, sh, borda(numFmt = fmt_pct, halign = "right"), rows = lin("categoria"), cols = 3)
addStyle(wb, sh, createStyle(border = "Bottom", borderColour = "#1F3864", borderStyle = "medium"),
         rows = ult, cols = 1:3, stack = TRUE)

marca <- c("", "\u1d43 ", "\u1d47 ")
for (i in seq_along(notas_tabela)) {
  escreve(wb, sh, paste0(marca[i], notas_tabela[i]), ult + 1 + i, 1)
  mergeCells(wb, sh, cols = 1:3, rows = ult + 1 + i)
}
addStyle(wb, sh, estilo(fontSize = 9, textDecoration = "italic", fontColour = "#595959",
                        wrapText = TRUE, valign = "top"),
         rows = ult + 1 + seq_along(notas_tabela), cols = 1)
setRowHeights(wb, sh, rows = ult + 1 + seq_along(notas_tabela), heights = c(26, 26, 14))
setColWidths(wb, sh, cols = 1:3, widths = c(58, 11, 11))
pageSetup(wb, sh, orientation = "portrait", paperSize = 9, fitToWidth = TRUE,
          fitToHeight = FALSE, printTitleRows = lin_cab)

# segunda aba: mesma tabela em colunas, com o texto "n (%)" pronto
final <- data.frame(Categoria = tabela$Categoria, Variavel = tabela$Variavel,
                    Desdobramento = tabela$Desdobramento,
                    texto = paste0(tabela$n, " (", formatC(tabela$pct, format = "f",
                                   digits = casas, decimal.mark = ","), "%)"))
final$Categoria[duplicated(tabela$Categoria)] <- ""
final$Variavel[duplicated(paste(tabela$Categoria, tabela$Variavel))] <- ""
names(final)[c(2, 4)] <- c("Variável", "n (%)")
addWorksheet(wb, "n (%)")
writeData(wb, "n (%)", final)
addStyle(wb, "n (%)", estilo(fontSize = 11), rows = 1 + seq_len(nrow(final)), cols = 1:4,
         gridExpand = TRUE)
addStyle(wb, "n (%)", estilo(fontSize = 11, textDecoration = "bold", border = "TopBottom"),
         rows = 1, cols = 1:4)
setColWidths(wb, "n (%)", cols = 1:4, widths = c(36, 44, 34, 14))
pageSetup(wb, "n (%)", orientation = "landscape", paperSize = 9, fitToWidth = TRUE,
          fitToHeight = FALSE, printTitleRows = 1)
saveWorkbook(wb, arquivo_tabela, overwrite = TRUE)

# ---- 11. Guardar os resultados para as partes 2 e 3 -----------------
nomes <- sapply(resultados, `[[`, "var")
saveRDS(list(
  perfil = perfil, reinc = reinc,
  testes_perfil = setNames(lapply(resultados, `[[`, "perfil"), nomes),
  testes_reinc  = setNames(lapply(resultados, `[[`, "reinc"),  nomes),
  linhas_tabela = linhas_tabela, titulo_tabela = titulo_tabela, notas_tabela = notas_tabela,
  casas = casas, B_mc = B_mc, semente = semente, data_consulta = data_consulta),
  arquivo_rds)

# ---- 12. Resumo no console ------------------------------------------
print(final, row.names = FALSE)
print(contagem[ordem[ordem %in% names(contagem)]])
cat("Arquivos salvos:", arquivo_tabela, arquivo_analise, arquivo_rds, sep = "\n")
