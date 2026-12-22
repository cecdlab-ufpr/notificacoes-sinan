# =====================================================================
# PARTE 2 de 3 – GRÁFICOS
# Notificações de violência sexual (0 a 19 anos), São José dos Pinhais
# (PR), 2017–2025 – SINAN
#
# Entrada: resultados_analise.rds (gerado pela parte 1, em pasta_saidas)
# Saída:   pasta "graficos", dentro de pasta_saidas, com PNG e PDF de cada gráfico:
#   grafico_notificacoes_por_ano   total e violência de repetição  [vai para o PDF]
#   grafico_estupro_assedio        estupro x assédio sexual        [vai para o PDF]
#   1_sexo_da_vitima               Perfil x Reincidência           [vai para o PDF]
#   2_outras_violencias            outras violências associadas
#   3_faixa_etaria                 barras 100%, Perfil x Reincidência
#   4_local_de_ocorrencia          barras 100%
#   5_completude                   % de ignorados por ano
# =====================================================================

# install.packages("ggplot2")
library(ggplot2)

# ---- 0. Configuração ------------------------------------------------
# pasta dos resultados da parte 1 e onde os gráficos são salvos (a mesma de pasta_saidas na parte 1)
pasta_saidas <- "C:/Users/vinic/OneDrive/Desktop/Sinan g/saídas"
arquivo_rds  <- file.path(pasta_saidas, "resultados_analise.rds")
pasta        <- file.path(pasta_saidas, "graficos")
if (!file.exists(arquivo_rds))
  stop("Não encontrei ", arquivo_rds, ". Rode primeiro a parte 1.")
dir.create(pasta, showWarnings = FALSE)

res    <- readRDS(arquivo_rds)
perfil <- res$perfil
reinc  <- res$reinc

ign      <- "Ignorado/em branco"
fonte    <- paste0("Fonte: Sinan Net/Tabnet-DATASUS, consulta em ", res$data_consulta, ".")
cores    <- c("#2A78D6", "#EB6834", "#1BAF7A", "#EDA100")   # ordem fixa
cinza    <- "#5F5E5A"
rotulos_tab <- c(perfil = "Todas as notificações (Perfil)",
                 reinc  = "Violência de repetição (Reincidência)")

# ---- 1. Funções auxiliares ------------------------------------------
sem_ign <- function(tab) tab[rownames(tab) != ign, , drop = FALSE]

# tabela -> formato longo com % dentro de cada ano (sem ignorados)
longo <- function(M) {
  tot <- colSums(M)
  data.frame(ano       = rep(as.integer(colnames(M)), each = nrow(M)),
             categoria = rep(rownames(M), times = ncol(M)),
             n         = as.vector(M),
             total     = rep(tot, each = nrow(M)),
             pct       = 100 * as.vector(M) / rep(tot, each = nrow(M)))
}

# % de "Sim" entre os preenchidos (Sim + Não)
pct_sim <- function(tab) 100 * tab["Sim", ] / (tab["Sim", ] + tab["Não", ])

fmt_p <- function(p)
  if (p < 0.0001) "p < 0,0001" else
    paste0("p = ", formatC(p, format = "f", digits = 3, decimal.mark = ","))

# p-valor do teste adotado na parte 1: X² comum se atende Cochran, senão Monte Carlo
p_teste <- function(d) if (d$cochran) d$p else d$p_mc
texto_teste <- function(d)
  paste0(if (d$cochran) "X² comum" else "X² Monte Carlo", " · ", fmt_p(p_teste(d)), " · ",
         if (p_teste(d) < 0.05) "houve mudança" else "sem mudança")

# faixa da pandemia (para os gráficos de linha)
pandemia <- function(y_texto, tamanho = 3.2) list(
  annotate("rect", xmin = 2019.5, xmax = 2021.5, ymin = -Inf, ymax = Inf,
           fill = "#F3F2EE"),
  annotate("text", x = 2020.5, y = y_texto, label = "Pandemia de COVID-19",
           colour = cinza, size = tamanho))

# tema comum
tema <- function() theme_minimal(base_size = 12) + theme(
  plot.title         = element_text(face = "bold", size = 14, colour = "#1A1A1A"),
  plot.subtitle      = element_text(colour = cinza, margin = margin(b = 8)),
  plot.caption       = element_text(colour = cinza, size = 9, hjust = 0),
  plot.title.position   = "plot",
  plot.caption.position = "plot",
  legend.position    = "bottom",
  legend.justification = "center",
  legend.text        = element_text(size = 10.5, margin = margin(r = 14)),
  legend.title       = element_text(size = 10.5, colour = cinza),
  legend.margin      = margin(t = 2, b = 2),
  strip.text         = element_text(face = "bold", hjust = 0, size = 11,
                                    colour = "#1A1A1A", lineheight = 1.15),
  panel.spacing      = unit(1.4, "lines"),
  panel.grid.major.x = element_blank(),
  panel.grid.minor   = element_blank(),
  panel.grid.major.y = element_line(colour = "#E6E4DE", linewidth = 0.4),
  axis.text          = element_text(colour = cinza),
  axis.title         = element_text(colour = cinza),
  axis.title.x       = element_text(margin = margin(t = 8)),
  axis.title.y       = element_text(margin = margin(r = 8)),
  plot.background    = element_rect(fill = "white", colour = NA),
  plot.margin        = margin(12, 16, 10, 12))

linha_eixo_x <- function() theme(axis.line.x = element_line(colour = "#9C9A92", linewidth = 0.4))

pontos <- function(tamanho = 3.4) geom_point(aes(fill = serie), shape = 21, colour = "white",
                                             size = tamanho, stroke = 1.1)
eixo_pct <- function(...) scale_y_continuous(labels = function(x) paste0(x, "%"), ...)

salvar <- function(g, nome, largura = 9, altura = 5.4) {
  if (interactive()) print(g)          # mostra no painel Plots do RStudio
  ggsave(file.path(pasta, paste0(nome, ".png")), g, width = largura, height = altura, dpi = 300)
  ggsave(file.path(pasta, paste0(nome, ".pdf")), g, width = largura, height = altura,
         device = cairo_pdf)
}

# =====================================================================
# NOTIFICAÇÕES POR ANO (Perfil e Reincidência)
# =====================================================================
por_ano <- function(tabelas) colSums(tabelas[["Sexo da vítima"]])   # variável sem ignorados
d_ano <- data.frame(
  ano   = rep(2017:2025, 2),
  n     = c(por_ano(perfil), por_ano(reinc)),
  serie = rep(unname(rotulos_tab), each = 9))
d_ano$serie  <- factor(d_ano$serie, levels = unname(rotulos_tab))
# rótulo acima da linha azul e abaixo da laranja
d_ano$desloc <- ifelse(d_ano$serie == rotulos_tab[["perfil"]], 6, -6)

g_ano <- ggplot(d_ano, aes(ano, n, colour = serie)) +
  pandemia(114, 3.3) +
  geom_line(linewidth = 1.1) + pontos(3.6) +
  geom_text(aes(y = n + desloc, label = n), colour = "#1A1A1A", size = 3.5,
            show.legend = FALSE) +
  scale_colour_manual(values = cores[1:2]) + scale_fill_manual(values = cores[1:2]) +
  scale_x_continuous(breaks = 2017:2025) +
  scale_y_continuous(limits = c(0, 120), breaks = seq(0, 120, 20),
                     expand = expansion(mult = c(0, 0.02))) +
  labs(title = "Notificações de violência sexual por ano (registradas no SINAN)",
       x = "Ano de notificação", y = "Número de notificações",
       colour = NULL, fill = NULL, caption = fonte) +
  tema() + linha_eixo_x()
salvar(g_ano, "grafico_notificacoes_por_ano")

# =====================================================================
# ESTUPRO x ASSÉDIO SEXUAL (Perfil, % de Sim entre as preenchidas)
# =====================================================================
vars_ea <- c("Estupro", "Assédio sexual")
d_ea <- do.call(rbind, lapply(vars_ea, function(v)
  data.frame(ano = 2017:2025, pct = pct_sim(perfil[[v]]), serie = v)))
d_ea$serie  <- factor(d_ea$serie, levels = vars_ea)
# rótulo acima do ponto da linha mais alta no ano e abaixo da mais baixa
d_ea$desloc <- ifelse(d_ea$pct == ave(d_ea$pct, d_ea$ano, FUN = max), 5, -5)

p_ea <- sapply(vars_ea, function(v) fmt_p(p_teste(res$testes_perfil[[v]])))
texto_ea <- if (p_ea[1] == p_ea[2]) paste(p_ea[1], "nas duas variáveis") else
  paste(vars_ea, p_ea, collapse = "; ")

g_ea <- ggplot(d_ea, aes(ano, pct, colour = serie)) +
  pandemia(105, 3.3) +
  geom_line(linewidth = 1.1) + pontos(3.6) +
  geom_text(aes(y = pct + desloc, label = paste0(round(pct), "%")),
            colour = "#1A1A1A", size = 3.5, show.legend = FALSE) +
  scale_colour_manual(values = cores[1:2]) + scale_fill_manual(values = cores[1:2]) +
  scale_x_continuous(breaks = 2017:2025) +
  eixo_pct(limits = c(0, 110), breaks = seq(0, 100, 20), expand = expansion(mult = c(0, 0.02))) +
  labs(title = "Proporção de notificações com registro de estupro e de assédio sexual",
       x = "Ano de notificação", y = "% das notificações do ano",
       colour = NULL, fill = NULL,
       caption = paste0("Percentual entre as notificações com o campo preenchido (Sim + Não); ",
                        "ignorados excluídos. Uma notificação pode ter os dois tipos.\n",
                        fonte, " Teste X²: ", texto_ea, ".")) +
  tema() + linha_eixo_x()
salvar(g_ea, "grafico_estupro_assedio")

# =====================================================================
# GRÁFICO 1 – Sexo da vítima (Perfil x Reincidência)
# =====================================================================




var <- "Sexo da vítima"
d1 <- rbind(
  cbind(longo(sem_ign(perfil[[var]])), painel = paste0(rotulos_tab["perfil"], "\n", texto_teste(res$testes_perfil[[var]]))),
  cbind(longo(sem_ign(reinc[[var]])),  painel = paste0(rotulos_tab["reinc"],  "\n", texto_teste(res$testes_reinc[[var]]))))
d1 <- d1[d1$categoria %in% c("Feminino", "Masculino"), ]
d1$painel <- factor(d1$painel, levels = unique(d1$painel))
d1$serie  <- factor(d1$categoria, levels = c("Feminino", "Masculino"))

# eixo em número de notificações; cada painel tem sua própria escala
topo      <- tapply(d1$n, d1$painel, max)              # maior valor de cada painel
d1$topo   <- topo[as.character(d1$painel)]
maior     <- ave(d1$n, d1$ano, d1$painel, FUN = max)
d1$desloc <- ifelse(d1$n == maior, 1, -1) * 0.07 * d1$topo   # rótulo acima/abaixo
n1 <- unique(d1[, c("ano", "painel", "total", "topo")])
limites <- data.frame(painel = factor(rep(names(topo), 2), levels = levels(d1$painel)),
                      ano = 2020, y = c(-0.16 * topo, 1.16 * topo))
txt_pand <- data.frame(painel = factor(names(topo), levels = levels(d1$painel)),
                       ano = 2020.5, y = 1.1 * topo)
quebras <- function(l) { b <- pretty(c(0, l[2])); b[b >= 0] }

# cores deste gráfico: linhas e fundo de cada painel (o fundo é aplicado com
# transparência, para sair bem claro e manter as linhas de grade visíveis)
cores_sexo <- c("Feminino" = "#D7191C", "Masculino" = "#000000")
fundo_painel <- function(i, cor) geom_rect(
  data = data.frame(painel = factor(levels(d1$painel)[i], levels = levels(d1$painel))),
  aes(xmin = -Inf, xmax = Inf, ymin = -Inf, ymax = Inf),
  inherit.aes = FALSE, fill = cor, alpha = 0.10)

g1 <- ggplot(d1, aes(ano, n, colour = serie)) +
  fundo_painel(1, "#2A78D6") +                         # Perfil: azul claro
  fundo_painel(2, "#F28C28") +                         # Reincidência: laranja claro
  annotate("rect", xmin = 2019.5, xmax = 2021.5, ymin = -Inf, ymax = Inf,
           fill = "#5F5E5A", alpha = 0.13) +
  geom_text(data = txt_pand, aes(x = ano, y = y), label = "Pandemia de COVID-19",
            inherit.aes = FALSE, colour = cinza, size = 2.6) +
  geom_blank(data = limites, aes(x = ano, y = y), inherit.aes = FALSE) +
  geom_hline(yintercept = 0, colour = "#9C9A92", linewidth = 0.4) +
  geom_line(linewidth = 1.1) + pontos() +
  geom_text(aes(y = n + desloc, label = n), colour = "#1A1A1A", size = 3.1,
            show.legend = FALSE) +
  geom_text(data = n1, aes(x = ano, y = -0.11 * topo, label = paste0("total=", total)),
            inherit.aes = FALSE, colour = cinza, size = 2.7) +
  facet_wrap(~ painel, scales = "free_y") +
  scale_colour_manual(values = cores_sexo) + scale_fill_manual(values = cores_sexo) +
  scale_x_continuous(breaks = 2017:2025) +
  scale_y_continuous(breaks = quebras, expand = expansion(mult = c(0, 0))) +
  labs(title = "Sexo da vítima, por ano de notificação",
       x = "Ano de notificação", y = "Número de notificações",
       colour = NULL, fill = NULL,
       caption = paste(fonte, "Os painéis têm escalas diferentes. O teste X² compara a",
                       "proporção de cada sexo entre os anos.")) +
  tema() + theme(axis.text.x = element_text(size = 9))
salvar(g1, "1_sexo_da_vitima", largura = 12, altura = 5.8)







################

cat("Gráficos salvos na pasta:", normalizePath(pasta), "\n")
