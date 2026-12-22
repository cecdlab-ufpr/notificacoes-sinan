# Notificações de violência sexual contra crianças e adolescentes – São José dos Pinhais (PR), 2017–2025

Análise em R das notificações de violência sexual em vítimas de 0 a 19 anos registradas no SINAN, em São José dos Pinhais (PR). O código lê as tabelas extraídas do Tabnet, testa se cada variável mudou ao longo dos anos, faz os gráficos e monta um relatório em PDF.

A análise usa dois recortes:

- **Perfil** (n = 693): todas as notificações.
- **Reincidência** (n = 258): somente as notificações com violência repetida = Sim.

## Resumo do fluxo

Os três códigos são rodados em ordem, porque cada um usa o que o anterior gerou.

| Ordem | Código | O que lê | O que gera |
|---|---|---|---|
| 1 | `parte_1_dados_e_analises.R` | `tabelas_contingencia_SJP.xlsx` | Tabela 1 formatada, planilha com os testes e `resultados_analise.rds` |
| 2 | `parte_2_graficos.R` | `resultados_analise.rds` | 3 gráficos, em PNG e PDF |
| 3 | `parte_3_relatorio_pdf.R` | `resultados_analise.rds` e os gráficos em PNG | `analise_SINAN_SJP_completa.pdf` |

## Dados

- **Fonte:** Sinan Net/Tabnet-DATASUS, consulta em 20/10/2026.
- **Filtros:** município de notificação e de ocorrência = São José dos Pinhais (412550); violência sexual = Sim; faixa etária de <1 a 15–19 anos.
- **Arquivo:** `tabelas_contingencia_SJP.xlsx`, com as abas `Perfil (693)` e `Reincidência (258)`.

São dados agregados: cada tabela traz a contagem de notificações por categoria (linhas) e por ano (colunas). Não há registros individuais.

O código reconhece cada tabela pela linha que tem o nome da variável na coluna A e `2017` na coluna B, e termina na linha `Total`. Mantenha esse formato e os nomes das abas se atualizar a planilha.

## Como rodar

### 1. Instalar os pacotes

É preciso ter o R (4.2 ou mais recente). Na primeira vez, rode no console:

```r
install.packages(c("readxl", "openxlsx", "ggplot2", "png", "qpdf"))
```

No macOS, pode ser necessário instalar também o [XQuartz](https://www.xquartz.org/), usado para gerar os PDFs.

### 2. Ajustar as pastas

Os caminhos ficam no início de cada código, em "Configuração". Troque pelos do seu computador:

```r
pasta_dados  <- "C:/caminho/para/Dados"    # onde está a planilha (só na parte 1)
pasta_saidas <- "C:/caminho/para/saídas"   # onde salvar os resultados (partes 1, 2 e 3)
```

- Use `/` no caminho, e não `\`.
- `pasta_saidas` precisa ser igual nas três partes.
- A pasta de saídas é criada pela parte 1 se ainda não existir.

### 3. Rodar as três partes em ordem

Abra cada arquivo no RStudio e clique em **Source**: primeiro a parte 1, depois a 2 e por último a 3. Feche antes os arquivos Excel e PDF gerados, se estiverem abertos.

## O que cada parte faz

### Parte 1 – Dados e análises

1. **Lê a planilha** e transforma cada variável dos dois recortes em uma tabela de categoria × ano.
2. **Prepara cada tabela para o teste:** retira "Ignorado/em branco" e as linhas e os anos com total zero.
3. **Aplica o teste do qui-quadrado** para verificar se a distribuição das categorias mudou entre os anos.
4. **Verifica a regra de Cochran** (nenhuma frequência esperada menor que 1 e no máximo 20% menores que 5):
   - se atende, usa o p-valor do qui-quadrado comum;
   - se não atende, usa o p-valor por simulação de Monte Carlo (10.000 réplicas, semente 123).
5. **Classifica cada variável**, com nível de significância de 0,05: mudou nos dois recortes, em apenas um ou em nenhum.
6. **Monta a Tabela 1**, com n e % de cada categoria sobre o total de notificações.
7. **Salva os resultados**, inclusive o `resultados_analise.rds`, que as partes 2 e 3 leem para não repetir os cálculos.

### Parte 2 – Gráficos

1. **Lê os resultados** da parte 1.
2. **Define o visual comum** dos gráficos (tema, cores e faixa da pandemia de COVID-19).
3. **Faz três gráficos** e salva cada um em PNG e PDF, na pasta `graficos`:

| Arquivo | Conteúdo |
|---|---|
| `grafico_notificacoes_por_ano` | Número de notificações por ano: total e violência de repetição |
| `grafico_estupro_assedio` | % de notificações com registro de estupro e de assédio sexual, entre as preenchidas (Sim + Não) |
| `1_sexo_da_vitima` | Número de notificações por sexo da vítima, no Perfil e na Reincidência |

### Parte 3 – Relatório em PDF

1. **Lê os resultados** da parte 1 e os gráficos da parte 2.
2. **Escreve a metodologia e as referências**, preenchendo as versões do R e dos pacotes usados.
3. **Desenha a Tabela 1.**
4. **Coloca cada gráfico em uma página**, seguido da sua descrição.
5. **Junta tudo** em um único PDF. Não é preciso ter Word nem LaTeX.

As descrições dos gráficos são textos fixos, em `descricoes`, no início do código. Se os dados desses gráficos mudarem, aparece um aviso para revisá-las.

## Arquivos gerados

```
saídas/
├── tabela_perfil_notificacoes_formatada.xlsx   Tabela 1 (n e %)
├── analise_Sinan_R.xlsx                        dados + abas "Qui-quadrado" e "Resumo do teste"
├── resultados_analise.rds                      resultados lidos pelas partes 2 e 3
├── analise_SINAN_SJP_completa.pdf              relatório final
└── graficos/                                   gráficos em PNG e PDF
```

## Cuidados na interpretação

- **Respostas múltiplas:** no vínculo com o autor e nos tipos de violência, uma notificação pode aparecer em mais de uma linha, e os percentuais podem somar mais de 100%.
- **Denominadores diferentes:** a Tabela 1 calcula os percentuais sobre as 693 notificações, incluindo os ignorados. O gráfico de estupro e assédio sexual usa só as notificações com o campo preenchido. Por isso os valores não são comparáveis diretamente.
- **Totais por variável:** no Perfil, cinco variáveis somam um pouco menos que 693 na planilha: Assédio sexual e Exploração sexual (691), Estupro e Pornografia infantil (692) e Outras violências (690).
- **Comparações múltiplas:** não foi aplicada correção. Resultados com p-valor próximo de 0,05 pedem cautela.

## Problemas comuns

| Mensagem | O que fazer |
|---|---|
| `Não encontrei a planilha em: ...` | Confira `pasta_dados` na parte 1 e o nome do arquivo |
| `Não encontrei ... Rode primeiro a parte 1.` | Rode a parte 1 e confira se `pasta_saidas` é igual nas três partes |
| `Faltam gráficos (rode a parte 2)` | Rode a parte 2 antes da parte 3 |
| `Os dados mudaram: revise os textos de 'descricoes'...` | Atualize as descrições na parte 3 |

