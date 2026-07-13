# Motor NBR 14.653-2 — Sistema Solum

Motor estatístico em R, aberto e auditável, para avaliação de imóveis
urbanos por regressão, seguindo a ABNT NBR 14.653-2. Parte do projeto
**Sistema Solum** (Seu Brasil Engenharia).

Este repositório contém **apenas o motor genérico** — nenhum dado de
caso real. Ele foi extraído e generalizado a partir de análises
técnicas específicas, removendo qualquer informação de processo,
cliente ou imóvel.

## O que o motor faz

Dado um CSV com dados de mercado (imóveis comparáveis) e um imóvel a
avaliar, a função `avaliar_nbr14653_2()`:

1. Saneia a amostra (remove registros marcados como `desab == 1`);
2. Ajusta um modelo de regressão linear, em um dos dois modos:
   - **`bestfit`** — testa exaustivamente todas as combinações de
     transformações (`identity`, `log`, `sqrt`, `rec`, `rsqrt`) para
     a variável dependente e cada variável independente, e escolhe a
     de maior R² ajustado (ótimo global, não uma aproximação
     stepwise);
   - **`replica`** — aplica uma fórmula fixa informada pelo usuário,
     útil para reproduzir/auditar um modelo já existente (ex.: de um
     laudo pericial de terceiros);
3. Calcula a tabela de fundamentação de 6 itens do Anexo da
   NBR 14.653-2 (os itens documentais, 1 e 3, são informados
   manualmente — não derivam da regressão);
4. Analisa extrapolação (se o imóvel avaliando está fora da faixa
   amostral em alguma variável);
5. Calcula grau de precisão (intervalos de confiança e predição) e
   campo de arbítrio;
6. Roda diagnósticos de resíduos (Shapiro-Wilk, Lilliefors,
   Anderson-Darling, Breusch-Pagan);
7. Opcionalmente, gera gráficos (poder de predição, resíduos, ponto
   de avaliação, extrapolação).

## Uso rápido

```r
source("motor_nbr14653_2.R")

avaliando <- data.frame(area_constr = 90, area_terreno = 700,
                         padrao_acab = 1, estado_cons = 2,
                         renda_ibge = 450)

resultado <- avaliar_nbr14653_2(
  dados_csv = "meus_dados.csv",
  dep       = "vu",
  indeps    = c("area_constr", "area_terreno", "padrao_acab",
                "estado_cons", "renda_ibge"),
  avaliando = avaliando,
  modo      = "bestfit",
  rotulo    = "CASA TÉRREA",
  unidade   = "R$/m2"
)
```

Veja `exemplo_uso.R` para um exemplo completo e reprodutível, com
dados 100% fictícios (`dados_exemplo.csv`), incluindo os dois modos
(`bestfit` e `replica`).

## Formato esperado do CSV de dados

Uma linha por dado de mercado, com uma coluna para a variável
dependente, uma para cada variável independente, e opcionalmente uma
coluna `desab` (1 = dado desabilitado/excluído da amostra; se
ausente, todos os registros são considerados habilitados).

## Dependências

Pacotes usados para gráficos e testes estatísticos avançados:
`ggplot2`, `gridExtra`, `nortest`, `lmtest`, `car`, `dplyr`, `broom`,
`scales`, `knitr`. O motor funciona em R base mesmo sem eles — os
recursos que dependem de cada pacote são desativados automaticamente
se ele não estiver instalado (gráficos e alguns testes de resíduos).
Rode `instalar_dependencias()` para instalar tudo de uma vez.

## Escopo e limitações

- Cobre a NBR 14.653-2 (imóveis urbanos). Não inclui a parte 3
  (rural) nem a parte 1 (procedimentos gerais).
- A busca `bestfit` cresce exponencialmente com o número de
  variáveis (6 transformações elevado a k+1); acima de ~6-7 variáveis
  o tempo de processamento pode ficar impraticável — o que, na
  prática, coincide com o número de variáveis normalmente aceito pela
  norma.
- Não há detecção automática de outliers — essa decisão permanece
  sob responsabilidade do profissional que usa a ferramenta.
- Os itens 1 e 3 da tabela de fundamentação dependem de documentação
  do laudo (caracterização do avaliando e identificação dos dados) e
  precisam ser informados manualmente (`item1_grau`, `item3_grau`).

## Licença

Código aberto — auditável por qualquer pessoa. [Defina aqui a licença
de sua preferência, ex.: MIT.]
