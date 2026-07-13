# ============================================================
# EXEMPLO DE USO — motor_nbr14653_2.R
# Dados 100% fictícios, apenas para demonstrar o funcionamento.
# ============================================================

source("motor_nbr14653_2.R")

# Descomente na primeira execução para instalar as dependências:
# instalar_dependencias()

# O imóvel a ser avaliado (mesmas variáveis usadas no modelo)
avaliando <- data.frame(
  area_constr  = 90,
  area_terreno = 700,
  padrao_acab  = 1,
  estado_cons  = 2,
  renda_ibge   = 450
)

# ---- MODO BESTFIT (busca o melhor modelo entre as amostras) ----
resultado_bestfit <- avaliar_nbr14653_2(
  dados_csv = "dados_exemplo.csv",
  dep       = "vu",
  indeps    = c("area_constr", "area_terreno", "padrao_acab",
                "estado_cons", "renda_ibge"),
  avaliando = avaliando,
  modo      = "bestfit",
  rotulo    = "CASA EXEMPLO",
  unidade   = "R$/m2"
)

# ---- MODO RÉPLICA (reproduz/audita um modelo já definido) -------
resultado_replica <- avaliar_nbr14653_2(
  dados_csv = "dados_exemplo.csv",
  dep       = "vu",
  indeps    = c("area_constr", "area_terreno", "padrao_acab",
                "estado_cons", "renda_ibge"),
  dep_t     = "identity",
  indep_t   = c(area_constr = "identity", area_terreno = "identity",
                padrao_acab = "rec", estado_cons = "identity",
                renda_ibge = "identity"),
  avaliando = avaliando,
  modo      = "replica",
  rotulo    = "CASA EXEMPLO",
  unidade   = "R$/m2"
)

# Cada resultado é uma lista com: fit (o objeto lm), summary,
# formula, extrapolacao, fundamentacao, precisao_confianca,
# precisao_predicao, campo_arbitrio e residuos.
cat("\nGrau de fundamentação (bestfit):", resultado_bestfit$fundamentacao$grau_label, "\n")
cat("Grau de fundamentação (réplica):", resultado_replica$fundamentacao$grau_label, "\n")
