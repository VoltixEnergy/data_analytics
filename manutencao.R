# ==============================================================================
# EDA - ESTATÍSTICA DE MANUTENÇÃO DAS MÁQUINAS (Voltix)
#
# Ideia: olhar os alertas que mais acontecem em cada máquina e, quando um componente
# dá problema com frequência e em muitos dias seguidos, sugerir ao cliente trocar
# esse componente por um mais atualizado.
# ==============================================================================


# ------------------------------------------------------------------------------
# 0. PACOTES
# ------------------------------------------------------------------------------
if (!require("ggplot2")) install.packages("ggplot2")
library(ggplot2)


# ------------------------------------------------------------------------------
# 1. CONFIGURAÇÕES
# ------------------------------------------------------------------------------
ARQUIVO_ALERTAS <- alertas_exemplo

# Regra para sugerir a troca de um componente de uma máquina:
MIN_ALERTAS  <- 20   # teve pelo menos 20 alertas...
MIN_PCT_DIAS <- 50   # em pelo menos 50% dos dias observados (problema recorrente)

PASTA_GRAFICOS <- "graficos_eda"


# ------------------------------------------------------------------------------
# 2. CARREGAR OS DADOS
# ------------------------------------------------------------------------------

#   SELECT i.endereco_mac  AS servidor,
#          e.nome          AS componente,
#          a.criado_em     AS criado_em
#   FROM alerta a
#   JOIN metrica m       ON m.id = a.metrica_id
#   JOIN especificacao e ON e.id = m.especificacao_id
#   JOIN instancia i     ON i.id = m.instancia_id;
#

alertas <- ARQUIVO_ALERTAS

nomes_bonitos <- c(
  cpu_use_percent    = "CPU",
  ram_use_percent    = "RAM",
  disk_use_percent   = "Disco",
  network_sent       = "Rede enviada",
  network_received   = "Rede recebida",
  package_drop_total = "Pacotes perdidos"
)
vem_do_banco <- alertas$componente %in% names(nomes_bonitos)
alertas$componente[vem_do_banco] <- nomes_bonitos[alertas$componente[vem_do_banco]]


# ------------------------------------------------------------------------------
# 3. CONHECER OS DADOS
# ------------------------------------------------------------------------------
cat("\n===== 3. CONHECENDO OS DADOS =====\n")
cat("Linhas:", nrow(alertas), "| Colunas:", ncol(alertas), "\n\n")

cat("Primeiras linhas:\n")
print(head(alertas))

cat("\nTipos das colunas:\n")
str(alertas)

cat("\nValores vazios por coluna:\n")
print(colSums(is.na(alertas)))

alertas$criado_em <- as.POSIXct(alertas$criado_em, format = "%Y-%m-%d %H:%M:%S", tz = "America/Sao_Paulo")
if (any(is.na(alertas$criado_em))) {
  stop("Há datas fora do formato 2026-11-20 14:35:10 na coluna criado_em.")
}
alertas$data <- as.Date(alertas$criado_em, tz = "America/Sao_Paulo")
alertas$hora <- as.integer(format(alertas$criado_em, "%H"))

# Se tem valor e limite, calcula o quanto o valor se afastou do limite (em %)
tem_valores <- all(c("valor", "limite") %in% names(alertas))
if (tem_valores) {
  alertas$desvio_pct <- ifelse(alertas$limite == 0, NA,
                               abs(alertas$valor - alertas$limite) / alertas$limite * 100)
}

primeiro_dia <- min(alertas$data)
ultimo_dia   <- max(alertas$data)
dias_observados <- as.numeric(ultimo_dia - primeiro_dia) + 1
dias <- seq(primeiro_dia, ultimo_dia, by = "day")   

cat("\nPeríodo analisado:", format(primeiro_dia), "a", format(ultimo_dia),
    "(", dias_observados, "dias )\n")
cat("Máquinas com alerta:", length(unique(alertas$servidor)), "\n")


# ------------------------------------------------------------------------------
# 4. ESTATÍSTICA DESCRITIVA
# ------------------------------------------------------------------------------
cat("\n===== 4. ESTATÍSTICA DESCRITIVA =====\n")

# 4.1 Quais componentes mais geram alerta
total_por_componente <- sort(table(alertas$componente), decreasing = TRUE)
cat("\nAlertas por componente:\n")
print(total_por_componente)
cat("\nPercentual de cada componente (%):\n")
print(round(prop.table(total_por_componente) * 100, 1))

# 4.2 Alertas por máquina e componente
cat("\nAlertas por máquina e componente:\n")
print(addmargins(table(alertas$servidor, alertas$componente)))

# 4.3 Média de alertas por dia (contando os dias sem alerta)
por_dia_componente <- table(factor(as.character(alertas$data), levels = as.character(dias)),
                            alertas$componente)
alertas_por_dia <- rowSums(por_dia_componente)
cat("\nAlertas por dia -> média:", round(mean(alertas_por_dia), 1),
    "| mediana:", median(alertas_por_dia),
    "| desvio padrão:", round(sd(alertas_por_dia), 1),
    "| máximo:", max(alertas_por_dia), "\n")
cat("Dia com mais alertas:", as.character(dias[which.max(alertas_por_dia)]), "\n")

# 4.4 Em que hora do dia os alertas acontecem
por_hora <- table(factor(alertas$hora, levels = 0:23))
cat("Hora com mais alertas:", names(which.max(por_hora)), "h (", max(por_hora), "alertas )\n")

# 4.5 O quanto o valor passou do limite, por componente
if (tem_valores) {
  estat <- data.frame()
  for (comp in unique(alertas$componente)) {
    x <- alertas$desvio_pct[alertas$componente == comp]
    estat <- rbind(estat, data.frame(
      componente    = comp,
      qtd           = length(x),
      media         = round(mean(x, na.rm = TRUE), 1),
      mediana       = round(median(x, na.rm = TRUE), 1),
      desvio_padrao = round(sd(x, na.rm = TRUE), 1),
      minimo        = round(min(x, na.rm = TRUE), 1),
      maximo        = round(max(x, na.rm = TRUE), 1)
    ))
  }
  estat <- estat[order(-estat$qtd), ]
  cat("\nQuanto o valor se afastou do limite (em %), por componente:\n")
  print(estat, row.names = FALSE)
}

# 4.6 Os componentes dão alerta nos mesmos dias? (correlação dos alertas por dia)
cat("\nCorrelação entre os alertas por dia de cada componente:\n")
print(round(cor(as.matrix(por_dia_componente)), 2))
cat("(perto de 1: dão alerta nos mesmos dias; perto de 0: não têm relação)\n")


# ------------------------------------------------------------------------------
# 5. GRÁFICOS
# ------------------------------------------------------------------------------
cat("\n===== 5. GRÁFICOS =====\n")
dir.create(PASTA_GRAFICOS, showWarnings = FALSE)

# Mostra o gráfico na tela e salva em PNG
salvar <- function(grafico, nome, largura = 9, altura = 5.5) {
  print(grafico)
  ggsave(file.path(PASTA_GRAFICOS, nome), grafico, width = largura, height = altura, dpi = 120)
}

# 5.1 Qual componente mais gera alerta? (o líder fica em laranja)
df1 <- as.data.frame(total_por_componente)
names(df1) <- c("componente", "qtd")
df1$pct <- round(df1$qtd / sum(df1$qtd) * 100, 1)
df1$lider <- df1$componente == df1$componente[which.max(df1$qtd)]
g1 <- ggplot(df1, aes(x = reorder(componente, -qtd), y = qtd, fill = lider)) +
  geom_col(show.legend = FALSE) +
  geom_text(aes(label = paste0(qtd, " (", pct, "%)")), vjust = -0.4) +
  scale_fill_manual(values = c("TRUE" = "#f97316", "FALSE" = "#9ca3af")) +
  labs(title = "1. Qual componente mais gera alerta?",
       subtitle = "A barra laranja é o componente que mais dá problema no período",
       x = "Componente", y = "Quantidade de alertas") +
  theme_minimal(base_size = 12)
salvar(g1, "01_alertas_por_componente.png")

# 5.2 Mapa de calor: em qual máquina está o problema?
df2 <- as.data.frame(table(alertas$servidor, alertas$componente))
names(df2) <- c("servidor", "componente", "qtd")
g2 <- ggplot(df2, aes(x = componente, y = servidor, fill = qtd)) +
  geom_tile(color = "white") +
  geom_text(aes(label = qtd)) +
  scale_fill_gradient(low = "#fff7ed", high = "#c2410c") +
  labs(title = "2. Em qual máquina e componente estão os alertas?",
       subtitle = "Quanto mais escura a célula, mais alertas. O número é a quantidade",
       x = "Componente", y = "Máquina", fill = "Alertas") +
  theme_minimal(base_size = 12)
salvar(g2, "02_mapa_maquina_componente.png")

# 5.3 Alertas ao longo dos dias, uma linha para cada componente
df3 <- as.data.frame(por_dia_componente)
names(df3) <- c("data", "componente", "qtd")
df3$data <- as.Date(as.character(df3$data))
g3 <- ggplot(df3, aes(x = data, y = qtd, color = componente)) +
  geom_line(linewidth = 0.8) +
  geom_hline(yintercept = mean(alertas_por_dia), linetype = "dashed", color = "gray40") +
  labs(title = "3. Os alertas estão aumentando ou diminuindo?",
       subtitle = paste0("Linha tracejada = média de todos os componentes por dia (",
                         round(mean(alertas_por_dia), 1), " alertas)"),
       x = "Dia", y = "Alertas no dia", color = "Componente") +
  theme_minimal(base_size = 12)
salvar(g3, "03_alertas_por_dia.png")

# 5.4 Mapa de calor: em que dia da semana e hora os alertas acontecem?
nomes_dias <- c("Dom", "Seg", "Ter", "Qua", "Qui", "Sex", "Sáb")
dia_semana <- factor(nomes_dias[as.POSIXlt(alertas$data)$wday + 1], levels = nomes_dias)
df4 <- as.data.frame(table(dia_semana, factor(alertas$hora, levels = 0:23)))
names(df4) <- c("dia_semana", "hora", "qtd")
g4 <- ggplot(df4, aes(x = hora, y = dia_semana, fill = qtd)) +
  geom_tile(color = "white") +
  scale_fill_gradient(low = "#f0fdf4", high = "#15803d") +
  labs(title = "4. Quando os alertas acontecem?",
       subtitle = "Quanto mais escuro, mais alertas naquele dia da semana e hora",
       x = "Hora do dia", y = "Dia da semana", fill = "Alertas") +
  theme_minimal(base_size = 12)
salvar(g4, "04_mapa_dia_hora.png")

# 5.5 O quanto o valor passou do limite (cada bolinha é um alerta)
if (tem_valores) {
  g5 <- ggplot(alertas, aes(x = componente, y = desvio_pct)) +
    geom_boxplot(fill = "#fdba74", outlier.shape = NA) +
    geom_jitter(width = 0.15, alpha = 0.35, color = "#9a3412") +
    labs(title = "5. Os alertas são graves ou só passam um pouquinho?",
         subtitle = "Quanto mais alto, mais o valor passou do limite. A caixa mostra onde estão os alertas mais comuns",
         x = "Componente", y = "Afastamento do limite (%)") +
    theme_minimal(base_size = 12)
  salvar(g5, "05_desvio_do_limite.png")
}

cat("Gráficos salvos na pasta:", PASTA_GRAFICOS, "\n")


# ------------------------------------------------------------------------------
# 6. MANUTENÇÃO: QUANDO SUGERIR A TROCA DE UM COMPONENTE
# ------------------------------------------------------------------------------
cat("\n===== 6. SUGESTÕES DE MANUTENÇÃO =====\n")

# Texto da sugestão para cada tipo de componente
sugestao_de_troca <- function(componente) {
  if (componente == "CPU")              return("Trocar por um processador mais novo, com mais núcleos e maior desempenho")
  if (componente == "RAM")              return("Trocar ou ampliar a memória RAM (módulos de maior capacidade e de geração mais nova)")
  if (componente == "Disco")            return("Trocar por um disco maior e mais rápido (SSD ou NVMe)")
  if (componente == "Rede enviada")     return("Trocar a placa de rede por uma de maior velocidade")
  if (componente == "Rede recebida")    return("Trocar a placa de rede por uma de maior velocidade")
  if (componente == "Pacotes perdidos") return("Revisar o cabeamento e trocar a placa de rede")
  return("Avaliar a troca do componente por um mais atualizado")
}

# Para cada máquina e componente: quantos alertas, em quantos dias e o quanto passou do limite
combinacoes <- unique(alertas[, c("servidor", "componente")])
resumo <- data.frame()
for (i in seq_len(nrow(combinacoes))) {
  srv  <- combinacoes$servidor[i]
  comp <- combinacoes$componente[i]
  sub  <- alertas[alertas$servidor == srv & alertas$componente == comp, ]
  
  linha <- data.frame(
    servidor        = srv,
    componente      = comp,
    qtd_alertas     = nrow(sub),
    dias_com_alerta = length(unique(sub$data)),
    pct_dias        = round(length(unique(sub$data)) / dias_observados * 100, 1)
  )
  if (tem_valores) linha$desvio_medio_pct <- round(mean(sub$desvio_pct, na.rm = TRUE), 1)
  resumo <- rbind(resumo, linha)
}
resumo <- resumo[order(-resumo$qtd_alertas), ]

cat("\nResumo por máquina e componente:\n")
print(resumo, row.names = FALSE)

# A regra: muitos alertas E em muitos dias = problema recorrente, não um pico isolado
recomendacoes <- resumo[resumo$qtd_alertas >= MIN_ALERTAS & resumo$pct_dias >= MIN_PCT_DIAS, ]

cat("\nRegra usada: pelo menos", MIN_ALERTAS, "alertas em pelo menos", MIN_PCT_DIAS, "% dos dias.\n")

if (nrow(recomendacoes) == 0) {
  cat("Nenhum componente atingiu a regra: nenhuma troca sugerida.\n")
} else {
  # Prioridade: alta se o problema aparece em 80% dos dias ou mais
  recomendacoes$prioridade <- ifelse(recomendacoes$pct_dias >= 80, "Alta", "Média")
  recomendacoes$sugestao <- sapply(recomendacoes$componente, sugestao_de_troca)
  
  cat("\nCOMPONENTES COM SUGESTÃO DE TROCA:\n")
  for (i in seq_len(nrow(recomendacoes))) {
    r <- recomendacoes[i, ]
    cat("\n", i, ") Máquina ", r$servidor, " - ", r$componente, " [prioridade ", r$prioridade, "]\n", sep = "")
    cat("   ", r$qtd_alertas, " alertas em ", r$dias_com_alerta, " dos ", dias_observados,
        " dias (", r$pct_dias, "%)\n", sep = "")
    cat("   Sugestão: ", r$sugestao, "\n", sep = "")
  }
  
  write.csv(recomendacoes, "recomendacoes_manutencao.csv", row.names = FALSE)
  cat("\nTabela salva em: recomendacoes_manutencao.csv\n")
}


# ------------------------------------------------------------------------------
# 7. GRÁFICOS DA SUGESTÃO DE TROCA
# ------------------------------------------------------------------------------
cat("\n===== 7. GRÁFICOS DA SUGESTÃO =====\n")

# 7.1 A regra em um gráfico: cada bolinha é um componente de uma máquina.
# A área laranja (muitos alertas E em muitos dias) é onde sugerimos a troca.
resumo$recomendar <- resumo$qtd_alertas >= MIN_ALERTAS & resumo$pct_dias >= MIN_PCT_DIAS
resumo$rotulo <- paste0(resumo$componente, " (", substring(resumo$servidor, nchar(resumo$servidor) - 4), ")")

g6 <- ggplot(resumo, aes(x = qtd_alertas, y = pct_dias)) +
  annotate("rect", xmin = MIN_ALERTAS, xmax = Inf, ymin = MIN_PCT_DIAS, ymax = Inf,
           fill = "#fdba74", alpha = 0.4) +
  geom_point(aes(color = recomendar), size = 4) +
  geom_text(aes(label = rotulo), vjust = -1, size = 3.2, check_overlap = TRUE) +
  scale_color_manual(values = c("TRUE" = "#dc2626", "FALSE" = "#6b7280"),
                     labels = c("TRUE" = "Sugerir troca", "FALSE" = "Sem troca"),
                     name = "") +
  scale_y_continuous(limits = c(0, 110)) +
  labs(title = "6. Quais componentes devem ser trocados?",
       subtitle = paste0("Área laranja = pelo menos ", MIN_ALERTAS, " alertas em pelo menos ",
                         MIN_PCT_DIAS, "% dos dias. O texto mostra o componente e o final do MAC"),
       x = "Quantidade total de alertas", y = "% dos dias com alerta") +
  theme_minimal(base_size = 12)
salvar(g6, "06_regra_de_troca.png")

# 7.2 Painel final: o que sugerimos para cada máquina
if (nrow(recomendacoes) > 0) {
  recomendacoes$texto <- ""
  for (i in seq_len(nrow(recomendacoes))) {
    r <- recomendacoes[i, ]
    sugestao_quebrada <- paste(strwrap(r$sugestao, width = 70), collapse = "\n")
    recomendacoes$texto[i] <- paste0(
      r$componente, " - máquina ", r$servidor, "  [prioridade ", r$prioridade, "]\n",
      r$qtd_alertas, " alertas em ", r$pct_dias, "% dos dias\n",
      "Sugestão: ", sugestao_quebrada)
  }
  recomendacoes$y <- rev(seq_len(nrow(recomendacoes)))
  
  g7 <- ggplot(recomendacoes, aes(x = 0, y = y)) +
    geom_label(aes(label = texto, fill = prioridade), hjust = 0, size = 3.6, label.size = 0.3,
               label.padding = unit(0.6, "lines")) +
    scale_fill_manual(values = c("Alta" = "#fecaca", "Média" = "#fef3c7"), name = "Prioridade") +
    scale_x_continuous(limits = c(0, 1)) +
    scale_y_continuous(limits = c(0.4, nrow(recomendacoes) + 0.6)) +
    labs(title = "7. Sugestões de troca de componente",
         subtitle = "Uma caixa para cada componente com problema recorrente") +
    theme_void(base_size = 12) +
    theme(plot.title = element_text(face = "bold", size = 14),
          plot.margin = margin(10, 10, 10, 10))
  salvar(g7, "07_sugestoes_de_troca.png", largura = 9, altura = 2 + 1.5 * nrow(recomendacoes))
}

cat("Pronto! Veja os gráficos na aba Plots e na pasta:", PASTA_GRAFICOS, "\n")