library(ggplot2)

# Converter a coluna de data/hora para o formato POSIXct
dados_completos$created_at <- as.POSIXct(
  as.character(dados_completos$created_at), 
  format = "%Y-%m-%d %H:%M:%S"
)

# Definir a ordem dos cenários
dados_completos$cenario <- factor(
  dados_completos$cenario, 
  levels = c("NORMAL", "ACIMA_DA_MEDIA", "ALTA_DEMANDA")
)

# Paleta de cores personalizada para os cenários
cores_cenario <- c(
  "NORMAL"         = "#2ecc71", 
  "ACIMA_DA_MEDIA" = "#f39c12", 
  "ALTA_DEMANDA"   = "#e74c3c"
)

ggplot(dados_completos, aes(x = cenario, y = cpu_use_percent, fill = cenario)) +
  geom_boxplot() +
  labs(
    title = "Uso de CPU por Cenário (%)",
    x = "Cenário",
    y = "CPU (%)"
  )

ggplot(dados_completos, aes(x = created_at, y = network_received, color = cenario, group = cenario)) +
  geom_line(size = 1) +
  geom_point(size = 2) +
  scale_color_manual(values = cores_cenario) +
  labs(
    title = "Ingestão de Dados em Tempo Real (network_received)",
    x = "Horário de Coleta",
    y = "Dados Recebidos (MB)",
    color = "Cenário"
  )

ggplot(dados_completos, aes(x = network_received, y = cpu_use_percent, color = cenario)) +
  geom_point(size = 2.5, alpha = 0.8) +
  geom_smooth(aes(group = 1), method = "lm", se = FALSE, color = "gray40", linetype = "dashed") +
  scale_color_manual(values = cores_cenario) +
  labs(
    title = "Impacto da Ingestão de Telemetria no Uso de CPU",
    x = "Rede Recebida (MB)",
    y = "Uso de CPU (%)",
    color = "Cenário"
  )



# 1. Selecionar colunas numéricas e calcular matriz de correlação
cols_num <- c("cpu_use_percent", "ram_free_gb", "disk_free_percent", "network_sent", "network_received", "package_drop_total")
cor_mat <- cor(dados_completos[, cols_num], use = "complete.obs")

# 2. Converter a matriz num Data Frame compatível com ggplot2
cor_df <- expand.grid(Var1 = colnames(cor_mat), Var2 = rownames(cor_mat))
#A função expand.grid() cria todas as combinações possíveis 
#(produto cartesiano) entre os nomes das colunas e os nomes das linhas da matriz.
cor_df$value <- as.vector(cor_mat)

# 3. Mapear rótulos 
nomes_rotulos <- c(
  "cpu_use_percent"   = "CPU",
  "ram_free_gb"       = "RAM Livre",
  "disk_free_percent" = "Disco Livre",
  "network_sent"      = "Rede Envia",
  "network_received"  = "Rede Rec",
  "package_drop_total"= "Drop Pacq"
)

cor_df$Var1 <- factor(cor_df$Var1, levels = cols_num, labels = nomes_rotulos)
cor_df$Var2 <- factor(cor_df$Var2, levels = rev(cols_num), labels = rev(nomes_rotulos))

#Desenhar o Heatmap
#quanto mais perto de 1 apresenta uma correlação possitiva forte
#quanto mais perto de -1 apresenta uma correlação negativa forte
#quanto mais perto de 0 ausencia de correlação
ggplot(cor_df, aes(x = Var1, y = Var2, fill = value)) +
  geom_tile(color = "white") +
  geom_text(aes(label = sprintf("%.2f", value)), color = "white", fontface = "bold", size = 3.5) +
  scale_fill_gradient2(low = "#3498db", mid = "#f1c40f", high = "#e74c3c", midpoint = 0, limit = c(-1, 1)) +
  labs(
    title = "Matriz de Correlação das Métricas",
    x = "",
    y = "",
    fill = "Correlação"
  ) +
  theme_minimal()
#A matriz de correlação confirma estatisticamente que a ingestão 
#de telemetria de rede é o principal fator gerador de estresse no 
#sistema MDM. O volume de dados recebidos apresenta altíssima correlação 
#positiva com o uso de CPU (0,96) e com a perda de pacotes (0,98), 
#evidenciando que o gargalo de desempenho ocorre na camada de 
#processamento e na fila de entrada durante picos de demanda.
