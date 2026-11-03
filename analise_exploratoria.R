    library(ggplot2)
    library(dplyr)
    library(corrplot)
    
    
    dados_completos <- rbind(`0a.ff.c6.8b.86.e1..27.10.2026.02.27.20a`, `0a.ff.c6.8b.86.e1..27.10.2026.02.02.39b`,
                             `0a.ff.c6.8b.86.e1..27.10.2026.01.25.01c`)
    
    dados_completos$created_at <- as.POSIXct(
      as.character(dados_completos$created_at), 
      format = "%d/%m/%Y %H:%M:%S"
    )
    dados_completos$instancia_id <- factor(dados_completos$instancia_id)
    
    # 3. Paleta de cores baseada na quantidade de instâncias
    num_grupos <- length(unique(dados_completos$instancia_id))
    cores_instancia <- c("#2ecc71", "#3498db", "#e74c3c", "#9b59b6", "#f1c40f")[1:num_grupos]
    
    
    # --- GRÁFICO 1: Boxplot de CPU por Instância ---
    ggplot(dados_completos, aes(x = instancia_id, y = cpu_use_percent, fill = instancia_id)) +
      geom_boxplot() +
      scale_fill_manual(values = cores_instancia) +
      labs(
        title = "Distribuição do Uso de CPU por Instância (%)",
        x = "ID da Instância",
        y = "Uso de CPU (%)",
        fill = "Instância"
      ) +
      theme_minimal()
    
    
    # --- GRÁFICO 2: Ingestão de Telemetria no Tempo ---
    ggplot(dados_completos, aes(x = created_at, y = network_received, color = instancia_id, group = instancia_id)) +
      geom_line(linewidth = 0.8) +
      geom_point(size = 1.8) +
      scale_color_manual(values = cores_instancia) +
      labs(
        title = "Ingestão de Dados em Tempo Real (network_received)",
        x = "Horário de Coleta",
        y = "Dados Recebidos (MB)",
        color = "Instância"
      ) +
      theme_minimal()
    
    
    # --- GRÁFICO 3: Impacto da Ingestão de Telemetria na CPU ---
    ggplot(dados_completos, aes(x = network_received, y = cpu_use_percent, color = instancia_id)) +
      geom_point(size = 2.5, alpha = 0.8) +
      geom_smooth(aes(group = 1), method = "lm", se = FALSE, color = "gray40", linetype = "dashed") +
      scale_color_manual(values = cores_instancia) +
      labs(
        title = "Impacto da Ingestão de Telemetria no Uso de CPU",
        x = "Rede Recebida (MB)",
        y = "Uso de CPU (%)",
        color = "Instância"
      ) +
      theme_minimal()
    
    
    # --- GRÁFICO 4: Matriz de Correlação com corrplot ---
    
    # 1. Selecionar colunas numéricas válidas
    cols_num <- c("cpu_use_percent", "ram_free_gb", "network_sent", "network_received", "containers_qnt")
    
    # 2. Calcular matriz de correlação
    cor_mat <- cor(dados_completos[, cols_num], use = "complete.obs")
    
    # 3. Definir rótulos legíveis para a matriz
    nomes_rotulos <- c("CPU (%)", "RAM Livre (GB)", "Rede Env (MB)", "Rede Rec (MB)", "Qtd Contêineres")
    rownames(cor_mat) <- nomes_rotulos
    colnames(cor_mat) <- nomes_rotulos
    
    # 4. Plotar a matriz completa (removido o type = "upper")
    corrplot(cor_mat, 
             method = "circle", 
             order = "hclust", 
             addCoef.col = "black", # Adiciona os valores numéricos de correlação
             tl.col = "black", 
             tl.srt = 45,           # Rotação dos rótulos
             col = colorRampPalette(c("#3498db", "white", "#e74c3c"))(200),
             title = "Matriz de Correlação Completa das Métricas do Sistema",
             mar = c(0, 0, 2, 0))
    
    
    # --- REGRESSÃO MÚLTIPLA CORRIGIDA (Com Interação) ---
    
    dados_completos$cenario_cont <- factor(dados_completos$containers_qnt)
    
    # 1. Ajustar o modelo permitindo inclinações diferentes para cada cenário de contêineres
    modelo_multiplo <- lm(cpu_use_percent ~ ram_free_gb + cenario_cont  , data = dados_completos)
    summary(modelo_multiplo)
    
    num_cenarios <- length(unique(dados_completos$cenario_cont))
    cores_cenario <- c("#2ecc71", "#3498db", "#e74c3c", "#9b59b6", "#f1c40f")[1:num_cenarios]
    
    # 2. Atualizar os valores preditos no dataframe
    dados_completos$predito <- predict(modelo_multiplo)
    
    ggplot(dados_completos, aes(x = ram_free_gb, y = cpu_use_percent, color = cenario_cont)) +
      geom_point(size = 2.5, alpha = 0.6) + 
      geom_line(aes(y = predito), linewidth = 1.2) + 
      scale_color_manual(values = cores_cenario) + 
      labs(
        title = "Regressão Múltipla: Impacto da RAM Livre no Uso de CPU",
        subtitle = "Ajuste com linhas independentes por cenário de contêineres",
        x = "RAM Livre (GB)",
        y = "Uso de CPU (%)",
        color = "Contêineres"
      ) +
      theme_minimal()
    
    
    
    
    # --- GRÁFICO 5: Evolução do Uso de CPU por Carga (Contêineres) ---
    ggplot(dados_completos, aes(x = cenario_cont, y = cpu_use_percent, fill = cenario_cont)) +
      geom_violin(alpha = 0.5, scale = "width") +
      geom_boxplot(width = 0.2, color = "black", alpha = 0.7, outlier.shape = NA) +
      scale_fill_manual(values = cores_cenario) +
      labs(
        title = "Custo Computacional: Uso de CPU por Carga de Contêineres",
        subtitle = "Distribuição densa mostrando o impacto do escalonamento",
        x = "Quantidade de Contêineres",
        y = "Uso de CPU (%)",
        fill = "Contêineres"
      ) +
      theme_minimal()
    
    #A linha está praticamente zerada na base. Isso indica o estado 
    #ocioso (idle) do sistema, provando que sem contêineres rodando 
    #o consumo de processamento é nulo ou próximo de zero, servindo 
    #como linha de base perfeita.
    
    
    #Cenário de 10 contêineres (vermelho): Mostra um salto expressivo
    #e uma alta dispersão. A mediana sobe para cerca de 15%, 
    #mas a cauda longa do violino estica-se até ultrapassar os 70% de CPU. 
    #Isso revela que sob carga máxima o sistema sofre picos severos de processamento, 
    #demonstrando claramente a não-linearidade do custo computacional conforme escalamos os contêineres
    
    
    # --- GRÁFICO 6: Saturação de Memória RAM Livre por Cenário ---
    ggplot(dados_completos, aes(x = cenario_cont, y = ram_free_gb, fill = cenario_cont)) +
      geom_boxplot() +
      scale_fill_manual(values = cores_cenario) +
      labs(
        title = "Saturação de Recursos: RAM Livre por Cenário de Carga",
        subtitle = "Comportamento da memória disponível conforme os contêineres sobem",
        x = "Quantidade de Contêineres",
        y = "RAM Livre (GB)",
        fill = "Contêineres"
      ) +
      theme_minimal()
    