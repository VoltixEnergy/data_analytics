set.seed(42)
n <- 200


opcoes_mdm <- c("database", "core processing")

opcoes_servidores <- c("srv-01", "srv-02", "srv-03", "srv-04", "srv-05",
                       "srv-06", "srv-07", "srv-08", "srv-09", "srv-10")

# Gera a amostragem aleatória com reposição para compor as 200 linhas
df_voltix <- data.frame(
  servidor = sample(opcoes_servidores, size = n, replace = TRUE),
  data = Sys.Date(),
  tipo = sample(opcoes_mdm, size = n, replace = TRUE),
  processos_ativos = round(rnorm(n = n, mean = 200, sd = 20)),
  uso_cpu = round(rnorm(n = n, mean = 50, sd = 20)),
  uso_disco = round(rnorm(n = n, mean = 50, sd = 20)),
  uso_ram = round(rnorm(n = n, mean = 50, sd = 20))
  
)

# Visualizar as primeiras linhas
head(df_voltix)

plot(as.factor(df_voltix$servidor), df_voltix$processos_ativos,
     main = "Grafico de distribuição de processos por servidor",
     xlab = "Servidores",
     ylab = "Processos ativos",
     col = as.factor(df_voltix$servidor))
