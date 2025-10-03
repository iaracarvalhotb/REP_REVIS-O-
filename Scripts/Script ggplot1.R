library(ggplot2)
library(dplyr)
library(tidyr)
library(terra)
set.seed(123

# Dados ecológicos simples (n = 100)
n <- 100
ecol <- tibble::tibble(
  parcela    = paste0("P", sprintf("%03d", sample(1:60, n, replace = TRUE))),
  habitat    = sample(c("Floresta", "Matriz"), n, replace = TRUE, prob = c(0.65, 0.35)),
  tratamento = sample(c("Controle", "Impacto"), n, replace = TRUE),
  gradiente  = scales::rescale(rnorm(n, mean = 0.25, sd = 0.18), to = c(0, 1)),
  riqueza    = rpois(n, lambda = 8 + 10*gradiente + ifelse(habitat == "Floresta", 2, 0)),
  biomassa   = rlnorm(n, meanlog = 2 + 0.5*gradiente + ifelse(tratamento == "Impacto", -0.2, 0), sdlog = 0.35),
  mes        = sample(1:12, n, replace = TRUE)
)

# Tabelas auxiliares para joins
traits <- tibble::tibble(
  especie = c("sp1","sp2","sp3","sp4"),
  altura_max_m = c(30, 12, 22, 7),
  dens_madeira = c(0.55, 0.40, 0.62, 0.35)
)         

# Pontos e rasters sintéticos mínimos (para treinar terra sem downloads externos)
r_template <- rast(nrows=40, ncols=40, xmin=-40, xmax=-39, ymin=-13, ymax=-12, crs="EPSG:4326")
values(r_template) <- runif(ncell(r_template), 18, 28) # "temperatura"
poly_bbox <- as.polygons(ext(r_template), crs=crs(r_template))
pts_demo  <- vect(cbind(runif(10, -39.9, -39.1), runif(10, -12.9, -12.1)), type="points", crs=crs(r_template))

# Scatter plot - gráfico de dispersão 
# indicando os dados e a estética do gráfico 
ggplot(ecol, aes(x = gradiente, y = biomassa, color = habitat)) +
  geom_point(alpha = 0.8, size = 3) + #definindo a estética dos pontos, função geom
  geom_smooth(method = "lm", se = FALSE, linewidth = 1) + #geom_smooth = ajuste estatistico dos dados que indica a relação entre as variaveis x e y; method = modelo linear, uma linha que se ajuste aos pontos, se = false: nao adiciona erro padrão ou intervalo de confiança; linewidth define a espessura da linha
  labs(
    title = "Relação entre Biomassa e Gradiente Ambiental",
    subtitle = "Colorido por Tipo de Habitat",
    x = "Gradiente Ambiental (0 a 1)",
    y = "Biomassa (unidades log-normais)",
    color = "Tipo de Habitat" # Rótulo da legenda
  ) +
  #labs adiciona titulo e rotulos 
  # Aplica um tema limpo (clássico ou minimalista são boas opções)
  theme_minimal() + #aplica um tema 
  theme(
    plot.title = element_text(face = "bold", size = 16),
    axis.title = element_text(size = 12),
    legend.title = element_text(face = "bold")
  ) #personaliza o tema 
  
  