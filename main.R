# install.packages(c("pdftools","tm","wordcloud","packcircles",
#                     "topicmodels","tidytext"))

library(pdftools)
library(tm)
library(wordcloud)
library(ggplot2)
library(packcircles)
library(tidyverse)
library(topicmodels)
library(tidytext)
library(viridis)
library(ggforce)

# Defina o caminho da sua pasta com os PDFs
pasta_pdfs <- "C:\\\\Users\\\\madra\\\\OneDrive\\\\Documentos\\\\artigos_pdf"

# Número de tópicos principais para identificar
n_topicos <- 10

# Palavras a remover (adicione palavras específicas do seu campo)
stopwords_custom <- c(
  stopwords("pt"), 
  stopwords("en"),
  "pode", "ser", "sobre", "ainda", "assim", "foi", "entre", "apenas",
  "figura", "tabela", "et", "al", "pp", "doi", "http", "https", "www",
  "fig","fernandes","da silva","da","silva","httpsdoiorg","data","paulo","são",
  "samples","zambuzzi","ferreira","usa","used","crossref","however"
)

# Função para ler todos os PDFs
ler_pdfs <- function(pasta) {
  arquivos <- list.files(pasta, pattern = "\\.pdf$", full.names = TRUE)
  
  dados <- map_df(arquivos, function(arquivo) {
    tryCatch({
      texto <- pdf_text(arquivo)
      texto_completo <- paste(texto, collapse = " ")
      
      tibble(
        arquivo = basename(arquivo),
        texto = texto_completo
      )
    }, error = function(e) {
      message("Erro ao ler: ", basename(arquivo))
      return(NULL)
    })
  })
  
  return(dados)
}

# Função para preprocessar texto
preprocessar_texto <- function(texto) {
  texto %>%
    tolower() %>%
    removePunctuation() %>%
    removeNumbers() %>%
    stripWhitespace() %>%
    removeWords(stopwords_custom)
}

cat("Lendo PDFs...\n")
dados <- ler_pdfs(pasta_pdfs)

cat("Total de artigos lidos:", nrow(dados), "\n\n")

# Preprocessar textos
dados <- dados %>%
  mutate(texto_limpo = map_chr(texto, preprocessar_texto))

# Criar corpus
corpus <- Corpus(VectorSource(dados$texto_limpo))

# Criar matriz documento-termo
dtm <- DocumentTermMatrix(corpus)

# Remover termos muito raros (aparecem em menos de 2 documentos)
dtm <- removeSparseTerms(dtm, 0.99)

cat("Dimensões da matriz documento-termo:", dim(dtm), "\n\n")

cat("Executando modelagem de tópicos LDA...\n")

# Modelo LDA
lda_model <- LDA(dtm, k = n_topicos, control = list(seed = 1234))

# Extrair tópicos
topicos <- tidy(lda_model, matrix = "beta")

# Top termos por tópico
top_termos <- topicos %>%
  group_by(topic) %>%
  top_n(10, beta) %>%
  ungroup() %>%
  arrange(topic, -beta)

# Nomear tópicos baseado nos principais termos
nomes_topicos <- top_termos %>%
  group_by(topic) %>%
  summarise(nome = paste(term[1:3], collapse = "-")) %>%
  pull(nome)

cat("\nTópicos identificados:\n")
for(i in 1:n_topicos) {
  cat(sprintf("Tópico %d: %s\n", i, nomes_topicos[i]))
}

# Atribuir cada documento ao tópico mais provável
doc_topicos <- tidy(lda_model, matrix = "gamma")

doc_topicos_principais <- doc_topicos %>%
  group_by(document) %>%
  top_n(1, gamma) %>%
  ungroup()

# Adicionar informação de tópico aos dados originais
dados <- dados %>%
  mutate(doc_id = row_number()) %>%
  left_join(
    doc_topicos_principais %>% 
      mutate(doc_id = as.numeric(document)),
    by = "doc_id"
  ) %>%
  mutate(topico_nome = nomes_topicos[topic])

cat("\nCriando Word Cloud...\n")

# Calcular frequência de termos
freq <- colSums(as.matrix(dtm))
freq <- sort(freq, decreasing = TRUE)

# Criar word cloud
png("wordcloud_geral.png", width = 1200, height = 800, res = 150)
par(bg = "white")
wordcloud(
  words = names(freq),
  freq = freq,
  max.words = 100,
  random.order = FALSE,
  colors = viridis::viridis(8),
  scale = c(4, 0.5)
)
title(main = "Word Cloud - Todos os Artigos", cex.main = 1.5)
dev.off()


cat("\nCriando Circle Pack...\n")

# Preparar dados para circle pack
dados_circlepack <- dados %>%
  group_by(topico_nome) %>%
  summarise(
    n_artigos = n(),
    artigos = list(arquivo)
  ) %>%
  ungroup()

# Expandir para ter um círculo por artigo
dados_expandidos <- dados_circlepack %>%
  unnest(artigos) %>%
  mutate(
    id = row_number(),
    value = 1
  )

# Criar estrutura hierárquica para packcircles
# Primeiro calcular círculos para grupos (tópicos)
grupos <- dados_circlepack %>%
  mutate(value = n_artigos)

packing_grupos <- circleProgressiveLayout(grupos$value, sizetype = 'area')
packing_grupos$topico <- grupos$topico_nome

# Agora calcular círculos para artigos dentro de cada grupo
dados_plot <- data.frame()

for(i in 1:nrow(grupos)) {
  artigos_topico <- dados %>%
    filter(topico_nome == grupos$topico_nome[i])
  
  if(nrow(artigos_topico) > 0) {
    packing_artigos <- circleProgressiveLayout(
      rep(1, nrow(artigos_topico)), 
      sizetype = 'area'
    )
    
    # Escalar e posicionar dentro do círculo do grupo
    escala <- packing_grupos$radius[i] * 0.8
    packing_artigos$x <- packing_artigos$x * escala / max(packing_artigos$x) + 
                         packing_grupos$x[i]
    packing_artigos$y <- packing_artigos$y * escala / max(packing_artigos$y) + 
                         packing_grupos$y[i]
    packing_artigos$radius <- packing_artigos$radius * escala / max(packing_artigos$radius)
    
    temp <- data.frame(
      x = packing_artigos$x,
      y = packing_artigos$y,
      r = packing_artigos$radius,
      topico = grupos$topico_nome[i],
      arquivo = artigos_topico$arquivo,
      tipo = "artigo"
    )
    
    dados_plot <- rbind(dados_plot, temp)
  }
}

# Adicionar círculos dos grupos
grupos_plot <- data.frame(
  x = packing_grupos$x,
  y = packing_grupos$y,
  r = packing_grupos$radius,
  topico = packing_grupos$topico,
  arquivo = "",
  tipo = "grupo"
)

dados_plot <- rbind(dados_plot, grupos_plot)

# Criar o gráfico
p <- ggplot(dados_plot) +
  # Círculos dos grupos (fundo)
  geom_circle(
    data = filter(dados_plot, tipo == "grupo"),
    aes(x0 = x, y0 = y, r = r, fill = topico),
    alpha = 0.3,
    color = "white",
    size = 2
  ) +
  # Círculos dos artigos
  geom_circle(
    data = filter(dados_plot, tipo == "artigo"),
    aes(x0 = x, y0 = y, r = r, fill = topico),
    alpha = 0.7,
    color = "white",
    size = 0.5
  ) +
  # Labels dos tópicos
  geom_text(
    data = filter(dados_plot, tipo == "grupo"),
    aes(x = x, y = y, label = paste0(topico, "\n(", 
        table(dados$topico_nome)[topico], " artigos)")),
    size = 4,
    fontface = "bold",
    color = "black"
  ) +
  scale_fill_viridis_d(option = "plasma") +
  coord_equal() +
  theme_void() +
  theme(
    legend.position = "none",
    plot.title = element_text(size = 16, face = "bold", hjust = 0.5),
    plot.subtitle = element_text(size = 12, hjust = 0.5, margin = margin(b = 20))
  ) +
  labs(
    title = "Circle Pack - Artigos Agrupados por Tópicos",
    subtitle = sprintf("Total: %d artigos em %d tópicos principais", 
                      nrow(dados), n_topicos)
  )

# Salvar
ggsave("circlepack_topicos.png", p, width = 14, height = 10, dpi = 300)