### Aula Fatos Estilizados - ACIEPE Séries Temporais Financeiras
### Código atualizado e corrigido

# 1. Instalação e carregamento de pacotes
# install.packages("BatchGetSymbols")
# install.packages("rugarch")
# install.packages("tidyverse")
# install.packages("ggthemes")
# install.packages("cowplot")

library(BatchGetSymbols) 
library(rugarch)
library(tidyverse)
library(ggthemes) 
library(cowplot)

# Limpar o diretório de trabalho do R
rm(list=ls())

# 2. Definição dos Tickers (Identificadores)
# Utilizaremos as ações de maior liquidez e peso do Ibovespa
tickers = c('EQTL3.SA', 'PETR4.SA', 'VALE3.SA', 'WEGE3.SA','EMBR3.SA',
            'CSNA3.SA', 'USIM5.SA','TOTS3.SA','ABEV3.SA','LREN3.SA','CIEL3.SA',
            'RADL3.SA', 'RENT3.SA', 'MDIA3.SA','EZTC3.SA', 'FLRY3.SA','OIBR3.SA','CVCB3.SA')

# 3. Importação dos Dados com BatchGetSymbols
# Atenção: O BatchGetSymbols tem um cache local automático. A primeira vez
# que rodar vai demorar, as próximas serão super rápidas.
assets <- BatchGetSymbols(tickers,
                          first.date = '2014-01-01',
                          last.date = Sys.time(),
                          type.return = "log", # Retorno logarítmico (contínuo)
                          freq.data = "daily",
                          cache.folder = file.path(tempdir(), 'BGS_Cache'))

# O BatchGetSymbols retorna uma lista. O elemento [[2]] contém o data.frame com os preços.
df.assets <- assets[[2]]

# 4. Visualização inicial dos dados consolidados
glimpse(df.assets)

# 5. Filtragem: Selecionando apenas a PETR4.SA para análise gráfica
petro <- df.assets %>% 
  filter(ticker == 'PETR4.SA') %>%
  # Limpar possíveis NAs gerados na primeira linha do retorno
  drop_na(ret.closing.prices)

# 6. Geração dos Gráficos (Baseados nos Fatos Estilizados)

# Gráfico 1: Preços de Fechamento Históricos
p <- ggplot(petro, aes(x = ref.date, y = price.close)) + 
  geom_line(color='#006600') +
  labs(x = "", y = 'Preço Fechamento', title = "Cotação Diária da PETR4",
       subtitle = "Período: de 02/01/2014 ao momento atual", 
       caption = "Fonte: Yahoo Finance via BatchGetSymbols") +
  theme_economist()

# Criando um subset limpo apenas com retornos
daily_returns <- petro %>% 
  select(ref.date, ticker, ret.closing.prices)

# Gráfico 2: Retornos Diários (Volatility Clustering)
plot.returns <- ggplot(daily_returns) +
  geom_line(aes(x = ref.date, y = ret.closing.prices), color='#006600') +
  labs(x = "", y = 'Retornos', title = "Retornos da PETR4",
       subtitle = "Período: de 02/01/2014 ao momento atual", 
       caption = "Fonte: Yahoo Finance") +
  theme_economist()

# Gráfico 3: Retornos Absolutos
plot.volatility <- ggplot(daily_returns) +
  geom_line(aes(x = ref.date, y = abs(ret.closing.prices)), color='#006600') +
  labs(x = "", y = 'Retornos absolutos', title = "Retornos abs da PETR4",
       subtitle = "Período: de 02/01/2014 ao momento atual", 
       caption = "Fonte: Yahoo Finance") +
  theme_economist()

# Gráfico 4: QQ-Plot (Evidência de Caudas Pesadas / Heavy Tails)
qqplot <- ggplot(daily_returns, aes(sample = ret.closing.prices)) + 
  stat_qq() + 
  stat_qq_line() +
  labs(x = "Teórico", y = 'Amostra', title = "QQplot",
       subtitle = "Retornos diários da PETR4.SA", 
       caption = "Fonte: Elaborado a partir de dados Yahoo Finance") +
  theme_economist()

# Gráfico 5: Histograma vs Curva Normal (Leptocurtose)
histogram <- ggplot(daily_returns) +
  geom_histogram(aes(x = ret.closing.prices, y = after_stat(density)),
                 color = "white", fill = "Dark grey", linetype = "solid", alpha = 0.8, bins = 50) +
  geom_density(aes(x = ret.closing.prices, y = after_stat(density)), color = "black") + 
  labs(x = "", y = 'Densidade', title = "Histograma de Retornos",
       subtitle = "Retornos diários da PETR4.SA vs Normal", 
       caption = "Fonte: Elaborado a partir de dados Yahoo Finance") +
  theme_economist()

# 7. Renderização do Painel Completo
cowplot::plot_grid(plot.returns, qqplot, plot.volatility, histogram, nrow = 2)