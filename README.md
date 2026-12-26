# Mega-Sena: teste empírico do efeito aniversário
**ALEA | Applied Research & Analytics**

## Pergunta
Combinações sorteadas com mais dezenas entre 1 e 31 estão associadas a um número maior de ganhadores da Sena?

## Desenho inicial
- Unidade de observação: concurso.
- Dependente: número de ganhadores da Sena.
- Variável principal: quantidade de dezenas sorteadas entre 1 e 31.
- Controles iniciais: apostas equivalentes (arrecadação / preço, como offset), ano e indicador de Mega da Virada.
- Modelos: Poisson e binomial negativa.
- Interpretação: associação condicional, não causalidade.

## Fonte
A coleta utiliza o endpoint público do Portal de Loterias da CAIXA:
`https://servicebus2.caixa.gov.br/portaldeloterias/api/megasena`
e a rota por concurso `/megasena/{numero}`. A rota é utilizada publicamente, mas não é uma API formalmente documentada; pode mudar. O projeto salva os JSONs brutos para auditoria e permite retomar a coleta.

## Como executar
No RStudio, abra a pasta do projeto e execute:
```r
install.packages(c("httr2", "jsonlite", "dplyr", "purrr", "tibble",
                   "stringr", "readr", "tidyr", "lubridate",
                   "ggplot2", "MASS", "broom"))
source("00_executar_tudo.R")
```

Antes de usar os resultados, confira a tabela `PRECOS` em `00_config.R`. Se você já rodou a versão anterior, apague `dados/raw` para baixar os JSONs originais.

## Limitações metodológicas importantes
1. `n_aniversario` é uma proxy grosseira de popularidade. Não observamos as combinações efetivamente apostadas.
2. Arrecadação não é número exato de apostas simples: há apostas múltiplas, bolões, mudanças tarifárias e diferentes canais.
3. Número de ganhadores depende do volume total de apostas e da distribuição das escolhas dos apostadores.
4. Mega da Virada e concursos especiais podem ter regras e comportamento de demanda diferentes.
5. Testes de frequências das dezenas não demonstram capacidade preditiva.
6. A especificação é exploratória. Para uma análise causal, precisaríamos de dados mais detalhados de vendas por combinação ou estratégia de identificação convincente.
7. A normalização dos campos do JSON pode exigir adaptação caso a CAIXA altere o esquema. O script deve parar diante de campos inesperados.

## Próximas extensões
- Conferir o esquema JSON e a consistência dos dados por período.
- Construir proxy de quantidade de combinações simples equivalentes a partir da arrecadação e tarifa vigente.
- Modelar separadamente concursos regulares e Mega da Virada.
- Adicionar variáveis de popularidade além de 1–31: sequências, múltiplos, padrões visuais e número 7.
- Testar especificações alternativas e sensibilidade a concursos extremos.
