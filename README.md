# MegaSena Lab
### Probabilidade, simulação e economia das loterias

**ALEA | Applied Research & Analytics**

[**Abrir o aplicativo interativo**](https://connect.posit.cloud/fernandobsabino/content/01a2b026-b40a-4811-fa58-0fcf80e693ef)

## Sobre o projeto

Por que milhões de pessoas apostam na Mega-Sena, mesmo sabendo que
a probabilidade de ganhar é extremamente pequena?

O MegaSena Lab é um projeto de pesquisa, experimentação e divulgação
científica dedicado à análise da Mega-Sena sob as perspectivas da
probabilidade, da estatística e da economia.

O projeto combina ferramentas interativas, simulações computacionais
e análise de dados para investigar as chances de ganhar, o comportamento
dos apostadores e a divisão dos prêmios.

A chance de acertar a Sena com uma aposta simples é de 1 em 50.063.860.
Mas compreender uma loteria envolve mais do que calcular probabilidades:
também exige analisar decisões, incentivos, riscos e escolhas individuais.

O MegaSena Lab não prevê resultados nem identifica combinações com
maior probabilidade de serem sorteadas. Seu objetivo é explorar
probabilisticamente e economicamente diferentes aspectos das loterias.

## O que você pode explorar

### Probabilidades
- Probabilidades de acerto.
- Número de combinações possíveis.
- Probabilidade de acertar a Sena, a Quina e a Quadra.

### Simulações
- Experimentos computacionais com apostas.
- Frequências de acertos em cenários simulados.
- Comportamento dos resultados ao longo de múltiplos concursos.

### Prêmios e rateio
- Divisão do prêmio entre diferentes ganhadores.
- Efeito do número de ganhadores sobre o valor individual recebido.
- Simulação de cenários de premiação.

### Economia das loterias
- Valor esperado e custo da aposta.
- Decisões sob incerteza.
- Relação entre probabilidades, risco e comportamento dos apostadores.

## Pesquisa empírica: o efeito aniversário

Uma das linhas de investigação do projeto examina se combinações
sorteadas com maior quantidade de dezenas entre 1 e 31 estão associadas
a um número maior de ganhadores da Sena.

A hipótese parte da possibilidade de que datas pessoais, como dias
e meses de nascimento, influenciem as escolhas dos apostadores,
concentrando apostas nas dezenas de 1 a 31.

Essa concentração não altera a probabilidade de uma combinação ser
sorteada, mas pode afetar a divisão do prêmio caso ela seja vencedora.

### Resultados exploratórios

Na análise dos concursos de 2009 a 2026, cada dezena sorteada entre 
1 e 31, em substituição a uma dezena entre 32 e 60, está associada
a aproximadamente 26% mais ganhadores por aposta equivalente.

O resultado é consistente com a hipótese de que combinações com mais
dezenas entre 1 e 31 sejam mais populares entre os apostadores. Como
não observamos diretamente as combinações efetivamente apostadas, essa
interpretação deve ser considerada com cautela.

### Desenho metodológico

- Unidade de observação: concurso.
- Variável dependente: número de ganhadores da Sena.
- Variável principal: quantidade de dezenas sorteadas entre 1 e 31.
- Exposição: volume estimado de apostas equivalentes.
- Controles: ano e indicador de Mega da Virada.
- Modelos: regressão de Poisson e binomial negativa.

A especificação é exploratória e busca identificar associações
condicionais entre as características dos resultados sorteados
e o número de ganhadores.

## Dados e fontes

Os dados são obtidos diretamente do Portal de Loterias da CAIXA:

https://servicebus2.caixa.gov.br/portaldeloterias/api/megasena

Também utiliza o endereço de consulta dos resultados pelo número do concurso:

`/megasena/{numero}`

O endpoint não constitui uma API formalmente documentada e pode sofrer
alterações. Os arquivos JSON originais são armazenados em `dados/raw`,
permitindo auditoria e retomada da coleta sem baixar novamente os concursos
já armazenados.

## Como reproduzir

O projeto foi desenvolvido em R e pode ser executado no RStudio.

Instale as dependências:

```r
install.packages(c(
  "httr2", "jsonlite", "dplyr", "purrr", "tibble",
  "stringr", "readr", "tidyr", "lubridate",
  "ggplot2", "MASS", "broom"
))
```

## Como citar

da Silva, Fernando B. Sabino (2026). *MegaSena Lab: Probabilidade, simulação e economia das loterias*. ALEA | Applied Research & Analytics.

Repositório: https://github.com/fsabino-quant/MegaSena-Lab

## Autor

**Fernando B. Sabino**

Professor de Economia e Estatística  
Universidade Federal do Rio Grande do Sul (UFRGS)

- [Página institucional – FCE/UFRGS](https://www.ufrgs.br/fce/fernando-augusto-boeira-sabino-da-silva/)
- [GitHub](https://github.com/fsabino-quant)

**ALEA | Applied Research & Analytics**