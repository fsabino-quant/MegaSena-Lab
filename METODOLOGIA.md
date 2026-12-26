# Nota metodológica

## Hipótese
Se apostadores escolhem números de aniversário com maior frequência, sorteios com mais dezenas no intervalo 1–31 podem apresentar mais apostas vencedoras na Sena, mantidas constantes condições observáveis.

## Problema de identificação
O número de ganhadores é função de (i) quantidade de apostas, (ii) distribuição das apostas entre as combinações e (iii) regras de rateio. A arrecadação mede receita, não diretamente o número de combinações simples independentes. Logo, controlar por arrecadação reduz, mas não elimina, o problema de exposição.

## Distribuição teórica de dezenas de aniversário
Sob sorteio uniforme de 6 dezenas sem reposição entre 60, a quantidade K de dezenas entre 1 e 31 segue:
`K ~ Hipergeométrica(N=60, M=31, n=6)`.
Essa distribuição descreve o sorteio, não as escolhas dos apostadores.

## Modelo inicial
`G_t | X_t ~ Poisson(mu_t)`
`log(mu_t) = beta0 + beta1 K_t + log(Arrecadacao_t / preco_t) + efeitos de ano + indicador da Virada`

O último termo de volume é um offset (coeficiente fixo em 1). Como sensibilidade, o coeficiente também é estimado livremente.

A hipótese de interesse é beta1 > 0. O modelo binomial negativo será usado se houver sobredispersão.

## Interpretação
Mesmo com beta1 positivo e estatisticamente significativo, a conclusão adequada será “associação compatível com a hipótese”, não “prova de que datas causam mais ganhadores”. A evidência mais direta exigiria dados de vendas por combinação.
