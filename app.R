# MegaSena Lab v2.0
# Fernando Sabino | ALEA - Applied Research & Analytics
# Requer: shiny. Execute com shiny::runApp()

library(shiny)

TOTAL <- choose(60, 6)
ARQ <- "dados/processed/megasena_modelo.csv"
PRECO_PADRAO <- 6 # conferir/atualizar conforme tarifa vigente da CAIXA

rs <- function(x, d = 2) paste0("R$ ", format(round(x, d), big.mark = ".", decimal.mark = ",", nsmall = d, scientific = FALSE, trim = TRUE))
pct <- function(x, d = 3) paste0(format(round(100 * x, d), big.mark = ".", decimal.mark = ",", nsmall = d), "%")
um_em <- function(p) ifelse(p <= 0, "Impossível", paste0("1 em ", format(round(1 / p), big.mark = ".", decimal.mark = ",", scientific = FALSE)))
prob_hits <- function(n) dhyper(0:n, m = 6, n = 54, k = n)
# Probabilidade de haver ao menos uma combinação premiada na faixa r
prob_faixa <- function(n, r) {
  ks <- 0:n
  sum(dhyper(ks, m=6, n=54, k=n) * (choose(ks, r) * choose(n-ks, 6-r) > 0), na.rm=TRUE)
}

# Modelo simples de utilidade, mantido na área técnica.
utilidade <- function(tipo, W, J, p, preco) {
  if (tipo == "log") {
    f <- function(c) p * log(W - c + J) + (1 - p) * log(W - c) - log(W)
    topo <- W * (1 - 1e-10)
    cmax <- if (f(0) <= 0) 0 else if (f(topo) >= 0) topo else uniroot(f, c(0, topo))$root
    ec <- exp(p * log(W - preco + J) + (1 - p) * log(W - preco))
  } else if (tipo == "linear") {
    cmax <- p * J
    ec <- W - preco + p * J
  } else {
    u <- function(w) w^2
    f <- function(c) p * u(W - c + J) + (1 - p) * u(W - c) - u(W)
    topo <- W * (1 - 1e-10)
    cmax <- if (f(0) <= 0) 0 else if (f(topo) >= 0) topo else uniroot(f, c(0, topo))$root
    ec <- sqrt(p * u(W - preco + J) + (1 - p) * u(W - preco))
  }
  list(cmax = cmax, ec = ec)
}

# Banco de perguntas: raciocínio probabilístico e econômico, sem padrão de respostas binárias.
QUIZ <- list(
  list(q="Um bolão registra 100 combinações simples distintas. Qual é a chance de acertar a Sena em um concurso?", a="100 em 50.063.860", opts=c("1 em 50.063.860","100 em 50.063.860","1 em 500.638,6","Depende do número de cotas"), hint="O total de combinações possíveis é 50.063.860. O bolão cobre 100 delas. As cotas não entram nesse cálculo.", e="A chance é 100/50.063.860. O número de cotas define como custo e prêmio são repartidos, não a chance do conjunto."),
  list(q="Você escolhe seis dezenas entre 1 e 31 por serem datas de aniversário. Qual é a consequência mais plausível?", a="Maior possibilidade de dividir o prêmio", opts=c("Maior chance de sorteio","Menor chance de sorteio","Maior possibilidade de dividir o prêmio","Garantia de prêmio menor"), hint="Pense em duas coisas diferentes: a chance de a combinação ser sorteada e quantas pessoas podem ter escolhido a mesma combinação.", e="Todas as combinações têm a mesma chance. Datas pessoais podem tornar certas escolhas mais populares e aumentar a possibilidade de haver outros ganhadores."),
  list(q="Você faz uma aposta simples três vezes por semana durante 50 anos. Qual é a chance aproximada de acertar ao menos uma Sena?", a="1 em 6.400", opts=c("1 em 64","1 em 640","1 em 6.400","1 em 64.000"), hint="São cerca de 7.800 concursos. Compare com 50 milhões de combinações.", e="7.800 tentativas em 50.063.860 combinações dão cerca de 1 em 6.400."),
  list(q="Uma aposta de 7 dezenas custa sete vezes o preço de uma aposta simples. Quantas vezes maior é a probabilidade de acertar a Sena?", a="7 vezes", opts=c("2 vezes","6 vezes","7 vezes","49 vezes"), hint="A aposta de sete dezenas contém sete grupos distintos de seis. Cada grupo equivale a uma aposta simples.", e="A cobertura e o custo aumentam na mesma proporção: sete vezes. Isso não torna a aposta sete vezes mais eficiente por real gasto."),
  list(q="Duas pessoas registram a mesma combinação no mesmo concurso. Quantas combinações distintas estão cobertas por essas duas apostas?", a="Uma combinação distinta", opts=c("Uma combinação distinta","Duas combinações distintas","Sete combinações distintas","Depende das cotas"), hint="Compare os conjuntos de números escolhidos. Se são exatamente iguais, eles representam resultados diferentes ou repetem a mesma combinação?", e="Há duas apostas registradas, mas apenas uma combinação distinta coberta. Se ela for sorteada, os dois bilhetes dividem o prêmio entre si."),
  list(q="Qual é a possível vantagem de escolher uma combinação menos popular?", a="Reduzir a chance de dividir o prêmio", opts=c("Aumentar a chance de sorteio","Reduzir a chance de dividir o prêmio","Garantir um prêmio maior","Eliminar o risco de não ganhar"), hint="A escolha não muda o mecanismo do sorteio. Pense no que acontece depois de uma combinação ser sorteada: quantos bilhetes podem ter acertado junto com você?", e="Uma combinação menos popular não tem maior chance de ser sorteada. Se vencer, porém, pode haver menos outros ganhadores e uma parcela individual maior."),
  list(q="Um bolão aumenta de 10 para 20 cotas, mas continua comprando as mesmas 100 combinações. O que muda?", a="A participação individual no custo e no prêmio", opts=c("A chance de Sena do bolão","A quantidade de combinações cobertas","A participação individual no custo e no prêmio","A probabilidade de cada combinação"), hint="As combinações compradas permaneceram iguais. O que as cotas repartem entre os participantes?", e="A chance do conjunto continua 100 em 50.063.860. Com o dobro de cotas iguais, cada participante assume uma fração menor do custo e recebe a mesma fração menor de eventual prêmio."),
  list(q="Uma aposta com 8 dezenas contém quantas combinações simples de seis números?", a="28 combinações", opts=c("8 combinações","14 combinações","21 combinações","28 combinações"), hint="Escolher 6 entre 8 é o mesmo que escolher os 2 que ficam de fora. Quantos pares diferentes existem entre 8 números?", e="São 28 combinações simples. Por isso, o custo e a chance de Sena equivalem a 28 apostas simples distintas."),
  list(q="Uma combinação não aparece há 200 concursos. Qual é a sua chance relativa no próximo sorteio?", a="A mesma de qualquer outra combinação", opts=c("Maior, por estar atrasada","Menor, por nunca ter saído","A mesma de qualquer outra combinação","Depende da dezena mais frequente"), hint="Os sorteios são independentes. O histórico altera as 50.063.860 possibilidades do próximo concurso?", e="Cada combinação específica continua com probabilidade 1 em 50.063.860 em cada concurso. Os sorteios são independentes: resultados passados não alteram essa probabilidade."),
  list(q="Imagine um prêmio de R$ 1 bilhão e 500 milhões de apostas espalhadas ao acaso. Quanto vale, em média, a chance na Sena de um bilhete de R$ 6?", a="Cerca de R$ 2", opts=c("Cerca de R$ 2","Cerca de R$ 6","Cerca de R$ 20","Cerca de R$ 200"), hint="Sozinho, você teria R$ 20 por bilhete (1 bilhão dividido por 50 milhões). Mas quantas outras apostas, entre 500 milhões, tenderiam a acertar junto?", e="Há, em média, cerca de dez outras apostas vencedoras. A parcela esperada é perto de 10% do prêmio, e o bilhete vale cerca de R$ 2 na faixa principal."),
  list(q="Bolão A: 50 combinações e 10 cotas. Bolão B: 100 combinações e 40 cotas. Qual tem maior chance de acertar a Sena?", a="O bolão B", opts=c("O bolão A","O bolão B","Os dois têm a mesma chance","Depende de quantas cotas você comprar"), hint="A chance do bolão depende do que foi apostado, não de como foi repartido.", e="B cobre o dobro de combinações. Em compensação, cada cota dele representa uma fatia menor do prêmio."),
  list(q="Com R$ 60, você pode fazer 10 apostas simples sozinho ou comprar 10% de um bolão com 100 combinações. O que o bolão oferece?", a="Mais chance de acertar, com uma fatia menor", opts=c("Mais chance de acertar, com uma fatia menor","A mesma chance, com um prêmio maior","Mais chance de acertar, com o prêmio inteiro","Menos chance, com uma fatia menor"), hint="Compare quantas combinações concorrem em cada caso e quanto do prêmio seria seu.", e="O bolão concorre com 100 combinações em vez de 10, mas você recebe 10% do prêmio. A chance é dez vezes maior e a fatia, dez vezes menor.")
)

css <- "
body{background:#0c1424;color:#e6eef8;font-family:'Segoe UI',system-ui,sans-serif}
.container-fluid{max-width:1180px}.topo{background:linear-gradient(120deg,#13233f,#0f3b3a);border:1px solid #24405f;border-radius:18px;padding:24px 30px;margin:18px 0}
.topo h1{font-size:48px;font-weight:800;margin:0;color:#fff}.topo p{color:#9fe9dc;font-size:17px;margin:5px 0 0}
.navbar{background:#101c30;border:0}.navbar-default .navbar-nav>li>a{color:#c0ccda}.navbar-default .navbar-nav>.active>a,.navbar-default .navbar-nav>.active>a:hover{background:#2dd4bf;color:#06201d;font-weight:700}
.navbar-default .navbar-brand{color:#fff}.well,.panel,.tab-content{background:#121d33;color:#e6eef8;border-color:#29415f}.well{border-radius:12px}
.form-control,.selectize-input,.selectize-dropdown{background:#0c1424!important;color:#e6eef8!important;border-color:#2b4263!important}
.btn{background:#1b3050;color:#e6eef8;border:1px solid #2dd4bf}.btn:hover{background:#2dd4bf;color:#06201d}
.table{color:#e6eef8;background:#162542}.table th{color:#2dd4bf}.table td,.table th{border-color:#2b4263!important}
.metric{background:#162542;border:1px solid #29415f;border-radius:12px;padding:14px;margin:5px 0}.metric b{display:block;color:#2dd4bf;font-size:23px}
.bola{display:inline-flex;width:45px;height:45px;margin:4px;border-radius:50%;align-items:center;justify-content:center;font-weight:800;color:#10203a;background:radial-gradient(circle at 32% 28%,#fff,#dbe4ee 55%,#8fa3b8)}
.small-note{color:#aab8ca;font-size:13px}.section-intro{font-size:16px;color:#c4d0df;line-height:1.55}.callout{border-left:4px solid #2dd4bf;padding:10px 14px;background:#162542;border-radius:5px;margin:12px 0}
.grade{display:grid;grid-template-columns:repeat(10,1fr);gap:4px}.casa{text-align:center;padding:6px 0;border:1px solid #29415f;border-radius:6px}.casa.on{background:#2dd4bf;color:#06201d;font-weight:800}
.shiny-output-error-validation{color:#ffd37a}
#ultimos_acertos,#aposta_tabela{overflow-x:auto}
@media(max-width:600px){.topo h1{font-size:32px}.topo{padding:18px}}
"

AVISO <- div(class="callout small-note", strong("Aviso: "), "projeto independente de pesquisa e educação, sem vínculo com a CAIXA. Não vende apostas, não recomenda números e não incentiva o jogo. Apostas são proibidas para menores de 18 anos. Se o jogo estiver causando problemas, procure ajuda na rede de saúde (SUS/CAPS) ou nos Jogadores Anônimos.")

ui <- navbarPage(
  title = "MegaSena Lab", id = "nav", header = tagList(tags$head(tags$style(HTML(css)))),
  footer = div(class="container-fluid", p(class="small-note", "Projeto educativo, sem vínculo com a CAIXA. Apostas: 18+.")),
  windowTitle = "MegaSena Lab | ALEA",
  tabPanel("Explore",
           fluidRow(column(12, div(class="topo", h1("MegaSena Lab"), p("A probabilidade e a economia por trás da sorte. Entenda as suas chances antes de apostar."), uiOutput("bolas_topo")))),
           tabsetPanel(id="explore_tabs", type="tabs",
                       tabPanel("Comece aqui", br(),
                                h3("A loteria é mais do que escolher seis números"),
                                p(class="section-intro", "Explore o custo de uma aposta, compare probabilidades, teste uma combinação e descubra como bolões e escolhas populares afetam o prêmio."),
                                div(class="callout",
                                    p(class="section-intro", "Imagine uma estrada de cerca de 50 quilômetros. Em algum ponto dela há um único milímetro marcado, e você precisa apontar para ele de primeira, ao acaso. Essa é, aproximadamente, a chance de acertar as seis dezenas da Mega-Sena com uma aposta simples: uma em 50.063.860."),
                                    p(HTML("p = 1 / C(60, 6) = 1 / 50.063.860"))),
                                fluidRow(
                                  column(6, div(class="metric", h4("Monte a sua aposta"), p("Escolha de 6 a 20 dezenas ou peça uma Surpresinha. Veja o custo, as chances e como a aposta teria se saído no histórico."), actionButton("go_aposta", "Montar aposta"))),
                                  column(6, div(class="metric", h4("Entenda os bolões"), p("Divida custos e prêmios sem confundir cotas com chances."), actionButton("go_bolao", "Simular bolão")))
                                ),
                                div(class="callout", strong("Uma ideia fundamental: "), "nenhuma combinação tem maior chance de ser sorteada. O que pode mudar é quantas combinações você compra e, se acertar, com quantas pessoas divide o prêmio."),
                                h4("Aprenda jogando"), actionButton("go_quiz", "Começar desafio dos mitos"), br(), br(), AVISO
                       ),
                       tabPanel("Monte a sua aposta", br(),
                                p(class="section-intro", "Marque de 6 a 20 dezenas ou peça uma Surpresinha. Veja o custo e as chances e compare a aposta com os concursos anteriores."),
                                sidebarLayout(
                                  sidebarPanel(
                                    sliderInput("surpresa_n", "Quantas dezenas na Surpresinha?", 6, 20, 6, 1),
                                    actionButton("surpresa", "Gerar Surpresinha"), br(), br(),
                                    selectizeInput("aposta_dezenas", "Ou escolha as suas dezenas", choices=1:60, selected=1:6, multiple=TRUE, options=list(maxItems=20)),
                                    numericInput("preco_simples", "Preço de uma combinação simples (R$)", PRECO_PADRAO, min=0.01, step=0.5),
                                    actionButton("testar_dezenas", "Comparar com o histórico"),
                                    p(class="small-note", "A Surpresinha sorteia as dezenas ao acaso. O preço deve ser atualizado conforme a tarifa vigente da CAIXA.")),
                                  mainPanel(uiOutput("dezenas_exemplo"), uiOutput("aposta_metricas"), tableOutput("aposta_tabela"), div(class="callout", uiOutput("aposta_explicacao")))
                                ),
                                h3("Como essa aposta teria se saído"),
                                p(class="section-intro", "É uma retrospectiva, não uma previsão."),
                                uiOutput("resultado_historico"), tableOutput("ultimos_acertos"), uiOutput("linha_area")
                       ),
                       tabPanel("Bolão", br(),
                                p(class="section-intro", "Um bolão permite dividir o custo de várias combinações. As cotas dividem também eventual prêmio. Elas não aumentam, por si só, a chance do conjunto."),
                                sidebarLayout(
                                  sidebarPanel(numericInput("bolao_combos", "Combinações simples distintas", 20, min=1, max=500000, step=1), numericInput("bolao_cotas", "Número de cotas iguais", 10, min=1, max=10000, step=1), numericInput("bolao_preco", "Preço por combinação simples (R$)", PRECO_PADRAO, min=0.01), numericInput("bolao_premio", "Prêmio hipotético (R$)", 1000000000, min=0)),
                                  mainPanel(uiOutput("bolao_metricas"), div(class="callout", "A simulação supõe combinações distintas e cotas iguais. Regras reais de bolões, tarifas e divisão devem ser conferidas no comprovante oficial.") )
                                )
                       ),
                       tabPanel("Datas e rateio", br(),
                                p(class="section-intro", "Datas de aniversário e outros números simbólicos podem influenciar as escolhas. Isso não muda a chance de sorteio, mas pode mudar quantas pessoas dividem o prêmio se a combinação sair."),
                                selectizeInput("datas_dezenas", "Monte uma combinação de seis dezenas", choices=1:60, selected=c(5,12,17,24,31,44), multiple=TRUE, options=list(maxItems=6)),
                                uiOutput("datas_resultado"),
                                div(class="callout", strong("A escolha dos números também importa. "), "Muita gente joga datas. Em uma análise dos concursos de 2009 a 2026, cada dezena sorteada de 1 a 12 esteve associada a cerca de 42% mais ganhadores da Sena por aposta do que uma de 32 a 60. Para as de 13 a 31, o aumento foi de 16%. Evitar essas dezenas não aumenta a chance de acertar, mas pode reduzir a divisão do prêmio, caso o improvável aconteça.",
                                    p(class="small-note", "A calculadora acima usa uma versão mais simples, que trata as dezenas de 1 a 31 como um só grupo (cerca de 26% por dezena).")),
                                div(class="callout", strong("Atenção: "), "a popularidade real das combinações não é observada diretamente. A quantidade de dezenas entre 1 e 31 é apenas uma proxy baseada na hipótese de escolha por datas pessoais. Todas as combinações continuam com a mesma probabilidade de sorteio.")
                       ),
                       tabPanel("O preço de apostar", br(),
                                p(class="section-intro", "Todo real apostado deixa de ter outro uso. Veja quanto o mesmo dinheiro acumularia se fosse aplicado. Apostar e poupar não são equivalentes: a loteria oferece uma chance ínfima de um ganho extraordinário."),
                                sliderInput("juro", "Retorno real anual hipotético (%)", 0, 10, 6, 0.5), sliderInput("op_anos", "Anos", 1, 50, 30), numericInput("op_apostas", "Apostas simples por semana", 3, min=0), tableOutput("topor"),
                                div(class="callout", strong("Apostar tem um preço. "), "Um bilhete de R$ 6 em cada um dos três concursos semanais soma R$ 936 por ano. Investido todo ano, durante 30 anos, a 6% ao ano acima da inflação, esse valor chegaria a cerca de R$ 74 mil. Já a chance de acertar a Sena ao menos uma vez apostando por todo esse período seria de apenas uma em 10.700."),
                                div(class="callout", p("Nada disso torna necessariamente irracional comprar um bilhete. Pagar um valor que cabe no orçamento pela diversão de sonhar é uma escolha legítima. Outra coisa é apostar acreditando que a loteria é um caminho provável para enriquecer."),
                                    p(strong("O bilhete compra o direito de sonhar; não é um plano de investimento. Boa sorte na Virada, mas não conte com ela.")))
                       ),
                       tabPanel("Sorteios", br(), actionButton("ant", "Anterior"), actionButton("prox", "Próximo"), actionButton("ult", "Último"), actionButton("alea", "Concurso antigo ao acaso"), h4(textOutput("qual")), fluidRow(column(7, uiOutput("grade")), column(5, h4("Seis dezenas mais frequentes"), p(class="small-note","Sair mais no passado não aumenta a chance futura."), tableOutput("top")))),
                       tabPanel("Desafio dos mitos", br(),
                                p(class="section-intro", "Oito perguntas sorteadas sobre escolhas, probabilidades e rateio, sendo pelo menos duas sobre bolões. Algumas parecem intuitivas, mas será que estão corretas?"),
                                actionButton("novo_quiz", "Sortear novo desafio"), br(), br(), uiOutput("quiz_ui"), actionButton("corrigir_quiz", "Conferir respostas"), br(), br(), uiOutput("quiz_resultado")
                       ),
                       tabPanel("Simulador", br(),
                                p(class="section-intro", "Imagine milhares de pessoas repetindo o mesmo padrão de apostas. O simulador mostra a distribuição de resultados possíveis. Os valores são cenários, não previsões."),
                                sidebarLayout(
                                  sidebarPanel(sliderInput("sim_anos", "Anos jogando", 1, 50, 10), sliderInput("sim_sem", "Concursos por semana", 1, 3, 3), sliderInput("sim_cartoes", "Cartões por concurso", 1, 20, 1), sliderInput("sim_n", "Dezenas por cartão", 6, 20, 6), numericInput("sim_preco", "Preço da combinação simples (R$)", PRECO_PADRAO, min=0.01)),
                                  mainPanel(uiOutput("sim_metricas"), plotOutput("sim_grafico", height=320), p(class="small-note", "Cada barra mostra quantas pessoas ganharam aquele número de vezes (Quadra, Quina ou Sena), sem considerar o valor recebido. Ganhar não significa recuperar o que foi gasto. A simulação supõe cartões com dezenas escolhidas ao acaso.") )
                                )
                       )
           )
  ),
  tabPanel("Laboratório (avançado)", 
           p(class="section-intro", "Área dedicada a análises mais avançadas, com modelos e conceitos que exigem maior familiaridade com probabilidade, estatística e economia."),
           tabsetPanel(type="pills",
                       tabPanel("Dados", br(), fileInput("csv", "Carregar base histórica (CSV)", accept=".csv"), p(class="small-note", "Opcional. A base deve conter concurso, data e as colunas d1 a d6.")),
                       tabPanel("Efeito aniversário", br(), p("Cenário de popularidade: as dezenas associadas a datas podem ser escolhidas com maior frequência. A chance de sorteio não muda; o rateio potencial pode mudar."), selectizeInput("dez", "Escolha seis dezenas", 1:60, c(3,7,11,21,25,30), TRUE, options=list(maxItems=6)), sliderInput("r1", "Popularidade relativa das dezenas 1 a 12", 1, 2, 1.42, 0.01), sliderInput("r2", "Popularidade relativa das dezenas 13 a 31", 1, 2, 1.16, 0.01), numericInput("apostas", "Apostas simples equivalentes no concurso", 5e8, min=0), tableOutput("taniv"), div(class="callout", uiOutput("aniv_texto")), p(class="small-note", "Os parâmetros de popularidade são hipóteses de cenário, não observação direta das combinações vendidas.")),
                       tabPanel("Utilidade esperada", br(), p("Exercício simplificado: considera apenas a Sena, sem rateio, e compara a utilidade esperada da aposta com a riqueza sem apostar."), selectInput("tipo", "Função de utilidade", c("Logarítmica (avessa ao risco)"="log", "Linear (neutra ao risco)"="linear", "Convexa (propensa ao risco)"="convexa")), numericInput("W", "Riqueza inicial (R$)", 50000, min=100), numericInput("J", "Prêmio individual hipotético (R$)", 1e9, min=0), numericInput("custo_util", "Custo da aposta (R$)", PRECO_PADRAO, min=0.01), tableOutput("tutil"), div(class="callout", strong("Como ler: "), "o preço máximo é o que deixa a pessoa indiferente entre apostar e não apostar. O equivalente certo é a riqueza garantida que daria a mesma satisfação que ficar com a aposta. O valor esperado pode ser positivo e, ainda assim, alguém avesso ao risco recusar. O exercício supõe um único ganhador e ignora Quina, Quadra, impostos e o prazer de jogar.")),
                       tabPanel("Histórico e qui-quadrado", br(), plotOutput("ghist", height=380), textOutput("qui"), h4("Teste por blocos de concursos"), tableOutput("qui_blocos"), p(class="small-note", "Blocos de 1.000 concursos (o último reúne o restante). Recorte exploratório: rejeitar a uniformidade em um bloco não indica dependência entre sorteios, não comprova qualquer irregularidade no processo de sorteio e não permite prever dezenas."), textOutput("qui_dezena"), h4("Um sorteio depende do anterior?"), textOutput("dep"))
           )
  ),
  tabPanel("Sobre", br(), h3("MegaSena Lab"), AVISO, p("Projeto de pesquisa, experimentação e divulgação científica sobre probabilidade, estatística e economia das loterias."), p("Desenvolvido por Fernando Sabino, Professor de Economia e Estatística da UFRGS."), p(tags$a(href="https://www.ufrgs.br/fce/fernando-augusto-boeira-sabino-da-silva/", "Página institucional: FCE/UFRGS")), p(tags$a(href="https://github.com/fsabino-quant/MegaSena-Lab", "Código-fonte no GitHub")), p("ALEA | Applied Research & Analytics"), p("O aplicativo não prevê sorteios, não recomenda números e não transforma resultados passados em vantagem futura."))
)

server <- function(input, output, session) {
  # Navegação rápida da página inicial.
  observeEvent(input$go_aposta, updateTabsetPanel(session, "explore_tabs", selected="Monte a sua aposta"))
  observeEvent(input$go_bolao, updateTabsetPanel(session, "explore_tabs", selected="Bolão"))
  observeEvent(input$go_quiz, updateTabsetPanel(session, "explore_tabs", selected="Desafio dos mitos"))
  
  output$dezenas_exemplo <- renderUI({
    n <- length(input$aposta_dezenas); d <- sort(as.integer(input$aposta_dezenas))
    div(tags$b(paste(n, "dezenas selecionadas")), div(lapply(d, function(i) span(class="bola", sprintf("%02d", i)))))
  })
  output$aposta_metricas <- renderUI({
    n <- length(input$aposta_dezenas); shiny::validate(shiny::need(n >= 6, "Escolha pelo menos seis dezenas.")); comb <- choose(n,6); custo <- comb * input$preco_simples
    pS <- comb / TOTAL; pQ <- phyper(4-1, 6, 54, n, lower.tail=FALSE); pQu <- phyper(5-1,6,54,n,lower.tail=FALSE)
    fluidRow(column(4,div(class="metric", "Combinações simples", tags$b(format(comb,big.mark=".",decimal.mark=",")))), column(4,div(class="metric", "Custo total", tags$b(rs(custo)))), column(4,div(class="metric", "Chance de Sena", tags$b(paste0(pct(pS,5), "  (", um_em(pS), ")")))))
  })
  output$aposta_tabela <- renderTable({
    n <- length(input$aposta_dezenas); shiny::validate(shiny::need(n >= 6, "Escolha pelo menos seis dezenas.")); data.frame(Faixa=c("Pelo menos uma Quadra", "Pelo menos uma Quina", "Sena"), Probabilidade=c(pct(prob_faixa(n,4),5), pct(prob_faixa(n,5),5), pct(prob_faixa(n,6),7)), `Chance aproximada`=c(um_em(prob_faixa(n,4)),um_em(prob_faixa(n,5)),um_em(prob_faixa(n,6))), check.names=FALSE)
  })
  output$aposta_explicacao <- renderUI({ n<-length(input$aposta_dezenas); shiny::validate(shiny::need(n >= 6, "Escolha pelo menos seis dezenas.")); k<-choose(n,6); HTML(if (k==1) "<b>O que isso significa?</b> Seis dezenas formam uma única combinação: é a aposta simples. Marcando sete, o mesmo cartão passa a cobrir 7 combinações, com custo e chance de Sena 7 vezes maiores." else sprintf("<b>O que muda?</b> Com %d dezenas, você cobre %s combinações de seis números. A chance de Sena e o custo são %s vezes os da aposta simples.", n, format(k,big.mark=".",decimal.mark=","), format(k,big.mark=".",decimal.mark=","))) })
  
  dados <- reactive({
    f <- if (!is.null(input$csv)) input$csv$datapath else ARQ
    shiny::validate(shiny::need(file.exists(f), "A base histórica não está disponível. Carregue um CSV na aba Laboratório > Dados."))
    d <- tryCatch(read.csv(f, stringsAsFactors=FALSE), error=function(e) NULL)
    shiny::validate(shiny::need(!is.null(d), "Não foi possível ler o CSV."), shiny::need(all(c("concurso","data",paste0("d",1:6)) %in% names(d)), "O CSV precisa conter concurso, data e d1 a d6."))
    d[order(d$concurso),]
  })
  dados_ok <- reactive({ tryCatch(dados(), error=function(e) NULL) })
  dezenas_atual <- reactive({ d<-dados_ok(); if(is.null(d)) return(1:6); as.numeric(d[nrow(d),paste0("d",1:6)]) })
  output$bolas_topo <- renderUI({ d<-dados_ok(); req(d); tagList(p(paste("Último concurso da base:", d$concurso[nrow(d)])), div(lapply(sprintf("%02d",sort(dezenas_atual())),span,class="bola"))) })
  output$qual <- renderText({ d<-dados(); i<-idx(); paste("Concurso",d$concurso[i],"em",format(as.Date(d$data[i]),"%d/%m/%Y")) })
  idx <- reactiveVal(1)
  observeEvent(dados_ok(), { d<-dados_ok(); if(!is.null(d)) idx(nrow(d)) })
  observeEvent(input$ant,{d<-dados();idx(max(1,idx()-1))})
  observeEvent(input$prox,{d<-dados();idx(min(nrow(d),idx()+1))})
  observeEvent(input$ult,{d<-dados();idx(nrow(d))})
  observeEvent(input$alea,{d<-dados();idx(sample(seq_len(nrow(d)),1))})
  output$grade <- renderUI({ d<-dados(); n<-as.numeric(d[idx(),paste0("d",1:6)]); div(class="grade", lapply(1:60,function(k) div(class=paste("casa",if(k%in%n)"on"),sprintf("%02d",k)))) })
  output$top <- renderTable({ d<-dados(); f<-sort(table(factor(unlist(d[paste0("d",1:6)]),levels=1:60)),decreasing=TRUE); z<-head(f,6); data.frame(Dezena=names(z),Vezes=as.integer(z)) })
  
  # O resultado é apagado quando a aposta ou a base muda, para não exibir dados antigos.
  hist_res <- reactiveVal(NULL)
  observeEvent(list(input$aposta_dezenas, input$csv), hist_res(NULL), ignoreNULL = FALSE)
  observeEvent(input$testar_dezenas, {
    n <- length(input$aposta_dezenas)
    if (n < 6) { showNotification("Escolha pelo menos seis dezenas.", type="warning"); return() }
    d <- dados_ok()
    if (is.null(d)) { showNotification("A base histórica não está disponível.", type="error"); return() }
    mat <- as.matrix(d[paste0("d",1:6)])
    hits <- rowSums(matrix(mat %in% as.integer(input$aposta_dezenas), nrow=nrow(mat)))
    hist_res(list(n=n, h=data.frame(concurso=d$concurso, data=d$data, acertos=hits)))
  })
  # Combinações premiadas: com k acertos em n dezenas, há C(k,r) * C(n-k, 6-r) na faixa r.
  premiadas <- function(k, n, r) choose(k, r) * choose(n - k, 6 - r)
  inteiro <- function(x) format(x, big.mark=".", decimal.mark=",", scientific=FALSE, trim=TRUE)
  
  output$resultado_historico <- renderUI({
    x <- hist_res()
    if (is.null(x)) return(p(class="small-note", "Clique em Comparar com o histórico para ver os resultados."))
    h <- x$h; comb <- choose(x$n, 6)
    faixa <- function(titulo, r) { v <- premiadas(h$acertos, x$n, r); column(4, div(class="metric", titulo, tags$b(inteiro(sum(v > 0))), span(class="small-note", paste(inteiro(sum(v)), "combinações premiadas")))) }
    preco <- input$preco_simples; req(preco)
    tagList(fluidRow(column(12, div(class="metric", sprintf("Custo total de repetir a aposta nos %s concursos da base", inteiro(nrow(h))), tags$b(rs(nrow(h) * comb * preco))))),
            fluidRow(faixa("Concursos com Quadra", 4), faixa("Concursos com Quina", 5), faixa("Concursos com Sena", 6)),
            div(class="callout", sprintf("Valor calculado para uma aposta de %d dezenas ao preço atual de %s por combinação. Um mesmo concurso pode aparecer em mais de uma faixa, porque uma aposta múltipla pode premiar várias combinações de uma vez. O passado não muda a chance do próximo sorteio.", x$n, rs(preco))))
  })
  output$ultimos_acertos <- renderTable({
    x <- req(hist_res()); h <- x$h; z <- h[h$acertos >= 4, ]
    if (nrow(z) == 0) return(data.frame(Mensagem="Nenhum concurso com quatro ou mais acertos nesta base."))
    z <- head(z[order(-z$acertos, -z$concurso), ], 10)
    data.frame(Concurso=as.integer(z$concurso), Data=format(as.Date(z$data), "%d/%m/%Y"), `Dezenas acertadas`=as.integer(z$acertos),
               Senas=inteiro(premiadas(z$acertos, x$n, 6)), Quinas=sapply(premiadas(z$acertos, x$n, 5), inteiro), Quadras=sapply(premiadas(z$acertos, x$n, 4), inteiro), check.names=FALSE)
  }, caption="Até 10 concursos com mais acertos (número de combinações premiadas em cada faixa)", caption.placement="top")
  output$linha_area <- renderUI({ req(hist_res()); plotOutput("linha_acertos", height=260) })
  output$linha_acertos <- renderPlot({ h<-req(hist_res())$h; plot(h$concurso,h$acertos,type="h",col="#2dd4bf",lwd=2,xlab="Concurso",ylab="Dezenas coincidentes",main="Acertos da aposta nos concursos históricos",ylim=c(0,6)); abline(h=4:6,lty=3,col="#9db0c8") })
  
  output$bolao_metricas <- renderUI({ m<-input$bolao_combos; cot<-input$bolao_cotas; custo<-m*input$bolao_preco; p<-min(1,m/TOTAL); caixa<-function(t,v) column(6,div(class="metric",t,tags$b(v))); tagList(fluidRow(caixa("Custo total do bolão",rs(custo)),caixa("Custo por cota",rs(custo/cot))),fluidRow(caixa("Chance de Sena do bolão",um_em(p)),caixa("Prêmio por cota",rs(input$bolao_premio/cot))),p(class="small-note","Prêmio por cota = prêmio hipotético dividido pelo número de cotas, supondo que o bolão seja o único ganhador. A chance de Sena é o número de combinações dividido por 50.063.860.")) })
  output$datas_resultado <- renderUI({
    d<-as.integer(input$datas_dezenas); shiny::validate(shiny::need(length(d)==6,"Escolha exatamente seis dezenas.")); n31<-sum(d<=31); n12<-sum(d<=12)
    k<-0:6; rel<-1.26^n31/sum(dhyper(k,31,29,6)*1.26^k)-1
    tagList(fluidRow(column(4,div(class="metric","Dezenas que podem ser dias do mês (1 a 31)",tags$b(n31))),column(4,div(class="metric","Chance de Sena",tags$b("1 em 50.063.860"))),column(4,div(class="metric","Ganhadores esperados em relação à média",tags$b(paste0(if(rel>=0) "+" else "",round(100*rel),"%"))))),
            p(sprintf("Como ler: se esta combinação fosse sorteada, esperaríamos cerca de %d%% %s ganhadores do que num sorteio típico, que tem em torno de 3 dezenas de 1 a 31. Isso não altera a sua chance de acertar.", abs(round(100*rel)), if(rel>=0) "mais" else "menos")), p(class="small-note", sprintf("Dezenas entre 1 e 12, que servem como dia ou mês: %d. A comparação extrapola uma associação observada nos sorteios de 2009 a 2026 (cerca de 26%% mais ganhadores por dezena de 1 a 31). É uma ilustração, não uma previsão. O período começa em 2009 porque a análise precisa da arrecadação, ausente em quase todos os concursos anteriores da base.", n12)))
  })
  
  criar_rodada_quiz <- function() {
    bol <- grep("bol", sapply(QUIZ, `[[`, "q"), ignore.case = TRUE)
    ids <- sample(c(sample(bol, 2), sample(setdiff(seq_along(QUIZ), bol), 6)))
    list(ids = ids, choices = lapply(ids, function(id) sample(QUIZ[[id]]$opts)))
  }
  quiz_state <- reactiveVal(criar_rodada_quiz())
  quiz_submitted <- reactiveVal(FALSE)
  observeEvent(input$novo_quiz,{ quiz_state(criar_rodada_quiz()); quiz_submitted(FALSE) })
  output$quiz_ui <- renderUI({
    rodada <- quiz_state()
    ids <- rodada$ids
    tagList(lapply(seq_along(ids), function(j) {
      q <- QUIZ[[ids[j]]]
      wellPanel(
        h4(paste(j, ". ", q$q)),
        radioButtons(paste0("quiz_", j), label = NULL, choices = rodada$choices[[j]], selected = character(0)),
        actionButton(paste0("hint_", j), "Ver dica", class = "btn-sm"),
        conditionalPanel(condition = sprintf("input.hint_%d > 0", j), div(class = "callout", strong("Dica: "), q$hint))
      )
    }))
  })
  observeEvent(input$corrigir_quiz,{ quiz_submitted(TRUE) })
  output$quiz_resultado <- renderUI({
    req(quiz_submitted())
    ids <- quiz_state()$ids
    ans <- vapply(seq_along(ids), function(j) { v <- input[[paste0("quiz_",j)]]; if (is.null(v)) "" else v }, character(1))
    ok <- sum(vapply(seq_along(ids), function(j) identical(ans[j], QUIZ[[ids[j]]]$a), logical(1)))
    nivel <- if (ok == 8) "Excelente: raciocínio afiado" else if (ok >= 6) "Bom desempenho: você está no caminho" else if (ok >= 3) "Vale explorar mais algumas ideias" else "Hora de investigar as probabilidades"
    tagList(
      h3(paste("Você acertou", ok, "de", length(ids))),
      h4(nivel),
      p("Confira as explicações: elas mostram o raciocínio por trás de cada resposta."),
      lapply(seq_along(ids), function(j) {
        q <- QUIZ[[ids[j]]]
        acertou <- identical(ans[j], q$a)
        div(class="callout", strong(paste0(if (acertou) "Correto · " else "Revisão · ", q$q)),
            p(paste("Resposta correta:", q$a)), p(q$e))
      })
    )
  })
  
  sim <- reactive({ req(input$sim_anos,input$sim_sem,input$sim_n,input$sim_preco,input$sim_cartoes); D<-input$sim_anos*52*input$sim_sem; nc<-input$sim_cartoes; ks<-0:input$sim_n; pk<-dhyper(ks,6,54,input$sim_n); q<-c(sum(pk[ks<4]),sum(pk[ks==4]),sum(pk[ks==5]),sum(pk[ks>=6])); p<-diff(c(0,cumsum(q)^nc)); set.seed(2026); x<-rmultinom(5000,D,p); list(D=D,x=x,p=p,custo=D*nc*choose(input$sim_n,6)*input$sim_preco) })
  output$sim_metricas <- renderUI({s<-sim(); chance<-1-(1-s$p[4])^s$D; fluidRow(column(4,div(class="metric","Concursos jogados por pessoa",tags$b(s$D))),column(4,div(class="metric","Gasto por pessoa",tags$b(rs(s$custo,0)))),column(4,div(class="metric","Chance de ao menos uma Sena",tags$b(pct(chance,5)))),column(4,div(class="metric","Pessoas sem Sena (de 5.000)",tags$b(sum(s$x[4,]==0)))),column(4,div(class="metric","Sem nenhum prêmio (de 5.000)",tags$b(sum(colSums(s$x[2:4,,drop=FALSE])==0))))) })
  output$sim_grafico <- renderPlot({s<-sim(); v<-colSums(s$x[2:4,,drop=FALSE]); tab<-if(max(v)<=15) table(cut(v,c(-1,0,1,2,5,10,Inf),labels=c("Nenhuma","1 vez","2 vezes","3 a 5","6 a 10","Mais de 10"))) else { br<-unique(round(seq(min(v)-1,max(v),length.out=9))); table(cut(v,br,labels=paste(head(br,-1)+1,"a",br[-1]))) }; par(bg="#121d33",fg="#9db0c8",col.axis="#e6eef8",col.lab="#e6eef8",col.main="#e6eef8"); barplot(tab,col="#2dd4bf",border=NA,xlab="Quantas vezes ganhou algum prêmio no período",ylab="Número de pessoas",main="Das 5.000 pessoas simuladas, quantas vezes cada uma ganhou?")})
  
  # Modelo de popularidade relativo por grupo; cenário ilustrativo, não dado observado de vendas.
  g<-expand.grid(a=0:6,b=0:6);g<-g[g$a+g$b<=6,];g$p<-choose(12,g$a)*choose(19,g$b)*choose(29,6-g$a-g$b)/TOTAL
  output$taniv <- renderTable({shiny::validate(shiny::need(length(input$dez)==6,"Escolha exatamente seis dezenas."));d<-as.numeric(input$dez);a<-sum(d<=12);b<-sum(d>12&d<=31);peso<-input$r1^a*input$r2^b/sum(g$p*input$r1^g$a*input$r2^g$b);lambda<-input$apostas/TOTAL*peso;parte<-if(lambda>0)-expm1(-lambda)/lambda else 1;data.frame(Indicador=c("Dezenas de 1 a 12", "Dezenas de 13 a 31", "Popularidade relativa estimada", "Outros ganhadores esperados", "Parcela esperada do prêmio se acertar"),Valor=c(a,b,round(peso,2),round(lambda,1),pct(parte,2)))})
  output$aniv_texto <- renderUI({ req(length(input$dez)==6, input$apostas>0); d<-as.numeric(input$dez); peso<-input$r1^sum(d<=12)*input$r2^sum(d>12&d<=31)/sum(g$p*input$r1^g$a*input$r2^g$b); media<-input$apostas/TOTAL; l<-media*peso; parte<- -expm1(-l)/l; n<-function(x) format(round(x,1),decimal.mark=",",big.mark=".")
  tagList(p(sprintf("Neste cenário, a popularidade desta combinação é %s vezes a de uma combinação média. Se for sorteada, esperam-se %s outras apostas vencedoras (contra %s para a média).", n(peso), n(l), n(media))), p(sprintf("Em média, quem acertasse ficaria com %s do prêmio. Em um prêmio de R$ 1 bilhão, isso equivale a cerca de %s milhões.", pct(parte,1), paste("R$", n(1000*parte)))), p("Popularidade acima de 1 significa mais concorrentes pelo mesmo prêmio. A chance de sorteio é igual para todas as combinações.")) })
  output$tutil <- renderTable({req(input$W>input$custo_util,input$J>=0);r<-utilidade(input$tipo,input$W,input$J,1/TOTAL,input$custo_util);data.frame(Medida=c("Valor esperado líquido (somente Sena)","Preço máximo no modelo", "Equivalente certo da aposta", "Decisão pelo critério do modelo"),Valor=c(rs(input$J/TOTAL-input$custo_util),rs(r$cmax,4),rs(r$ec),if(r$cmax>input$custo_util)"Apostaria" else "Não apostaria"))})
  output$topor <- renderTable({a<-PRECO_PADRAO*input$op_apostas*52;i<-input$juro/100;n<-input$op_anos;fv<-if(i==0)a*n else a*((1+i)^n-1)/i;data.frame(Indicador=c("Gasto anual","Gasto acumulado sem rendimento","Valor futuro se aplicado ao fim de cada ano"),Valor=c(rs(a),rs(a*n),rs(fv)))})
  output$ghist <- renderPlot({d<-dados();f<-table(factor(unlist(d[paste0("d",1:6)]),levels=1:60));par(bg="#121d33",fg="#9db0c8",col.axis="#9db0c8",col.lab="#e6eef8",col.main="#e6eef8");barplot(f,col="#2dd4bf",border=NA,las=2,cex.names=.65,ylab="Frequência observada",main="Frequência das 60 dezenas na base histórica");abline(h=mean(f),lty=2,col="white")})
  output$qui <- renderText({d<-dados();f<-as.numeric(table(factor(unlist(d[paste0("d",1:6)]),levels=1:60)));e<-sum(f)/60;x<-sum((f-e)^2/e)*59/54;pv<-pchisq(x,59,lower.tail=FALSE);paste0("Qui-quadrado (ajustado para sorteio sem reposição) = ",format(round(x,2),decimal.mark=","),"; p-valor = ",format.pval(pv,digits=3,decimal.mark=","),". ",if(pv>0.05) "Ao nível de 5%, as diferenças entre as frequências são compatíveis com o acaso." else "Ao nível de 5%, rejeita-se a hipótese de frequências uniformes. Esse resultado, isoladamente, não mostra se o desvio persistirá nem permite prever dezenas.")})
  output$qui_blocos <- renderTable({ d<-dados(); n<-nrow(d); b<-pmin((seq_len(n)-1)%/%1000, max(0,n%/%1000-1))
  do.call(rbind, lapply(split(d,b), function(z) { f<-tabulate(unlist(z[paste0("d",1:6)]),nbins=60); x<-sum((f-mean(f))^2/mean(f))*59/54; data.frame(Concursos=paste(min(z$concurso),"a",max(z$concurso)), `Qui-quadrado`=format(round(x,1),nsmall=1,decimal.mark=","), `p-valor`=format.pval(pchisq(x,59,lower.tail=FALSE),digits=2,eps=0.001,decimal.mark=","), check.names=FALSE) })) })
  output$dep <- renderText({ d<-dados(); M<-as.matrix(d[paste0("d",1:6)]); r<-sapply(2:nrow(M), function(i) sum(M[i,] %in% M[i-1,])); obs<-tabulate(pmin(r,3)+1, nbins=4); pr<-c(dhyper(0:2,6,54,6), phyper(2,6,54,6,lower.tail=FALSE)); pv<-chisq.test(obs, p=pr)$p.value
  paste0("Comparamos quantas dezenas cada concurso repete do anterior com o esperado em sorteios independentes, com as mesmas chances para todas as dezenas. p-valor = ", format.pval(pv,digits=2,decimal.mark=","), ". ", if(pv>0.05) "Ao nível de 5%, não há evidência de dependência entre concursos consecutivos." else "Ao nível de 5%, as repetições diferem do esperado.", " Este teste não avalia outras formas de dependência temporal ou associações entre dezenas.") })
  output$qui_dezena <- renderText({ d<-dados(); n<-nrow(d); ini<-(max(1,n%/%1000)-1)*1000+1; z<-d[ini:n,]; m<-nrow(z); f<-tabulate(unlist(z[paste0("d",1:6)]),nbins=60); desvio<-(f-m*0.1)/sqrt(m*0.1*0.9); i<-which.max(abs(desvio)); pa<-min(1,60*2*pnorm(-abs(desvio[i])))
  paste0("No bloco mais recente, a dezena que mais se afasta do esperado é a ", i, " (", f[i], " vezes, contra cerca de ", round(m*0.1), "). Considerando que examinamos 60 dezenas, o p-valor ajustado (Bonferroni) é ", format(round(pa,2),decimal.mark=","), if(pa>0.05) ": nenhuma dezena, isoladamente, é significativa ao nível de 5%." else ": o desvio dessa dezena é significativo ao nível de 5%.", " Frequências, sozinhas, não demonstram irregularidade no sorteio.") })
  observeEvent(input$surpresa, updateSelectizeInput(session, "aposta_dezenas", selected = as.character(sort(sample(1:60, input$surpresa_n)))))
}

shinyApp(ui, server)