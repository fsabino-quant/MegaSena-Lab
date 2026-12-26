# MegaSena Lab: laboratório de probabilidade e decisão. Rode com shiny::runApp()
library(shiny)

TOTAL <- choose(60, 6)
ARQ <- "dados/processed/megasena_modelo.csv"
rs <- function(x, d = 2) paste("R$", format(round(x, d), big.mark = ".", decimal.mark = ",", nsmall = d, scientific = FALSE, trim = TRUE))
um_em <- function(p) paste("1 em", format(round(1 / p), big.mark = ".", decimal.mark = ",", scientific = FALSE))
pct <- function(x) paste0(format(signif(100 * x, 3), decimal.mark = ",", scientific = FALSE), "%")
probs <- function(n) dhyper(4:6, 6, 54, n)  # quadra, quina, sena

# Utilidade: preço máximo e equivalente certo
utilidade <- function(tipo, W, J, p, preco) {
  u <- switch(tipo, linear = identity, log = log, convexa = function(w) w^2)
  inv <- switch(tipo, linear = identity, log = exp, convexa = sqrt)
  f <- switch(tipo,
              linear = function(c) p * J - c,
              log = function(c) log1p(-c / W) + p * (log(W - c + J) - log(W - c)),
              convexa = function(c) -2 * W * c + c^2 + p * (J^2 + 2 * J * (W - c)))
  topo <- W * (1 - 1e-9)
  cmax <- if (f(topo) > 0) W else uniroot(f, c(0, topo), tol = 1e-10)$root
  list(cmax = cmax, ec = inv(p * u(W - preco + J) + (1 - p) * u(W - preco)))
}

# Efeito aniversário: popularidade relativa conforme as dezenas (cenário)
g <- expand.grid(a = 0:6, b = 0:6); g <- g[g$a + g$b <= 6, ]
g$p <- choose(12, g$a) * choose(19, g$b) * choose(29, 6 - g$a - g$b) / TOTAL

escuro <- function() par(bg = "#121d33", fg = "#9db0c8", col.axis = "#9db0c8", col.lab = "#e6eef8")

ui <- fluidPage(
  tags$head(tags$style(HTML("
    body{background:#0c1424;color:#e6eef8;font-family:'Segoe UI',system-ui,sans-serif}
    .container-fluid{max-width:1100px}
    .topo{background:linear-gradient(120deg,#13233f,#0f3b3a);border:1px solid #24405f;border-radius:18px;padding:26px 30px;margin:18px 0}
    .topo h1{font-size:54px;font-weight:800;margin:0;color:#fff} .topo p{color:#9fe9dc;font-size:18px}
    .bola{display:inline-flex;width:52px;height:52px;margin:5px;border-radius:50%;align-items:center;justify-content:center;font-weight:800;font-size:20px;color:#10203a;background:radial-gradient(circle at 32% 28%,#fff,#dbe4ee 55%,#8fa3b8)}
    .grade{display:grid;grid-template-columns:repeat(10,1fr);gap:6px;max-width:560px}
    .casa{text-align:center;padding:7px 0;border-radius:50px;border:1px solid #2b4263;color:#9db0c8}
    .casa.on{background:#2dd4bf;border-color:#2dd4bf;color:#06201d;font-weight:800}
    .nav-tabs{border-color:#24405f} .nav-tabs>li>a{color:#9db0c8}
    .nav-tabs>li>a:hover{background:#162542;border-color:#24405f}
    .nav-tabs>li.active>a,.nav-tabs>li.active>a:focus,.nav-tabs>li.active>a:hover{background:#2dd4bf;color:#06201d;border-color:#2dd4bf;font-weight:700}
    .tab-content{background:#121d33;border:1px solid #24405f;border-top:0;padding:8px 26px 26px}
    .table{background:#162542;font-size:16px} .table th{color:#2dd4bf}
    .table td,.table th{border-color:#2b4263!important}
    .form-control,.selectize-input,.selectize-dropdown,.input-group-addon{background:#0c1424!important;color:#e6eef8!important;border-color:#2b4263!important}
    .selectize-input .item{background:#2dd4bf!important;color:#06201d!important}
    .btn{background:#1b3050;color:#e6eef8;border-color:#2dd4bf;margin-right:6px}
    .btn:hover,.btn:focus{background:#2dd4bf;color:#06201d}
    .irs-bar,.irs-single{background:#2dd4bf!important;border-color:#2dd4bf!important;color:#06201d!important}
    .irs-min,.irs-max,.irs-grid-text{color:#9db0c8!important}
  "))),
  div(class = "topo", h1("MegaSena Lab"),
      p("A matemática por trás da sorte. Este aplicativo não sugere números."),
      uiOutput("bolas")),
  tabsetPanel(
    tabPanel("Sorteios", br(),
             actionButton("ant", "Anterior"), actionButton("prox", "Próximo"),
             actionButton("ult", "Último"), actionButton("alea", "Ver um sorteio ao acaso"),
             h4(textOutput("qual")),
             fluidRow(column(7, uiOutput("grade")), column(5, h4("Mais sorteadas no histórico"), tableOutput("top"))),
             fileInput("csv", "Base (megasena_modelo.csv), se não for achada na pasta do projeto", accept = ".csv")),
    tabPanel("Probabilidades", br(),
             sliderInput("n", "Dezenas na aposta", 6, 20, 6),
             numericInput("preco", "Preço da aposta simples (R$)", 6, min = 0.01),
             tableOutput("tprob"),
             p("Probabilidade de acertar exatamente 4, 5 ou 6 das dezenas sorteadas.")),
    tabPanel("Simulador", br(),
             sliderInput("anos", "Anos jogando", 1, 50, 30),
             sliderInput("sem", "Apostas por semana (dezenas por aposta: aba Probabilidades)", 1, 10, 3),
             numericInput("seed", "Semente", 2026),
             tableOutput("tsim"), plotOutput("gsim", height = 300)),
    tabPanel("Efeito aniversário", br(),
             selectizeInput("dez", "Escolha 6 dezenas", 1:60, c(3, 7, 11, 21, 25, 30), TRUE, options = list(maxItems = 6)),
             sliderInput("r1", "Popularidade relativa de cada dezena de 1 a 12", 1, 2, 1.42, 0.01),
             sliderInput("r2", "Popularidade relativa de cada dezena de 13 a 31", 1, 2, 1.16, 0.01),
             numericInput("apostas", "Apostas simples no concurso", 5e8, min = 0),
             tableOutput("taniv"),
             p("Cenário hipotético. Os valores iniciais vêm de uma estimativa preliminar (32 a 60 = 1). A chance de sair não muda; muda a divisão do prêmio.")),
    tabPanel("Utilidade e valor", br(),
             selectInput("tipo", "Função de utilidade", c("Logarítmica (avesso ao risco)" = "log", "Linear (neutro)" = "linear", "Convexa (propenso ao risco)" = "convexa")),
             numericInput("W", "Riqueza inicial (R$)", 50000, min = 100),
             numericInput("J", "Prêmio individual (R$)", 1e9, min = 0),
             tableOutput("tutil"),
             p("Considera só a Sena em aposta simples, sem divisão do prêmio."),
             h4("Custo de oportunidade"),
             sliderInput("juro", "Retorno real anual (%)", 0, 10, 4, 0.5),
             p("Usa os anos e as apostas semanais do Simulador."), tableOutput("topor")),
    tabPanel("Mitos", br(),
             radioButtons("q1", "Uma dezena atrasada tem mais chance de sair?", c("Sim", "Não"), character(0)),
             radioButtons("q2", "01-02-03-04-05-06 é menos provável que outra combinação?", c("Sim", "Não"), character(0)),
             radioButtons("q3", "Jogar as mesmas dezenas toda semana aumenta a chance em cada concurso?", c("Sim", "Não"), character(0)),
             radioButtons("q4", "Escolher dezenas acima de 31 aumenta a chance de acertar?", c("Sim", "Não"), character(0)),
             uiOutput("mitos")),
    tabPanel("Histórico", br(),
             plotOutput("ghist"), textOutput("qui"),
             p("Frequência passada não prevê o próximo concurso."))
  )
)

server <- function(input, output, session) {
  output$tprob <- renderTable({
    p <- probs(input$n)
    data.frame(Faixa = c("Quadra", "Quina", "Sena"), Probabilidade = sapply(p, um_em),
               "Custo da aposta" = rs(choose(input$n, 6) * input$preco), check.names = FALSE)
  })
  sim <- reactive({
    req(input$preco)
    set.seed(input$seed)
    D <- input$anos * 52 * input$sem
    p <- probs(input$n)
    list(D = D, p = p, x = rmultinom(10000, D, c(1 - sum(p), p)))
  })
  output$tsim <- renderTable({
    s <- sim()
    data.frame(Medida = c("Apostas feitas", "Total gasto", "Chance de ao menos uma Sena",
                          "De 10.000 pessoas simuladas, sem nenhuma Sena", "Sem sequer uma quadra"),
               Valor = c(s$D, rs(s$D * choose(input$n, 6) * input$preco), pct(-expm1(s$D * log1p(-s$p[3]))),
                         sum(s$x[4, ] == 0), sum(colSums(s$x[2:4, , drop = FALSE]) == 0)))
  })
  output$gsim <- renderPlot({
    q <- sim()$x[2, ]
    escuro()
    barplot(table(factor(q, 0:max(q))), col = "#2dd4bf", border = NA,
            xlab = "Sorteios com exatamente 4 acertos", ylab = "Pessoas")
  })
  output$taniv <- renderTable({
    shiny::validate(need(length(input$dez) == 6, "Escolha exatamente 6 dezenas."))
    req(input$apostas >= 0)
    d <- as.numeric(input$dez)
    a <- sum(d <= 12); b <- sum(d > 12 & d <= 31)
    peso <- input$r1^a * input$r2^b / sum(g$p * input$r1^g$a * input$r2^g$b)
    lambda <- input$apostas / TOTAL * peso
    parte <- if (lambda > 0) -expm1(-lambda) / lambda else 1
    data.frame(Medida = c("Dezenas até 12", "Dezenas até 31", "Popularidade vs. combinação média",
                          "Outros ganhadores esperados", "Fração esperada do prêmio, se acertar", "Sorteios com este nº de dezenas até 31"),
               Valor = c(a, a + b, format(round(peso, 2), decimal.mark = ","), format(round(lambda, 1), decimal.mark = ","),
                         pct(parte), pct(dhyper(a + b, 31, 29, 6))))
  })
  output$tutil <- renderTable({
    req(input$W > input$preco, input$J >= 0, input$preco > 0)
    r <- utilidade(input$tipo, input$W, input$J, 1 / TOTAL, input$preco)
    data.frame(Medida = c("Valor esperado líquido", "Preço máximo que aceitaria pagar", "Equivalente certo se apostar", "Aposta?"),
               Valor = c(rs(input$J / TOTAL - input$preco), rs(r$cmax, 4), rs(r$ec), if (r$cmax > input$preco) "Sim" else "Não"))
  })
  output$topor <- renderTable({
    req(input$preco)
    a <- choose(input$n, 6) * input$preco * input$sem * 52
    i <- input$juro / 100
    final <- if (i == 0) a * input$anos else a * ((1 + i)^input$anos - 1) / i
    data.frame("Gasto por ano" = rs(a), "Gasto total" = rs(a * input$anos), "Se investisse" = rs(final), check.names = FALSE)
  })
  output$mitos <- renderUI({
    why <- c("Os sorteios são independentes.", "Todas as combinações de 6 são equiprováveis.",
             "Cada concurso começa do zero.", "A chance é a mesma; só pode mudar a divisão do prêmio.")
    lapply(1:4, function(k) {
      r <- input[[paste0("q", k)]]
      if (length(r)) p(strong(paste0("Pergunta ", k, ": ", if (r == "Não") "certo. " else "não é bem assim. ")), why[k])
    })
  })
  dados <- reactive({
    f <- if (!is.null(input$csv)) input$csv$datapath else ARQ
    shiny::validate(need(file.exists(f), "Envie o CSV gerado pelo projeto."))
    d <- read.csv(f)
    shiny::validate(need(all(c("concurso", "data", paste0("d", 1:6)) %in% names(d)), "O CSV precisa de concurso, data e d1 a d6."))
    d[order(d$concurso), ]
  })
  base <- reactive(table(factor(unlist(dados()[paste0("d", 1:6)]), 1:60)))
  i <- reactiveVal(1)
  observeEvent(dados(), i(nrow(dados())))
  observeEvent(input$ant, i(max(1, i() - 1)))
  observeEvent(input$prox, i(min(nrow(dados()), i() + 1)))
  observeEvent(input$ult, i(nrow(dados())))
  observeEvent(input$alea, i(sample(nrow(dados()), 1)))
  atual <- reactive(dados()[min(i(), nrow(dados())), ])
  dezenas <- reactive(sort(as.numeric(atual()[paste0("d", 1:6)])))
  output$bolas <- renderUI({
    n <- if (file.exists(ARQ) || !is.null(input$csv)) dezenas() else 1:6
    div(lapply(sprintf("%02d", n), span, class = "bola"))
  })
  output$qual <- renderText(paste("Concurso", atual()$concurso, "em", format(as.Date(atual()$data), "%d/%m/%Y")))
  output$grade <- renderUI({
    n <- dezenas()
    div(class = "grade", lapply(1:60, function(k) div(class = paste("casa", if (k %in% n) "on"), sprintf("%02d", k))))
  })
  output$top <- renderTable({
    f <- sort(base(), decreasing = TRUE)[1:5]
    data.frame(Dezena = names(f), Vezes = as.integer(f))
  })
  output$ghist <- renderPlot({
    f <- base()
    escuro()
    barplot(f, col = "#2dd4bf", border = NA, las = 2, cex.names = 0.6, ylab = "Vezes sorteada")
    abline(h = mean(f), lty = 2, col = "white")
  })
  output$qui <- renderText({
    f <- as.numeric(base()); e <- sum(f) / 60
    x <- sum((f - e)^2 / e) * 59 / 54  # correção: 6 dezenas sem reposição
    paste0("Teste de uniformidade: qui-quadrado = ", round(x, 1), ", p aproximado = ", round(pchisq(x, 59, lower.tail = FALSE), 3))
  })
}

shinyApp(ui, server)