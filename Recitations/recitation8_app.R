# =====================================================================
#  BIOL 4260 Population Genetics | Recitation 8 companion app
#  Native or invader? Coalescent genealogies of Lake Champlain lampreys
#
#  How to run (RStudio on UVM Open OnDemand, or your own computer):
#    1. install.packages("shiny")      # only the first time
#    2. Open this file and click "Run App", or in the console type:
#         shiny::runApp("recitation8_app.R")
#
#  Only needs the 'shiny' package. All plots use base R graphics.
#
#  Model (lectures 17, 20, 21). Neutral, no recombination within a locus,
#  diploid population with 2N_e gene copies.
#    Two lineages coalesce per generation with probability 1/(2N_e)
#    P(T_2 = t)          = (1 - 1/2N)^(t-1) (1/2N)
#    H_t / H_0           = (1 - 1/2N_e)^t  ~  exp(-t / 2N_e)
#    E[T_k]              = 4N_e / [k(k - 1)]
#    E[T_MRCA]           = 4N_e (1 - 1/n)
#    E[L]                = 4N_e a_n,   a_n = 1 + 1/2 + ... + 1/(n - 1)
#    E[S]                = theta a_n,  theta = 4N_e mu
#    theta_W             = S / a_n
#    pi                  = sum_c c(n - c) xi_c / [n(n - 1)/2]
#    E[xi_c]             = theta / c   (constant size)
#  In this app c is the SFS class (number of sampled copies carrying the
#  derived allele j). The coalescence probability is written 1/(2N_e).
#
#  Simulations use the standard (continuous-time) coalescent: with k
#  lineages the waiting time is exponential with rate k(k - 1)/(4N_e).
#  The optional founder generation in tab 5 is a discrete Wright-Fisher
#  generation with 2N_f parent copies.
# =====================================================================

library(shiny)

# ---------- small helpers --------------------------------------------
a_n <- function(n) sapply(n, function(m) if (m < 2) 0 else sum(1 / (1:(m - 1))))
fmt <- function(x, d = 3) format(signif(x, d), big.mark = ",", scientific = FALSE, trim = TRUE)

# colour-blind-safe palette (Okabe-Ito), same as the recitation 2 app
col_main <- "#0072B2"; col_C <- "#D55E00"; col_A <- "#0072B2"
col_alt <- "#009E73"; col_pink <- "#CC79A7"; col_ref <- "grey55"; col_mark <- "#E69F00"

# ---------- tab 1: two lineages in a tiny Wright-Fisher population ---
# Trace two gene copies back until they pick the same parent copy.
trace_two <- function(N2, max_gen = 10000) {
  a <- sample.int(N2, 1); b <- sample.int(N2, 1)
  while (b == a) b <- sample.int(N2, 1)           # two distinct sampled copies
  path <- matrix(c(a, b), nrow = 1); t <- 0
  repeat {
    t <- t + 1
    a <- sample.int(N2, 1); b <- sample.int(N2, 1)   # one "roll" per lineage
    path <- rbind(path, c(a, b))
    if (a == b || t >= max_gen) break
  }
  list(T2 = t, path = path)
}

# ---------- coalescent tree machinery --------------------------------
# A tree is a list: time (node ages, generations), parent (index or NA),
# tips (logical matrix, nodes x sampled copies), pop (tip labels "C"/"A").
new_tree <- function(n_tips, pop) {
  nn <- 2 * n_tips - 1
  list(time = numeric(nn), parent = rep(NA_integer_, nn),
       tips = rbind(diag(n_tips) == 1, matrix(FALSE, n_tips - 1, n_tips)),
       pop = pop, n = n_tips, next_id = n_tips + 1)
}

merge_pair <- function(tr, a, b, t) {
  id <- tr$next_id
  tr$time[id] <- t; tr$parent[c(a, b)] <- id
  tr$tips[id, ] <- tr$tips[a, ] | tr$tips[b, ]
  tr$next_id <- id + 1
  tr
}

pick2 <- function(v) v[sample.int(length(v), 2)]

# One population, piecewise-constant N_e. breaks = start time of each
# epoch going back (first is 0); Nes = N_e in each epoch.
sim_tree_epochs <- function(n, breaks = 0, Nes) {
  tr <- new_tree(n, rep("A", n))
  active <- 1:n; t <- 0; e <- 1
  while (length(active) > 1) {
    k <- length(active)
    dt <- rexp(1, k * (k - 1) / (4 * Nes[e]))
    if (e < length(breaks) && t + dt > breaks[e + 1]) { t <- breaks[e + 1]; e <- e + 1; next }
    t <- t + dt
    pr <- pick2(active)
    tr <- merge_pair(tr, pr[1], pr[2], t)
    active <- c(setdiff(active, pr), tr$next_id - 1)
  }
  tr
}

# Split ("pipes") model. Champlain (n_C copies, N_e = NeC) branches off the
# Atlantic (n_A copies, N_e = NeA) tau generations ago. Optional founder
# generation of Nf diploids at tau (Nf = 0 means none). No gene flow.
sim_tree_split <- function(n_C, n_A, NeC, NeA, tau, Nf = 0) {
  n <- n_C + n_A
  tr <- new_tree(n, c(rep("C", n_C), rep("A", n_A)))
  actC <- if (n_C > 0) 1:n_C else integer(0)
  actA <- if (n_A > 0) (n_C + 1):n else integer(0)
  t <- 0
  # phase 1: two separate populations
  repeat {
    kC <- length(actC); kA <- length(actA)
    rC <- kC * (kC - 1) / (4 * NeC); rA <- kA * (kA - 1) / (4 * NeA)
    if (rC + rA == 0) { t <- tau; break }
    dt <- rexp(1, rC + rA)
    if (t + dt > tau) { t <- tau; break }
    t <- t + dt
    if (runif(1) < rC / (rC + rA)) {
      pr <- pick2(actC); tr <- merge_pair(tr, pr[1], pr[2], t)
      actC <- c(setdiff(actC, pr), tr$next_id - 1)
    } else {
      pr <- pick2(actA); tr <- merge_pair(tr, pr[1], pr[2], t)
      actA <- c(setdiff(actA, pr), tr$next_id - 1)
    }
  }
  # founder generation: each Champlain lineage picks one of 2Nf parent copies;
  # lineages that pick the same copy coalesce at time tau
  if (Nf > 0 && length(actC) > 1) {
    par_copy <- sample.int(2 * Nf, length(actC), replace = TRUE)
    newC <- integer(0)
    for (g in unique(par_copy)) {
      grp <- actC[par_copy == g]
      while (length(grp) > 1) {
        tr <- merge_pair(tr, grp[1], grp[2], tau)
        grp <- c(grp[-(1:2)], tr$next_id - 1)
      }
      newC <- c(newC, grp)
    }
    actC <- newC
  }
  # phase 2: everything is in the ancestral Atlantic population
  active <- c(actC, actA)
  while (length(active) > 1) {
    k <- length(active)
    t <- t + rexp(1, k * (k - 1) / (4 * NeA))
    pr <- pick2(active)
    tr <- merge_pair(tr, pr[1], pr[2], t)
    active <- c(setdiff(active, pr), tr$next_id - 1)
  }
  tr$tau <- tau
  tr
}

# Branch lengths, and the part of each branch inside the Champlain pipe.
branch_info <- function(tr, tau = Inf) {
  nn <- length(tr$time); kids <- which(!is.na(tr$parent))
  len <- tr$time[tr$parent[kids]] - tr$time[kids]
  isC <- tr$pop == "C"
  allC <- apply(tr$tips[kids, , drop = FALSE], 1, function(r) all(isC[r]))
  in_pipe <- ifelse(allC, pmax(0, pmin(tr$time[tr$parent[kids]], tau) - tr$time[kids]), 0)
  list(node = kids, len = len, in_pipe = in_pipe)
}

# Drop infinite-sites mutations on a tree. mu = rate per locus per generation.
add_mutations <- function(tr, mu) {
  bi <- branch_info(tr, if (is.null(tr$tau)) Inf else tr$tau)
  nm <- rpois(length(bi$len), mu * bi$len)
  n_pipe <- rbinom(length(nm), nm, ifelse(bi$len > 0, bi$in_pipe / bi$len, 0))
  carriers <- tr$tips[rep(bi$node, nm), , drop = FALSE]
  list(carriers = carriers, n_pipe = sum(n_pipe))
}

# Summaries for one population from a carriers matrix (columns = its copies).
pop_stats <- function(carr) {
  n <- ncol(carr); cnt <- rowSums(carr)
  seg <- cnt > 0 & cnt < n
  sfs <- tabulate(cnt[seg], nbins = n - 1)
  S <- sum(sfs)
  list(sfs = sfs, S = S, pi = sum((1:(n - 1)) * (n - (1:(n - 1))) * sfs) / choose(n, 2),
       thetaW = S / a_n(n))
}

is_monophyletic <- function(tr, which_pop = "C") {
  target <- tr$pop == which_pop
  if (sum(target) < 2) return(TRUE)
  any(apply(tr$tips, 1, function(r) all(r == target)))
}

# Expected SFS shape (proportions) from many trees: each branch with c
# descendant tips contributes its length to class c.
sfs_shape <- function(n, breaks, Nes, reps = 400) {
  acc <- numeric(n - 1)
  for (r in 1:reps) {
    tr <- sim_tree_epochs(n, breaks, Nes)
    kids <- which(!is.na(tr$parent))
    cnt <- rowSums(tr$tips[kids, , drop = FALSE])
    len <- tr$time[tr$parent[kids]] - tr$time[kids]
    acc <- acc + sapply(1:(n - 1), function(c) sum(len[cnt == c]))
  }
  acc / sum(acc)
}

# ---------- drawing a genealogy ---------------------------------------
# col_branch(node) gives a colour for the branch above a node. ytrans:
# "lin" or "log" (log10(1 + t), useful when the Atlantic part is very deep).
plot_tree <- function(tr, ytrans = "lin", tau = NULL, main = "",
                      years = NULL, tip_col = NULL, branch_col = NULL, ylab = NULL) {
  nn <- length(tr$time); root <- which(is.na(tr$parent))
  kids <- lapply(1:nn, function(i) which(tr$parent == i))
  ord <- integer(0)
  walk <- function(i) { if (length(kids[[i]]) == 0) ord <<- c(ord, i) else for (k in kids[[i]]) walk(k) }
  walk(root)
  x <- numeric(nn); x[ord] <- seq_along(ord)
  set_x <- function(i) { if (length(kids[[i]]) > 0) { for (k in kids[[i]]) set_x(k); x[i] <<- mean(x[kids[[i]]]) } }
  set_x(root)
  fy <- if (ytrans == "log") function(t) log10(1 + t) else identity
  y <- fy(tr$time)
  if (is.null(branch_col)) branch_col <- function(i) "black"
  if (is.null(ylab)) ylab <- if (ytrans == "log") "Generations ago (log scale)" else "Generations ago"
  par(mar = c(3, 6.5, 3, 2))
  plot(NA, xlim = c(0.5, length(ord) + 0.5), ylim = c(0, max(y) * 1.05), xaxt = "n", yaxt = "n",
       xlab = "", ylab = "", main = main, bty = "n")
  mtext(ylab, side = 2, line = 5)
  if (ytrans == "log") {
    tk <- 10^(0:ceiling(log10(max(tr$time) + 1)))
    axis(2, at = log10(1 + c(0, tk)), labels = format(c(0, tk), big.mark = ",", scientific = FALSE), las = 1, cex.axis = 0.8)
  } else axis(2, las = 1)
  if (!is.null(tau)) {
    abline(h = fy(tau), lty = 2, col = col_mark, lwd = 2)
    text(length(ord) + 0.5, fy(tau), "branch point", pos = 3, col = col_mark, cex = 0.8, xpd = TRUE)
  }
  # branch_col may return one colour, or c(below, above) the branch point
  for (i in which(!is.na(tr$parent))) {
    p <- tr$parent[i]; cl <- branch_col(i)
    if (length(cl) == 2 && !is.null(tau) && tr$time[i] < tau && tr$time[p] > tau) {
      segments(x[i], y[i], x[i], fy(tau), col = cl[1], lwd = 3)
      segments(x[i], fy(tau), x[i], y[p], col = cl[2], lwd = 3)
    } else {
      use <- if (length(cl) == 2 && !is.null(tau) && tr$time[p] > tau) cl[2] else cl[1]
      segments(x[i], y[i], x[i], y[p], col = use, lwd = 3)
    }
  }
  for (i in setdiff(1:nn, ord)) {
    cl <- branch_col(i)
    use <- if (length(cl) == 2 && !is.null(tau) && tr$time[i] > tau) cl[2] else cl[1]
    segments(min(x[kids[[i]]]), y[i], max(x[kids[[i]]]), y[i], lwd = 3, col = use)
  }
  lab <- if (!is.null(tr$pop) && any(tr$pop == "C")) {
    paste0(tr$pop[ord], ave(seq_along(ord), tr$pop[ord], FUN = seq_along))
  } else paste0("g", seq_along(ord))
  mtext(lab, side = 1, at = seq_along(ord), line = 0.5, cex = 0.8,
        col = if (is.null(tip_col)) "black" else tip_col[ord])
  invisible(list(x = x, y = y))
}

# ---------- user interface -------------------------------------------
num_row <- function(...) fluidRow(lapply(list(...), function(z) column(3, z)))

ui <- fluidPage(
  titlePanel("Recitation 8: Native or invader? Reading lamprey genealogies"),
  helpText("Tip: write down your prediction BEFORE you press a button or move a slider.",
           "Slider defaults are not the recitation's numbers. Enter your own."),
  tabsetPanel(id = "tabs",

    # ---- tab 1 -------------------------------------------------------
    tabPanel("1. Two lineages (dice)",
      sidebarLayout(
        sidebarPanel(width = 3,
          sliderInput("N1", "N (diploid lampreys in the toy population)", min = 2, max = 20, value = 5, step = 1),
          helpText(HTML("Gene copies per generation: 2N. Each generation back, each lineage picks a parent copy at random.",
                        "They coalesce when they pick the same one, probability 1/(2N).")),
          actionButton("roll1", "Trace 1 pair"), actionButton("roll10", "Trace 10"),
          actionButton("roll100", "Trace 100"), actionButton("reset1", "Reset"),
          hr(),
          textAreaInput("class_T2", "Class data: paste T2 values (commas or spaces)", "", rows = 3),
          checkboxInput("use_class", "Plot the class data instead of the app's runs", FALSE)
        ),
        mainPanel(width = 9,
          fluidRow(column(5, plotOutput("grid_plot", height = "460px")),
                   column(7, plotOutput("t2_hist", height = "460px"))),
          htmlOutput("t2_text")))),

    # ---- tab 2 -------------------------------------------------------
    tabPanel("2. Losing diversity",
      sidebarLayout(
        sidebarPanel(width = 3,
          numericInput("t_found", "t (generations since founding)", value = 50, min = 1, max = 1e5),
          numericInput("ratio_obs", HTML("Observed H<sub>t</sub>/H<sub>0</sub> (your value)"), value = 0.75, min = 0.001, max = 0.999, step = 0.01),
          hr(),
          checkboxInput("founder2", "Add a tiny founding generation", FALSE),
          conditionalPanel("input.founder2",
            sliderInput("Nf2", HTML("N<sub>f</sub> (founders, one generation)"), min = 1, max = 50, value = 8, step = 1)),
          helpText(HTML("Curve: H<sub>t</sub>/H<sub>0</sub> = (1 \u2212 1/2N<sub>e</sub>)<sup>t</sup>.",
                        "With founders: (1 \u2212 1/2N<sub>f</sub>)(1 \u2212 1/2N<sub>e</sub>)<sup>t\u22121</sup>."))
        ),
        mainPanel(width = 9,
          fluidRow(column(6, plotOutput("h_vs_ne", height = "420px")),
                   column(6, plotOutput("h_vs_t", height = "420px"))),
          htmlOutput("h_text")))),

    # ---- tab 3 -------------------------------------------------------
    tabPanel("3. Waiting times & MRCA",
      sidebarLayout(
        sidebarPanel(width = 3,
          sliderInput("n3", "n (sampled gene copies)", min = 2, max = 20, value = 6, step = 1),
          numericInput("Ne3", HTML("N<sub>e</sub>"), value = 500, min = 1, max = 1e7),
          numericInput("gen_yr", "Years per generation", value = 5, min = 0.1, max = 50, step = 0.5),
          actionButton("sim3", "Draw a random genealogy"),
          checkboxInput("show_exp3", "Show the expected (average) genealogy", TRUE),
          numericInput("event3", "Mark an event (years ago, 0 = none)", value = 0, min = 0)
        ),
        mainPanel(width = 9,
          fluidRow(column(6, plotOutput("tree3", height = "430px")),
                   column(6, plotOutput("tmrca_n", height = "430px"))),
          tableOutput("wait_table"),
          htmlOutput("t3_text")))),

    # ---- tab 4 -------------------------------------------------------
    tabPanel("4. Branches & segregating sites",
      sidebarLayout(
        sidebarPanel(width = 3,
          sliderInput("n4", "n (sampled gene copies)", min = 2, max = 100, value = 8, step = 1),
          numericInput("Ne4", HTML("N<sub>e</sub>"), value = 20000, min = 1, max = 1e8),
          numericInput("mu4", HTML("\u03bc per locus per generation"), value = 5e-6, min = 0, step = 1e-6),
          actionButton("sim4", "Simulate 500 genealogies"),
          hr(),
          h4(HTML("Watterson's \u03b8<sub>W</sub> calculator")),
          numericInput("S_in", "S (segregating sites)", value = 50, min = 0),
          numericInput("n_in", "n (copies in that sample)", value = 8, min = 2)
        ),
        mainPanel(width = 9,
          fluidRow(column(6, plotOutput("stage_bar", height = "380px")),
                   column(6, plotOutput("an_plot", height = "380px"))),
          plotOutput("S_hist", height = "250px"),
          htmlOutput("t4_text")))),

    # ---- tab 5 -------------------------------------------------------
    tabPanel("5. Pipes: native or invader?",
      sidebarLayout(
        sidebarPanel(width = 3,
          h4("Two-pipe model"),
          numericInput("tau5", "t: generations since Champlain branched off", value = 300, min = 1),
          numericInput("NeC5", HTML("N<sub>e</sub> of Champlain since then"), value = 2000, min = 1),
          numericInput("NeA5", HTML("N<sub>e</sub> of the Atlantic"), value = 50000, min = 1),
          numericInput("Nf5", HTML("Founders N<sub>f</sub> (one generation, 0 = none)"), value = 0, min = 0),
          numericInput("mu5", HTML("\u03bc per locus per generation"), value = 5e-6, min = 0, step = 1e-6),
          fluidRow(column(6, numericInput("nC5", "Champlain copies", value = 6, min = 2, max = 20)),
                   column(6, numericInput("nA5", "Atlantic copies", value = 6, min = 2, max = 20))),
          numericInput("L5", "Unlinked loci", value = 20, min = 1, max = 200),
          actionButton("sim5", "Simulate loci"),
          actionButton("save5", "Save result for comparison"),
          hr(),
          h4("Pair curve"),
          fluidRow(column(6, numericInput("NeP1", HTML("N<sub>e</sub> curve 1"), value = 500, min = 1)),
                   column(6, numericInput("NeP2", HTML("N<sub>e</sub> curve 2"), value = 4000, min = 1))),
          fluidRow(column(6, numericInput("tP1", "Mark t 1", value = 50, min = 0)),
                   column(6, numericInput("tP2", "Mark t 2", value = 1000, min = 0)))
        ),
        mainPanel(width = 9,
          fluidRow(column(6, plotOutput("pair_curve", height = "380px")),
                   column(6, plotOutput("tree5", height = "380px"))),
          fluidRow(column(6, radioButtons("ytrans5", "Tree time axis", c("Log" = "log", "Linear" = "lin"), inline = TRUE)),
                   column(6, numericInput("locus5", "Show locus number", value = 1, min = 1))),
          tableOutput("pipe_table"),
          htmlOutput("t5_text")))),

    # ---- tab 6 -------------------------------------------------------
    tabPanel("6. Site frequency spectrum",
      sidebarLayout(
        sidebarPanel(width = 3,
          radioButtons("sfs_src", "Spectra to analyse",
                       c("Typed in below" = "typed", "Simulated in tab 5" = "sim")),
          conditionalPanel("input.sfs_src == 'typed'",
            numericInput("n6", "n (copies per sample)", value = 8, min = 3, max = 50),
            textInput("sfs1", "Population 1 SFS (classes c = 1 to n \u2212 1)", "30, 12, 9, 7, 6, 5, 5"),
            textInput("lab1", "Population 1 name", "Population 1"),
            textInput("sfs2", "Population 2 SFS", "8, 7, 7, 6, 6, 6, 5"),
            textInput("lab2", "Population 2 name", "Population 2")),
          hr(),
          h4("Example trees and expected shapes"),
          radioButtons("hist6", "History", c("Constant size" = "const",
                                            "Recent expansion" = "exp",
                                            "Recent bottleneck" = "bott")),
          sliderInput("n6t", "n for example tree", min = 4, max = 12, value = 6),
          actionButton("sim6", "New example tree"),
          radioButtons("ytrans6", "Tree time axis", c("Log" = "log", "Linear" = "lin"), inline = TRUE),
          checkboxInput("shape6", "Overlay this history's expected SFS on the bar charts", FALSE),
          helpText("Expansion: N_e = 20,000 now, 200 before 400 generations ago.",
                   "Bottleneck: N_e = 20,000 now, 100 from 100 to 160 generations ago, 20,000 before.")
        ),
        mainPanel(width = 9,
          fluidRow(column(6, plotOutput("sfs_p1", height = "330px")),
                   column(6, plotOutput("sfs_p2", height = "330px"))),
          tableOutput("sfs_table"),
          fluidRow(column(6, plotOutput("tree6", height = "360px")),
                   column(6, htmlOutput("t6_text"))))))
  )
)

# ---------- server ----------------------------------------------------
server <- function(input, output, session) {

  # ===== tab 1: dice =====
  runs1 <- reactiveVal(numeric(0)); last1 <- reactiveVal(NULL)
  do_runs <- function(k) {
    res <- lapply(1:k, function(z) trace_two(2 * input$N1))
    runs1(c(runs1(), sapply(res, `[[`, "T2"))); last1(res[[k]])
  }
  observeEvent(input$roll1, do_runs(1))
  observeEvent(input$roll10, do_runs(10))
  observeEvent(input$roll100, do_runs(100))
  observeEvent(list(input$reset1, input$N1), { runs1(numeric(0)); last1(NULL) }, ignoreInit = TRUE)

  t2_data <- reactive({
    if (isTRUE(input$use_class)) {
      v <- suppressWarnings(as.numeric(strsplit(trimws(input$class_T2), "[,[:space:]]+")[[1]]))
      v[!is.na(v) & v >= 1]
    } else runs1()
  })

  output$grid_plot <- renderPlot({
    N2 <- 2 * input$N1; lp <- last1()
    G <- if (is.null(lp)) 8 else min(nrow(lp$path), 25)
    Gshow <- max(G, 8)
    par(mar = c(4.5, 4.5, 3, 1))
    plot(NA, xlim = c(0.5, N2 + 0.5), ylim = c(-0.5, Gshow - 0.5), xaxt = "n", yaxt = "n",
         xlab = "Gene copy", ylab = "Generations back", main = "Last traced pair")
    axis(1, at = 1:N2); axis(2, at = 0:(Gshow - 1), las = 1, cex.axis = 0.8)
    for (g in 0:(Gshow - 1)) points(1:N2, rep(g, N2), pch = 21, bg = "grey92", col = "grey60", cex = 1.6)
    if (!is.null(lp)) {
      pth <- lp$path[1:G, , drop = FALSE]
      lines(pth[, 1] + 0.08, 0:(G - 1), col = col_C, lwd = 3, type = "o", pch = 19)
      lines(pth[, 2] - 0.08, 0:(G - 1), col = col_A, lwd = 3, type = "o", pch = 19)
      if (nrow(lp$path) <= 25) points(lp$path[G, 1], G - 1, pch = 8, cex = 3, lwd = 2)
      legend("topright", c("lineage 1", "lineage 2", "coalescence"), col = c(col_C, col_A, "black"),
             lwd = c(3, 3, NA), pch = c(19, 19, 8), bty = "n", bg = "white", cex = 0.85)
    } else text(N2 / 2 + 0.5, (G - 1) / 2, "Press a button to trace a pair", cex = 1.1)
  })

  output$t2_hist <- renderPlot({
    v <- t2_data(); N2 <- 2 * input$N1; tmax <- max(20, if (length(v)) max(v) else 0)
    expd <- (1 - 1 / N2)^(0:(tmax - 1)) / N2
    obs <- if (length(v)) tabulate(v, nbins = tmax) / length(v) else rep(0, tmax)
    par(mar = c(4.5, 4.5, 3, 1))
    b <- barplot(obs, names.arg = 1:tmax, col = "grey80", border = "grey50", las = 1,
                 ylim = c(0, max(c(obs, expd)) * 1.15), xlab = expression(T[2] ~ "(generations)"),
                 ylab = "Proportion of runs",
                 main = sprintf("Distribution of T2 (%d runs, 2N = %d)", length(v), N2))
    lines(b, expd, type = "b", pch = 19, col = col_C, lwd = 2)
    legend("topright", c("observed", "expected (1 - 1/2N)^(t-1) (1/2N)"),
           fill = c("grey80", NA), border = c("grey50", NA), col = c(NA, col_C),
           lwd = c(NA, 2), pch = c(NA, 19), bty = "n")
  })

  output$t2_text <- renderUI({
    v <- t2_data(); N2 <- 2 * input$N1
    if (!length(v)) return(HTML("No runs yet."))
    HTML(sprintf(paste0("Runs: <b>%d</b>. Mean T<sub>2</sub> = <b>%s</b> (expected 2N = %d). ",
                        "Most common value: <b>%s</b>. Shortest %d, longest %d. ",
                        "Proportion of runs longer than 2N: <b>%s</b>."),
                 length(v), fmt(mean(v)), N2, names(which.max(table(v))), min(v), max(v),
                 fmt(mean(v > N2), 2)))
  })

  # ===== tab 2: losing diversity =====
  ne_grid <- 10^seq(0.5, 5, length.out = 300)
  ratio_fun <- function(Ne, t) {
    if (isTRUE(input$founder2)) (1 - 1 / (2 * input$Nf2)) * (1 - 1 / (2 * Ne))^(t - 1)
    else (1 - 1 / (2 * Ne))^t
  }
  ne_needed <- reactive({
    r <- input$ratio_obs; t <- input$t_found
    f <- function(lNe) ratio_fun(10^lNe, t) - r
    if (f(log10(0.51)) > 0 || f(8) < 0) return(NA)
    10^uniroot(f, c(log10(0.51), 8))$root
  })

  output$h_vs_ne <- renderPlot({
    t <- input$t_found
    par(mar = c(5, 5, 3, 2))
    plot(ne_grid, ratio_fun(ne_grid, t), log = "x", type = "l", lwd = 3, col = col_main, las = 1,
         ylim = c(0, 1), xaxt = "n", xlab = expression(N[e] ~ "(log scale)"),
         ylab = expression(H[t] / H[0]), main = sprintf("Diversity kept after t = %s generations", fmt(t)))
    axis(1, at = 10^(0:5), labels = format(10^(0:5), big.mark = ",", scientific = FALSE))
    lines(ne_grid, exp(-t / (2 * ne_grid)), col = col_mark, lwd = 2, lty = 2)
    abline(h = input$ratio_obs, col = col_C, lwd = 2)
    ne <- ne_needed(); if (!is.na(ne)) { abline(v = ne, col = col_C, lty = 3); points(ne, input$ratio_obs, pch = 19, col = col_C, cex = 1.5) }
    legend("bottomright", c("exact (1 - 1/2Ne)^t", "approx. exp(-t/2Ne)", "your observed ratio"),
           col = c(col_main, col_mark, col_C), lwd = c(3, 2, 2), lty = c(1, 2, 1), bty = "n")
  })

  output$h_vs_t <- renderPlot({
    tt <- 0:max(100, 3 * input$t_found); nes <- c(10, 100, 1000, 10000)
    cols <- c(col_C, col_mark, col_alt, col_main)
    par(mar = c(5, 5, 3, 2))
    plot(NA, xlim = range(tt), ylim = c(0, 1), las = 1, xlab = "Generations since founding",
         ylab = expression(H[t] / H[0]), main = "Loss of diversity over time")
    for (i in seq_along(nes)) lines(tt, (1 - 1 / (2 * nes[i]))^tt, col = cols[i], lwd = 2.5)
    ne <- ne_needed(); if (!is.na(ne)) lines(tt, (1 - 1 / (2 * ne))^tt, col = "black", lwd = 2, lty = 2)
    abline(v = input$t_found, lty = 3, col = col_ref); abline(h = input$ratio_obs, lty = 3, col = col_ref)
    legend("bottomleft", c(paste("Ne =", format(nes, big.mark = ",")), if (!is.na(ne)) sprintf("Ne = %s (fits your ratio)", fmt(ne))),
           col = c(cols, if (!is.na(ne)) "black"), lwd = 2.5, lty = c(rep(1, 4), if (!is.na(ne)) 2), bty = "n")
  })

  output$h_text <- renderUI({
    ne <- ne_needed()
    HTML(paste0(
      sprintf("To keep only %s of the founding diversity after %s generations, N<sub>e</sub> must have been about <b>%s</b> every generation.",
              fmt(input$ratio_obs), fmt(input$t_found), if (is.na(ne)) "(not reachable with these settings)" else fmt(ne)),
      if (isTRUE(input$founder2)) sprintf(" The founding generation alone keeps 1 \u2212 1/2N<sub>f</sub> = <b>%s</b> of the diversity.",
                                         fmt(1 - 1 / (2 * input$Nf2))) else ""))
  })

  # ===== tab 3: waiting times =====
  wait_df <- reactive({
    n <- input$n3; Ne <- input$Ne3; k <- n:2
    ET <- 4 * Ne / (k * (k - 1))
    data.frame(k = k, pairs = choose(k, 2), `E[T_k] (gens)` = ET, `E[T_k] (years)` = ET * input$gen_yr,
               `Time back at merger (gens)` = cumsum(ET), check.names = FALSE)
  })
  tree3 <- reactiveVal(NULL)
  observeEvent(list(input$sim3, input$n3, input$Ne3), {
    if (isTRUE(input$sim3 > 0)) tree3(sim_tree_epochs(input$n3, 0, input$Ne3))
  })

  output$tree3 <- renderPlot({
    n <- input$n3; d <- wait_df(); tr <- tree3()
    if (!is.null(tr) && tr$n != n) tr <- NULL
    ymax <- max(c(sum(d[[3]]), if (!is.null(tr)) max(tr$time)))
    par(mar = c(4, 5, 3, 5))
    plot(NA, xlim = c(0.5, n + 0.5), ylim = c(0, ymax * 1.05), xaxt = "n", las = 1,
         xlab = "", ylab = "Generations ago", main = "Genealogy drawn to scale", bty = "n")
    yr <- pretty(c(0, ymax * input$gen_yr)); axis(4, at = yr / input$gen_yr, labels = format(yr, big.mark = ","), las = 1, col.axis = "grey40")
    mtext("Years ago", side = 4, line = 3.5, col = "grey40")
    if (isTRUE(input$show_exp3)) {
      # expected genealogy: a "ladder" with mergers at their expected times
      tm <- d[[5]]; xs <- 1:n; ycur <- rep(0, n); pos <- 1:n
      for (j in seq_along(tm)) {
        a <- pos[1]; b <- pos[2]
        segments(xs[a], ycur[a], xs[a], tm[j], col = col_ref, lwd = 4)
        segments(xs[b], ycur[b], xs[b], tm[j], col = col_ref, lwd = 4)
        segments(xs[a], tm[j], xs[b], tm[j], col = col_ref, lwd = 4)
        xs[a] <- (xs[a] + xs[b]) / 2; ycur[a] <- tm[j]; pos <- c(a, pos[-(1:2)])
      }
      abline(h = tm, lty = 3, col = "grey80")
      text(n + 0.5, tm, paste0("k=", d$k), cex = 0.7, col = "grey40", pos = 2)
    }
    if (!is.null(tr)) {
      nn <- length(tr$time); root <- which(is.na(tr$parent))
      kids <- lapply(1:nn, function(i) which(tr$parent == i)); ord <- integer(0)
      walk <- function(i) { if (!length(kids[[i]])) ord <<- c(ord, i) else for (k in kids[[i]]) walk(k) }
      walk(root); x <- numeric(nn); x[ord] <- seq_along(ord)
      sx <- function(i) { if (length(kids[[i]])) { for (k in kids[[i]]) sx(k); x[i] <<- mean(x[kids[[i]]]) } }
      sx(root)
      for (i in which(!is.na(tr$parent))) segments(x[i], tr$time[i], x[i], tr$time[tr$parent[i]], col = col_main, lwd = 2)
      for (i in setdiff(1:nn, ord)) segments(min(x[kids[[i]]]), tr$time[i], max(x[kids[[i]]]), tr$time[i], col = col_main, lwd = 2)
    }
    if (input$event3 > 0) {
      abline(h = input$event3 / input$gen_yr, col = col_C, lwd = 2, lty = 2)
      text(1, input$event3 / input$gen_yr, "your event", pos = 3, col = col_C, cex = 0.85)
    }
    legend("topleft", c(if (isTRUE(input$show_exp3)) "expected", if (!is.null(tr)) "one random genealogy"),
           col = c(if (isTRUE(input$show_exp3)) col_ref, if (!is.null(tr)) col_main), lwd = 3, bty = "n")
  })

  output$tmrca_n <- renderPlot({
    ns <- 2:64
    par(mar = c(5, 5, 3, 2))
    plot(ns, 4 * (1 - 1 / ns), type = "l", lwd = 3, col = col_main, log = "x", las = 1, ylim = c(0, 4.3),
         xlab = "n (sampled copies, log scale)", ylab = expression(E[T[MRCA]] / N[e]),
         main = expression("Expected " * T[MRCA] * " in units of " * N[e]))
    abline(h = 4, lty = 2, col = col_C, lwd = 2)
    points(input$n3, 4 * (1 - 1 / input$n3), pch = 19, cex = 1.6, col = col_main)
    text(2.2, 4, expression(4 * N[e]), pos = 3, col = col_C)
  })

  output$wait_table <- renderTable(wait_df(), digits = 1)

  output$t3_text <- renderUI({
    d <- wait_df(); n <- input$n3; Ne <- input$Ne3
    tm <- 4 * Ne * (1 - 1 / n)
    HTML(sprintf(paste0("Sum of the table: <b>%s</b> generations. Formula 4N<sub>e</sub>(1 \u2212 1/n): <b>%s</b> generations ",
                        "(<b>%s</b> years). Share of the depth spent with only two lineages: <b>%s</b>."),
                 fmt(sum(d[[3]]), 5), fmt(tm, 5), fmt(tm * input$gen_yr, 5), fmt(d[[3]][nrow(d)] / sum(d[[3]]), 3)))
  })

  # ===== tab 4: branches and S =====
  output$stage_bar <- renderPlot({
    n <- input$n4; k <- n:2; Ne <- input$Ne4
    bl <- 4 * Ne / (k - 1)
    par(mar = c(5, 5, 3, 2))
    barplot(rev(bl), names.arg = rev(k), col = ifelse(rev(k) == 2, col_C, col_main), border = NA, las = 1,
            xlab = "k (lineages during the stage)", ylab = "Expected branch length (generations)",
            main = expression("Branch length per stage, " * k %.% E[T[k]] == 4 * N[e] / (k - 1)))
    mtext(sprintf("k = 2 stage: %s   all other stages together: %s", fmt(4 * Ne), fmt(sum(bl) - 4 * Ne)),
          side = 3, line = 0, cex = 0.85)
  })

  output$an_plot <- renderPlot({
    ns <- 2:100
    par(mar = c(5, 5, 3, 2))
    plot(ns, a_n(ns), type = "l", lwd = 3, col = col_C, las = 1, ylim = c(0, max(a_n(100)) * 1.05),
         xlab = "n (sampled copies)", ylab = "Value", main = "Branches keep growing, depth levels off")
    lines(ns, 1 - 1 / ns, col = col_main, lwd = 3)
    points(input$n4, a_n(input$n4), pch = 19, col = col_C, cex = 1.5)
    points(input$n4, 1 - 1 / input$n4, pch = 19, col = col_main, cex = 1.5)
    legend("topleft", c(expression(a[n] * " (total branch length / " * 4 * N[e] * ")"),
                        expression(1 - 1/n * " (tree depth / " * 4 * N[e] * ")")),
           col = c(col_C, col_main), lwd = 3, bty = "n")
  })

  sims4 <- reactiveVal(NULL)
  observeEvent(input$sim4, {
    S <- replicate(500, {
      tr <- sim_tree_epochs(input$n4, 0, input$Ne4)
      bi <- branch_info(tr); sum(rpois(length(bi$len), input$mu4 * bi$len))
    })
    sims4(list(S = S, n = input$n4, Ne = input$Ne4, mu = input$mu4))
  })

  output$S_hist <- renderPlot({
    sv <- sims4(); par(mar = c(4.5, 4.5, 2.5, 2))
    if (is.null(sv)) { plot.new(); text(0.5, 0.5, "Press 'Simulate 500 genealogies' to see how S varies among loci."); return() }
    hist(sv$S, breaks = seq(-0.5, max(sv$S) + 0.5, 1), col = "grey80", border = "grey50", las = 1,
         xlab = "S at one locus", main = sprintf("S across 500 simulated loci (n = %d, theta = %s)", sv$n, fmt(4 * sv$Ne * sv$mu)))
    abline(v = 4 * sv$Ne * sv$mu * a_n(sv$n), col = col_C, lwd = 3)
    abline(v = mean(sv$S), col = col_main, lwd = 2, lty = 2)
    legend("topright", c("E[S] = theta a_n", "simulated mean"), col = c(col_C, col_main), lwd = c(3, 2), lty = c(1, 2), bty = "n")
  })

  output$t4_text <- renderUI({
    n <- input$n4; th <- 4 * input$Ne4 * input$mu4
    HTML(sprintf(paste0("\u03b8 = 4N<sub>e</sub>\u03bc = <b>%s</b> per locus. a<sub>%d</sub> = %s, so E[S] = <b>%s</b>. ",
                        "With 10\u00d7 the sample (n = %d): a = %s, E[S] = <b>%s</b>, while 1 \u2212 1/n only goes from %s to %s.<br>",
                        "Calculator: \u03b8<sub>W</sub> = S / a<sub>n</sub> = %s / %s = <b>%s</b>."),
                 fmt(th, 4), n, fmt(a_n(n), 4), fmt(th * a_n(n), 4), 10 * n, fmt(a_n(10 * n), 4),
                 fmt(th * a_n(10 * n), 4), fmt(1 - 1 / n, 3), fmt(1 - 1 / (10 * n), 3),
                 fmt(input$S_in), fmt(a_n(input$n_in), 4), fmt(input$S_in / a_n(input$n_in), 4)))
  })

  # ===== tab 5: pipes =====
  output$pair_curve <- renderPlot({
    tmax <- max(3000, 1.2 * c(input$tP1, input$tP2)); tt <- seq(0, tmax, length.out = 400)
    f <- function(t, Ne) 1 - exp(-t / (2 * Ne))
    par(mar = c(5, 5, 3, 2))
    plot(tt, f(tt, input$NeP1), type = "l", lwd = 3, col = col_C, las = 1, ylim = c(0, 1),
         xlab = "t (generations back to the branch point)",
         ylab = "P(two lineages merged inside Champlain)", main = expression(1 - e^{-t / (2 * N[e])}))
    lines(tt, f(tt, input$NeP2), lwd = 3, col = col_main)
    for (tm in c(input$tP1, input$tP2)) {
      abline(v = tm, lty = 3, col = col_ref)
      points(c(tm, tm), c(f(tm, input$NeP1), f(tm, input$NeP2)), pch = 19, col = c(col_C, col_main), cex = 1.4)
    }
    legend("bottomright", paste("Ne =", format(c(input$NeP1, input$NeP2), big.mark = ",")),
           col = c(col_C, col_main), lwd = 3, bty = "n")
  })

  sim5 <- reactiveVal(NULL); saved5 <- reactiveVal(NULL)
  run_pipes <- function() {
    nC <- input$nC5; nA <- input$nA5
    loci <- lapply(1:input$L5, function(l) {
      tr <- sim_tree_split(nC, nA, input$NeC5, input$NeA5, input$tau5, input$Nf5)
      m <- add_mutations(tr, input$mu5)
      cc <- m$carriers[, 1:nC, drop = FALSE]; ca <- m$carriers[, (nC + 1):(nC + nA), drop = FALSE]
      cC <- rowSums(cc); cA <- rowSums(ca)
      list(tree = tr,
           mono = is_monophyletic(tr, "C"),
           private = any((cC > 0 & cA == 0) | (cC < nC & cA == nA)),
           n_pipe = m$n_pipe,
           C = pop_stats(cc), A = pop_stats(ca))
    })
    # pair coalescence inside Champlain: do copies C1 and C2 share an ancestor younger than t?
    for (l in seq_along(loci)) {
      tr <- loci[[l]]$tree
      anc <- which(tr$tips[, 1] & tr$tips[, 2]); loci[[l]]$pair_in <- min(tr$time[anc]) < input$tau5
    }
    list(loci = loci, pars = list(tau = input$tau5, NeC = input$NeC5, NeA = input$NeA5, Nf = input$Nf5,
                                  mu = input$mu5, nC = nC, nA = nA, L = input$L5))
  }
  observeEvent(input$sim5, sim5(run_pipes()))
  observeEvent(input$save5, if (!is.null(sim5())) saved5(sim5()))

  summ5 <- function(s) {
    if (is.null(s)) return(NULL)
    lo <- s$loci; p <- s$pars
    g <- function(f) sum(sapply(lo, f))
    piC <- g(function(z) z$C$pi); piA <- g(function(z) z$A$pi)
    twC <- g(function(z) z$C$thetaW); twA <- g(function(z) z$A$thetaW)
    c(`Settings` = sprintf("t=%s, NeC=%s, NeA=%s, Nf=%s", fmt(p$tau), fmt(p$NeC), fmt(p$NeA), p$Nf),
      `Loci where C1 and C2 merge inside Champlain` = sprintf("%d of %d", g(function(z) z$pair_in), p$L),
      `Loci where all Champlain copies form their own cluster` = sprintf("%d of %d", g(function(z) z$mono), p$L),
      `Loci with a Champlain allele not seen in the Atlantic sample` = sprintf("%d of %d", g(function(z) z$private), p$L),
      `Mutations that arose inside the Champlain pipe (all loci)` = as.character(g(function(z) z$n_pipe)),
      `S Champlain / Atlantic (summed)` = sprintf("%d / %d", g(function(z) z$C$S), g(function(z) z$A$S)),
      `pi Champlain / Atlantic (summed)` = sprintf("%s / %s", fmt(piC), fmt(piA)),
      `pi minus theta_W, Champlain / Atlantic` = sprintf("%s / %s", fmt(piC - twC), fmt(piA - twA)))
  }

  output$pipe_table <- renderTable({
    a <- summ5(sim5()); if (is.null(a)) return(data.frame(Note = "Press 'Simulate loci'."))
    df <- data.frame(Quantity = names(a), Current = unname(a), check.names = FALSE)
    b <- summ5(saved5()); if (!is.null(b)) df$Saved <- unname(b)
    df
  })

  output$tree5 <- renderPlot({
    s <- sim5()
    if (is.null(s)) { plot.new(); text(0.5, 0.5, "Press 'Simulate loci' to draw a gene tree."); return() }
    l <- min(max(1, input$locus5), length(s$loci)); tr <- s$loci[[l]]$tree
    isC <- tr$pop == "C"
    bc <- function(i) {
      allC <- all(isC[tr$tips[i, ]])
      if (allC && tr$time[i] < s$pars$tau) c(col_C, col_A) else col_A
    }
    plot_tree(tr, ytrans = input$ytrans5, tau = s$pars$tau, branch_col = bc,
              tip_col = ifelse(isC, col_C, col_A),
              main = sprintf("Locus %d: orange = inside the Champlain pipe", l))
  })

  output$t5_text <- renderUI({
    p <- list(tau = input$tau5, NeC = input$NeC5, nC = input$nC5, mu = input$mu5, L = input$L5)
    HTML(sprintf(paste0("Pair curve formula: P = 1 \u2212 e<sup>\u2212t/(2N<sub>e</sub>)</sup>. For your two-pipe settings: <b>%s</b>.<br>",
                        "Upper bound on Champlain-pipe branch length per locus: n \u00d7 t = %s generations, so at most about <b>%s</b> ",
                        "mutations can arise inside Champlain across %d loci.<br>",
                        "Compare the last two cluster/allele rows. An allele \"not seen in the Atlantic sample\" can be one that the small Atlantic sample simply missed."),
                 fmt(1 - exp(-p$tau / (2 * p$NeC))), fmt(p$nC * p$tau), fmt(p$nC * p$tau * p$mu * p$L), p$L))
  })

  # ===== tab 6: SFS =====
  parse_sfs <- function(txt) {
    v <- suppressWarnings(as.numeric(strsplit(trimws(txt), "[,[:space:]]+")[[1]])); v[!is.na(v)]
  }
  spectra <- reactive({
    if (input$sfs_src == "sim") {
      s <- sim5(); if (is.null(s)) return(NULL)
      list(n = s$pars$nC, nA = s$pars$nA,
           s1 = Reduce(`+`, lapply(s$loci, function(z) z$A$sfs)), l1 = "Atlantic (simulated)",
           s2 = Reduce(`+`, lapply(s$loci, function(z) z$C$sfs)), l2 = "Champlain (simulated)")
    } else list(n = input$n6, nA = input$n6, s1 = parse_sfs(input$sfs1), l1 = input$lab1,
                s2 = parse_sfs(input$sfs2), l2 = input$lab2)
  })

  hist_pars <- reactive(switch(input$hist6,
    const = list(breaks = 0, Nes = 20000),
    exp   = list(breaks = c(0, 400), Nes = c(20000, 200)),
    bott  = list(breaks = c(0, 100, 160), Nes = c(20000, 100, 20000))))

  shape6 <- reactive({ if (!isTRUE(input$shape6)) return(NULL); sp <- spectra(); if (is.null(sp)) return(NULL)
    hp <- hist_pars(); set.seed(8); list(a = sfs_shape(sp$nA, hp$breaks, hp$Nes), b = sfs_shape(sp$n, hp$breaks, hp$Nes)) })

  sfs_plot <- function(x, n, lab, shape) {
    par(mar = c(4.5, 4.5, 3, 1))
    if (length(x) != n - 1 || sum(x) == 0) {
      plot.new(); text(0.5, 0.5, sprintf("Need %d numbers (classes 1 to %d) for %s.", n - 1, n - 1, lab)); return()
    }
    cs <- 1:(n - 1); obs <- x / sum(x); expd <- (1 / cs) / a_n(n)
    m <- rbind(obs, expd, if (!is.null(shape)) shape)
    barplot(m, beside = TRUE, names.arg = cs, las = 1, border = NA,
            col = c(col_main, "grey75", if (!is.null(shape)) col_alt), ylim = c(0, max(m) * 1.15),
            xlab = "c (copies carrying the derived allele j)", ylab = "Proportion of segregating sites",
            main = sprintf("%s (S = %s)", lab, fmt(sum(x))))
    legend("topright", c("observed", "constant size: (1/c)/a_n", if (!is.null(shape)) "selected history"),
           fill = c(col_main, "grey75", if (!is.null(shape)) col_alt), border = NA, bty = "n")
  }
  output$sfs_p1 <- renderPlot({ sp <- spectra(); if (is.null(sp)) { plot.new(); text(0.5, 0.5, "Run tab 5 first."); return() }
    sfs_plot(sp$s1, sp$nA, sp$l1, shape6()$a) })
  output$sfs_p2 <- renderPlot({ sp <- spectra(); if (is.null(sp)) { plot.new(); text(0.5, 0.5, "Run tab 5 first."); return() }
    sfs_plot(sp$s2, sp$n, sp$l2, shape6()$b) })

  stats_row <- function(x, n, lab) {
    if (length(x) != n - 1) return(NULL)
    cs <- 1:(n - 1); S <- sum(x); pi <- sum(cs * (n - cs) * x) / choose(n, 2); tw <- S / a_n(n)
    data.frame(Population = lab, S = S, `Singleton share` = x[1] / S, `pi (avg pairwise differences)` = pi,
               `theta_W = S / a_n` = tw, `pi - theta_W` = pi - tw,
               `Sign` = ifelse(abs(pi - tw) < 1e-9, "0", ifelse(pi > tw, "positive", "negative")), check.names = FALSE)
  }
  output$sfs_table <- renderTable({ sp <- spectra(); if (is.null(sp)) return(NULL)
    rbind(stats_row(sp$s1, sp$nA, sp$l1), stats_row(sp$s2, sp$n, sp$l2)) }, digits = 2)

  tree6 <- reactiveVal(NULL)
  observeEvent(list(input$sim6, input$hist6, input$n6t), {
    req(input$hist6, input$n6t); hp <- hist_pars(); tree6(sim_tree_epochs(input$n6t, hp$breaks, hp$Nes))
  })
  output$tree6 <- renderPlot({
    tr <- tree6(); if (is.null(tr)) return()
    term <- function(i) if (i <= tr$n) col_C else "grey40"
    yt <- if (is.null(input$ytrans6)) "log" else input$ytrans6
    plot_tree(tr, ytrans = yt, branch_col = term,
              main = "Example genealogy: terminal branches in orange")
    hp <- hist_pars()
    if (length(hp$breaks) > 1) abline(h = if (yt == "log") log10(1 + hp$breaks[-1]) else hp$breaks[-1], lty = 3, col = col_ref)
  })
  output$t6_text <- renderUI({
    tr <- tree6(); if (is.null(tr)) return(NULL)
    bi <- branch_info(tr); term <- sum(bi$len[bi$node <= tr$n]); tot <- sum(bi$len)
    HTML(sprintf(paste0("<br><br>In this tree, terminal branches make up <b>%s</b> of the total branch length ",
                        "(constant-size expectation for n = %d: 1/a<sub>n</sub> = %s).<br><br>",
                        "Mutations on terminal branches become singletons. Press 'New example tree' a few times: ",
                        "how much do single trees vary? Dotted lines mark when the population size changed."),
                 fmt(term / tot, 2), tr$n, fmt(1 / a_n(tr$n), 2)))
  })
}

shinyApp(ui, server)
