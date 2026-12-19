# =====================================================================
#  BIOL 4260 Population Genetics | Recitation 7 companion app
#  Booming grounds: effective population size and the limits of
#  selection in greater prairie chickens
#
#  How to run (RStudio on UVM Open OnDemand, or your own computer):
#    1. install.packages("shiny")      # only the first time
#    2. Open this file and click "Run App", or in the console type:
#         shiny::runApp("recitation7_app.R")
#
#  Only needs the 'shiny' package. All plots use base R graphics.
#
#  Models (lectures 17, 18, 19). Alleles i (new/mutant, frequency p)
#  and j (frequency q = 1 - p). Fitness w_ii = 1 + s, w_ij = 1 + hs,
#  w_jj = 1.
#    Sex ratio:      N_e = 4 N_f N_m / (N_f + N_m)
#    Unequal success within a sex: effective number of breeders of
#                    that sex = (sum x_k)^2 / sum x_k^2, x_k = offspring
#    Harmonic mean:  Nbar_e = T / sum(1 / N_e,t)
#    Heterozygosity: H_T = H_0 prod(1 - 1/(2 N_e,t))
#                        ~ H_0 (1 - 1/(2 Nbar_e))^T
#    Kimura (new mutation, relative to a neutral one):
#                    R = S / (1 - e^-S),   S = 4 N_e h s
#    Exact diffusion (any h, weak selection, p0 = 1/(2N_e)):
#                    u(p0) = int_0^p0 G / int_0^1 G,
#                    G(x) = exp(-2 N_e s [2 h x + (1 - 2h) x^2])
#                    R_exact = 2 N_e u(p0)
# =====================================================================

library(shiny)

# ---------- model functions ------------------------------------------
ne_sex <- function(Nf, Nm) 4 * Nf * Nm / (Nf + Nm)

# effective number of breeders when contributions x are unequal
n_eff <- function(x) sum(x)^2 / sum(x^2)

# draw per-parent contributions with a given coefficient of variation
draw_contrib <- function(n, cv) {
  if (cv <= 0) return(rep(1, n))
  rgamma(n, shape = 1 / cv^2, rate = 1 / cv^2)
}

harm_mean <- function(x) length(x) / sum(1 / x)

parse_series <- function(txt) {
  v <- suppressWarnings(as.numeric(strsplit(gsub("[;\n]", ",", txt), ",")[[1]]))
  v <- v[!is.na(v) & v > 0]
  if (length(v) == 0) NULL else v
}

# expected H after each generation of a series of N_e values
H_exact <- function(H0, ne) H0 * cumprod(c(1, 1 - 1 / (2 * ne)))
H_const <- function(H0, ne, T) H0 * (1 - 1 / (2 * ne))^(0:T)

# Kimura relative fixation probability, safe at S = 0
R_kimura <- function(S) {
  out <- S / (-expm1(-S))
  out[abs(S) < 1e-8] <- 1
  out
}

# exact diffusion result for any h (log-scaled to avoid overflow)
x_grid <- sort(unique(c(seq(0, 1, length.out = 20001),
                        10^seq(-9, 0, length.out = 3001),
                        1 - 10^seq(-9, 0, length.out = 3001))))
trap <- function(x, y) sum(diff(x) * (head(y, -1) + tail(y, -1)) / 2)

R_exact <- function(Ne, s, h) {
  if (s == 0) return(1)
  g <- function(x) -2 * Ne * s * (2 * h * x + (1 - 2 * h) * x^2)
  gx <- g(x_grid); m <- max(gx)
  denom <- trap(x_grid, exp(gx - m))
  p0 <- 1 / (2 * Ne)
  xs <- seq(0, p0, length.out = 2001)
  numer <- trap(xs, exp(g(xs) - m))
  2 * Ne * numer / denom
}

# Wright-Fisher simulation of many independent new mutations (one copy each)
sim_fates <- function(Ne, s, h, reps, keep = 40) {
  twoN <- 2 * Ne
  x <- rep(1L, reps)
  maxgen <- 40 * Ne + 200
  tr <- matrix(NA_real_, nrow = maxgen + 1, ncol = min(keep, reps))
  tr[1, ] <- x[seq_len(ncol(tr))] / twoN
  g <- 0
  while (any(x > 0 & x < twoN) && g < maxgen) {
    p <- x / twoN; q <- 1 - p
    wbar <- p^2 * (1 + s) + 2 * p * q * (1 + h * s) + q^2
    pp <- (p^2 * (1 + s) + p * q * (1 + h * s)) / wbar
    x <- rbinom(reps, twoN, pp)
    g <- g + 1
    tr[g + 1, ] <- x[seq_len(ncol(tr))] / twoN
  }
  list(fixed = sum(x == twoN), lost = sum(x == 0), reps = reps,
       traj = tr[1:(g + 1), , drop = FALSE], gens = g)
}

# many loci: drift + selection (+ optional mutation j -> i) on standing variation
sim_loci <- function(Ne, L, p0, s, h, mu, T) {
  twoN <- 2 * Ne
  p <- rep(p0, L)
  wbar_mat <- matrix(NA_real_, T + 1, L)
  wb <- function(p) { q <- 1 - p; p^2 * (1 + s) + 2 * p * q * (1 + h * s) + q^2 }
  wbar_mat[1, ] <- wb(p)
  for (t in 1:T) {
    p <- p + mu * (1 - p)
    q <- 1 - p
    pp <- (p^2 * (1 + s) + p * q * (1 + h * s)) / wb(p)
    p <- rbinom(L, twoN, pp) / twoN
    wbar_mat[t + 1, ] <- wb(p)
  }
  list(rel_fit = apply(wbar_mat, 1, prod) / prod(wbar_mat[1, ]),
       fixed = sum(p == 1), lost = sum(p == 0), p_end = p)
}

# colour-blind-safe palette (Okabe-Ito)
col_main <- "#0072B2"; col_alt <- "#D55E00"; col_grn <- "#009E73"
col_pink <- "#CC79A7"; col_ref <- "grey55"; col_mark <- "#E69F00"

fmt <- function(x, d = 3) format(signif(x, d), big.mark = ",", scientific = FALSE, trim = TRUE)
fmt_s <- function(x, d = 3) {
  if (!is.finite(x)) return(as.character(x))
  if (x != 0 && (abs(x) < 1e-3 || abs(x) >= 1e6)) formatC(x, format = "e", digits = d - 1) else fmt(x, d)
}

tip <- helpText("Tip: write down your prediction BEFORE you move a slider.")

# ---------- user interface -------------------------------------------
ui <- fluidPage(
  titlePanel("Recitation 7: Effective population size and the limits of selection"),
  tabsetPanel(id = "tabs",

    # ---- tab 1 ----
    tabPanel("1. Who breeds? (sex ratio)",
      sidebarLayout(
        sidebarPanel(width = 3,
          sliderInput("Nf", HTML("N<sub>f</sub>: hens that breed"), min = 1, max = 200, value = 40),
          sliderInput("Nm", HTML("N<sub>m</sub>: males that actually mate"), min = 1, max = 200, value = 6),
          numericInput("Nm_disp", "Males displaying on leks (for comparison)", value = 30, min = 1),
          hr(),
          checkboxInput("unequal", "Breeders of the same sex contribute unequally", FALSE),
          conditionalPanel("input.unequal",
            sliderInput("cv_f", "Variation in hen nest success (CV)", min = 0, max = 2, value = 1, step = 0.1),
            sliderInput("cv_m", "Variation in mating success among mating males (CV)", min = 0, max = 2, value = 0, step = 0.1),
            actionButton("redraw", "Redraw breeders")),
          tip),
        mainPanel(width = 9,
          fluidRow(
            column(7, plotOutput("sex_plot", height = "400px")),
            column(5, plotOutput("sex_bars", height = "400px"))),
          conditionalPanel("input.unequal", plotOutput("contrib_plot", height = "220px")),
          htmlOutput("sex_text")))),

    # ---- tab 2 ----
    tabPanel("2. Memory of a bottleneck",
      sidebarLayout(
        sidebarPanel(width = 3,
          textAreaInput("series", HTML("N<sub>e</sub> in each generation (comma separated)"),
                        value = "500, 350, 250, 120, 50, 25, 12, 12, 15, 20", rows = 3),
          checkboxInput("boom", "Add one more generation at the end", FALSE),
          conditionalPanel("input.boom",
            numericInput("boom_ne", HTML("N<sub>e</sub> of the added generation"), value = 3000, min = 1)),
          sliderInput("range", "Generations to total up (bar chart)", min = 1, max = 10,
                      value = c(6, 10), step = 1),
          tip),
        mainPanel(width = 9,
          fluidRow(
            column(6, plotOutput("ne_plot", height = "400px")),
            column(6, plotOutput("loss_bars", height = "400px"))),
          htmlOutput("hm_text")))),

    # ---- tab 3 ----
    tabPanel("3. Loss of heterozygosity",
      sidebarLayout(
        sidebarPanel(width = 3,
          h4("Past: uses the series from tab 2"),
          sliderInput("H0", HTML("H<sub>0</sub> at the start"), min = 0.05, max = 0.95, value = 0.70, step = 0.01),
          numericInput("H_obs", "Observed H at the end (leave blank if none)", value = NA, min = 0, max = 1, step = 0.01),
          numericInput("N_census", "Census size N (a constant, for comparison)", value = 80, min = 1),
          checkboxInput("sim_loci_H", "Simulate 20 individual loci (drift)", FALSE),
          conditionalPanel("input.sim_loci_H", actionButton("resim_H", "Simulate again")),
          hr(),
          h4("Future: compare two plans"),
          numericInput("H_start", "H now", value = 0.40, min = 0, max = 1, step = 0.01),
          numericInput("NeA", HTML("Plan A: N<sub>e</sub>"), value = 20, min = 1),
          numericInput("NeB", HTML("Plan B: N<sub>e</sub>"), value = 80, min = 1),
          sliderInput("T_fut", "Generations ahead", min = 1, max = 50, value = 15),
          tip),
        mainPanel(width = 9,
          fluidRow(
            column(6, plotOutput("H_past", height = "400px")),
            column(6, plotOutput("H_future", height = "400px"))),
          htmlOutput("H_text")))),

    # ---- tab 4 ----
    tabPanel("4. Selection vs drift: R vs S",
      sidebarLayout(
        sidebarPanel(width = 3,
          numericInput("Ne4", HTML("N<sub>e</sub>"), value = 100, min = 1),
          sliderInput("s4", "s (fitness of ii is 1 + s)", min = -0.5, max = 0.5, value = 0.02, step = 0.005),
          sliderInput("h4", "h (dominance of i)", min = 0, max = 1, value = 0.5, step = 0.05),
          checkboxInput("logR", "Log scale for R", FALSE),
          checkboxInput("exact4", "Compare with the exact diffusion result for this h", FALSE),
          tip),
        mainPanel(width = 9,
          plotOutput("R_plot", height = "430px"),
          htmlOutput("R_text")))),

    # ---- tab 5 ----
    tabPanel("5. Same allele, different populations",
      sidebarLayout(
        sidebarPanel(width = 3,
          h4("Three alleles (hs of the heterozygote)"),
          numericInput("hs1", "Allele 1: hs", value = -0.002, step = 0.001),
          numericInput("hs2", "Allele 2: hs", value = -0.02, step = 0.001),
          numericInput("hs3", "Allele 3: hs", value = -0.1, step = 0.001),
          hr(),
          h4("Two populations"),
          numericInput("NeL", HTML("Large population N<sub>e</sub>"), value = 2000, min = 1),
          numericInput("NeS", HTML("Small population N<sub>e</sub>"), value = 20, min = 1),
          tip),
        mainPanel(width = 9,
          fluidRow(
            column(6, plotOutput("S_vs_Ne", height = "420px")),
            column(6, plotOutput("R_vs_Ne", height = "420px"))),
          htmlOutput("S_text")))),

    # ---- tab 6 ----
    tabPanel("6. Fate of new mutations (simulation)",
      sidebarLayout(
        sidebarPanel(width = 3,
          sliderInput("Ne6", HTML("N<sub>e</sub> (here N = N<sub>e</sub>)"), min = 5, max = 200, value = 50),
          sliderInput("s6", "s", min = -0.3, max = 0.3, value = 0.05, step = 0.005),
          sliderInput("h6", "h", min = 0, max = 1, value = 0.5, step = 0.05),
          selectInput("reps6", "Number of new mutations to follow", c(1000, 5000, 20000), selected = 5000),
          numericInput("seed6", "Random seed", value = 1, min = 1),
          actionButton("run6", "Run simulation", class = "btn-primary"),
          helpText("Each run starts many independent copies of the mutation at p = 1/(2N) and follows them until they are lost or fixed."),
          tip),
        mainPanel(width = 9,
          plotOutput("fate_plot", height = "420px"),
          htmlOutput("fate_text")))),

    # ---- tab 7 ----
    tabPanel("7. Many small effects (hatching)",
      sidebarLayout(
        sidebarPanel(width = 3,
          numericInput("L7", "Number of loci", value = 100, min = 1, max = 2000),
          sliderInput("p07", "Starting frequency of the harmful allele i at each locus",
                      min = 0.005, max = 0.5, value = 0.2, step = 0.005),
          sliderInput("s7", "s (ii fitness = 1 + s)", min = -0.5, max = 0, value = -0.05, step = 0.005),
          sliderInput("h7", "h", min = 0, max = 1, value = 0.1, step = 0.05),
          numericInput("mu7", HTML("Mutation rate j \u2192 i per generation (\u03bc)"), value = 0, min = 0, step = 1e-5),
          numericInput("NeS7", HTML("Small population N<sub>e</sub>"), value = 15, min = 1),
          numericInput("NeL7", HTML("Large population N<sub>e</sub>"), value = 1000, min = 1),
          sliderInput("T7", "Generations", min = 1, max = 200, value = 20),
          actionButton("run7", "Run again"),
          helpText("Each run is one possible history. Run it several times before you draw conclusions."),
          tip),
        mainPanel(width = 9,
          fluidRow(
            column(6, plotOutput("load_plot", height = "400px")),
            column(6, plotOutput("pend_plot", height = "400px"))),
          htmlOutput("load_text"))))
  )
)

# ---------- server ----------------------------------------------------
server <- function(input, output, session) {

  # ===== tab 1: sex ratio =====
  contrib <- reactive({
    input$redraw
    set.seed(100 + input$redraw)
    list(f = draw_contrib(input$Nf, if (isTRUE(input$unequal)) input$cv_f else 0),
         m = draw_contrib(input$Nm, if (isTRUE(input$unequal)) input$cv_m else 0))
  })
  ne_eq   <- reactive(ne_sex(input$Nf, input$Nm))
  ne_disp <- reactive(ne_sex(input$Nf, input$Nm_disp))
  ne_uneq <- reactive(ne_sex(n_eff(contrib()$f), n_eff(contrib()$m)))

  output$sex_plot <- renderPlot({
    Nm <- 10^seq(0, 3, length.out = 300); Nf <- input$Nf
    par(mar = c(5, 5, 3, 2))
    plot(Nm, ne_sex(Nf, Nm), log = "x", type = "l", lwd = 3, col = col_main, las = 1,
         ylim = c(0, 4 * Nf * 1.08), xaxt = "n",
         xlab = expression(N[m] * " (males that breed, log scale)"), ylab = expression(N[e]),
         main = bquote(N[e] * " vs " * N[m] * "  (" * N[f] == .(Nf) * ")"))
    axis(1, at = c(1, 2, 5, 10, 20, 50, 100, 200, 500, 1000))
    abline(h = 4 * Nf, lty = 2, col = col_ref); abline(v = Nf, lty = 3, col = col_ref)
    text(1, 4 * Nf, expression(4 * N[f]), pos = 3, col = "grey40", xpd = TRUE)
    points(input$Nm, ne_eq(), pch = 19, cex = 1.6, col = col_main)
    points(input$Nm_disp, ne_disp(), pch = 21, bg = col_mark, cex = 1.6)
    if (isTRUE(input$unequal)) points(input$Nm, ne_uneq(), pch = 17, cex = 1.6, col = col_alt)
    legend("bottomright", bty = "n", pch = c(19, 21, if (isTRUE(input$unequal)) 17),
           col = c(col_main, "black", if (isTRUE(input$unequal)) col_alt),
           pt.bg = c(NA, col_mark, NA),
           legend = c("only mating males", "if all displaying males bred",
                      if (isTRUE(input$unequal)) "mating males, unequal success"))
  })

  output$sex_bars <- renderPlot({
    v <- c(Males = 1 / (4 * input$Nm), Females = 1 / (4 * input$Nf))
    par(mar = c(5, 5, 3, 1))
    b <- barplot(v, col = c(col_main, col_grn), las = 1, ylim = c(0, max(v) * 1.2),
                 ylab = expression("Contribution to " * 1 / N[e]),
                 main = "Where the drift comes from")
    text(b, v, sprintf("%.0f%%", 100 * v / sum(v)), pos = 3)
    mtext(expression(1 / N[e] == 1 / (4 * N[m]) + 1 / (4 * N[f])), side = 1, line = 3)
  })

  output$contrib_plot <- renderPlot({
    cf <- contrib()$f
    par(mar = c(4, 5, 2, 1))
    barplot(sort(cf / sum(cf), decreasing = TRUE), col = col_grn, border = NA, las = 1,
            ylab = "Share of chicks", xlab = "Hens, most to least successful",
            main = "Each hen's share of the chicks (equal shares would be a flat line)")
    abline(h = 1 / length(cf), lty = 2, col = col_ref)
  })

  output$sex_text <- renderUI({
    txt <- sprintf(paste0(
      "With N<sub>f</sub> = %d and N<sub>m</sub> = %d mating males: <b>N<sub>e</sub> = %s</b> ",
      "(N<sub>e</sub>/N = %s, taking N = N<sub>f</sub> + displaying males = %d).<br>",
      "If all %d displaying males had bred: N<sub>e</sub> = %s (N<sub>e</sub>/N = %s).<br>",
      "Ceiling as males become common: 4N<sub>f</sub> = %d."),
      input$Nf, input$Nm, fmt(ne_eq()), fmt(ne_eq() / (input$Nf + input$Nm_disp), 2),
      input$Nf + input$Nm_disp, input$Nm_disp, fmt(ne_disp()),
      fmt(ne_disp() / (input$Nf + input$Nm_disp), 2), 4 * input$Nf)
    if (isTRUE(input$unequal))
      txt <- paste0(txt, sprintf(paste0(
        "<br>Unequal success: hens act like <b>%s</b> equal hens and mating males like <b>%s</b> equal males, ",
        "so N<sub>e</sub> = <b>%s</b>. (Effective number of a sex = (\u03a3x)<sup>2</sup>/\u03a3x<sup>2</sup>, x = each parent's chicks.)"),
        fmt(n_eff(contrib()$f)), fmt(n_eff(contrib()$m)), fmt(ne_uneq())))
    HTML(txt)
  })

  # ===== tab 2: harmonic mean =====
  series <- reactive({
    v <- parse_series(input$series)
    validate(need(!is.null(v), "Enter at least one positive number for N_e."))
    if (isTRUE(input$boom)) v <- c(v, max(1, input$boom_ne))
    v
  })
  observe({
    n <- length(series()); r <- isolate(input$range)
    updateSliderInput(session, "range", max = n,
                      value = c(min(r[1], n), min(max(r[2], r[1]), n)))
  })

  output$ne_plot <- renderPlot({
    v <- series(); am <- mean(v); hm <- harm_mean(v)
    par(mar = c(5, 5, 3, 2))
    plot(seq_along(v), v, log = "y", type = "b", pch = 19, lwd = 2, col = col_main, las = 1,
         ylim = range(c(v, am, hm)) * c(0.8, 1.25), xaxt = "n",
         xlab = "Generation", ylab = expression(N[e] * " (log scale)"),
         main = expression(N[e] * " through time"))
    axis(1, at = seq_along(v))
    abline(h = am, col = col_alt, lwd = 2, lty = 2)
    abline(h = hm, col = col_grn, lwd = 2, lty = 2)
    legend("topright", bty = "n", lwd = 2, lty = 2, col = c(col_alt, col_grn),
           legend = c(sprintf("arithmetic mean = %s", fmt(am)), sprintf("harmonic mean = %s", fmt(hm))))
  })

  output$loss_bars <- renderPlot({
    v <- series(); r <- input$range; loss <- 1 / (2 * v)
    cols <- ifelse(seq_along(v) >= r[1] & seq_along(v) <= r[2], col_mark, col_main)
    par(mar = c(5, 5, 3, 1))
    barplot(loss, names.arg = seq_along(v), col = cols, las = 1,
            xlab = "Generation", ylab = expression(1 / (2 * N[e * "," * t])),
            main = "Fraction of H lost to drift each generation")
    legend("topleft", fill = c(col_main, col_mark), bty = "n",
           legend = c("other generations", sprintf("generations %d-%d", r[1], r[2])))
  })

  output$hm_text <- renderUI({
    v <- series(); r <- input$range; loss <- 1 / (2 * v)
    sel <- sum(loss[r[1]:r[2]]) / sum(loss)
    HTML(sprintf(paste0(
      "T = %d generations. Arithmetic mean = <b>%s</b>, harmonic mean = <b>%s</b>.<br>",
      "Generations %d to %d hold <b>%s%%</b> of the summed bar heights (\u03a3 1/2N<sub>e,t</sub>).<br>",
      "<i>The harmonic mean is the constant N<sub>e</sub> that gives the same total of these bars.</i>"),
      length(v), fmt(mean(v), 4), fmt(harm_mean(v), 4), r[1], r[2], fmt(100 * sel, 3)))
  })

  # ===== tab 3: heterozygosity =====
  sim_H <- reactive({
    input$resim_H
    if (!isTRUE(input$sim_loci_H)) return(NULL)
    v <- series(); H0 <- input$H0; K <- 12
    # allele frequencies proportional to r^k chosen so that 1 - sum(f^2) = H0
    fr <- function(r) { f <- r^(0:(K - 1)); f / sum(f) }
    Hmax <- 1 - 1 / K
    if (H0 >= Hmax) f <- rep(1 / K, K) else
      f <- fr(uniroot(function(r) 1 - sum(fr(r)^2) - H0, c(1e-6, 1))$root)
    set.seed(7 + input$resim_H)
    sapply(1:20, function(l) {
      fl <- f; out <- 1 - sum(fl^2)
      for (n in v) {
        twoN <- max(2, round(2 * n))
        fl <- as.vector(rmultinom(1, twoN, fl)) / twoN
        out <- c(out, 1 - sum(fl^2))
      }
      out
    })
  })

  output$H_past <- renderPlot({
    v <- series(); T <- length(v); H0 <- input$H0
    he <- H_exact(H0, v)
    par(mar = c(5, 5, 3, 2))
    plot(0:T, he, type = "n", ylim = c(0, max(H0, 0.01) * 1.05), las = 1,
         xlab = "Generations", ylab = "Heterozygosity H", main = "Past: predicted H")
    sh <- sim_H()
    if (!is.null(sh)) matlines(0:T, sh, col = adjustcolor(col_ref, 0.5), lty = 1, lwd = 1)
    lines(0:T, H_const(H0, harm_mean(v), T), col = col_grn, lwd = 3, lty = 2)
    lines(0:T, H_const(H0, mean(v), T), col = col_alt, lwd = 3, lty = 2)
    lines(0:T, H_const(H0, input$N_census, T), col = col_pink, lwd = 3, lty = 3)
    lines(0:T, he, col = col_main, lwd = 3)
    if (!is.na(input$H_obs)) points(T, input$H_obs, pch = 23, bg = col_mark, cex = 2)
    legend("bottomleft", bty = "n", lwd = 2.5, col = c(col_main, col_grn, col_alt, col_pink, if (!is.null(sh)) col_ref),
           lty = c(1, 2, 2, 3, if (!is.null(sh)) 1),
           legend = c("generation by generation (exact)", "harmonic mean", "arithmetic mean",
                      "census N", if (!is.null(sh)) "single simulated loci"))
  })

  output$H_future <- renderPlot({
    Tf <- input$T_fut; H <- input$H_start
    a <- H_const(H, max(1, input$NeA), Tf); b <- H_const(H, max(1, input$NeB), Tf)
    par(mar = c(5, 5, 3, 2))
    plot(0:Tf, a, type = "l", lwd = 3, col = col_alt, ylim = c(0, max(H, 0.01) * 1.05), las = 1,
         xlab = "Generations from now", ylab = "Expected H", main = "Future: two plans")
    lines(0:Tf, b, lwd = 3, col = col_main)
    legend("bottomleft", bty = "n", lwd = 3, col = c(col_alt, col_main),
           legend = c(paste("Plan A: N_e =", input$NeA), paste("Plan B: N_e =", input$NeB)))
  })

  output$H_text <- renderUI({
    v <- series(); T <- length(v); H0 <- input$H0
    p <- c(exact = tail(H_exact(H0, v), 1), hm = tail(H_const(H0, harm_mean(v), T), 1),
           am = tail(H_const(H0, mean(v), T), 1), cen = tail(H_const(H0, input$N_census, T), 1))
    Tf <- input$T_fut
    HTML(sprintf(paste0(
      "Predicted H after %d generations: exact <b>%s</b>, harmonic mean <b>%s</b>, arithmetic mean <b>%s</b>, census N <b>%s</b>.%s<br>",
      "Future, after %d generations: Plan A <b>%s</b>, Plan B <b>%s</b> (difference %s).<br>",
      "<i>These are expected values. Tick \u201cSimulate\u201d to see how much single loci scatter around them.</i>"),
      T, fmt(p["exact"]), fmt(p["hm"]), fmt(p["am"]), fmt(p["cen"]),
      if (!is.na(input$H_obs)) sprintf(" Observed: <b>%s</b>.", fmt(input$H_obs)) else "",
      Tf, fmt(tail(H_const(input$H_start, input$NeA, Tf), 1)), fmt(tail(H_const(input$H_start, input$NeB, Tf), 1)),
      fmt(tail(H_const(input$H_start, input$NeB, Tf), 1) - tail(H_const(input$H_start, input$NeA, Tf), 1))))
  })

  # ===== tab 4: R vs S =====
  S4 <- reactive(4 * input$Ne4 * input$h4 * input$s4)

  output$R_plot <- renderPlot({
    S <- seq(-6, 12, length.out = 600); R <- R_kimura(S)
    lg <- if (isTRUE(input$logR)) "y" else ""
    yl <- if (isTRUE(input$logR)) c(0.01, 15) else c(0, 12.5)
    par(mar = c(5, 5, 3, 2))
    plot(S, pmax(R, 1e-3), type = "n", log = lg, ylim = yl, las = 1,
         xlab = expression(S == 4 * N[e] * h * s), ylab = "R (fixation probability / neutral)",
         main = "Kimura: how much selection beats drift")
    rect(-1, if (isTRUE(input$logR)) 1e-3 else -1, 1, 100, col = adjustcolor(col_mark, 0.2), border = NA)
    abline(h = 1, lty = 2, col = col_ref); abline(v = 0, lty = 3, col = col_ref)
    lines(S, R, lwd = 3, col = col_main)
    if (isTRUE(input$exact4) && input$h4 > 0) {
      Nes <- S / (4 * input$h4)                 # N_e s along the S axis
      Re <- sapply(Nes, function(ns) R_exact(input$Ne4, ns / input$Ne4, input$h4))
      lines(S, pmax(Re, 1e-3), lwd = 2.5, lty = 2, col = col_alt)
    }
    Sc <- S4(); Rc <- R_kimura(Sc)
    if (Sc >= -6 && Sc <= 12) points(Sc, max(Rc, 1e-3), pch = 19, cex = 1.8, col = col_main)
    text(0, yl[2] * 0.97, "nearly neutral zone", col = "grey30")
    legend("bottomright", bty = "n", lwd = 2.5, lty = c(1, if (isTRUE(input$exact4) && input$h4 > 0) 2),
           col = c(col_main, if (isTRUE(input$exact4) && input$h4 > 0) col_alt),
           legend = c("R = S / (1 - exp(-S))", if (isTRUE(input$exact4) && input$h4 > 0)
                        sprintf("exact diffusion, h = %.2f", input$h4)))
  })

  output$R_text <- renderUI({
    Sc <- S4(); Rc <- R_kimura(Sc)
    txt <- sprintf(paste0(
      "N<sub>e</sub> = %s, s = %s, h = %s, so hs = %s and <b>S = %s</b>. Kimura's approximation: <b>R = %s</b>.<br>",
      "Absolute fixation probability = R \u00d7 1/(2N) = %s (taking N = N<sub>e</sub>).%s"),
      fmt(input$Ne4), input$s4, input$h4, fmt(input$h4 * input$s4), fmt_s(Sc), fmt_s(Rc),
      fmt_s(Rc / (2 * input$Ne4)),
      if (Sc < -6 || Sc > 12) "<br><i>Your S is off the plotted range.</i>" else "")
    if (isTRUE(input$exact4)) {
      Re <- R_exact(input$Ne4, input$s4, input$h4)
      txt <- paste0(txt, sprintf(paste0(
        "<br>Exact diffusion result for these N<sub>e</sub>, s and h: <b>R = %s</b>.",
        " The approximation treats the mutation as if it were always in heterozygotes; ",
        "the exact result also counts homozygotes once the allele drifts up."), fmt_s(Re)))
    }
    HTML(txt)
  })

  # ===== tab 5: S vs N_e =====
  hs5 <- reactive(c(input$hs1, input$hs2, input$hs3))
  Ne_grid <- 10^seq(0, 4, length.out = 300)
  cols5 <- c(col_main, col_alt, col_grn)

  output$S_vs_Ne <- renderPlot({
    hs <- hs5()
    par(mar = c(5, 5, 4.5, 2))
    plot(NA, xlim = c(1, 1e4), ylim = c(1e-3, 1e4), log = "xy", las = 1, xaxt = "n", yaxt = "n",
         xlab = expression(N[e] * " (log scale)"), ylab = "|S| (log scale)")
    title(expression("|S| = 4" * N[e] * "|hs|"), line = 2.5)
    axis(1, at = 10^(0:4), labels = c("1", "10", "100", "1,000", "10,000"))
    axis(2, at = 10^(-3:4), labels = c("0.001", "0.01", "0.1", "1", "10", "100", "1,000", "10,000"), las = 1)
    rect(0.1, 1e-4, 1e5, 1, col = adjustcolor(col_mark, 0.2), border = NA)
    abline(h = 1, lty = 2)
    for (k in 1:3) if (!is.na(hs[k]) && hs[k] != 0) lines(Ne_grid, 4 * Ne_grid * abs(hs[k]), lwd = 3, col = cols5[k])
    abline(v = c(input$NeL, input$NeS), lty = 3, col = "grey30")
    axis(3, at = c(input$NeL, input$NeS), labels = c("large", "small"), tick = FALSE, line = -0.5)
    legend("topleft", bty = "n", lwd = 3, col = cols5, legend = paste("hs =", hs))
  })

  output$R_vs_Ne <- renderPlot({
    hs <- hs5()
    par(mar = c(5, 5, 3, 2))
    plot(NA, xlim = c(1, 1e4), ylim = c(1e-6, 20), log = "xy", las = 1, xaxt = "n", yaxt = "n",
         xlab = expression(N[e] * " (log scale)"), ylab = "R (log scale)",
         main = "Relative fixation probability")
    axis(1, at = 10^(0:4), labels = c("1", "10", "100", "1,000", "10,000"))
    axis(2, at = 10^(-6:1), labels = formatC(10^(-6:1), format = "g"), las = 1)
    abline(h = 1, lty = 2)
    for (k in 1:3) if (!is.na(hs[k])) lines(Ne_grid, pmax(R_kimura(4 * Ne_grid * hs[k]), 1e-7), lwd = 3, col = cols5[k])
    abline(v = c(input$NeL, input$NeS), lty = 3, col = "grey30")
  })

  output$S_text <- renderUI({
    hs <- hs5()
    rows <- sapply(1:3, function(k) {
      if (is.na(hs[k]) || hs[k] == 0) return("")
      sprintf(paste0("<tr><td>hs = %s</td><td>%s</td><td>%s</td><td>%s</td><td>%s</td><td>%s</td></tr>"),
              hs[k], fmt(1 / (4 * abs(hs[k]))),
              fmt_s(4 * input$NeL * hs[k]), fmt_s(R_kimura(4 * input$NeL * hs[k])),
              fmt_s(4 * input$NeS * hs[k]), fmt_s(R_kimura(4 * input$NeS * hs[k])))
    })
    HTML(paste0(
      "<table class='table table-condensed' style='width:auto'><tr><th>Allele</th>",
      "<th>N<sub>e</sub> where |S| = 1</th><th>S (large)</th><th>R (large)</th><th>S (small)</th><th>R (small)</th></tr>",
      paste(rows, collapse = ""), "</table>",
      "Shaded band: |S| < 1, the nearly neutral zone."))
  })

  # ===== tab 6: simulation =====
  fates <- eventReactive(input$run6, {
    set.seed(input$seed6)
    list(sim = sim_fates(input$Ne6, input$s6, input$h6, as.integer(input$reps6)),
         Ne = input$Ne6, s = input$s6, h = input$h6)
  })

  output$fate_plot <- renderPlot({
    validate(need(input$run6 > 0, "Set N_e, s and h, write down your predicted R, then click 'Run simulation'."))
    f <- fates(); tr <- f$sim$traj
    par(mar = c(5, 5, 3, 2))
    matplot(0:(nrow(tr) - 1), tr, type = "l", lty = 1, lwd = 1.3,
            col = adjustcolor(col_main, 0.6), las = 1, ylim = c(0, 1),
            xlab = "Generation", ylab = "Frequency of i, p",
            main = sprintf("40 of the %s new mutations (N_e = %d, s = %s, h = %s)",
                           format(f$sim$reps, big.mark = ","), f$Ne, f$s, f$h))
  })

  output$fate_text <- renderUI({
    req(input$run6 > 0)
    f <- fates(); sim <- f$sim; twoN <- 2 * f$Ne
    pf <- sim$fixed / sim$reps
    se <- sqrt(max(pf, 1 / sim$reps) * (1 - pf) / sim$reps)
    S <- 4 * f$Ne * f$h * f$s
    HTML(sprintf(paste0(
      "Fixed: <b>%s</b> of %s (%s). Lost: %s. Still segregating: %s.<br>",
      "Neutral expectation 1/(2N) = %s, so simulated <b>R = %s</b> (rough 95%% range %s to %s).<br>",
      "Kimura's approximation with S = %s: <b>R = %s</b>. Exact diffusion: R = %s."),
      format(sim$fixed, big.mark = ","), format(sim$reps, big.mark = ","), fmt_s(pf),
      format(sim$lost, big.mark = ","), sim$reps - sim$fixed - sim$lost,
      fmt_s(1 / twoN), fmt(pf * twoN), fmt(max(0, pf - 2 * se) * twoN), fmt((pf + 2 * se) * twoN),
      fmt_s(S), fmt_s(R_kimura(S)), fmt_s(R_exact(f$Ne, f$s, f$h))))
  })

  # ===== tab 7: many loci =====
  loads <- reactive({
    input$run7
    set.seed(70 + input$run7)
    args <- list(L = max(1, round(input$L7)), p0 = input$p07, s = input$s7, h = input$h7,
                 mu = max(0, input$mu7), T = input$T7)
    list(small = do.call(sim_loci, c(list(Ne = max(1, round(input$NeS7))), args)),
         large = do.call(sim_loci, c(list(Ne = max(1, round(input$NeL7))), args)))
  })

  output$load_plot <- renderPlot({
    ld <- loads(); T <- input$T7
    par(mar = c(5, 5, 3, 2))
    plot(0:T, ld$small$rel_fit, type = "l", lwd = 3, col = col_alt, las = 1,
         ylim = range(c(0, 1.05, ld$small$rel_fit, ld$large$rel_fit)),
         xlab = "Generation", ylab = "Mean fitness relative to generation 0",
         main = "Hatching success (all loci together)")
    lines(0:T, ld$large$rel_fit, lwd = 3, col = col_main)
    abline(h = 1, lty = 2, col = col_ref)
    legend("bottomleft", bty = "n", lwd = 3, col = c(col_alt, col_main),
           legend = c(paste("small N_e =", input$NeS7), paste("large N_e =", input$NeL7)))
  })

  output$pend_plot <- renderPlot({
    ld <- loads(); br <- seq(0, 1, by = 0.05)
    hs <- hist(ld$small$p_end, breaks = br, plot = FALSE)
    hl <- hist(ld$large$p_end, breaks = br, plot = FALSE)
    par(mar = c(5, 5, 3, 2))
    barplot(rbind(hs$counts, hl$counts), beside = TRUE, col = c(col_alt, col_main), border = NA,
            names.arg = sprintf("%.2f", head(br, -1)), las = 2, cex.names = 0.7,
            xlab = "Frequency of harmful allele i at the end (bin start)", ylab = "Number of loci",
            main = sprintf("Where the loci ended up after %d generations", input$T7))
    legend("topright", bty = "n", fill = c(col_alt, col_main), legend = c("small", "large"))
  })

  output$load_text <- renderUI({
    ld <- loads()
    HTML(sprintf(paste0(
      "Each locus costs heterozygotes hs = %s and homozygotes s = %s. Loci are independent and their effects multiply.<br>",
      "Small population: relative fitness <b>%s</b>, harmful allele fixed at <b>%d</b> loci, lost at %d.<br>",
      "Large population: relative fitness <b>%s</b>, harmful allele fixed at <b>%d</b> loci, lost at %d.<br>",
      "<i>With \u03bc = 0, every change comes from alleles that were already present at the start.</i>"),
      fmt(input$h7 * input$s7), input$s7,
      fmt(tail(ld$small$rel_fit, 1)), ld$small$fixed, ld$small$lost,
      fmt(tail(ld$large$rel_fit, 1)), ld$large$fixed, ld$large$lost))
  })
}

shinyApp(ui, server)
