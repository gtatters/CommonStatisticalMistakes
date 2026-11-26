# app.R
# Common Statistical Mistakes, Mishaps, and Misconceptions in Science,
# Sampling, and Experimental Design
#
# Original 10 mistakes based on:
#   Makin, T.R. & Orban de Xivry, J-J. (2019). eLife 8:e48175
# Additional topics drawn from statistical education literature.
#
# Base R only - no tidyverse / ggplot / MASS / boot dependencies.
# Place bomber.png in a www/ subfolder next to app.R

# ---- shared palette ---------------------------------------------------------
blue   <- "#195190"
teal   <- "#009499"
orange <- "#E07B39"
grey   <- "gray60"

# ---- small helpers ----------------------------------------------------------
mean_ci <- function(x) {
  n  <- length(x); m <- mean(x); se <- sd(x) / sqrt(n)
  ci <- se * qt(0.975, n - 1)
  list(m = m, lo = m - ci, hi = m + ci)
}

draw_ci <- function(xpos, s, col) {
  arrows(xpos, s$lo, xpos, s$hi, angle = 90, code = 3,
         length = 0.06, col = col, lwd = 2)
  points(xpos, s$m, pch = 19, col = col, cex = 1.8)
}

crit_r <- function(df) {
  df <- pmax(df, 1); tc <- qt(0.975, df)
  tc / sqrt(df + tc^2)
}

boot_r_ci <- function(x, y, reps = 600) {
  n <- length(x); bs <- numeric(reps)
  for (i in seq_len(reps)) {
    idx <- sample.int(n, n, replace = TRUE)
    bs[i] <- suppressWarnings(cor(x[idx], y[idx]))
  }
  quantile(bs, c(.025, .975), na.rm = TRUE)
}

r_pval <- function(r, n) {
  t_stat <- r * sqrt((n - 2) / (1 - r^2))
  2 * pt(-abs(t_stat), df = n - 2)
}

# ---- Safari-safe plotting ----------------------------------------------------
# Draws a base-R plot as a PNG image. Stand-in for renderPlot(), which
# currently fails in Safari under Shinylive. Use with imageOutput().
render_base <- function(id, session, draw) {
  renderImage({
    cd <- session$clientData
    w  <- cd[[paste0("output_", id, "_width")]]
    h  <- cd[[paste0("output_", id, "_height")]]
    req(w > 0, h > 0)
    pr <- cd$pixelratio
    if (is.null(pr)) pr <- 1
    f <- tempfile(fileext = ".png")
    png(f, width = w * pr, height = h * pr, res = 72 * pr)
    tryCatch(draw(), finally = dev.off())
    list(src = f, contentType = "image/png", width = w, height = h)
  }, deleteFile = TRUE)
}

# ================================ UI =========================================
ui <- fluidPage(
  titlePanel("Common Mistakes, Mishaps, and Misconceptions in Science",
             windowTitle = "Statistical Mistakes"),
  
  tags$head(tags$style(HTML(
    ".action-button { color:#fff; background-color:#569BBD; border:none; }
     .action-button:hover { color:#fff; background-color:#3E7C99; }
     .action-button:active { transform:scale(0.97); }

     /* While R is busy redrawing, grey out buttons so repeated clicks
        can't pile up (rapid updates can crash Safari under Shinylive) */
     html.shiny-busy .action-button { pointer-events: none; opacity: 0.5; }

     /* Active tab: teal text, bold, top border highlight */
     .nav-tabs > li.active > a,
     .nav-tabs > li.active > a:hover,
     .nav-tabs > li.active > a:focus {
       color: #009499 !important;
      font-size: 12px; font-weight: bold;
      background-color: #f0fafa !important;
     }

     /* Inactive tabs: muted, compact */
     .nav-tabs > li > a {
       color: #666;
       font-size: 12px;
       padding: 5px 9px;
     }
     .nav-tabs > li > a:hover {
       color: #009499;
       background-color: #f0fafa;
     }"
  ))),
  
  tabsetPanel(
    type = "tabs",
    
    # ======= OVERVIEW =======================================================
    tabPanel(
      "Overview",
      fluidRow(
        column(
          width = 8,
          h2("Common mistakes, mishaps, and misconceptions",
             style = paste0("color:", teal, "; font-weight:700;")),
          
          p(style = "font-size:17px; line-height:1.6;",
            "Most errors in published research are not failures of advanced mathematics. ",
            "They are everyday mistakes of design, sampling, and interpretation that are ",
            "easy to make and easy to miss. Each tab demonstrates one such mistake with ",
            "simulated, randomly generated data. Drag the sliders, press ", strong("Resample"),
            " to draw fresh data, and watch how conclusions can shift dramatically from ",
            "nothing more than chance, study size, or a seemingly innocent choice the ",
            "researcher made."),
          h4(style = paste0("color:", teal, ";"), "Sampling & selection problems"),
          tags$ol(
            style = "font-size:16px; line-height:1.9;",
            start = "1",
            tags$li(strong("Biased sampling:"),
                    " non-random sampling produces biased estimates that more data won't fix."),
            tags$li(strong("Survivorship bias:"),
                    " we only see the cases that survived a hidden filter."),
            tags$li(strong("Filtering bias:"),
                    " studying only top performers reveals a Collider effect that can invent a correlation."),
            tags$li(strong("Base rate neglect:"),
                    " even an accurate test gives mostly false positives when the condition is rare."),
            tags$li(strong("Small samples:"),
                    " small studies only ever find big effects, making their results misleading."),
            tags$li(strong("Regression to the mean:"),
                    " extreme scorers move back toward average on retesting with no real change."),
            tags$li(strong("Winner's curse:"),
                    " the first study to report an effect almost always overestimates its size.")
          ),
          h4(style = paste0("color:", teal, ";"), "Analysis & modelling errors"),
          tags$ol(
            style = "font-size:16px; line-height:1.9;",
            start = "8",
            tags$li(strong("Pseudoreplication:"),
                    " counting repeated measurements as independent observations."),
            tags$li(strong("Circular analysis:"),
                    " splitting data by the very result you are testing."),
            tags$li(strong("Garden of forking paths:"),
                    " reasonable-looking analysis choices that quietly inflate false positives."),
            tags$li(strong("p-hacking:"),
                    " trying many analyses until one works."),
            tags$li(strong("Multiple comparisons:"),
                    " run enough tests and something looks significant by chance."),
            tags$li(strong("Overfitting:"),
                    " a model that fits training data perfectly predicts new data poorly."),
            tags$li(strong("Measurement error:"),
                    " noise in your predictor shrinks the estimated slope toward zero.")
          ),
          h4(style = paste0("color:", teal, ";"), "Interpretation errors"),
          tags$ol(
            style = "font-size:16px; line-height:1.9;",
            start = "15",
            tags$li(strong("Missing a control group:"),
                    " mistaking natural change over time for a treatment effect."),
            tags$li(strong("Comparing significance:"),
                    " 'significant here, not there' is not a real difference."),
            tags$li(strong("Non-significant results:"),
                    " absence of evidence is not evidence of absence."),
            tags$li(strong("P-value \u2260 effect size:"),
                    " a smaller p-value does not mean a bigger or more trustworthy effect."),
            tags$li(strong("Spurious correlations:"),
                    " one outlier or two subgroups can manufacture a correlation."),
            tags$li(strong("Ecological fallacy:"),
                    " a group-level correlation need not hold for individuals."),
            tags$li(strong("Correlation vs. causation:"),
                    " a shared hidden cause can fake a relationship between two variables.")
          ),
          br(),
          p(style = "font-size:15px; color:#555;",
            em("These are not exotic errors - they pass peer review constantly. ",
               "Knowing how they arise is the best defence against being fooled, ",
               "whether you are running a study or reading one."))
        ),
        column(
          width = 4,
          br(),
          wellPanel(
            p(strong("References")),
            p("Gelman, A. & Loken, E. (2014). The statistical crisis in science. ",
              em("American Scientist"), " 102:460."),
            p("Ioannidis, J.P.A. (2005). Why most published research findings are false. ",
              em("PLOS Medicine"), " 2:e124."),
            p("Kahneman, D. (2011). ", em("Thinking, Fast and Slow."),
              " Farrar, Straus and Giroux."),
            p("Makin, T.R. & Orban de Xivry, J-J. (2019). ",
              em("Ten common statistical mistakes to watch out for when writing ",
                 "or reviewing a manuscript."), " eLife 8:e48175."),
            p("Nieuwenhuis, S., Forstmann, B.U., and Wagenmakers, E.-J. (2011). Erroneous Analyses of Interactions in Neuroscience: A Problem of Significance. ",
              em("Nature Neuroscience"), " 14:1105-1107."),
            hr(),
            helpText("Glenn Tattersall, PhD"),
            helpText("For use in BIOL 3P96 - Biostatistics")
          )
        )
      )
    ),
    
    # ======= 1. BIASED SAMPLING ==============================================
    tabPanel(
      "1. Biased Sampling",
      br(),
      fluidRow(
        column(
          width = 4,
          wellPanel(
            p(strong("The mistake")),
            p("Random sampling gives every individual an equal chance of being measured. ",
              "Non-random sampling does not, and the result is a ", strong("biased estimate"),
              " that is systematically wrong no matter how large your sample grows. ",
              "More data from a biased method just gives you a more precise wrong answer."),
            p("Here a lake holds fish of many sizes. Teal shows what a truly random sample ",
              "looks like. Orange shows what your chosen sampling method selects. ",
              "Watch the right-hand plot to see how 500 simulated studies accumulate around ",
              "different values. Bias is the gap between the two histogram clouds."),
            hr(),
            sliderInput("t1_npop", "Population size (fish in lake):",
                        value = 800, min = 200, max = 2000, step = 100),
            sliderInput("t1_n", "Sample size (fish measured):",
                        value = 30, min = 10, max = 100, step = 5),
            selectInput("t1_method", "Comparison sampling method:",
                        choices = c(
                          "Random (second draw)"      = "random",
                          "Convenience (shore only)"  = "convenience",
                          "Size threshold (net mesh)" = "threshold",
                          "Volunteer (boldness bias)" = "volunteer"
                        ), selected = "random"),
            conditionalPanel(
              condition = "input.t1_method == 'threshold'",
              sliderInput("t1_thresh", "Minimum size retained (cm):",
                          value = 45, min = 10, max = 65, step = 1)
            ),
            conditionalPanel(
              condition = "input.t1_method == 'volunteer'",
              sliderInput("t1_bold", "Boldness-size correlation strength:",
                          value = 0.5, min = 0, max = 1, step = 0.05)
            ),
            actionButton("t1_new", "Resample")
          )
        ),
        column(
          width = 8,
          fluidRow(
            column(6, imageOutput("t1_pop",  height = "380px")),
            column(6, imageOutput("t1_sim",  height = "380px"))
          ),
          br(),
          wellPanel(div(uiOutput("t1_verdict"), align = "justify"))
        )
      )
    ),
    
    # ======= 2. SURVIVORSHIP BIAS ===========================================
    tabPanel(
      "2. Survivorship Bias",
      br(),
      fluidRow(
        column(
          width = 4,
          wellPanel(
            p(strong("The mistake")),
            p("During World War II, engineers analysed bullet-hole patterns on ",
              "returning bombers and recommended reinforcing the most-damaged areas. ",
              "Statistician Abraham Wald pointed out the fatal flaw: ",
              strong("we only see the planes that came back.")),
            p("The wings and fuselage were riddled with holes on returning planes - ",
              "but those planes ", em("returned."), " The areas showing little damage ",
              "on survivors are exactly where the ", em("lost"), " planes were hit. ",
              "Reinforcing the already-damaged areas would waste armour on the parts ",
              "that do not bring a plane down."),
            p("This same error appears everywhere: we study successful people and ",
              "conclude their habits cause success, ignoring the many who failed with ",
              "identical habits. We see only published studies, not the file drawer ",
              "of null results."),
            hr(),
            sliderInput("t2_engine_vuln",
                        "Engine vulnerability (how often an engine hit = plane lost):",
                        value = 0.80, min = 0.10, max = 0.99, step = 0.05),
            sliderInput("t2_wing_vuln",
                        "Wing/fuselage vulnerability (low - planes limp home):",
                        value = 0.10, min = 0.01, max = 0.50, step = 0.01),
            sliderInput("t2_n",
                        "Planes sent out:",
                        value = 200, min = 50, max = 1000, step = 50),
            actionButton("t2_new", "Resample")
          )
        ),
        column(
          width = 8,
          fluidRow(
            column(
              width = 7,
              imageOutput("t2_plot", height = "380px")
            ),
            column(
              width = 5,
              br(),
              tags$div(
                style = "text-align:center;",
                tags$img(src = "bomber.png", width = "100%",
                         style = "border-radius:6px;"),
                tags$p(style = "font-size:11px; color:#888; margin-top:4px;",
                       "Damage map of returning WWII bombers. The quiet areas are ",
                       "where the lost planes were hit. (Public domain / USAF)")
              )
            )
          ),
          fluidRow(
            column(
              width = 12,
              wellPanel(div(uiOutput("t2_verdict"), align = "justify"))
            )
          )
        )
      )
    ),
    
    # ======= 3. FILTERING BIAS ==============================================
    tabPanel(
      "3. Filtering Bias",
      br(),
      fluidRow(
        column(
          width = 4,
          wellPanel(
            p(strong("The mistake")),
            p("When we study only the top performers from a larger group - elite ",
              "athletes, top students, short-listed job applicants - we are working ",
              "with a non-random slice of the population. This filtering can ",
              strong("create a negative correlation"), " between two traits even when",
              "those traits are unrelated, or positively correlated in the full population."),
            p("Once someone has cleared a high bar, having an exceptional score on one",
              "one dimension means they did not need to be as exceptional on the other to still",
              "make the cut. Among the elite group, high effort and high talent become a",
              "trade-off, simply because the filtering process made them look that way."),
            p("This is sometimes called ", strong("Berkson's paradox"), " or ",
              strong("selection bias.")),
            
            sliderInput("t3_n",   "Population size:",
                        value = 800, min = 200, max = 5000, step = 100),
            sliderInput("t3_pct", "Selection threshold (top X%):",
                        value = 80, min = 1, max = 99, step = 1),
            sliderInput("t3_rho", "True population correlation (\u03c1):",
                        value = 0.10, min = 0, max = 0.90, step = 0.05),
            radioButtons("t3_method", "Filter method:",
                         choices = c("Composite score (effort + talent)" = "composite",
                                     "Both axes independently"            = "both"),
                         selected = "composite"),
            actionButton("t3_new", "Resample")
          )
        ),
        column(
          width = 8,
          fluidRow(
            column(6, imageOutput("t3_plot_pop",   height = "380px")),
            column(6, imageOutput("t3_plot_elite", height = "380px"))
          ),
          wellPanel(
            fluidRow(
              column(3, p("Population r",
                          style = "color:#555;font-size:13px;margin-bottom:2px;"),
                     uiOutput("t3_r_pop")),
              column(3, p("Elite r",
                          style = "color:#555;font-size:13px;margin-bottom:2px;"),
                     uiOutput("t3_r_elite")),
              column(3, p("Elite n",
                          style = "color:#555;font-size:13px;margin-bottom:2px;"),
                     uiOutput("t3_n_elite")),
              column(3, p("Filter",
                          style = "color:#555;font-size:13px;margin-bottom:2px;"),
                     uiOutput("t3_method_label"))
            )
          ),
          wellPanel(div(uiOutput("t3_verdict"), align = "justify"))
        )
      )
    ),
    
    # ======= 4. BASE RATE NEGLECT ===========================================
    tabPanel(
      "4. Base Rate",
      br(),
      fluidRow(
        column(
          width = 4,
          wellPanel(
            p(strong("The mistake")),
            p("Imagine a disease test that is 95% accurate. Sounds reassuring. But ",
              "what does a positive result actually mean? The answer depends critically ",
              "on how ", strong("common"), " the disease is in the population being tested."),
            p("If the disease affects 1 person in 1000, then in a crowd of 1000 people ",
              "there is roughly 1 true case and 999 healthy people. The test correctly ",
              "flags the 1 sick person (true positive) but also incorrectly flags about ",
              "50 of the 999 healthy people (false positives). So when you get a positive ",
              "result, the chance you actually have the disease is only about 1 in 51 - ",
              "less than 2% - even though the test is 95% accurate."),
            p("This is called the ", strong("positive predictive value (PPV)"),
              " and it depends on prevalence, not just accuracy. It explains why ",
              "screening programmes must be carefully targeted at higher-risk groups."),
            sliderInput("t4_prev", "Disease prevalence (% of population):",
                        value = 1, min = 0.1, max = 50, step = 0.1),
            sliderInput("t4_sens", "Test sensitivity (% of sick people correctly flagged):",
                        value = 95, min = 50, max = 99.9, step = 0.1),
            sliderInput("t4_spec", "Test specificity (% of healthy people correctly cleared):",
                        value = 95, min = 50, max = 99.9, step = 0.1),
            sliderInput("t4_n",   "Population size tested:",
                        value = 10000, min = 1000, max = 100000, step = 1000),
            actionButton("t4_new", "Resample")
          )
        ),
        column(
          width = 8,
          fluidRow(
            column(6, imageOutput("t4_ppv",   height = "380px")),
            column(6, imageOutput("t4_crowd", height = "380px"))
          ),
          wellPanel(div(uiOutput("t4_verdict"), align = "justify"))
        )
      )
    ),
    
    # ======= 5. SMALL SAMPLES ===============================================
    tabPanel(
      "5. Small n",
      br(),
      fluidRow(
        column(
          width = 4,
          wellPanel(
            p(strong("The mistake")),
            p("With a small sample you can only detect large effects. So any ",
              "correlation that does reach significance is bound to be large - ",
              "which makes a big r from a small study look convincing when it is ",
              "really just noise. Here X and Y are completely unrelated (the true ",
              "correlation is zero). The left plot is one experiment at the chosen ",
              "sample size; the right plot repeats the experiment many times to ",
              "show the full range of correlations you would find purely by chance. ",
              "Watch how that range shrinks as the sample size grows."),
            sliderInput("t5_n",   "Sample size:", value = 15, min = 5, max = 200),
            actionButton("t5_new", "Resample")
          )
        ),
        column(
          width = 8,
          fluidRow(
            column(6, imageOutput("t5_scatter", height = "440px")),
            column(6, imageOutput("t5_hist",    height = "440px"))
          ),
          wellPanel(div(uiOutput("t5_verdict"), align = "justify"))
        )
      )
    ),
    
    # ======= 6. REGRESSION TO THE MEAN =====================================
    tabPanel(
      "6. Regression to Mean",
      br(),
      fluidRow(
        column(
          width = 4,
          wellPanel(
            p(strong("The mistake")),
            p("Pick the highest-scoring individuals from any noisy measurement, ",
              "then test them again with ", strong("no real intervention at all."),
              " Their scores will drop back toward the group average on the second test."),
            p("This is not because the treatment wore off - there was no treatment. ",
              "It happens because extreme scorers got there partly by luck ",
              "(measurement noise), and luck does not repeat perfectly. This is called ",
              strong("regression to the mean"), " and it fools people constantly."),
            p("Classic examples: the ",
              tags$a("Sports Illustrated cover jinx",
                     href = "https://en.wikipedia.org/wiki/Sports_Illustrated_cover_jinx",
                     target = "_blank"),
              " (athletes peak before the photo), patients in most pain seeking ",
              "treatment and then improving naturally, and schools with the worst ",
              "exam results one year appearing to improve after intervention the next."),
            sliderInput("t6_n",   "Number of individuals:",
                        value = 200, min = 50, max = 1000, step = 50),
            sliderInput("t6_rel", "Test reliability (0 = pure noise, 1 = perfect):",
                        value = 0.5, min = 0.1, max = 0.99, step = 0.01),
            sliderInput("t6_pct", "Select top X% for follow-up:",
                        value = 20, min = 5, max = 50, step = 5),
            actionButton("t6_new", "Resample")
          )
        ),
        column(
          width = 8,
          fluidRow(
            column(6, imageOutput("t6_scatter", height = "380px")),
            column(6, imageOutput("t6_bars",    height = "380px"))
          ),
          wellPanel(div(uiOutput("t6_verdict"), align = "justify"))
        )
      )
    ),
    
    # ======= 7. WINNER'S CURSE ==============================================
    tabPanel(
      "7. Winner's Curse",
      br(),
      fluidRow(
        column(
          width = 4,
          wellPanel(
            p(strong("The mistake")),
            p("When a true effect is small and a study has limited sample size, only ",
              "the largest observed effects will clear the significance threshold. ",
              "This means the first studies to report a finding will systematically ",
              strong("overestimate"), " its true size - not through dishonesty, but ",
              "simply because smaller estimates of the same real effect would not have ",
              "been deemed significant enough to publish."),
            p("The left plot shows the full distribution of observed effect sizes. ",
              "The right plot shows what gets published (those clearing the significance ",
              "bar) vs. the true effect. Watch what happens as sample size grows or ",
              "the true effect shrinks."),
            hr(),
            sliderInput("t7_true_eff", "True effect size (Cohen's d):",
                        value = 0.3, min = 0, max = 1.0, step = 0.05),
            sliderInput("t7_n",        "Sample size per study:",
                        value = 20, min = 5, max = 200, step = 5),
            sliderInput("t7_sims",     "Number of simulated studies:",
                        value = 2000, min = 500, max = 10000, step = 500),
            actionButton("t7_new", "Resample")
          )
        ),
        column(
          width = 8,
          fluidRow(
            column(6, imageOutput("t7_all",       height = "380px")),
            column(6, imageOutput("t7_published", height = "380px"))
          ),
          wellPanel(div(uiOutput("t7_verdict"), align = "justify"))
        )
      )
    ),
    
    # ======= 8. PSEUDOREPLICATION ===========================================
    tabPanel(
      "8. Pseudoreplicate",
      br(),
      fluidRow(
        column(
          width = 4,
          wellPanel(
            p(strong("The mistake")),
            p("In a pre-post study, a measure is recorded twice per subject ",
              "(before and after) and correlated with a clinical parameter. ",
              "With 10 subjects there are really only 10 independent values ",
              "(8 degrees of freedom) so the correlation must reach about ",
              "r = 0.63 to count as significant (at \u03b1 = 0.05). If the pre and post values are ",
              "pooled and treated as 20 separate observations, the degrees of ",
              "freedom jump to 18 and the bar drops to about r = 0.44. The same ",
              "relationship now looks significant even though no new independent ",
              "information was added. This is pseudoreplication: counting ",
              "measurements as if they were subjects."),
            sliderInput("t8_subj", "Number of subjects:",
                        value = 10, min = 4, max = 40),
            sliderInput("t8_obs",  "Repeated measurements per subject (pre & post = 2):",
                        value = 2, min = 1, max = 10),
            actionButton("t8_new", "Resample")
          )
        ),
        column(
          width = 8,
          fluidRow(
            column(6, imageOutput("t8_plot",    height = "440px")),
            column(6, imageOutput("t8_scatter", height = "440px"))
          ),
          wellPanel(div(uiOutput("t8_verdict"), align = "justify"))
        )
      )
    ),
    
    # ======= 9. CIRCULAR ANALYSIS ===========================================
    tabPanel(
      "9. Circular",
      br(),
      fluidRow(
        column(
          width = 4,
          wellPanel(
            p(strong("The mistake")),
            p("If we split athletes into a 'low' and a 'high' group using their ",
              "'before' scores, the low group (who were partly unlucky on day one) ",
              "drifts up on retesting, and the high group (who were partly lucky) ",
              "drifts down. This looks like a dramatic crossover interaction - ",
              "'the weak improved, the strong declined' - but it is just regression ",
              "to the mean, manufactured by choosing the groups from the very same ",
              "noisy data being analysed."),
            p(strong("Reliability"), " is how closely an athlete's two scores agree when ",
              "nothing has changed: at 0 the scores are pure luck, near 1 they are almost ",
              "identical. The ", strong("interaction"), " test asks whether the low and high ",
              "groups changed by different amounts; it is called significant when p < 0.05. ",
              "There is no training or treatment between the two tests."),
            sliderInput("t9_n",   "Number of athletes:",
                        value = 30, min = 10, max = 200),
            sliderInput("t9_rel", "Test reliability (0 = pure noise, 1 = perfect):",
                        value = 0.3, min = 0, max = 0.99, step = 0.05),
            actionButton("t9_new", "Resample")
          )
        ),
        column(
          width = 8,
          fluidRow(
            column(6, imageOutput("t9_plot", height = "400px")),
            column(6, imageOutput("t9_sim",  height = "400px"))
          ),
          wellPanel(div(uiOutput("t9_verdict"), align = "justify"))
        )
      )
    ),
    
    # ======= 10. GARDEN OF FORKING PATHS =====================================
    tabPanel(
      "10. Forking Paths",
      br(),
      fluidRow(
        column(
          width = 4,
          wellPanel(
            p(strong("The mistake")),
            p("A researcher collects data and peeks at the results partway through. ",
              "If p < 0.05, they stop and publish. If not, they collect a few more ",
              "participants and check again. Each peek is a ", strong("forking path"),
              " - a decision point where the analysis could have gone another way. ",
              "Even if every individual decision seems reasonable, the combined effect ",
              "of multiple decision points inflates the false positive rate far above 5%."),
            p("This is distinct from p-hacking (Tab 11) because here the researcher ",
              "is not trying many different analyses - they are just deciding ",
              strong("when to stop collecting data"), " based on the results so far. ",
              "This is called ", strong("optional stopping"), " and is surprisingly common."),
            sliderInput("t10_peeks", "Maximum number of peeks:",
                        value = 5, min = 1, max = 10, step = 1),
            sliderInput("t10_batch", "Participants added per peek:",
                        value = 10, min = 5, max = 30, step = 5),
            sliderInput("t10_sims",  "Number of simulated experiments:",
                        value = 1000, min = 200, max = 5000, step = 200),
            actionButton("t10_new",  "Resample")
          )
        ),
        column(
          width = 8,
          fluidRow(
            column(6, imageOutput("t10_pvals", height = "380px")),
            column(6, imageOutput("t10_fpr",   height = "380px"))
          ),
          wellPanel(div(uiOutput("t10_verdict"), align = "justify"))
        )
      )
    ),
    
    # ======= 11. P-HACKING ==================================================
    tabPanel(
      "11. p-Hacking",
      br(),
      fluidRow(
        column(
          width = 4,
          wellPanel(
            p(strong("The mistake")),
            p("A researcher tries many different analyses on the same dataset - ",
              "different outcomes, excluding 'outliers', adding covariates - and ",
              "reports whichever one gives p < 0.05. Each choice is defensible on ",
              "its own, but together they inflate the false-positive rate far above 5%."),
            radioButtons("t11_outcome", "Which outcome variable?",
                         c("Outcome A" = "A", "Outcome B" = "B")),
            checkboxInput("t11_excl", "Exclude the most extreme data point", FALSE),
            checkboxInput("t11_cov",  "Include a covariate in the model",    FALSE),
            actionButton("t11_new",   "Resample")
          )
        ),
        column(
          width = 8,
          fluidRow(
            column(6, imageOutput("t11_plot", height = "440px")),
            column(6, imageOutput("t11_raw",  height = "440px"))
          ),
          wellPanel(div(uiOutput("t11_verdict"), align = "justify"))
        )
      )
    ),
    
    # ======= 12. MULTIPLE COMPARISONS =======================================
    tabPanel(
      "12. Multiplicity",
      br(),
      fluidRow(
        column(
          width = 4,
          wellPanel(
            p(strong("The mistake")),
            p("Each test has a 5% chance of a false positive. Run many tests on a ",
              "dataset and the chance of at least one false 'hit' climbs quickly. ",
              "The curve shows how that chance grows, with and without correction; ",
              "each square is a test on pure noise, and orange squares are false positives."),
            sliderInput("t12_m",     "Number of tests:", value = 20, min = 1, max = 100),
            selectInput("t12_alpha", "Significance threshold (α):",
                        choices = c("0.001", "0.01", "0.05", "0.1"),
                        selected = "0.05"),
            actionButton("t12_new", "Resample")
          )
        ),
        column(
          width = 8,
          fluidRow(
            column(6, imageOutput("t12_squares", height = "440px")),
            column(6, imageOutput("t12_curve",   height = "440px"))
          ),
          wellPanel(div(uiOutput("t12_verdict"), align = "justify"))
        )
      )
    ),
    
    # ======= 13. OVERFITTING ================================================
    tabPanel(
      "13. Overfitting",
      br(),
      fluidRow(
        column(
          width = 4,
          wellPanel(
            p(strong("The mistake")),
            p("A statistical model can be made to fit any dataset perfectly simply by ",
              "making it complex enough. But a model that perfectly traces every wiggle ",
              "in your current data - including the random noise - will predict new data ",
              "very poorly. This is called ", strong("overfitting.")),
            p("Think of it like memorising the answers to last year's exam instead of ",
              "understanding the material. You score 100% on old questions but fail ",
              "when the questions change slightly."),
            p("The left plot shows how training fit always improves with model complexity. ",
              "The right plot shows what happens when you predict ", em("new"),
              " data with the same models. The gap between the two is the cost of overfitting."),
            p(em("Note: polynomial regression is shown here for illustration only. ",
                 "The key lesson is the train vs test gap, not the mathematics.")),
            sliderInput("t13_n",     "Training sample size:",
                        value = 20, min = 10, max = 100, step = 5),
            sliderInput("t13_noise", "Noise level:",
                        value = 1.5, min = 0.2, max = 4, step = 0.1),
            sliderInput("t13_maxd",  "Maximum polynomial degree to try:",
                        value = 10, min = 2, max = 15, step = 1),
            actionButton("t13_new",  "Resample")
          )
        ),
        column(
          width = 8,
          fluidRow(
            column(6, imageOutput("t13_fit", height = "380px")),
            column(6, imageOutput("t13_err", height = "380px"))
          ),
          wellPanel(div(uiOutput("t13_verdict"), align = "justify"))
        )
      )
    ),
    
    # ======= 14. MEASUREMENT ERROR ==========================================
    tabPanel(
      "14. Measurement Error",
      br(),
      fluidRow(
        column(
          width = 4,
          wellPanel(
            p(strong("The mistake")),
            p("Ordinary regression (OLS) assumes your predictor variable X is measured ",
              strong("without error."), " In practice, biological measurements always ",
              "carry some noise - body mass, temperature, enzyme activity, heart rate. ",
              "When X is measured with error, OLS systematically ",
              strong("underestimates"), " the true slope, pulling it toward zero. ",
              "The more noise in X, the more the slope shrinks.",
              "This is called ", strong("attenuation bias"), " or regression dilution."),
            hr(),
            sliderInput("t14_n",      "Sample size:",
                        value = 80, min = 20, max = 300, step = 10),
            sliderInput("t14_true_b", "True slope (\u03b2):",
                        value = 1.0, min = 0.1, max = 3.0, step = 0.1),
            sliderInput("t14_bio",    "Biological variation in Y (real differences between individuals):",
                        value = 0.8, min = 0, max = 2.0, step = 0.1),
            sliderInput("t14_err_x",  "Measurement error in X (instrument / observer noise):",
                        value = 0.5, min = 0, max = 2.0, step = 0.1),
            sliderInput("t14_err_y",  "Measurement error in Y (instrument / observer noise):",
                        value = 0.2, min = 0, max = 2.0, step = 0.1),
            p(style = "font-size:13px; color:#555;",
              "How to tell them apart: measure the same individual twice. ",
              strong("Biological variation"), " stays (that animal really is different). ",
              strong("Measurement error"), " changes from one reading to the next. ",
              "A regression cannot separate the two; both show up as scatter around the line."),
            actionButton("t14_new",   "Resample"),
            checkboxInput("t14_rma",  "Show RMA (Model II) regression line", FALSE),
            hr(),
            p("When error exists in ", em("both"), " X and Y - common in biology - ",
              "a method called ", strong("reduced major axis (RMA) regression"),
              " (also called Model II regression) accounts for measurement error in ",
              "both variables and gives a less biased slope. Toggle the RMA line ",
              "to see how it compares to the OLS fit as you increase noise.")
          )
        ),
        column(
          width = 8,
          fluidRow(
            column(6, imageOutput("t14_scatter", height = "380px")),
            column(6, imageOutput("t14_slopes",  height = "380px"))
          ),
          br(),
          wellPanel(div(uiOutput("t14_verdict"), align = "justify"))
        )
      )
    ),
    
    # ======= 15. MISSING CONTROL GROUP ======================================
    tabPanel(
      "15. Missing Controls",
      br(),
      fluidRow(
        column(
          width = 4,
          wellPanel(
            p(strong("The mistake")),
            p("A group is measured before and after a treatment, improves, and the ",
              "improvement is credited to the treatment - with no control group to ",
              "show how much change happens anyway."),
            p("The ", strong("practice / time effect"), " is any change that happens to ",
              "everyone between the two measurements, treated or not: getting used to ",
              "the test, learning, growing older, or the season changing. Only a control ",
              "group, measured at the same times but left untreated, reveals how big it is."),
            p("Two tests are shown, both at \u03b1 = 0.05. The ", strong("wrong way"),
              " compares the treated group's before and after scores on their own. The ",
              strong("right way"), " compares how much the treated group changed with how ",
              "much the control group changed."),
            sliderInput("t15_eff",   "True treatment effect:",
                        value = 0,   min = 0, max = 4, step = 0.25),
            sliderInput("t15_drift", "Practice / time effect (everyone):",
                        value = 1.5, min = 0, max = 4, step = 0.25),            sliderInput("t15_n",     "Participants per group:",
                        value = 25,  min = 8, max = 80),
            actionButton("t15_new",  "Resample")
          )
        ),
        column(
          width = 8,
          imageOutput("t15_plot", height = "440px"),
          wellPanel(div(uiOutput("t15_verdict"), align = "justify"))
        )
      )
    ),
    
    # ======= 16. COMPARING SIGNIFICANCE =====================================
    tabPanel(
      "16. Comparing Significance",
      br(),
      fluidRow(
        column(
          width = 4,
          wellPanel(
            p(strong("The mistake")),
            p("Two groups each get their own test against zero. One comes out ",
              "significant and one does not, so people conclude the groups differ. ",
              "But comparing the two groups directly often shows no difference. ",
              "This is a well-documented error (Nieuwenhuis et al., 2011): a ",
              "difference in significance is not a significant difference."),
            sliderInput("t16_eff", "True effect (same in both groups):",
                        value = 0.6, min = 0, max = 1.5, step = 0.05),
            sliderInput("t16_var", "Extra spread in Group B:",
                        value = 1.8, min = 1, max = 3, step = 0.1),
            sliderInput("t16_n",   "Participants per group:",
                        value = 20, min = 8, max = 80),
            selectInput("t16_alpha", "Significance threshold (\u03b1):",
                        choices = c("0.001", "0.01", "0.05", "0.1"),
                        selected = "0.05"),
            actionButton("t16_new", "Resample")
          )
        ),
        column(
          width = 8,
          fluidRow(
            column(6, imageOutput("t16_plot", height = "440px")),
            column(6, imageOutput("t16_sim",  height = "440px"))
          ),
          wellPanel(div(uiOutput("t16_verdict"), align = "justify"))
        )
      )
    ),
    
    # ======= 17. NON-SIGNIFICANT RESULTS ====================================
    tabPanel(
      "17. Non-Significant ≠ No Effect",
      br(),
      fluidRow(
        column(
          width = 4,
          wellPanel(
            p(strong("The mistake")),
            p("A non-significant result is read as 'no effect'. But a real effect ",
              "studied with too few independent samples gives a wide confidence ",
              "interval that includes zero - the study simply could not tell. ",
              "Absence of evidence is not evidence of absence."),
            p("Each row on the left plot is one study of the same true effect, using a ",
              "different sample size (n = 8 up to n = 128). A study is significant at ",
              "\u03b1 = 0.05 when its 95% confidence interval does not include zero."),         sliderInput("t17_eff", "True effect size:",
                        value = 0.4, min = 0, max = 1, step = 0.05),
            actionButton("t17_new", "Resample")
          )
        ),
        column(
          width = 8,
          fluidRow(
            column(6, imageOutput("t17_plot",  height = "440px")),
            column(6, imageOutput("t17_width", height = "440px"))
          ),
          wellPanel(div(uiOutput("t17_verdict"), align = "justify"))
        )
      )
    ),
    
    # ======= 18. P-VALUE != EFFECT SIZE =====================================
    tabPanel(
      "18. P-Value \u2260 Effect Size",
      br(),
      fluidRow(
        column(
          width = 4,
          wellPanel(
            p(strong("The mistake")),
            p("Some people read a smaller p-value as proof of a bigger, more ",
              "trustworthy effect: \"my p was really small, so I'm confident in my ",
              "result.\" But a p-value does not measure the size of an effect at all. ",
              "If the null hypothesis is exactly ", strong("true"), " - no real effect - ",
              "the p-value from a single study is equally likely to land anywhere ",
              "between 0 and 1. A p of 0.001 is not \"more significant\" than a p of ",
              "0.049; under a true null, both are just as likely to occur by chance."),
            p(style = "font-size:14px;",
              "Effect size here is measured with ", strong("Cohen's d"),
              ": the difference between the two group means, divided by their ",
              "pooled standard deviation. As a rough guide, d \u2248 0.2 is a small effect, ",
              "0.5 medium, and 0.8 or more, large - and this ",
              "does not depend on sample size. A p-value, by contrast, mixes effect ",
              "size together with sample size and chance, so the same d can produce ",
              "very different p-values from study to study."),
            hr(),
            sliderInput("t18_meandiff", "True mean difference between groups:",
                        value = 0, min = -1, max = 1, step = 0.05),
            sliderInput("t18_n", "Sample size per group:",
                        value = 20, min = 5, max = 100, step = 5),
            sliderInput("t18_reps", "Number of replications:",
                        value = 200, min = 50, max = 1000, step = 50),
            actionButton("t18_new", "Resample")
          )
        ),
        column(
          width = 8,
          fluidRow(
            column(6, imageOutput("t18_curve", height = "380px")),
            column(6, imageOutput("t18_hist",  height = "380px"))
          ),
          p(style = "font-size:12.5px; color:#777; margin:6px 2px 0;",
            "The dots on the left are this run's actual simulated results, plotted ",
            "against Cohen's d. They land exactly on the curve because p is fully ",
            "determined by d once you know the sample size - no extra randomness at ",
            "that step. The histogram on the right is those same dots' p-values, ",
            "with the d-axis dropped."),
          br(),
          wellPanel(div(uiOutput("t18_verdict"), align = "justify"))
        )
      )
    ),
    
    # ======= 19. SPURIOUS CORRELATIONS ======================================
    tabPanel(
      "19. Spurious Correlation",
      br(),
      fluidRow(
        column(
          width = 4,
          wellPanel(
            p(strong("The mistake")),
            p("A correlation looks real but is created by a single far-away point, ",
              "or by two clusters that have been pooled together."),
            radioButtons("t19_type", "Cause of the spurious correlation:",
                         c("A single outlier" = "outlier",
                           "Two subgroups"     = "subgroup")),
            uiOutput("t19_slider"),
            actionButton("t19_new", "Resample")
          )
        ),
        column(
          width = 8,
          imageOutput("t19_plot", height = "440px"),
          wellPanel(div(uiOutput("t19_verdict"), align = "justify"))
        )
      )
    ),
    
    # ======= 20. ECOLOGICAL FALLACY =========================================
    tabPanel(
      "20. Ecological Fallacy",
      br(),
      fluidRow(
        column(
          width = 4,
          wellPanel(
            p(strong("The mistake")),
            p("A correlation observed at the ", strong("group level"),
              " does not necessarily hold at the ", strong("individual level."),
              " This is called the ecological fallacy."),
            p("A famous example: countries with higher average income tend to have ",
              "lower average birth rates. But within any one country, wealthier ",
              "individuals do not necessarily have fewer children. The group-level ",
              "pattern is driven by between-group differences, not individual behaviour."),
            p("The extreme version is ", strong("Simpson's paradox"),
              " - where the direction of a relationship ", em("reverses"),
              " when you move from groups to individuals. Increase the group ",
              "separation below to push toward a reversal."),
            sliderInput("t20_groups",  "Number of groups:",
                        value = 4, min = 2, max = 10, step = 1),
            sliderInput("t20_n",       "Individuals per group:",
                        value = 70, min = 10, max = 100, step = 10),
            sliderInput("t20_between", "Between-group separation:",
                        value = 4, min = 0, max = 5, step = 0.25),
            sliderInput("t20_within",  "Within-group correlation (true individual r):",
                        value = 0.5, min = -0.8, max = 0.8, step = 0.1),
            actionButton("t20_new",    "Resample")
          )
        ),
        column(
          width = 8,
          fluidRow(
            column(6, imageOutput("t20_grouped",    height = "380px")),
            column(6, imageOutput("t20_individual", height = "380px"))
          ),
          wellPanel(div(uiOutput("t20_verdict"), align = "justify"))
        )
      )
    ),
    
    # ======= 21. CORRELATION VS CAUSATION ===================================
    tabPanel(
      "21. Correlation ≠ Causation",
      br(),
      fluidRow(
        column(
          width = 4,
          wellPanel(
            p(strong("The mistake")),
            p("A correlation between two things does not mean one causes the other. ",
              "They may rise and fall together only because some third, often ",
              "unmeasured, variable - a confounder - is driving both. Control for ",
              "that hidden cause and the apparent link can vanish."),
            p("The classic example: across countries, chocolate consumption is ",
              "correlated with the number of Nobel laureates. Wealthier countries ",
              "simply have both more chocolate and more research funding. National ",
              "wealth is the hidden common cause. (The data here are illustrative ",
              "and simulated, but the relationship is real.)"),
            sliderInput("t21_str", "Strength of national wealth as a common cause:",
                        value = 0.7, min = 0, max = 0.95, step = 0.05),
            checkboxInput("t21_ctrl", "Account for national wealth (GDP)", FALSE)
          )
        ),
        column(
          width = 8,
          imageOutput("t21_plot", height = "440px"),
          wellPanel(div(uiOutput("t21_verdict"), align = "justify"))
        )
      )
    )
    
    
  )   # end tabsetPanel
)   # end fluidPage


# ============================== SERVER =======================================
server <- function(input, output, session) {
  
  # ===== 1. BIASED SAMPLING ===================================================
  
  # True population: sizes normally distributed, mean=50, sd=10
  # Boldness correlated with size for volunteer method
  t1_pop <- reactive({
    set.seed(200 + input$t1_new)
    n    <- input$t1_npop
    size <- rnorm(n, mean = 50, sd = 10)
    # boldness correlated with size, used for volunteer method
    bold <- input$t1_bold * scale(size)[,1] + sqrt(1 - input$t1_bold^2) * rnorm(n)
    list(size = size, bold = bold)
  })
  
  # Draw one random sample (teal, always the reference)
  t1_rand_samp <- reactive({
    pop <- t1_pop()
    idx <- sample(length(pop$size), input$t1_n)
    pop$size[idx]
  })
  
  # Draw one biased sample (orange, depends on method)
  t1_bias_samp <- reactive({
    pop    <- t1_pop()
    size   <- pop$size
    bold   <- pop$bold
    n_samp <- input$t1_n
    method <- input$t1_method
    
    idx <- switch(method,
                  random = sample(length(size), n_samp),
                  convenience = {
                    # Only fish below the 40th percentile of size (shore-accessible)
                    eligible <- which(size <= quantile(size, 0.40))
                    if (length(eligible) < n_samp) eligible else sample(eligible, n_samp)
                  },
                  threshold = {
                    eligible <- which(size >= input$t1_thresh)
                    if (length(eligible) < n_samp) eligible else sample(eligible, n_samp)
                  },
                  volunteer = {
                    # Probability of capture proportional to boldness (rescaled to 0-1)
                    prob <- bold - min(bold) + 0.05
                    prob <- prob / sum(prob)
                    sample(length(size), n_samp, prob = prob)
                  }
    )
    size[idx]
  })
  
  # 500 simulations for teal (random): reruns only when n or pop changes
  t1_rand_sims <- reactive({
    pop    <- t1_pop()
    size   <- pop$size
    n_samp <- input$t1_n
    replicate(500, mean(size[sample(length(size), n_samp)]))
  })
  
  # 500 simulations for orange (biased): reruns when method or bias sliders change
  t1_bias_sims <- reactive({
    pop    <- t1_pop()
    size   <- pop$size
    bold   <- pop$bold
    n_samp <- input$t1_n
    method <- input$t1_method
    thresh <- input$t1_thresh
    bstr   <- input$t1_bold
    
    replicate(500, {
      idx <- switch(method,
                    random = sample(length(size), n_samp),
                    convenience = {
                      elig <- which(size <= quantile(size, 0.40))
                      if (length(elig) < n_samp) elig else sample(elig, n_samp)
                    },
                    threshold = {
                      elig <- which(size >= thresh)
                      if (length(elig) < n_samp) elig else sample(elig, n_samp)
                    },
                    volunteer = {
                      b    <- bstr * scale(size)[,1] + sqrt(1 - bstr^2) * rnorm(length(size))
                      prob <- b - min(b) + 0.05
                      prob <- prob / sum(prob)
                      sample(length(size), n_samp, prob = prob)
                    }
      )
      mean(size[idx])
    })
  })
  
  output$t1_pop <- render_base("t1_pop", session, function() {
    pop      <- t1_pop()
    rs       <- t1_rand_samp()
    bs       <- t1_bias_samp()
    true_mn  <- mean(pop$size)
    rand_mn  <- mean(rs)
    bias_mn  <- mean(bs)
    xlim  <- c(10, 90)
    brks  <- seq(min(floor(min(pop$size)) - 3, 10),
                 max(ceiling(max(pop$size)) + 3, 90),
                 by = 3)
    
    par(mar = c(4.5, 4.5, 3, 1), cex.axis = 1.1, cex.lab = 1.2, cex.main = 1.1)
    h <- hist(pop$size, breaks = brks, plot = FALSE)
    ylim <- c(0, max(h$counts) * 1.20)
    plot(h, col = "gray88", border = "white",
         xlim = xlim, ylim = ylim,
         xlab = "Body size (cm)", ylab = "Count",
         main = "Lake population and your two samples",
         las = 1, bty = "l")
    
    # Teal rug above axis = random sample; orange rug below = biased sample
    rug(rs, col = adjustcolor(teal,   0.8), lwd = 1.5, ticksize = 0.04)
    rug(bs, col = adjustcolor(orange, 0.8), lwd = 1.5, ticksize = -0.04)
    
    # Vertical lines capped at 70% of y-axis height for readability
    half_y <- ylim[2] * 0.7
    segments(true_mn, 0, true_mn, half_y, lty = 2, col = "gray30", lwd = 2)
    segments(rand_mn, 0, rand_mn, half_y, lty = 1, col = teal,     lwd = 2)
    segments(bias_mn, 0, bias_mn, half_y, lty = 1, col = orange,   lwd = 2)
    
    legend("topleft", bty = "n", cex = 0.95,
           lty = c(2, 1, 1),
           lwd = c(2, 2, 2),
           col = c("gray30", teal, orange),
           legend = c(
             paste0("True mean: ", round(true_mn, 1), " cm"),
             paste0("Random mean: ",  round(rand_mn, 1), " cm"),
             paste0("Biased mean: ",  round(bias_mn, 1), " cm")
           ))
  })
  
  output$t1_sim <- render_base("t1_sim", session, function() {
    rs_means <- t1_rand_sims()
    bs_means <- t1_bias_sims()
    true_mn  <- mean(t1_pop()$size)
    
    # x-axis expands if biased means fall far from population centre (e.g. high threshold)
    # but keeps at least true_mn ± 15 cm wide for stability across resamples
    all_means <- c(rs_means, bs_means)
    xlim <- c(min(floor(min(all_means)) - 1, true_mn - 15),
              max(ceiling(max(all_means)) + 1, true_mn + 15))
    brks <- seq(xlim[1] - 1, xlim[2] + 1, by = 0.5)
    
    h_rand <- hist(rs_means, breaks = brks, plot = FALSE)
    h_bias <- hist(bs_means, breaks = brks, plot = FALSE)
    ylim   <- c(0, max(h_rand$counts, h_bias$counts) * 1.20)
    
    par(mar = c(4.5, 4.5, 3, 1), cex.axis = 1.1, cex.lab = 1.2, cex.main = 1.1)
    # Teal = random sampling distribution; orange = biased sampling distribution
    plot(h_rand, col = adjustcolor(teal, 0.5), border = "white",
         xlim = xlim, ylim = ylim,
         xlab = "Estimated mean body size (cm)", ylab = "Count (out of 500 simulations)",
         main = "500 simulated studies: where do estimates land?",
         las = 1, bty = "l")
    plot(h_bias, col = adjustcolor(orange, 0.5), border = "white", add = TRUE)
    
    # True mean reference line capped at 70% height
    segments(true_mn, 0, true_mn, ylim[2] * 0.7, lty = 2, col = "gray30", lwd = 2)
    
    rand_bias <- round(mean(rs_means) - true_mn, 1)
    bias_bias <- round(mean(bs_means) - true_mn, 1)
    
    # Legend combines fill swatches (histograms) with dashed line (true mean)
    legend("topleft", bty = "n", cex = 0.95,
           fill   = c(adjustcolor(teal, 0.6), adjustcolor(orange, 0.6), NA),
           border = c("white", "white", NA),
           lty    = c(NA, NA, 2),
           lwd    = c(NA, NA, 2),
           col    = c(NA, NA, "gray30"),
           legend = c(
             paste0("Random  (avg bias: ", ifelse(rand_bias >= 0, "+", ""), rand_bias, " cm)"),
             paste0("Biased  (avg bias: ", ifelse(bias_bias >= 0, "+", ""), bias_bias, " cm)"),
             paste0("True mean: ", round(true_mn, 1), " cm")
           ))
  })
  
  output$t1_verdict <- renderUI({
    pop      <- t1_pop()
    true_mn  <- round(mean(pop$size), 1)
    rs       <- t1_rand_samp()
    bs       <- t1_bias_samp()
    rand_est <- round(mean(rs), 1)
    bias_est <- round(mean(bs), 1)
    rand_sd  <- round(sd(rs), 1)
    bias_sd  <- round(sd(bs), 1)
    rand_bias_obs <- round(rand_est - true_mn, 1)
    bias_bias_obs <- round(bias_est - true_mn, 1)
    
    rs_sims  <- t1_rand_sims()
    bs_sims  <- t1_bias_sims()
    avg_rand_bias <- round(mean(rs_sims) - true_mn, 1)
    avg_bias_bias <- round(mean(bs_sims) - true_mn, 1)
    
    method_name <- switch(input$t1_method,
                          random      = "a second random draw",
                          convenience = "convenience sampling (shore only)",
                          threshold   = paste0("size-threshold sampling (minimum ", input$t1_thresh, " cm)"),
                          volunteer   = "volunteer sampling (boldness bias)"
    )
    
    method_expl <- switch(input$t1_method,
                          random      = paste0("Both samples are drawn at random, so both are unbiased. ",
                                               "Any difference between their means is pure chance and shrinks as n grows."),
                          convenience = paste0("Sampling only from shore captures the smaller, shallower fish. ",
                                               "Larger fish in deeper water are never encountered. ",
                                               "Increasing sample size just gives a more precise underestimate; ",
                                               "the bias never goes away."),
                          threshold   = paste0("A net with large mesh releases everything below ", input$t1_thresh,
                                               " cm. Only larger fish are retained. ",
                                               "The harder the size cutoff, the further the estimate strays from truth. ",
                                               "This is exactly how commercial fishing data can mislead stock assessments."),
                          volunteer   = paste0("Bolder fish approach traps, cameras, or observers more readily, ",
                                               "and boldness is correlated with size. ",
                                               "The bias is subtler than a hard cutoff but accumulates invisibly across studies. ",
                                               "Moving the boldness slider toward 1 reveals how severe it can become.")
    )
    
    HTML(paste0(
      "True population mean: <b>", true_mn, " cm</b>.<br><br>",
      "This single resample: random = <b>", rand_est, " cm</b> (SD = ", rand_sd,
      ", bias = ", ifelse(rand_bias_obs >= 0, "+", ""), rand_bias_obs, " cm); ",
      method_name, " = <b>", bias_est, " cm</b> (SD = ", bias_sd,
      ", bias = ", ifelse(bias_bias_obs >= 0, "+", ""), bias_bias_obs, " cm).",
      "<br><br>",
      "Across 500 simulated studies, random sampling averages <b>",
      ifelse(avg_rand_bias >= 0, "+", ""), avg_rand_bias, " cm</b> from the truth.<br>",
      "The biased method averages <b>",
      ifelse(avg_bias_bias >= 0, "+", ""), avg_bias_bias, " cm</b> from the truth.",
      "<br><br>",
      method_expl
    ))
  })
  
  # ===== 2. SURVIVORSHIP BIAS ===============================================
  t2_data <- reactive({
    set.seed(101 + input$t2_new)
    n  <- input$t2_n; ev <- input$t2_engine_vuln; wv <- input$t2_wing_vuln
    zones    <- c("Engines", "Wings", "Fuselage", "Tail")
    hit_zone <- sample(zones, n, replace = TRUE, prob = c(0.25, 0.35, 0.30, 0.10))
    vuln     <- c(Engines = ev, Wings = wv, Fuselage = wv * 0.8, Tail = wv * 1.2)
    lost     <- runif(n) < vuln[hit_zone]
    list(zones = zones, hit_zone = hit_zone, returned = !lost, lost = lost, n = n)
  })
  
  output$t2_plot <- render_base("t2_plot", session, function() {
    d <- t2_data(); zones <- d$zones
    ret_counts  <- table(factor(d$hit_zone[d$returned], levels = zones))
    lost_counts <- table(factor(d$hit_zone[d$lost],     levels = zones))
    n_ret <- sum(d$returned); n_lost <- sum(d$lost)
    ret_pct  <- 100 * ret_counts  / max(n_ret,  1)
    lost_pct <- 100 * lost_counts / max(n_lost, 1)
    ylim <- c(0, max(ret_pct, lost_pct) * 1.30)
    xs <- seq_along(zones); gap <- 0.22
    par(mar = c(4.5, 4.5, 3.5, 1), cex.axis = 1.1, cex.lab = 1.2, cex.main = 1.15)
    plot(NULL, xlim = c(0.5, length(zones) + 0.5), ylim = ylim,
         xaxt = "n", xlab = "", ylab = "% of planes in that group",
         main = "Where planes were hit: survivors vs. lost", bty = "l")
    axis(1, at = xs, labels = zones, cex.axis = 1.15)
    rect(xs - gap * 1.05, 0, xs, ret_pct,
         col = adjustcolor(teal, 0.85), border = "white")
    rect(xs, 0, xs + gap * 1.05, lost_pct,
         col = adjustcolor(orange, 0.30), border = NA)
    rect(xs, 0, xs + gap * 1.05, lost_pct,
         col = NA, border = adjustcolor(orange, 0.80), lwd = 1.2, density = 25, angle = 45)
    text(xs - gap * 0.5, ret_pct  + ylim[2] * 0.02,
         paste0(round(ret_pct),  "%"), cex = 0.95, col = teal, font = 2)
    text(xs + gap * 0.5, lost_pct + ylim[2] * 0.02,
         paste0(round(lost_pct), "%"), cex = 0.95, col = adjustcolor(orange, 0.90), font = 2)
    legend("topright", bty = "n", cex = 1.0,
           fill   = c(adjustcolor(teal, 0.85), adjustcolor(orange, 0.40)),
           border = c("white", adjustcolor(orange, 0.80)),
           legend = c(paste0("Returned  (n = ", n_ret, ")"),
                      paste0("Lost  (n = ", n_lost, "), never observed")))
    arrows(1, ylim[2] * 0.80, 1, lost_pct["Engines"] + ylim[2] * 0.07,
           col = adjustcolor(orange, 0.85), lwd = 2, length = 0.10)
    text(1, ylim[2] * 0.84, "Wald: reinforce\nthese planes!",
         cex = 0.88, col = adjustcolor(orange, 0.90), font = 3, adj = c(0.5, 0))
  })
  
  output$t2_verdict <- renderUI({
    d <- t2_data(); zones <- d$zones
    ret_counts  <- table(factor(d$hit_zone[d$returned], levels = zones))
    lost_counts <- table(factor(d$hit_zone[d$lost],     levels = zones))
    n_ret <- sum(d$returned); n_lost <- sum(d$lost)
    eng_ret  <- round(100 * ret_counts["Engines"]  / max(n_ret,  1))
    eng_lost <- round(100 * lost_counts["Engines"] / max(n_lost, 1))
    wing_ret <- round(100 * ret_counts["Wings"]    / max(n_ret,  1))
    HTML(paste0(
      "Out of <b>", d$n, "</b> planes sent out, <b>", n_ret,
      "</b> returned and <b>", n_lost, "</b> were lost. ",
      "Among returning planes, only <b>", eng_ret,
      "%</b> of hits were to the engines - it looks like engines are safe. ",
      "But among planes we never saw again, an estimated <b>", eng_lost,
      "%</b> of hits were to engines. ",
      "Wings absorbed <b>", wing_ret, "%</b> of hits on returning planes - ",
      "not because wings are targeted more, but because wing hits ",
      em("let planes limp home."),
      " Wald's insight: the damage map of survivors tells you what the plane can ",
      strong("absorb"), " - not what brings it down. ",
      "Raise the engine vulnerability slider to make the distortion more extreme. ",
      "Lower it toward the wing vulnerability and watch the ghost bars equalise."
    ))
  })
  
  # ===== 3. FILTERING BIAS ==================================================
  t3_data <- reactive({
    set.seed(1100 + input$t3_new)
    n <- input$t3_n; rho <- input$t3_rho
    effort <- rnorm(n)
    talent <- rho * effort + sqrt(1 - rho^2) * rnorm(n)
    list(effort = effort, talent = talent)
  })
  t3_elite <- reactive({
    d <- t3_data(); pct <- input$t3_pct / 100
    if (input$t3_method == "composite") {
      comp <- d$effort + d$talent; comp >= quantile(comp, pct)
    } else {
      d$effort >= quantile(d$effort, pct) & d$talent >= quantile(d$talent, pct)
    }
  })
  output$t3_r_pop <- renderUI({
    d <- t3_data(); r <- round(cor(d$effort, d$talent), 2)
    col <- if (r >= 0) blue else orange
    tags$p(style = paste0("font-size:28px;font-weight:700;color:", col, ";margin:0;"),
           if (r >= 0) paste0("+", r) else as.character(r))
  })
  output$t3_r_elite <- renderUI({
    d <- t3_data(); elite <- t3_elite()
    if (sum(elite) < 3)
      return(tags$p(style = "font-size:28px;font-weight:700;margin:0;", "n/a"))
    r <- round(cor(d$effort[elite], d$talent[elite]), 2)
    col <- if (r >= 0) blue else orange
    tags$p(style = paste0("font-size:28px;font-weight:700;color:", col, ";margin:0;"),
           if (r >= 0) paste0("+", r) else as.character(r))
  })
  output$t3_n_elite <- renderUI({
    tags$p(style = "font-size:28px;font-weight:700;color:#222;margin:0;", sum(t3_elite()))
  })
  output$t3_method_label <- renderUI({
    tags$p(style = "font-size:16px;font-weight:600;color:#222;margin:0;padding-top:6px;",
           if (input$t3_method == "composite") "composite" else "both axes")
  })
  output$t3_plot_pop <- render_base("t3_plot_pop", session, function() {
    d <- t3_data(); elite <- t3_elite()
    r_pop <- round(cor(d$effort, d$talent), 2)
    col_pts <- ifelse(elite, adjustcolor(blue, 0.80), adjustcolor("gray55", 0.40))
    cex_pts <- ifelse(elite, 1.1, 0.65)
    par(mar = c(4.5, 4.5, 3, 1), cex.axis = 1.1, cex.lab = 1.2, cex.main = 1.2)
    plot(d$effort, d$talent, pch = 19, col = col_pts, cex = cex_pts,
         xlab = "Effort", ylab = "Talent", main = "Full population", bty = "l")
    if (input$t3_method == "composite") {
      comp <- d$effort + d$talent; thresh <- quantile(comp, input$t3_pct / 100)
      xl <- par("usr")[1:2]
      lines(xl, thresh - xl, col = "#C0392B", lwd = 2, lty = 2)
      polygon(c(xl[1], xl[2], xl[2], xl[1]),
              c(thresh - xl[1], thresh - xl[2], par("usr")[3], par("usr")[3]),
              col = adjustcolor("#C0392B", 0.06), border = NA)
    } else {
      te <- quantile(d$effort, input$t3_pct / 100)
      tt <- quantile(d$talent, input$t3_pct / 100)
      abline(v = te, col = "#C0392B", lwd = 2, lty = 2)
      abline(h = tt, col = "#C0392B", lwd = 2, lty = 2)
      usr <- par("usr")
      polygon(c(usr[1], te, te, usr[1]), c(usr[3], usr[3], usr[4], usr[4]),
              col = adjustcolor("#C0392B", 0.06), border = NA)
      polygon(c(te, usr[2], usr[2], te), c(usr[3], usr[3], tt, tt),
              col = adjustcolor("#C0392B", 0.06), border = NA)
    }
    abline(lm(d$talent ~ d$effort), col = blue, lwd = 2.2)
    legend("topleft", bty = "n", cex = 0.90,
           legend = paste0("r (population) = ", if (r_pop >= 0) paste0("+", r_pop) else r_pop),
           text.col = blue)
    legend("bottomright", bty = "n", cex = 0.85,
           pch = c(19, 19, NA), lty = c(NA, NA, 2), lwd = c(NA, NA, 2),
           col = c(adjustcolor(blue, 0.80), adjustcolor("gray55", 0.60), "#C0392B"),
           legend = c("Elite", "Below threshold", "Selection boundary"))
  })
  output$t3_plot_elite <- render_base("t3_plot_elite", session, function() {
    d <- t3_data(); elite <- t3_elite()
    if (sum(elite) < 3) {
      plot.new(); text(0.5, 0.5, "Too few elite\nto plot.\nLower the threshold.",
                       cex = 1.3, col = "gray50"); return()
    }
    ef_e <- d$effort[elite]; ta_e <- d$talent[elite]
    r_el <- round(cor(ef_e, ta_e), 2)
    par(mar = c(4.5, 4.5, 3, 1), cex.axis = 1.1, cex.lab = 1.2, cex.main = 1.2)
    plot(ef_e, ta_e, pch = 19, col = adjustcolor(orange, 0.72), cex = 1.1,
         xlab = "Effort", ylab = "Talent", main = "Elite individuals only", bty = "l")
    abline(lm(ta_e ~ ef_e), col = orange, lwd = 2.2)
    legend("topleft", bty = "n", cex = 0.95,
           legend = paste0("r (elite) = ", if (r_el >= 0) paste0("+", r_el) else r_el),
           text.col = orange)
  })
  output$t3_verdict <- renderUI({
    d <- t3_data(); elite <- t3_elite()
    if (sum(elite) < 3) return(HTML("Too few elite individuals selected."))
    r_pop <- round(cor(d$effort, d$talent), 2)
    r_el  <- round(cor(d$effort[elite], d$talent[elite]), 2)
    n_el  <- sum(elite); p_el <- r_pval(r_el, n_el)
    p_txt <- if (p_el < 0.001) "p < 0.001" else paste0("p = ", round(p_el, 3))
    sig_txt <- if (p_el < 0.05) paste0("statistically significant (", p_txt, ")")
    else paste0("not statistically significant (", p_txt, ")")
    HTML(paste0(
      "In the full population of <b>", input$t3_n, "</b> individuals, the true correlation is <b>r = ",
      if (r_pop >= 0) paste0("+", r_pop) else r_pop, "</b>. ",
      "After filtering to the top <b>", input$t3_pct, "%</b>, the elite correlation is <b>r = ",
      if (r_el >= 0) paste0("+", r_el) else r_el, "</b> (", sig_txt, "). ",
      "The filtering process creates a trade-off within the selected group that does not exist in ",
      "the population. Studying the elite in isolation leads to fundamentally wrong conclusions."
    ))
  })
  
  # ===== 4. BASE RATE NEGLECT ===============================================
  t4_vals <- reactive({
    prev <- input$t4_prev / 100; sens <- input$t4_sens / 100
    spec <- input$t4_spec / 100; n    <- input$t4_n
    tp <- round(n * prev * sens); fn <- round(n * prev * (1 - sens))
    fp <- round(n * (1 - prev) * (1 - spec)); tn <- round(n * (1 - prev) * spec)
    list(tp=tp, fn=fn, fp=fp, tn=tn,
         ppv = tp / max(tp + fp, 1), npv = tn / max(tn + fn, 1),
         prev=prev, sens=sens, spec=spec, n=n)
  })
  output$t4_ppv <- render_base("t4_ppv", session, function() {
    v <- t4_vals()
    prev_seq <- seq(0.001, 0.5, length.out = 200)
    ppv_seq  <- (prev_seq * v$sens) / (prev_seq * v$sens + (1 - prev_seq) * (1 - v$spec))
    par(mar = c(4.5, 4.5, 3, 1), cex.axis = 1.1, cex.lab = 1.2, cex.main = 1.2)
    plot(prev_seq * 100, ppv_seq * 100, type = "l", lwd = 3, col = blue,
         xlab = "Disease prevalence (%)", ylab = "Positive predictive value (%)",
         main = "How prevalence determines what a positive test means",
         ylim = c(0, 100), bty = "l")
    abline(v = input$t4_prev, col = orange, lwd = 2, lty = 2)
    abline(h = v$ppv * 100,   col = orange, lwd = 2, lty = 2)
    points(input$t4_prev, v$ppv * 100, pch = 19, col = orange, cex = 2)
    legend("topleft", bty = "n", cex = 1.0,
           legend = paste0("At ", input$t4_prev, "% prevalence:\nPPV = ", round(v$ppv * 100, 1), "%"),
           text.col = orange)
  })
  output$t4_crowd <- render_base("t4_crowd", session, function() {
    v <- t4_vals(); total_pos <- v$tp + v$fp
    ymax <- max(v$tp, v$fp) * 1.40   # 40% headroom keeps legend clear of bars
    par(mar = c(3, 4.5, 3, 1), cex.axis = 1.1, cex.lab = 1.2, cex.main = 1.15)
    bp <- barplot(c(v$tp, v$fp), col = c(teal, orange), border = "white",
                  names.arg = c("True positives\n(sick, test +ve)", "False positives\n(healthy, test +ve)"),
                  ylab = "Number of people",
                  main = paste0("Of ", total_pos, " positive tests: who actually has the disease?"),
                  ylim = c(0, ymax),
                  cex.names = 0.95)
    text(bp, c(v$tp, v$fp) + ymax * 0.03, labels = c(v$tp, v$fp), cex = 1.4, font = 2)
    legend("topright", bty = "n", cex = 1.0, fill = c(teal, orange), border = NA,
           legend = c("True positive (has disease)", "False positive (healthy)"))
  })
  output$t4_verdict <- renderUI({
    v <- t4_vals(); total_pos <- v$tp + v$fp
    HTML(paste0(
      "With a prevalence of <b>", input$t4_prev, "%</b>, sensitivity <b>", input$t4_sens,
      "%</b>, and specificity <b>", input$t4_spec, "%</b>: out of <b>",
      format(input$t4_n, big.mark = ","), "</b> people tested, approximately <b>", total_pos,
      "</b> will test positive. Of these, only <b>", v$tp, "</b> truly have the disease. The ",
      strong(paste0("positive predictive value (PPV) is ", round(v$ppv * 100, 1), "%")),
      " - meaning about ", round(100 * (1 - v$ppv), 1), "% of positive results are false alarms. ",
      "Test accuracy (", input$t4_sens, "%) and PPV are very different numbers, and confusing them is dangerous."
    ))
  })
  
  # ===== 5. SMALL SAMPLES ===================================================
  t5_sim <- reactive({
    set.seed(50 + input$t5_new); n <- input$t5_n; r <- numeric(600)
    for (i in seq_len(600)) r[i] <- cor(rnorm(n), rnorm(n)); r
  })
  t5_one <- reactive({
    set.seed(51 + input$t5_new); n <- input$t5_n
    list(X = rnorm(n), Y = rnorm(n), n = n)
  })
  output$t5_scatter <- render_base("t5_scatter", session, function() {
    d <- t5_one(); r <- cor(d$X, d$Y); p <- cor.test(d$X, d$Y)$p.value; rc <- crit_r(d$n - 2)
    par(mar = c(4.5, 4.5, 3, 1), cex.axis = 1.1, cex.lab = 1.2, cex.main = 1.2)
    plot(d$X, d$Y, pch = 19, col = blue, cex = 1.3,
         xlab = "X", ylab = "Y", main = "One random sample of unrelated X and Y", bty = "l")
    abline(lm(d$Y ~ d$X), col = orange, lwd = 2, lty = 2)
    legend("topleft", bty = "n", cex = 1.0,
           legend = c(paste0("r = ", round(r, 2), if (abs(r) > rc) " (significant)" else " (not significant)"),
                      paste0("critical |r| = ", round(rc, 2)), paste0("p = ", signif(p, 2))))
  })
  output$t5_hist <- render_base("t5_hist", session, function() {
    r <- t5_sim(); n <- input$t5_n; rc <- crit_r(n - 2)
    hist(r, breaks = 30, col = teal, border = "white", xlim = c(-1, 1),
         main = "Correlations found by chance between unrelated variables",
         xlab = "Observed correlation r", ylab = "Frequency",
         cex.main = 1.2, cex.lab = 1.2, cex.axis = 1.1)
    abline(v = c(-rc, rc), col = orange, lwd = 2, lty = 2)
    legend("topright", bty = "n", cex = 1.0, lty = 2, lwd = 2, col = orange,
           legend = paste0("Significant beyond |r| = ", round(rc, 2)))
  })
  output$t5_verdict <- renderUI({
    r <- t5_sim(); n <- input$t5_n; rc <- crit_r(n - 2); sig <- abs(r) > rc
    typical <- if (any(sig)) round(mean(abs(r[sig])), 2) else NA
    HTML(paste0("X and Y are unrelated, yet about <b>", round(100 * mean(sig)),
                "%</b> of samples still cross the significance line. With n = ", n,
                ", any significant correlation must be at least |r| = <b>", round(rc, 2), "</b>",
                if (!is.na(typical)) paste0(" (false positives here average |r| = <b>", typical, "</b>)"),
                ". Small samples can only detect - and so only report - large effects."))
  })
  
  # ===== 6. REGRESSION TO THE MEAN ==========================================
  t6_data <- reactive({
    set.seed(505 + input$t6_new)
    n <- input$t6_n; rel <- input$t6_rel; pct <- input$t6_pct / 100
    true_score <- rnorm(n)
    test1 <- rel * true_score + sqrt(1 - rel^2) * rnorm(n)
    test2 <- rel * true_score + sqrt(1 - rel^2) * rnorm(n)
    list(test1 = test1, test2 = test2, selected = test1 >= quantile(test1, 1 - pct), pct = pct)
  })
  output$t6_scatter <- render_base("t6_scatter", session, function() {
    d <- t6_data()
    col_pts <- ifelse(d$selected, adjustcolor(orange, 0.75), adjustcolor("gray55", 0.40))
    cex_pts <- ifelse(d$selected, 1.1, 0.60)
    par(mar = c(4.5, 4.5, 3, 1), cex.axis = 1.1, cex.lab = 1.2, cex.main = 1.2)
    plot(d$test1, d$test2, pch = 19, col = col_pts, cex = cex_pts,
         xlab = "Test 1 score", ylab = "Test 2 score",
         main = "Both tests, no intervention between them", bty = "l")
    abline(0, 1, col = "gray60", lty = 3, lwd = 1.5)   # line of equality
    abline(lm(d$test2 ~ d$test1), col = blue, lwd = 2)
    abline(v = quantile(d$test1, 1 - d$pct), col = orange, lwd = 2, lty = 2)
    
    legend("topleft", bty = "n", cex = 0.90,
           pch = c(19, 19, NA), lty = c(NA, NA, 2), lwd = c(NA, NA, 2),
           col = c(adjustcolor(orange, 0.75), adjustcolor("gray55", 0.60), orange),
           legend = c(paste0("Top ", input$t6_pct, "% (selected)"),
                      "Rest of population", "Selection threshold"))
    
  })
  output$t6_bars <- render_base("t6_bars", session, function() {
    d <- t6_data()
    m1_sel <- mean(d$test1[d$selected]); m2_sel <- mean(d$test2[d$selected]); m1_all <- mean(d$test1)
    par(mar = c(4, 4.5, 3, 1), cex.axis = 1.1, cex.lab = 1.2, cex.main = 1.2)
    bp <- barplot(c(m1_sel, m2_sel, m1_all),
                  col = c(orange, adjustcolor(orange, 0.55), "gray70"), border = "white",
                  names.arg = c("Selected\n(Test 1)", "Selected\n(Test 2)", "Full group\n(Test 1)"),
                  ylab = "Mean score", main = "Selected group regresses toward the population mean",
                  ylim = c(0, max(m1_sel, m2_sel, m1_all) * 1.25), cex.names = 0.95)
    text(bp, c(m1_sel, m2_sel, m1_all) + 0.05, labels = round(c(m1_sel, m2_sel, m1_all), 2), cex = 1.3, font = 2)
    abline(h = m1_all, col = "gray40", lty = 2, lwd = 2)
  })
  output$t6_verdict <- renderUI({
    d <- t6_data()
    m1 <- round(mean(d$test1[d$selected]), 2); m2 <- round(mean(d$test2[d$selected]), 2)
    HTML(paste0(
      "The top <b>", input$t6_pct, "%</b> scored an average of <b>", m1,
      "</b> on Test 1. With test reliability of <b>", input$t6_rel,
      "</b> and ", strong("no real intervention"), " between tests, their average on Test 2 was <b>",
      m2, "</b> - a drop of <b>", round(m1 - m2, 2), "</b> units, purely by chance. ",
      "If a coach introduced a training programme between the two tests, this natural decline ",
      "would be attributed to the programme failing - even if it had no effect at all."
    ))
  })
  
  # ===== 7. WINNER'S CURSE ==================================================
  t7_sim <- reactive({
    set.seed(606 + input$t7_new)
    n <- input$t7_n; d <- input$t7_true_eff; nsim <- input$t7_sims
    obs_d <- numeric(nsim); sig <- logical(nsim)
    for (i in seq_len(nsim)) {
      g1 <- rnorm(n, 0, 1); g2 <- rnorm(n, d, 1)
      p  <- t.test(g1, g2, var.equal = TRUE)$p.value
      obs_d[i] <- mean(g2) - mean(g1)
      sig[i]   <- p < 0.05
    }
    list(obs_d = obs_d, sig = sig, true_d = d, n = n, nsim = nsim)
  })
  output$t7_all <- render_base("t7_all", session, function() {
    s <- t7_sim()
    all_d <- s$obs_d; sig <- s$sig
    # Fix x-axis to true effect ± 4 SE of d, stable across resamples but responsive to sliders
    se_d  <- sqrt(2 / input$t7_n)     # standard error of Cohen's d
    xlo   <- input$t7_true_eff - 5 * se_d
    xhi   <- input$t7_true_eff + 5 * se_d
    brks  <- seq(xlo - 0.1, xhi + 0.1, length.out = 40)
    par(mar = c(4.5, 4.5, 3, 1), cex.axis = 1.1, cex.lab = 1.2, cex.main = 1.2)
    bw    <- diff(brks[1:2])                          # bin width
    peak  <- dnorm(0, 0, se_d) * input$t7_sims * bw  # expected count at peak
    ylim  <- c(0, peak * 1.15)                        # 15% headroom for legend
    hist(all_d, breaks = brks, col = adjustcolor("gray70", 0.6), border = "white",
         xlab = "Observed effect size (d)", ylab = "Frequency",
         main = "All studies", freq = TRUE, xlim = c(xlo, xhi), ylim = ylim)
    hist(all_d[sig], breaks = brks, col = adjustcolor(orange, 0.75), border = "white", add = TRUE)
    abline(v = s$true_d, col = blue, lwd = 2.5, lty = 2)
    legend("topright", bty = "n", cex = 0.95,
           fill = c(adjustcolor("gray70", 0.6), adjustcolor(orange, 0.75)),
           border = "white",
           legend = c("Non-significant", "Significant (published)"))
    legend("topleft", bty = "n", cex = 0.95, lty = 2, lwd = 2.5, col = blue,
           legend = paste0("True effect d = ", s$true_d))
  })
  output$t7_published <- render_base("t7_published", session, function() {
    s <- t7_sim(); pub <- s$obs_d[s$sig]
    par(mar = c(4.5, 4.5, 3, 1), cex.axis = 1.1, cex.lab = 1.2, cex.main = 1.2)
    if (length(pub) < 5) {
      plot.new(); text(0.5, 0.5, "Too few significant results.\nTry increasing n or true effect.",
                       cex = 1.2, col = "gray50"); return()
    }
    ylim <- c(0, max(s$true_d, mean(pub)) * 1.4 + 0.1)
    bp <- barplot(c(s$true_d, mean(pub)),
                  col = c(blue, orange), border = "white",
                  names.arg = c("True effect", "Mean of\npublished studies"),
                  ylab = "Effect size (d)",
                  main = paste0("Winner's curse: published studies overestimate\n(",
                                sum(s$sig), " of ", s$nsim, " studies were significant)"),
                  ylim = ylim, cex.names = 1.0, cex.main = 1.0)
    text(bp, c(s$true_d, mean(pub)) + ylim[2] * 0.05,
         labels = round(c(s$true_d, mean(pub)), 2), cex = 1.4, font = 2)
    pct_inflate <- round(100 * (mean(pub) - s$true_d) / max(s$true_d, 0.001))
    if (pct_inflate > 0)
      text(bp[2], ylim[2] * 0.95,
           paste0("+", pct_inflate, "% inflation"),
           col = orange, font = 2, cex = 1.1)
  })
  output$t7_verdict <- renderUI({
    s <- t7_sim(); pub <- s$obs_d[s$sig]
    if (length(pub) < 5)
      return(HTML("Too few significant results to summarise. Try a larger sample size or true effect."))
    inflation <- round(100 * (mean(pub) - s$true_d) / max(s$true_d, 0.001))
    power     <- round(100 * mean(s$sig))
    HTML(paste0(
      "The true effect size is <b>d = ", s$true_d, "</b>. Across <b>", s$nsim,
      "</b> simulated studies with n = ", s$n, " per group, only <b>", power,
      "%</b> reached significance (study power). ",
      "The mean effect size among those that did reach significance was <b>d = ",
      round(mean(pub), 2), "</b> - an overestimate of <b>", inflation, "%</b>. ",
      "Significance acts as a filter that selects for unusually large obvserved effects. ",
      "The first published study on a topic is almost ",
      "always drawn from the right tail of the distribution, making it look more ",
      "impressive than follow-up studies will confirm. ",
      "Increase the sample size to raise power - watch the inflation shrink as the ",
      "filter becomes less selective.",
      "<br><br>This effect is called the ", strong("winner's curse "),
      " (borrowing a term from auction theory). It explains why initial ",
      "exciting findings in genetics, psychology, and medicine so often shrink ",
      "or disappear in follow-up studies. The original study was not necessarily ",
      "wrong - it was just selected from a distribution of possible outcomes ",
      "by virtue of being large enough to publish."
    ))
  })
  
  # ===== 8. PSEUDOREPLICATION ===============================================
  t8_data <- reactive({
    set.seed(15 + input$t8_new)
    N <- input$t8_subj; m <- input$t8_obs; X <- rnorm(N)
    subj <- 0.5 * X + rnorm(N, 0, 0.85)
    Y <- matrix(NA, N, m)
    for (i in 1:N) Y[i, ] <- subj[i] + rnorm(m, 0, 0.2)
    list(X = X, Ycorrect = rowMeans(Y), Xpool = rep(X, each = m), Ypool = as.vector(t(Y)), N = N, m = m)
  })
  output$t8_scatter <- render_base("t8_scatter", session, function() {
    d <- t8_data(); rc <- cor(d$X, d$Ycorrect); rp <- cor(d$Xpool, d$Ypool)
    crc <- crit_r(d$N - 2); crp <- crit_r(d$N * d$m - 2)
    par(mar = c(4.5, 4.5, 3, 1), cex.axis = 1.1, cex.lab = 1.2, cex.main = 1.2)
    yr <- range(d$Ypool)   # extra headroom so the 3-line legend sits above the points
    plot(d$Xpool, d$Ypool, pch = 1, col = "gray70", cex = 1.1,
         xlab = "Clinical parameter", ylab = "Measure",
         ylim = c(yr[1], yr[2] + 0.45 * diff(yr)),
         main = "Same data, two ways to count it", bty = "l")
    points(d$X, d$Ycorrect, pch = 19, col = teal, cex = 1.3)
    abline(lm(d$Ypool ~ d$Xpool), col = orange, lwd = 2, lty = 2)
    abline(lm(d$Ycorrect ~ d$X),  col = teal,   lwd = 2)
    # Legend states what each line counts as "n", so the inflation is visible
    legend("topleft", bty = "n", cex = 0.95,
           pch = c(1, 19, NA), lty = c(NA, 1, 2), lwd = c(NA, 2, 2),
           col = c("gray70", teal, orange),
           legend = c("One measurement",
                      paste0("Subject averages (n = ", d$N, "): r = ", round(rc, 2),
                             if (abs(rc) > crc) " (sig)" else " (n.s.)"),
                      paste0("All ", d$N * d$m, " pooled (wrong n): r = ", round(rp, 2),
                             if (abs(rp) > crp) " (sig)" else " (n.s.)")))
  })
  output$t8_plot <- render_base("t8_plot", session, function() {
    N <- input$t8_subj; obs <- input$t8_obs; dfc <- N - 2; dfp <- N * obs - 2
    crc <- crit_r(dfc); crp <- crit_r(dfp)
    dfseq <- 1:max(60, dfp + 5)
    par(mar = c(4.5, 4.5, 3, 1), cex.axis = 1.1, cex.lab = 1.2, cex.main = 1.2)
    plot(dfseq, crit_r(dfseq), type = "l", lwd = 2, col = blue, ylim = c(0, 1),
         xlab = "Degrees of freedom (values counted \u2212 2)",
         ylab = "Critical r (at \u03b1 = 0.05)",
         main = "More pseudoreplication = lower bar for significance", bty = "l")
    # Dotted guides from each point to the y-axis so the critical r can be read off
    x0 <- par("usr")[1]
    segments(x0, crc, dfc, crc, col = teal,   lty = 3, lwd = 1.5)
    segments(x0, crp, dfp, crp, col = orange, lty = 3, lwd = 1.5)
    points(dfc, crc, pch = 19, col = teal,   cex = 2)
    points(dfp, crp, pch = 19, col = orange, cex = 2)
    legend("topright", bty = "n", cex = 0.9,
           pch = c(NA, 19, 19), col = c("gray30", teal, orange),
           legend = c("Critical r = smallest |r| significant at \u03b1 = 0.05",
                      paste0("Subject averages (df = ", dfc, "): critical r = ", round(crc, 2)),
                      paste0("All pooled, wrong n (df = ", dfp, "): critical r = ", round(crp, 2))))
  })
  output$t8_verdict <- renderUI({
    d <- t8_data()
    rc <- round(cor(d$X, d$Ycorrect), 2); rp <- round(cor(d$Xpool, d$Ypool), 2)
    crc <- round(crit_r(d$N - 2), 2);     crp <- round(crit_r(d$N * d$m - 2), 2)
    sig <- function(r, cr) if (abs(r) > cr) "significant" else "not significant"
    HTML(paste0(
      "With <b>", d$N, "</b> subjects and <b>", d$m, "</b> measurements each, the correct analysis uses <b>",
      d$N - 2, "</b> df and requires |r| > <b>", crc, "</b>. Here r = <b>", rc, "</b> (", sig(rc, crc), "). ",
      "Pooling all ", d$N * d$m, " measurements gives ", d$N * d$m - 2, " df and drops the bar to |r| = <b>",
      crp, "</b>; pooled r = <b>", rp, "</b> (", sig(rp, crp), ").",
      "<br><br>The <b>critical r</b> is the smallest correlation (ignoring its sign, hence |r|) ",
      "that counts as significant at \u03b1 = 0.05. If X and Y were truly unrelated, a correlation ",
      "at least this large would turn up by chance less than 5% of the time."
    ))
  })
  
  # ===== 9. CIRCULAR ANALYSIS ===============================================
  t9_data <- reactive({
    set.seed(606 + input$t9_new)
    n <- input$t9_n; rel <- input$t9_rel; pre <- rnorm(n)
    post <- rel * pre + sqrt(1 - rel^2) * rnorm(n)
    list(pre = pre, post = post, high = pre >= median(pre))
  })
  
  # 1000-simulation reactive: reruns when n or reliability changes
  t9_sims <- reactive({
    set.seed(6060 + input$t9_new)
    n <- input$t9_n; rel <- input$t9_rel; nsim <- 1000
    p_vals <- numeric(nsim)
    for (i in seq_len(nsim)) {
      pre  <- rnorm(n)
      post <- rel * pre + sqrt(1 - rel^2) * rnorm(n)
      high <- pre >= median(pre)
      chg  <- post - pre
      p_vals[i] <- tryCatch(t.test(chg ~ high)$p.value, error = function(e) NA)
    }
    p_vals[!is.na(p_vals)]
  })
  
  output$t9_plot <- render_base("t9_plot", session, function() {
    d <- t9_data()
    lo_pre <- mean(d$pre[!d$high]); lo_post <- mean(d$post[!d$high])
    hi_pre <- mean(d$pre[d$high]);  hi_post <- mean(d$post[d$high])
    par(mar = c(4.5, 4.5, 3, 1), cex.axis = 1.1, cex.lab = 1.2, cex.main = 1.2)
    plot(NULL, xlim = c(0.7, 2.3), ylim = c(-3.5, 3.5), xaxt = "n",
         xlab = "", ylab = "Score",
         main = "Splitting by baseline creates a fake before/after interaction", bty = "l")
    axis(1, at = c(1, 2), labels = c("Before", "After"), cex.axis = 1.2)
    lc <- adjustcolor(teal, 0.35); hc <- adjustcolor(orange, 0.35)
    points(jitter(rep(1, sum(!d$high)), amount = 0.05), d$pre[!d$high],  pch = 19, col = lc, cex = 0.8)
    points(jitter(rep(2, sum(!d$high)), amount = 0.05), d$post[!d$high], pch = 19, col = lc, cex = 0.8)
    points(jitter(rep(1, sum(d$high)),  amount = 0.05), d$pre[d$high],   pch = 19, col = hc, cex = 0.8)
    points(jitter(rep(2, sum(d$high)),  amount = 0.05), d$post[d$high],  pch = 19, col = hc, cex = 0.8)
    segments(1, lo_pre, 2, lo_post, col = teal,   lwd = 3)
    segments(1, hi_pre, 2, hi_post, col = orange, lwd = 3)
    points(c(1, 2), c(lo_pre, lo_post), pch = 19, col = teal,   cex = 1.8)
    points(c(1, 2), c(hi_pre, hi_post), pch = 19, col = orange, cex = 1.8)
    chg  <- d$post - d$pre; ti_p <- t.test(chg ~ d$high)$p.value
    chh  <- chg[d$high]; chl <- chg[!d$high]
    sp   <- sqrt(((length(chh)-1)*var(chh) + (length(chl)-1)*var(chl)) / (length(chg) - 2))
    dval <- abs(mean(chl) - mean(chh)) / sp
    mag  <- if (dval < 0.2) "negligible" else if (dval < 0.5) "small" else if (dval < 0.8) "medium" else "large"
    legend("topleft", bty = "n", cex = 1.1,
           legend = c(paste0("Interaction p = ", signif(ti_p, 2), if (ti_p < 0.05) " (significant)" else " (n.s.)"),
                      paste0("Effect size d = ", round(dval, 2), " (", mag, ")")))
  })
  
  output$t9_sim <- render_base("t9_sim", session, function() {
    p_vals  <- t9_sims()
    n_sig   <- sum(p_vals < 0.05)
    pct_sig <- round(100 * n_sig / length(p_vals))
    bar_cols <- ifelse(
      seq(0, 0.95, by = 0.05) < 0.05, orange, "gray85"
    )
    h <- hist(p_vals, breaks = seq(0, 1, by = 0.05), plot = FALSE)
    par(mar = c(4.5, 4.5, 3, 1), cex.axis = 1.1, cex.lab = 1.2, cex.main = 1.2)
    plot(h, col = bar_cols, border = "white",
         xlab = "Interaction p-value", ylab = "Count",
         main = "1000 simulated experiments",
         las = 1, bty = "l",
         ylim = c(0, max(h$counts) * 1.3))
    abline(v = 0.05, col = "red", lty = 2, lwd = 2)
    text(0.5, max(h$counts) * 1.2,
         paste0(pct_sig, "% significant: all false positives"),
         col = orange, cex = 1.05, font = 2, adj = 0.5)
  })
  
  output$t9_verdict <- renderUI({
    d <- t9_data(); chg <- d$post - d$pre; ti_p <- t.test(chg ~ d$high)$p.value
    chh <- chg[d$high]; chl <- chg[!d$high]
    sp  <- sqrt(((length(chh)-1)*var(chh) + (length(chl)-1)*var(chl)) / (length(chg) - 2))
    dval <- round(abs(mean(chl) - mean(chh)) / sp, 2)
    p_vals  <- t9_sims()
    pct_sig <- round(100 * sum(p_vals < 0.05) / length(p_vals))
    HTML(paste0(
      "This single experiment: interaction p = <b>", signif(ti_p, 2),
      if (ti_p < 0.05) "</b> (<b>significant" else "</b> (<b>not significant",
      "</b>), effect size d = <b>", dval, "</b>. ",
      "Across 1000 simulated experiments with these same settings, <b>", pct_sig,
      "%</b> produced a significant interaction, yet there is no real effect in any of them. ",
      "Every significant result is a false positive, manufactured by splitting groups ",
      "using the same noisy baseline data that is then being analysed."
    ))
  })
  
  # ===== 10. GARDEN OF FORKING PATHS =========================================
  t10_sim <- reactive({
    set.seed(808 + input$t10_new)
    peeks <- input$t10_peeks; batch <- input$t10_batch; nsim <- input$t10_sims
    n_total <- peeks * batch; fp_fixed <- 0L; fp_peeking <- 0L
    p_at_peek <- matrix(NA, nsim, peeks)
    for (s in seq_len(nsim)) {
      x <- rnorm(n_total); y <- rnorm(n_total)
      if (t.test(x, y)$p.value < 0.05) fp_fixed <- fp_fixed + 1L
      stopped <- FALSE
      for (k in seq_len(peeks)) {
        idx <- seq_len(k * batch); p_k <- t.test(x[idx], y[idx])$p.value
        p_at_peek[s, k] <- p_k
        if (!stopped && p_k < 0.05) { fp_peeking <- fp_peeking + 1L; stopped <- TRUE }
      }
    }
    list(fp_fixed = fp_fixed / nsim, fp_peeking = fp_peeking / nsim,
         p_at_peek = p_at_peek, peeks = peeks, batch = batch, nsim = nsim)
  })
  output$t10_pvals <- render_base("t10_pvals", session, function() {
    d <- t10_sim(); p_final <- d$p_at_peek[, d$peeks]
    hist(p_final, breaks = 30, col = teal, border = "white",
         main = "Distribution of p-values at final peek\n(true effect = zero)",
         xlab = "p-value", ylab = "Frequency", cex.main = 1.15, cex.lab = 1.2, cex.axis = 1.1)
    abline(v = 0.05, col = orange, lwd = 2, lty = 2)
    legend("topright", bty = "n", cex = 1.0, lty = 2, lwd = 2, col = orange, legend = "p = 0.05")
  })
  output$t10_fpr <- render_base("t10_fpr", session, function() {
    d <- t10_sim()
    fpr_by_peek <- numeric(d$peeks)
    for (k in seq_len(d$peeks))
      fpr_by_peek[k] <- mean(apply(d$p_at_peek[, 1:k, drop = FALSE], 1,
                                   function(row) any(row < 0.05, na.rm = TRUE)))
    pocock_k   <- c(1,2,3,4,5,6,7,8,9,10)
    pocock_fpr <- c(0.050,0.083,0.107,0.126,0.142,0.156,0.167,0.177,0.186,0.193)
    k_seq <- seq_len(d$peeks); poc <- pocock_fpr[k_seq]
    ylim_top <- min(100, max(fpr_by_peek * 100, poc * 100) * 1.35 + 5)
    par(mar = c(4.5, 4.5, 3.5, 1), cex.axis = 1.1, cex.lab = 1.2, cex.main = 1.15)
    plot(k_seq, fpr_by_peek * 100, type = "b", pch = 19, lwd = 2.5, col = orange,
         ylim = c(0, ylim_top), xlab = "Number of interim peeks",
         ylab = "False positive rate (%)", main = "Peeking inflates the false positive rate", bty = "l")
    lines(k_seq, poc * 100, type = "b", pch = 17, lwd = 2, lty = 2, col = teal)
    abline(h = 5, col = blue, lwd = 2, lty = 2)
    abline(h = d$fp_fixed * 100, col = "gray50", lwd = 1.5, lty = 3)
    legend("topleft", bty = "n", cex = 0.95, inset = c(0.02, 0.02),
           lty = c(1,2,2,3), lwd = c(2.5,2,2,1.5), pch = c(19,17,NA,NA),
           col = c(orange, teal, blue, "gray50"),
           legend = c("Simulated FPR (this run)", "Pocock (1977) approximation",
                      "5% nominal target", "Fixed sample (no peeking)"))
    usr <- par("usr")
    
  })
  output$t10_verdict <- renderUI({
    d <- t10_sim()
    k        <- d$peeks
    upper    <- round((1 - (1 - 0.05)^k) * 100, 1)
    pocock_k   <- c(1,2,3,4,5,6,7,8,9,10)
    pocock_fpr <- c(0.050,0.083,0.107,0.126,0.142,0.156,0.167,0.177,0.186,0.193)
    poc      <- if (k <= 10) round(pocock_fpr[k] * 100, 1) else NA
    poc_txt  <- if (!is.na(poc)) paste0("<b>", poc, "%</b> (Pocock)") else "see Pocock (1977)"
    HTML(paste0(
      "With <b>no peeking</b> (single test at the end), the false positive rate is <b>",
      round(d$fp_fixed * 100, 1), "%</b> - close to the expected 5%. ",
      "With <b>", k, " peek(s)</b> of ", d$batch, " participants each, ",
      "stopping whenever p < 0.05, the false positive rate rises to <b>",
      round(d$fp_peeking * 100, 1), "%</b>. ",
      "There is no real effect here - every significant result is a false alarm. ",
      "<br><br>",
      "The peeks are not independent - each one reuses all previous data - so the inflation ",
      "is less than a simple multiplication would predict, but still substantial. ",
      "For <b>", k, "</b> peek(s) at \u03b1 = 0.05, the true false positive rate is bounded by:",
      "<br><br>",
      "<div style='text-align:center; font-size:1.1em; margin: 6px 0;'>",
      "5% &nbsp;&lt;&nbsp; FPR &nbsp;&le;&nbsp; ", upper, "% &nbsp;&nbsp; (actual: ", poc_txt, ")",
      "</div>",
      "<br>",
      "The lower bound (5%) assumes no inflation at all. The upper bound (",
      upper, "%) assumes each peek were a completely fresh, independent experiment - ",
      "which overstates the problem because the tests share data. ",
      "The Pocock value sits between them because it correctly accounts for the dependence. ",
      "Pre-registration of your stopping rule before data collection is the cleanest protection. ",
      "<br><br><b>Reference</b><br>",
      "Pocock, SJ. 1977. Group sequential methods in the design and analysis of clinical trials. ",
      "<i>Biometrika</i>, 64: 191\u2013199."
    ))
  })
  
  # ===== 11. P-HACKING ======================================================
  t11_full <- reactive({
    set.seed(707 + input$t11_new); n <- 40; group <- rep(c(0,1), each=n/2)
    data.frame(group, yA=rnorm(n), yB=rnorm(n), cov=rnorm(n))
  })
  t11_p <- function(dat, outcome, excl, cov) {
    y <- if (outcome=="A") dat$yA else dat$yB; g <- dat$group; co <- dat$cov
    if (excl) { drop <- which.max(abs(y-mean(y))); y<-y[-drop]; g<-g[-drop]; co<-co[-drop] }
    if (cov) summary(lm(y~g+co))$coefficients["g","Pr(>|t|)"]
    else     summary(lm(y~g))$coefficients["g","Pr(>|t|)"]
  }
  output$t11_plot <- render_base("t11_plot", session, function() {
    dat <- t11_full()
    combos <- expand.grid(outcome=c("A","B"), excl=c(FALSE,TRUE), cov=c(FALSE,TRUE), stringsAsFactors=FALSE)
    ps  <- mapply(function(o,e,c) t11_p(dat,o,e,c), combos$outcome,combos$excl,combos$cov)
    cur <- t11_p(dat, input$t11_outcome, input$t11_excl, input$t11_cov)
    par(mar=c(4.5,4.5,3,1), cex.axis=1.1, cex.lab=1.2, cex.main=1.2)
    bp <- barplot(ps, col=ifelse(ps<0.05,orange,blue), border="white", ylim=c(0,1),
                  names.arg=seq_along(ps), xlab="Analysis path", ylab="p-value",
                  main="Every analysis of the same noisy data gives a different p")
    abline(h=0.05, col="black", lty=2, lwd=2)
    sel <- which(combos$outcome==input$t11_outcome & combos$excl==input$t11_excl & combos$cov==input$t11_cov)
    points(bp[sel], cur+0.04, pch=25, bg="black", col="black", cex=1.8)
    legend("topright", bty="n", cex=1.0, pch=25, pt.bg="black", legend="your current choice")
  })
  output$t11_raw <- render_base("t11_raw", session, function() {
    dat <- t11_full()
    y <- if (input$t11_outcome=="A") dat$yA else dat$yB; g <- dat$group; co <- dat$cov
    removed <- if (input$t11_excl) which.max(abs(y-mean(y))) else NA
    keep <- rep(TRUE,length(y)); if (!is.na(removed)) keep[removed] <- FALSE
    if (input$t11_cov) {
      fit <- lm(y[keep]~g[keep]+co[keep]); bcov <- coef(fit)[3]
      yplot <- y - bcov*(co-mean(co[keep]))
      ylab  <- paste0("Outcome ",input$t11_outcome," (covariate-adjusted)")
    } else { yplot <- y; ylab <- paste0("Outcome ",input$t11_outcome) }
    p <- t11_p(dat, input$t11_outcome, input$t11_excl, input$t11_cov); xg <- ifelse(g==0,1,2)
    par(mar=c(4.5,4.5,3,1), cex.axis=1.1, cex.lab=1.1, cex.main=1.2)
    plot(NULL, xlim=c(0.5,2.5), ylim=c(-3.5,3.5), xaxt="n", xlab="", ylab=ylab,
         main="Data for the path you have selected", bty="l")
    axis(1, at=c(1,2), labels=c("Group 1","Group 2"), cex.axis=1.2)
    points(jitter(xg[keep],amount=0.08), yplot[keep], pch=19, col=adjustcolor(blue,0.45), cex=1.1)
    if (!is.na(removed)) { points(xg[removed],yplot[removed],pch=1,col="red",cex=2,lwd=2)
      text(xg[removed],yplot[removed],"removed",pos=4,col="red",cex=0.9) }
    for (gg in c(1,2)) draw_ci(gg, mean_ci(yplot[xg==gg & keep]), teal)
    legend("topleft", bty="n", cex=1.0,
           legend=paste0("p = ",signif(p,2), if(p<0.05)" (significant)" else " (not significant)"))
  })
  output$t11_verdict <- renderUI({
    dat <- t11_full()
    combos <- expand.grid(outcome=c("A","B"), excl=c(FALSE,TRUE), cov=c(FALSE,TRUE), stringsAsFactors=FALSE)
    ps  <- mapply(function(o,e,c) t11_p(dat,o,e,c), combos$outcome,combos$excl,combos$cov)
    cur <- t11_p(dat, input$t11_outcome, input$t11_excl, input$t11_cov)
    HTML(paste0(
      "Your current path gives <b>p = ",signif(cur,2),
      if(cur<0.05)" - significant!" else " - not significant",
      "</b>. Across all 8 paths, <b>",sum(ps<0.05)," out of 8</b> are significant. ",
      "If you pick the path after seeing the results, significance reflects the searching, not the data.",
      "<br><br><i>These choices are shown only to explain why p-hacking is a problem. ",
      "Decide your analysis before seeing the data, and report every choice you made.</i>"
    ))
  })
  
  # ===== 12. MULTIPLE COMPARISONS ===========================================
  t12_p <- reactive({ set.seed(80 + input$t12_new); runif(input$t12_m) })
  output$t12_squares <- render_base("t12_squares", session, function() {
    p <- t12_p(); m <- length(p); g <- ceiling(sqrt(m))
    alpha <- as.numeric(input$t12_alpha)
    xs <- ((seq_len(m)-1) %% g)+1; ys <- g-((seq_len(m)-1) %/% g)
    par(mar=c(1,1,3,1))
    plot(NULL, xlim=c(0.5,g+0.5), ylim=c(0.5,g+0.5),
         xaxt="n", yaxt="n", xlab="", ylab="",
         main=paste0(m," tests on pure noise  (α = ", alpha, ")"),
         cex.main=1.4, bty="n", asp=1)
    symbols(xs, ys, squares=rep(0.9,m), inches=FALSE, add=TRUE,
            bg=ifelse(p<alpha, orange, "gray85"), fg="white")
  })
  output$t12_curve <- render_base("t12_curve", session, function() {
    m <- input$t12_m; alpha <- as.numeric(input$t12_alpha); nn <- 1:100
    fwer <- 1-(1-alpha)^nn; bonf <- 1-(1-alpha/nn)^nn
    par(mar=c(4.5,4.5,3,1), cex.axis=1.1, cex.lab=1.2, cex.main=1.2)
    plot(nn, fwer, type="l", lwd=3, col=orange, ylim=c(0,1.05),
         xlab="Number of tests", ylab="Chance of at least one false positive",
         main="Why correction matters", bty="l")
    lines(nn, bonf, lwd=3, col=teal)
    abline(h=alpha, col="gray60", lty=2)
    text(102, alpha, paste0("α = ", alpha), col="gray40", cex=0.9, adj=0, xpd=TRUE)
    points(m, 1-(1-alpha)^m,   pch=19, col=orange, cex=1.8)
    points(m, 1-(1-alpha/m)^m, pch=19, col=teal,   cex=1.8)
    abline(v=m, col="gray80", lty=3)
    text(2, 1.02, expression(P(at~least~one~FP)==1-(1-alpha)^n), col=orange, cex=1.0, adj=0)
    legend(x=50, y=0.75, bty="n", cex=1.0, lwd=3, col=c(orange,teal),
           legend=c("No correction","Bonferroni correction"))
  })
  output$t12_verdict <- renderUI({
    m <- input$t12_m; alpha <- as.numeric(input$t12_alpha)
    fwer  <- 1-(1-alpha)^m
    bonf  <- alpha/m
    fwer_c <- 1-(1-bonf)^m
    HTML(paste0(
      "With α = <b>", alpha, "</b> and <b>", m, "</b> independent tests on pure noise, ",
      "the chance of at least one false positive is about <b>", round(100*fwer, 1), "%</b>. ",
      "The Bonferroni correction sets each test's threshold to <b>",
      signif(bonf, 2), " (= ", alpha, " / ", m, ")</b>, ",
      "holding the family-wise false-positive rate at about <b>", round(100*fwer_c, 1), "%</b>."
    ))
  })
  
  # ===== 13. OVERFITTING ====================================================
  t13_data <- reactive({
    set.seed(1111 + input$t13_new); n <- input$t13_n; noise <- input$t13_noise
    x_tr <- runif(n,-3,3); y_tr <- sin(x_tr)+rnorm(n,0,noise)
    x_te <- runif(500,-3,3); y_te <- sin(x_te)+rnorm(500,0,noise)
    list(x_tr=x_tr, y_tr=y_tr, x_te=x_te, y_te=y_te)
  })
  t13_errors <- reactive({
    d <- t13_data(); maxd <- input$t13_maxd
    train_err <- numeric(maxd); test_err <- numeric(maxd)
    for (deg in 1:maxd) {
      Xtr <- poly(d$x_tr, deg, raw=TRUE); Xte <- poly(d$x_te, deg, raw=TRUE)
      fit <- lm(d$y_tr ~ Xtr)
      train_err[deg] <- mean((d$y_tr - predict(fit))^2)
      test_err[deg]  <- tryCatch(mean((d$y_te - cbind(1,Xte) %*% coef(fit))^2), error=function(e) NA)
    }
    list(train=train_err, test=test_err, maxd=maxd)
  })
  output$t13_fit <- render_base("t13_fit", session, function() {
    d <- t13_data(); maxd <- input$t13_maxd; xseq <- seq(-3,3,length.out=300)
    fit2 <- lm(d$y_tr ~ poly(d$x_tr,2,raw=TRUE))
    y2   <- as.numeric(cbind(1,poly(xseq,2,raw=TRUE)) %*% coef(fit2))
    fitH <- lm(d$y_tr ~ poly(d$x_tr,maxd,raw=TRUE))
    yH   <- tryCatch(as.numeric(cbind(1,poly(xseq,maxd,raw=TRUE)) %*% coef(fitH)), error=function(e) rep(NA,length(xseq)))
    all_y <- c(d$y_tr,y2,yH); ypad <- diff(range(all_y,na.rm=TRUE))*0.10
    ylim  <- c(min(all_y,na.rm=TRUE)-ypad, max(all_y,na.rm=TRUE)+ypad)
    par(mar=c(4.5,4.5,3,1), cex.axis=1.1, cex.lab=1.2, cex.main=1.2)
    plot(d$x_tr, d$y_tr, pch=19, col=adjustcolor(blue,0.60), cex=1.0,
         xlab="X", ylab="Y", ylim=ylim, main="Training data with fitted curves", bty="l")
    lines(xseq, y2, col=teal,   lwd=2.5)
    lines(xseq, yH, col=orange, lwd=2.5)
    legend("topleft", bty="n", cex=1.0, lwd=2.5, col=c(teal,orange), inset=c(0.02,0.03),
           legend=c("Simple (degree 2)","Complex (degree max)"))
  })
  output$t13_err <- render_base("t13_err", session, function() {
    e <- t13_errors()
    all_err <- c(e$train, e$test); ypad <- diff(range(all_err,na.rm=TRUE))*0.10
    ylim <- c(max(0, min(all_err,na.rm=TRUE)-ypad), max(all_err,na.rm=TRUE)+ypad)
    par(mar=c(4.5,4.5,3,1), cex.axis=1.1, cex.lab=1.2, cex.main=1.2)
    plot(1:e$maxd, e$train, type="b", pch=19, lwd=2.5, col=teal, ylim=ylim,
         xlab="Model complexity (polynomial degree)", ylab="Mean squared error",
         main="Training fit vs prediction error on new data", bty="l")
    lines(1:e$maxd, e$test, type="b", pch=19, lwd=2.5, col=orange)
    legend("topleft", bty="n", cex=1.0, lwd=2.5, pch=19, inset=c(0.02,0.03),
           col=c(teal,orange), legend=c("Training error (always drops)","Test error (rises again)"))
  })
  output$t13_verdict <- renderUI({
    e <- t13_errors(); best_tr <- which.min(e$train); best_te <- which.min(e$test[!is.na(e$test)])
    HTML(paste0("Training error keeps falling, reaching a minimum at degree <b>",best_tr,
                "</b>. But the error on new data is lowest at degree <b>",best_te,
                "</b> and rises again. A model that memorises noise fits the past perfectly but predicts the future poorly. ",
                "The gap between the teal and orange curves is the cost of overfitting."))
  })
  
  # ===== 14. MEASUREMENT ERROR / ATTENUATION BIAS ===========================
  t14_data <- reactive({
    set.seed(1313 + input$t14_new)
    n      <- input$t14_n
    beta   <- input$t14_true_b
    err_x  <- input$t14_err_x
    err_y  <- input$t14_err_y
    bio    <- input$t14_bio                       # biological variation in Y (real, repeatable)
    # True underlying variables
    x_true <- rnorm(n, 0, 1)
    y_true <- beta * x_true + rnorm(n, 0, bio)
    # Add measurement error (changes every time you measure)
    x_obs  <- x_true + rnorm(n, 0, err_x)
    y_obs  <- y_true + rnorm(n, 0, err_y)
    list(x_true=x_true, y_true=y_true, x_obs=x_obs, y_obs=y_obs,
         beta=beta, err_x=err_x, err_y=err_y, bio=bio, n=n)
  })
  
  output$t14_scatter <- render_base("t14_scatter", session, function() {
    d <- t14_data()
    # OLS on observed data
    fit_ols <- lm(d$y_obs ~ d$x_obs)
    b_ols   <- round(coef(fit_ols)[2], 3)
    # RMA slope = OLS slope / cor(x_obs, y_obs)  [when both have error]
    r_obs   <- cor(d$x_obs, d$y_obs)
    sd_x    <- sd(d$x_obs); sd_y <- sd(d$y_obs)
    b_rma   <- round(sign(r_obs) * sd_y / sd_x, 3)
    
    xseq <- seq(min(d$x_obs), max(d$x_obs), length.out = 200)
    
    par(mar=c(4.5,4.5,3,1), cex.axis=1.1, cex.lab=1.2, cex.main=1.2)
    plot(d$x_obs, d$y_obs, pch=19, col=adjustcolor(blue,0.45), cex=0.9,
         xlab="X (measured with error)", ylab="Y (measured with error)",
         main="Attenuation: measurement error shrinks the slope", bty="l")
    
    # True slope line through origin of means
    mx <- mean(d$x_obs); my <- mean(d$y_obs)
    abline(my - d$beta * mx, d$beta, col="gray50", lwd=2, lty=3)
    
    # OLS line
    abline(fit_ols, col=orange, lwd=2.5)
    
    # RMA line (optional)
    if (input$t14_rma) {
      b0_rma <- my - b_rma * mx
      abline(b0_rma, b_rma, col=teal, lwd=2.5, lty=2)
    }
    
    legend_labs <- c(paste0("True slope (\u03b2 = ", d$beta, ")"),
                     paste0("OLS slope (b = ", b_ols, ")"))
    legend_cols <- c("gray50", orange)
    legend_lty  <- c(3, 1); legend_lwd <- c(2, 2.5)
    
    if (input$t14_rma) {
      legend_labs <- c(legend_labs, paste0("RMA slope (b = ", b_rma, ")"))
      legend_cols <- c(legend_cols, teal)
      legend_lty  <- c(legend_lty, 2)
      legend_lwd  <- c(legend_lwd, 2.5)
    }
    legend("topleft", bty="n", cex=0.95, lty=legend_lty, lwd=legend_lwd,
           col=legend_cols, legend=legend_labs)
  })
  
  output$t14_slopes <- render_base("t14_slopes", session, function() {
    d <- t14_data()
    # Simulate many resamples to show distribution of OLS slope vs true
    set.seed(1313 + input$t14_new)
    nsim <- 400; b_vec <- numeric(nsim)
    for (i in seq_len(nsim)) {
      xt <- rnorm(d$n, 0, 1)
      yt <- d$beta * xt + rnorm(d$n, 0, d$bio)
      xo <- xt + rnorm(d$n, 0, d$err_x)
      yo <- yt + rnorm(d$n, 0, d$err_y)
      b_vec[i] <- coef(lm(yo ~ xo))[2]
    }
    b_rma_theory <- d$beta / (1 + (d$err_x^2) / (1 + d$err_y^2 / d$beta^2 + 0.001))
    
    # Bin first so we know the tallest bar, then leave headroom for the legend
    h        <- hist(b_vec, breaks = 30, plot = FALSE)
    xlim     <- range(c(h$breaks, d$beta))
    xlim     <- xlim + c(-1, 1) * diff(xlim) * 0.05   # small side padding
    ylim     <- c(0, max(h$counts) * 1.40)             # 40% headroom keeps legend clear of bars
    line_top <- max(h$counts) * 1.08                   # vertical lines stop below the legend
    
    par(mar=c(4.5,4.5,3,1), cex.axis=1.1, cex.lab=1.2, cex.main=1.2)
    plot(h, col=adjustcolor(orange,0.65), border="white",
         xlim=xlim, ylim=ylim,
         xlab="Estimated OLS slope", ylab="Frequency",
         main="Distribution of OLS slope estimates\nacross repeated studies",
         cex.main=1.1, las=1, bty="l")
    segments(d$beta,      0, d$beta,      line_top, col=blue,   lwd=2.5, lty=2)
    segments(mean(b_vec), 0, mean(b_vec), line_top, col=orange, lwd=2.5)
    legend("topright", bty="n", cex=0.95, lty=c(2,1), lwd=2.5, col=c(blue,orange),
           legend=c(paste0("True \u03b2 = ",d$beta),
                    paste0("Mean OLS b = ",round(mean(b_vec),3))))
  })
  
  output$t14_verdict <- renderUI({
    d <- t14_data()
    fit_ols <- lm(d$y_obs ~ d$x_obs)
    b_ols   <- round(coef(fit_ols)[2], 3)
    r_obs   <- cor(d$x_obs, d$y_obs)
    b_rma   <- round(sign(r_obs) * sd(d$y_obs) / sd(d$x_obs), 3)
    pct_att <- round(100 * (d$beta - b_ols) / d$beta)
    
    HTML(paste0(
      "The true slope is <b>\u03b2 = ", d$beta, "</b>. With measurement error of <b>",
      d$err_x, "</b> in X and <b>", d$err_y, "</b> in Y, the OLS slope estimate is <b>b = ",
      b_ols, "</b> - an underestimate of approximately <b>", pct_att, "%</b>. ",
      "This is attenuation bias: noise in the predictor dilutes the apparent relationship ",
      "because some of the variation in X that we are trying to use for prediction is just ",
      "random error, not true signal. ",
      if (input$t14_rma) paste0(
        "<br><br>The RMA (Model II) slope is <b>b = ", b_rma, "</b>, which corrects for error in ",
        "both variables and sits closer to the true slope. RMA is appropriate when neither ",
        "variable is controlled by the experimenter - common in comparative biology, allometry, ",
        "and physiological scaling studies. "
      ) else
        "<br><br>Tick the RMA box to see how Model II regression corrects for error in both variables. ",
      "The right plot shows that across many hypothetical studies, the OLS slope ",
      "systematically underestimates the truth - this is a bias, not just random noise."
    ))
  })
  
  # ===== 15. MISSING CONTROL GROUP ==========================================
  t15_data <- reactive({
    set.seed(101 + input$t15_new); n <- input$t15_n
    ctrl_pre  <- rnorm(n,10,2); ctrl_post <- ctrl_pre + input$t15_drift + rnorm(n,0,2)
    trt_pre   <- rnorm(n,10,2); trt_post  <- trt_pre  + input$t15_drift + input$t15_eff + rnorm(n,0,2)
    list(ctrl_pre=ctrl_pre, ctrl_post=ctrl_post, trt_pre=trt_pre, trt_post=trt_post)
  })
  # Wrong way: paired t-test, treated before vs after only.
  # Right way: t-test comparing treated change with control change.
  t15_tests <- reactive({
    d <- t15_data()
    chg_t <- d$trt_post - d$trt_pre; chg_c <- d$ctrl_post - d$ctrl_pre
    list(p_wrong = t.test(d$trt_post, d$trt_pre, paired = TRUE)$p.value,
         p_right = t.test(chg_t, chg_c)$p.value)
  })
  t15_fmt <- function(p) {
    paste0(if (p < 0.001) "p < 0.001" else paste0("p = ", format(round(p, 3), nsmall = 3)),
           if (p < 0.05) " (sig)" else " (n.s.)")
  }
  output$t15_plot <- render_base("t15_plot", session, function() {
    d <- t15_data(); s <- t15_tests()
    pts <- list(d$ctrl_pre,d$ctrl_post,d$trt_pre,d$trt_post)
    xs <- c(1,2,4,5); cols <- c(grey,grey,teal,teal)
    yr <- range(unlist(pts)); yl <- c(yr[1] - 1, yr[2] + 0.42 * diff(yr))   # headroom for test labels
    par(mar=c(4.5,4.5,3,1), cex.axis=1.1, cex.lab=1.2, cex.main=1.2)
    plot(NULL, xlim=c(0.5,5.5), ylim=yl, xaxt="n", xlab="", ylab="Measurement",
         main="Before vs after, with and without a control group", bty="l")
    axis(1, at=xs, labels=c("Control\nbefore","Control\nafter","Treated\nbefore","Treated\nafter"),
         padj=0.6, cex.axis=1.0)
    for (i in 1:4) {
      points(jitter(rep(xs[i],length(pts[[i]])),amount=0.08), pts[[i]], col="gray80", pch=19, cex=0.8)
      draw_ci(xs[i], mean_ci(pts[[i]]), cols[i])
    }
    segments(1,mean(d$ctrl_pre),2,mean(d$ctrl_post), col=grey, lwd=2)
    segments(4,mean(d$trt_pre), 5,mean(d$trt_post),  col=teal, lwd=2)
    
    # Wrong way: bracket over the treated pair only
    h  <- diff(par("usr")[3:4]); tk <- h * 0.02
    y1 <- yr[2] + 0.08 * diff(yr)
    lines(c(4,4,5,5), c(y1-tk, y1, y1, y1-tk), col=orange, lwd=1.5)
    text(4.5, y1, paste0("Wrong way: ", t15_fmt(s$p_wrong)),
         pos=3, col=orange, cex=0.9, font=2)
    
    # Right way: bracket comparing the two groups' changes
    y2 <- yr[2] + 0.26 * diff(yr)
    lines(c(1.5,1.5,4.5,4.5), c(y2-tk, y2, y2, y2-tk), col="gray30", lwd=1.5)
    text(3, y2, paste0("Right way (change vs change): ", t15_fmt(s$p_right)),
         pos=3, col="gray30", cex=0.9, font=2)
    mtext("\u03b1 = 0.05", side=1, line=3.8, adj=1, cex=0.85, col="gray50")
  })
  output$t15_verdict <- renderUI({
    d <- t15_data(); s <- t15_tests()
    apparent <- mean(d$trt_post)-mean(d$trt_pre); control <- mean(d$ctrl_post)-mean(d$ctrl_pre)
    sig <- function(p) if (p < 0.05) "<b>significant</b>" else "<b>not significant</b>"
    HTML(paste0("Looking at the treated group alone, the score rose by <b>",round(apparent,2),
                "</b> units. But the control group rose by <b>",round(control,2),
                "</b> units with no treatment at all. The estimated treatment effect ",
                "(treated rise minus control rise) is about <b>",
                round(apparent-control,2),"</b> units.<br><br>",
                "<b>Wrong way:</b> testing the treated group's before vs after scores on their own ",
                "gives ", t15_fmt(s$p_wrong), ", which is ", sig(s$p_wrong), " at \u03b1 = 0.05. ",
                "<b>Right way:</b> comparing the treated group's change with the control group's ",
                "change gives ", t15_fmt(s$p_right), ", which is ", sig(s$p_right), ". ",
                "Without a control group you would have credited the whole rise to the treatment."))
  })
  
  # ===== 16. COMPARING SIGNIFICANCE =========================================
  t16_data <- reactive({
    set.seed(202 + input$t16_new); n <- input$t16_n
    list(C=rnorm(n,input$t16_eff,1), D=rnorm(n,input$t16_eff,input$t16_var))
  })
  t16_rates <- reactive({
    set.seed(202 + input$t16_new); n <- input$t16_n; eff <- input$t16_eff; v <- input$t16_var
    alpha <- as.numeric(input$t16_alpha)
    tc1 <- qt(1 - alpha/2, n-1); wrong <- 0L; right <- 0L
    for (i in seq_len(1000)) {
      C <- rnorm(n,eff,1); D <- rnorm(n,eff,v)
      sigC <- abs(mean(C)/(sd(C)/sqrt(n)))>tc1; sigD <- abs(mean(D)/(sd(D)/sqrt(n)))>tc1
      vC<-var(C); vD<-var(D); se<-sqrt(vC/n+vD/n); tCD<-(mean(C)-mean(D))/se
      df <- (vC/n+vD/n)^2/((vC/n)^2/(n-1)+(vD/n)^2/(n-1))
      if (xor(sigC,sigD)) wrong <- wrong+1L
      if (abs(tCD)>qt(1 - alpha/2, df)) right <- right+1L
    }
    c(wrong=wrong/1000, right=right/1000)
  })
  output$t16_plot <- render_base("t16_plot", session, function() {
    d <- t16_data(); sC <- mean_ci(d$C); sD <- mean_ci(d$D)
    pC <- t.test(d$C, mu=0)$p.value
    pD <- t.test(d$D, mu=0)$p.value
    
    yl <- c(-2, 3)
    
    # Taller top margin + two-line title so it fits on a half-width iPad column
    par(mar=c(4.5, 4.5, 3, 1), cex.axis=1.1, cex.lab=1.2, cex.main=1.2)
    plot(NULL, xlim=c(0.5, 2.5), ylim=yl, xaxt="n", xlab="",
         ylab="Effect (difference from zero)",
         main="Each group vs. zero, then vs. each other", bty="l")
    axis(1, at=c(1,2), labels=c("Group A","Group B"), cex.axis=1.2)
    abline(h=0, col="gray70", lty=2)
    points(jitter(rep(1,length(d$C)),amount=0.08), d$C, col="gray80", pch=19, cex=0.5)
    points(jitter(rep(2,length(d$D)),amount=0.08), d$D, col="gray80", pch=19, cex=0.5)
    draw_ci(1, sC, teal); draw_ci(2, sD, orange)
    
    # ── Correct way bracket (top of plot, spanning C to D) ──────────────────
    usr   <- par("usr")
    bk_y  <- usr[4] * 0.92
    bk_dy <- diff(usr[3:4]) * 0.03
    lines(c(1, 1, 2, 2), c(bk_y-bk_dy, bk_y, bk_y, bk_y-bk_dy),
          col="gray40", lwd=1.5)
    text(1.5, bk_y + diff(usr[3:4])*0.02,
         "Direct Comparison - Correct Way", col="gray40", cex=1, font=3)
    
    # ── Wrong way: vertical brackets from mean down to y=0 ──────────────────
    tick_w <- 0.08
    bk_bot <- 0
    draw_vseg <- function(xpos, top, col, side) {
      segments(xpos, bk_bot, xpos, top, col=col, lwd=1.8)
      segments(xpos, top, xpos + side*tick_w, top, col=col, lwd=1.8)
      segments(xpos, bk_bot, xpos + side*tick_w, bk_bot, col=col, lwd=1.8)
    }
    draw_vseg(1 + 0.15, sC$m, teal,   -1)
    draw_vseg(2 - 0.15, sD$m, orange, +1)
    
    mid_C <- sC$m / 2
    mid_D <- sD$m / 2
    text(1 + 0.20, mid_C, paste0("p=", format(round(pC,3), nsmall=3)),
         col=teal,   cex=0.95, font=2, adj=0)
    text(2 - 0.20, mid_D, paste0("p=", format(round(pD,3), nsmall=3)),
         col=orange, cex=0.95, font=2, adj=1)
    
    # ── Horizontal bracket connecting C and D at y=0 (wrong way) ────────────
    brk_y  <- bk_bot - diff(usr[3:4]) * 0.06
    brk_dy <- diff(usr[3:4]) * 0.025
    lines(c(1+0.10, 1+0.10, 2-0.10, 2-0.10),
          c(brk_y+brk_dy, brk_y, brk_y, brk_y+brk_dy),
          col="gray30", lwd=1.5)
    text(1.5, brk_y - diff(usr[3:4])*0.04,
         "Indirect Comparison \u2013 Wrong Way",
         col="gray30", cex=0.9, font=3, adj=0.5)
  })
  output$t16_sim <- render_base("t16_sim", session, function() {
    r <- t16_rates()
    pct <- ifelse(100*r < 10, sprintf("%.1f", 100*r), sprintf("%.0f", 100*r))
    alpha <- as.numeric(input$t16_alpha)
    par(mar=c(4.5,4.5,3,1), cex.axis=1.1, cex.lab=1.2, cex.main=1.2)
    bp <- barplot(c(r["wrong"],r["right"])*100, col=c(orange,teal), border="white", ylim=c(0,100),
                  names.arg=c("Wrong way","Correct way"),
                  ylab="% of 1000 studies finding a difference",
                  main="Same mean: every difference is a false alarm")
    abline(h=100*alpha, col="black", lty=2, lwd=2)
    legend("topright", bty="n", cex=1.0, lty=2, lwd=2, col="black",
           legend=paste0("\u03b1 = ", alpha, " (expected false-alarm rate)"))
    text(bp, c(r["wrong"],r["right"])*100+2, adj=c(0.5, 0), cex=1.4, font=2,
         labels=paste0(pct, "%\n(", round(1000*r), " of 1000)"))
  })
  output$t16_verdict <- renderUI({
    d <- t16_data(); r <- t16_rates()
    alpha <- as.numeric(input$t16_alpha)
    pC  <- t.test(d$C, mu=0)$p.value
    pD  <- t.test(d$D, mu=0)$p.value
    pCD <- t.test(d$C, d$D)$p.value
    sig <- function(p) if (p < alpha) "significant" else "not significant"
    
    # Wrong-way logic: indirect comparison concludes "are different" only when
    # exactly one group is significant (one crosses threshold, one does not)
    sig_C <- pC < alpha
    sig_D <- pD < alpha
    indirect_conclusion <- if (xor(sig_C, sig_D)) "<b>are</b>" else "<b>are not</b>"
    
    HTML(paste0(
      "Using \u03b1 = <b>", alpha, "</b>:<br>",
      "Group A vs zero: <b>p = ", signif(pC,2), "</b> (<b>", sig(pC), "</b>)<br>",
      "Group B vs zero: <b>p = ", signif(pD,2), "</b> (<b>", sig(pD), "</b>)<br>",
      "Group A vs Group B (direct comparison): <b>p = ", signif(pCD,2), "</b> (<b>", sig(pCD), "</b>)<br><br>",
      "The indirect comparison would conclude that Group A and Group B ",
      indirect_conclusion, " significantly different from each other.<br><br>",
      "Both groups have the same true mean, so any 'difference' is a false alarm. ",
      "The wrong method declares a difference about <b>", round(100*r["wrong"]),
      "%</b> of the time. The correct method does so about <b>", sprintf("%.1f", 100*r["right"]),
      "%</b> of the time, close to the ", round(100*alpha, 1),
      "% you agreed to risk when you chose \u03b1. ",
      "A difference in significance is not a significant difference."
    ))
  })
  
  # ===== 17. NON-SIGNIFICANT RESULTS ========================================
  t17_data <- reactive({
    eff <- input$t17_eff; ns <- c(8,16,32,64,128)
    set.seed(909 + input$t17_new)
    pool <- rnorm(max(ns),eff,1)
    list(ns=ns, ests=lapply(ns, function(n) mean_ci(pool[1:n])), eff=eff)
  })
  output$t17_plot <- render_base("t17_plot", session, function() {
    d <- t17_data()
    max_hw  <- qt(0.975, min(d$ns) - 1) / sqrt(min(d$ns))  # widest possible CI half-width (smallest n)
    xlim    <- c(min(0, input$t17_eff) - max_hw - 0.6,
                 max(0, input$t17_eff) + max_hw + 0.8)
    par(mar=c(4.5,4.5,3,1), cex.axis=1.1, cex.lab=1.2, cex.main=1.2)
    plot(NULL, xlim=xlim, ylim=c(0.5,length(d$ns)+0.5),
         yaxt="n", xlab="Estimated effect (95% CI)", ylab="",
         main="Each study: estimate and its interval", bty="l")
    axis(2, at=seq_along(d$ns), labels=paste0("n=",d$ns), las=1, cex.axis=1.1)
    abline(v=0, col="gray60", lty=2); abline(v=d$eff, col=teal, lty=3, lwd=2)
    for (i in seq_along(d$ns)) {
      s <- d$ests[[i]]; col <- if(s$lo<=0 & s$hi>=0) orange else blue
      arrows(s$lo,i,s$hi,i,angle=90,code=3,length=0.06,col=col,lwd=2)
      points(s$m,i,pch=19,col=col,cex=1.6)
    }
    legend("bottomright", bty="n", cex=1.0, lwd=2, col=c(blue,orange),
           legend=c("CI excludes 0 (sig, \u03b1 = 0.05)","CI includes 0 (n.s.)"))
  })
  output$t17_width <- render_base("t17_width", session, function() {
    d <- t17_data(); obs_hw <- sapply(d$ests,function(s)(s$hi-s$lo)/2)
    # Colour each study's dot to match the left plot: orange = CI includes 0
    dot_col <- sapply(d$ests, function(s) if (s$lo <= 0 & s$hi >= 0) orange else blue)
    nn <- seq(min(d$ns),max(d$ns)); theo <- qt(0.975,nn-1)/sqrt(nn)
    ytop <- max(obs_hw, theo, d$eff) * 1.35          # headroom keeps legend clear of the effect line
    par(mar=c(4.5,4.5,3,1), cex.axis=1.1, cex.lab=1.2, cex.main=1.2)
    plot(nn,theo,type="l",lwd=3,col=teal, ylim=c(0,ytop),
         xlab="Sample size (n)", ylab="95% CI half-width (the \u00b1 part)",
         main="The interval shrinks as n grows", bty="l")
    if (d$eff > 0) abline(h=d$eff, col="gray40", lty=2, lwd=2)
    points(d$ns,obs_hw,pch=19,col=dot_col,cex=1.6)
    leg_txt <- c("Expected half-width", "Study: CI excludes 0 (sig)", "Study: CI includes 0 (n.s.)")
    leg_lty <- c(1, NA, NA); leg_lwd <- c(3, NA, NA); leg_pch <- c(NA, 19, 19)
    leg_col <- c(teal, blue, orange)
    if (d$eff > 0) {
      leg_txt <- c(leg_txt, paste0("True effect (", d$eff, ")"))
      leg_lty <- c(leg_lty, 2); leg_lwd <- c(leg_lwd, 2); leg_pch <- c(leg_pch, NA)
      leg_col <- c(leg_col, "gray40")
    }
    legend("topright", bty="n", cex=0.95, lty=leg_lty, lwd=leg_lwd, pch=leg_pch,
           col=leg_col, legend=leg_txt)
  })
  output$t17_verdict <- renderUI({
    eff <- input$t17_eff
    theory_note <- paste0(
      "<b>Reading the right-hand plot:</b> the <b>half-width</b> is how far a 95% confidence ",
      "interval reaches either side of its estimate - the '\u00b1' part. The teal curve is the ",
      "expected half-width at each sample size: t<sub>0.05(2), n\u22121</sub> \u00d7 s / \u221an, ",
      "where t<sub>0.05(2), n\u22121</sub> is the two-tailed critical t value at \u03b1 = 0.05 ",
      "and s = 1 is the standard deviation used in this simulation. The dots are this run's five ",
      "studies, coloured as on the left; they scatter around the curve because each sample's ",
      "standard deviation varies a little.",
      if (eff > 0) paste0(
        " The dashed line marks the true effect (", eff, "). A study is significant only when ",
        "its estimate is farther from zero than its half-width, so studies whose dots sit ",
        "above the line usually cannot tell the effect apart from zero.") else "")
    if (eff==0) HTML(paste0("Here the true effect really is <b>zero</b>. Even so, small studies cannot prove that - their intervals are wide. A non-significant result with a small sample is uninformative, not proof of no effect.<br><br>", theory_note))
    else HTML(paste0("The true effect is <b>",eff,"</b>. Yet small studies give wide intervals that may include zero and read as non-significant. The effect did not disappear - the study was too small to detect it.<br><br>", theory_note))
  })
  
  # ===== 18. P-VALUE != EFFECT SIZE =========================================
  t18_data <- reactive({
    set.seed(3141 + input$t18_new)
    n     <- input$t18_n
    reps  <- input$t18_reps
    delta <- input$t18_meandiff
    pvals <- numeric(reps)
    dvals <- numeric(reps)
    for (i in seq_len(reps)) {
      x  <- rnorm(n, 0, 1)
      y  <- rnorm(n, delta, 1)
      pvals[i] <- t.test(x, y)$p.value
      sp       <- sqrt(((n - 1) * var(x) + (n - 1) * var(y)) / (2 * n - 2))
      dvals[i] <- (mean(y) - mean(x)) / sp
    }
    list(p = pvals, d = dvals)
  })
  output$t18_curve <- render_base("t18_curve", session, function() {
    d  <- t18_data()
    n  <- input$t18_n
    xr <- max(1, max(abs(d$d), na.rm = TRUE) * 1.1)
    dgrid <- seq(-xr, xr, length.out = 300)
    tgrid <- dgrid * sqrt(n / 2)
    pgrid <- 2 * pt(-abs(tgrid), df = 2 * n - 2)
    par(mar=c(4.5,4.5,3,1), cex.axis=1.1, cex.lab=1.2, cex.main=1.2)
    plot(dgrid, pgrid, type="l", lwd=3, col=teal, xlim=c(-xr,xr), ylim=c(0,1),
         xlab="Observed effect size (Cohen's d)", ylab="p-value",
         main=paste0("This run's draws (n = ", n, " per group)"), bty="l")
    abline(h=0.05, col=orange, lty=2, lwd=2)
    points(d$d, d$p, pch=19, cex=0.9,
           col=adjustcolor(ifelse(d$p < 0.05, orange, blue), 0.75))
    legend("topright", bty="n", cex=0.95, lwd=c(3,NA,NA), lty=c(1,NA,NA), pch=c(NA,19,19),
           col=c(teal, orange, blue),
           legend=c("theoretical curve (this n)", "significant (p<.05)", "not significant"))
  })
  output$t18_hist <- render_base("t18_hist", session, function() {
    d <- t18_data()
    par(mar=c(4.5,4.5,3,1), cex.axis=1.1, cex.lab=1.2, cex.main=1.2)
    hist(d$p, breaks=seq(0,1,0.05), col=teal, border="white",
         xlab="p-value", ylab="Number of replications",
         main="Same draws, p-value only", bty="l")
    abline(v=0.05, col=orange, lty=2, lwd=2)
    legend("topright", bty="n", cex=1.0, lwd=2, lty=2, col=orange, legend="\u03b1 = 0.05")
  })
  output$t18_verdict <- renderUI({
    d       <- t18_data()
    n       <- input$t18_n
    pct_sig <- round(100 * mean(d$p < 0.05))
    delta   <- input$t18_meandiff
    if (delta == 0) {
      HTML(paste0(
        "The true mean difference here is <b>zero</b> - there is no real effect. Even so, ",
        "<b>", pct_sig, "%</b> of your ", input$t18_reps, " replications came out ",
        "'significant' at \u03b1 = 0.05, purely by chance. On the left, your dots trace out ",
        "the curve for n = ", n, " per group exactly - once you know the observed d and the ",
        "sample size, p is fixed, with no extra randomness at that step. On the right, notice ",
        "the flat histogram: under a true null, p-values are spread roughly <b>uniformly</b> ",
        "from 0 to 1 - a p of 0.01 is exactly as likely as a p of 0.51. A small p-value here ",
        "does not mean a big effect; there is no effect at all."
      ))
    } else {
      HTML(paste0(
        "The true mean difference is <b>", delta, "</b>. Of these replications, <b>", pct_sig,
        "%</b> of replications were significant at \u03b1 = 0.05. Every dot on the left sits ",
        "exactly on the curve for n = ", n, " per group - that curve is the complete, fixed ",
        "conversion from observed effect size to p-value at this sample size. Change the ",
        "sample-size slider and watch the curve itself shift: the same p = 0.05 threshold ",
        "lines up with a much bigger d for a small study than for a large one. That's why a ",
        "p-value alone, without knowing the sample size, tells you nothing about how big the ",
        "effect actually was."
      ))
    }
  })
  
  # ===== 19. SPURIOUS CORRELATIONS ==========================================
  output$t19_slider <- renderUI({
    if (input$t19_type=="outlier")
      sliderInput("t19_d","Distance of the outlier:", value=4,min=0,max=8,step=0.5)
    else
      sliderInput("t19_s","Separation of the two subgroups:", value=3,min=0,max=6,step=0.5)
  })
  t19_base <- reactive({ set.seed(40+input$t19_new); list(X=rnorm(20,0,1),Y=rnorm(20,0,1)) })
  t19_data <- reactive({
    b <- t19_base()
    if (input$t19_type=="outlier") {
      req(input$t19_d)
      list(X=c(b$X,input$t19_d), Y=c(b$Y,input$t19_d), grp=c(rep(1,20),2))
    } else {
      req(input$t19_s); shift <- c(rep(0,10),rep(input$t19_s,10))
      list(X=b$X+shift, Y=b$Y+shift, grp=c(rep(1,10),rep(2,10)))
    }
  })
  output$t19_plot <- render_base("t19_plot", session, function() {
    d <- t19_data(); r <- cor(d$X,d$Y); ci <- boot_r_ci(d$X,d$Y)
    par(mar=c(4.5,4.5,3,1), cex.axis=1.1, cex.lab=1.2, cex.main=1.2)
    plot(d$X,d$Y,pch=19,col=ifelse(d$grp==2,orange,blue),cex=1.3,
         xlab="X",ylab="Y", main="Pearson correlation can be created by structure in the data",bty="l")
    abline(lm(d$Y~d$X),col="black",lty=2,lwd=2)
    legend("topleft",bty="n",cex=1.2,
           legend=paste0("r = ",round(r,2),"   95% CI [",round(ci[1],2),", ",round(ci[2],2),"]"))
  })
  output$t19_verdict <- renderUI({
    d <- t19_data(); r <- cor(d$X,d$Y)
    if (input$t19_type=="outlier")
      HTML(paste0("X and Y are unrelated, plus one extra point. As it moves away, r climbs to <b>",round(r,2),"</b> even though nothing changed. Always plot the data."))
    else
      HTML(paste0("Two unrelated clusters pooled together. As they pull apart, r rises to <b>",round(r,2),"</b>, purely from the gap between groups."))
  })
  
  # ===== 20. ECOLOGICAL FALLACY =============================================
  t20_data <- reactive({
    set.seed(1616 + input$t20_new)
    ng <- input$t20_groups; ni <- input$t20_n; rw <- input$t20_within; bs <- input$t20_between
    gm_x <- seq(0, bs*(ng-1), length.out=ng); gm_y <- rev(gm_x)
    all_x <- all_y <- grp <- numeric(ng*ni)
    for (g in seq_len(ng)) {
      idx <- (g-1)*ni+seq_len(ni); x_i <- rnorm(ni,gm_x[g],1)
      y_i <- rw*x_i + sqrt(1-rw^2)*rnorm(ni) + (gm_y[g]-rw*gm_x[g])
      all_x[idx]<-x_i; all_y[idx]<-y_i; grp[idx]<-g
    }
    gx <- tapply(all_x,grp,mean); gy <- tapply(all_y,grp,mean)
    list(x=all_x,y=all_y,grp=grp,gx=as.numeric(gx),gy=as.numeric(gy),
         r_ind=cor(all_x,all_y), r_grp=if(ng>1) cor(as.numeric(gx),as.numeric(gy)) else NA)
  })
  grp_cols <- function(ng) sapply(seq(0.1,0.9,length.out=ng), function(h) hsv(h,0.65,0.75))
  output$t20_grouped <- render_base("t20_grouped", session, function() {
    d <- t20_data(); ng <- input$t20_groups; cols <- grp_cols(ng)
    par(mar=c(4.5,4.5,3,1), cex.axis=1.1, cex.lab=1.2, cex.main=1.2)
    plot(d$gx,d$gy,pch=19,col=cols,cex=3.5,
         xlab="Group mean X",ylab="Group mean Y",main="Group-level data",bty="l",
         xlim=range(d$x)+c(-0.5,0.5), ylim=range(d$y)+c(-0.5,0.5))
    if (ng>1) abline(lm(d$gy~d$gx),col="black",lwd=2.5,lty=2)
    legend("topright",bty="n",cex=1.1,
           legend=paste0("r (groups) = ",if(!is.na(d$r_grp)) round(d$r_grp,2) else "N/A"))
  })
  output$t20_individual <- render_base("t20_individual", session, function() {
    d <- t20_data(); ng <- input$t20_groups; cols <- grp_cols(ng)
    par(mar=c(4.5,4.5,3,1), cex.axis=1.1, cex.lab=1.2, cex.main=1.2)
    plot(d$x,d$y,pch=19,col=adjustcolor(cols[d$grp],0.60),cex=0.8,
         xlab="Individual X",ylab="Individual Y",main="Individual-level data",bty="l")
    abline(lm(d$y~d$x),col="black",lwd=2.5,lty=2)
    for (g in seq_len(ng)) {
      xi<-d$x[d$grp==g]; yi<-d$y[d$grp==g]
      if(length(xi)>2) abline(lm(yi~xi),col=adjustcolor(cols[g],0.80),lwd=1.5)
    }
    legend("topright",bty="n",cex=1.1,legend=paste0("r (all individuals, ignoring groups) = ",round(d$r_ind,2)))
  })
  output$t20_verdict <- renderUI({
    d    <- t20_data()
    rw   <- input$t20_within   # true within-group (individual) correlation from slider
    r_g  <- if (!is.na(d$r_grp)) round(d$r_grp, 2) else "N/A"
    r_i  <- round(d$r_ind, 2)  # pooled across all individuals ignoring group structure
    
    # Direction flip: group-level r vs pooled individual r
    flip <- !is.na(d$r_grp) && sign(d$r_grp) != sign(d$r_ind) &&
      abs(d$r_grp) > 0.1 && abs(d$r_ind) > 0.1
    
    # Does the pooled individual r misrepresent the true within-group relationship?
    # True individual relationship is set by the slider (rw)
    # Pooled r is d$r_ind; if they differ in sign, the fallacy is clearly visible
    wrong_sign  <- sign(r_i) != sign(rw) && abs(rw) > 0.05
    wrong_dirn  <- if (rw > 0.05)  "positive" else if (rw < -0.05) "negative" else "near-zero"
    pooled_dirn <- if (r_i > 0)    "positive" else if (r_i < 0)    "negative" else "near-zero"
    
    # Build the misleading-conclusion sentence
    mislead_txt <- if (wrong_sign) {
      paste0(
        "The pooled individual r = <b>", r_i, "</b> is <b>", pooled_dirn, "</b>, ",
        "yet the true within-group correlation set by the slider is <b>", wrong_dirn,
        " (", rw, ")</b>. ",
        "An analyst using the pooled data without accounting for group structure would draw ",
        "<b>the wrong conclusion</b> about the direction of the individual-level relationship."
      )
    } else if (abs(r_i - rw) > 0.2) {
      paste0(
        "The pooled individual r = <b>", r_i, "</b> differs notably from the true ",
        "within-group correlation of <b>", rw, "</b>. ",
        "Ignoring group structure distorts the apparent strength of the individual relationship."
      )
    } else {
      paste0(
        "Here the pooled individual r = <b>", r_i,
        "</b> happens to be close to the true within-group correlation (<b>", rw, "</b>), ",
        "but this agreement is coincidental; group structure can distort it severely ",
        "when between-group separation is large."
      )
    }
    
    HTML(paste0(
      "At the group level, r = <b>", r_g, "</b>. ",
      "Pooled across all individuals (ignoring groups), r = <b>", r_i, "</b>. ",
      "The true within-group (individual-level) correlation is <b>", rw, "</b>. <br><br>",
      if (flip) "<b>The direction of the relationship has reversed between levels</b>. This is Simpson's paradox. "
      else "The relationship differs between levels of analysis. ",
      mislead_txt,
      "<br><br>Drawing conclusions about individuals from group-level data is the ecological fallacy."
    ))
  })
  
  # ===== 21. CORRELATION VS CAUSATION =======================================
  t21_data <- reactive({
    set.seed(1010); n<-80; s<-input$t21_str; Z<-rnorm(n)
    Xz<-s*Z+sqrt(1-s^2)*rnorm(n); Yz<-s*Z+sqrt(1-s^2)*rnorm(n)
    list(X=round(pmax(0,5+2.2*Xz),1), Y=round(pmax(0,8+3*Yz),1), Z=Z)
  })
  output$t21_plot <- render_base("t21_plot", session, function() {
    d <- t21_data()
    if (input$t21_ctrl) {
      rx<-resid(lm(d$X~d$Z)); ry<-resid(lm(d$Y~d$Z)); r<-cor(rx,ry)
      par(mar=c(4.5,4.5,3,1), cex.axis=1.1, cex.lab=1.15, cex.main=1.2)
      plot(rx,ry,pch=19,col=blue,cex=1.2,
           xlab="Chocolate consumption (after removing wealth)",
           ylab="Nobel laureates (after removing wealth)",
           main="Once national wealth is accounted for, the link is gone",bty="l")
      abline(lm(ry~rx),col="black",lty=2,lwd=2)
    } else {
      r<-cor(d$X,d$Y)
      par(mar=c(4.5,4.5,3,1), cex.axis=1.1, cex.lab=1.15, cex.main=1.2)
      plot(d$X,d$Y,pch=19,col=orange,cex=1.2,
           xlab="Chocolate consumption per person", ylab="Nobel laureates per capita",
           main="Chocolate and Nobel prizes look related - but neither causes the other",bty="l")
      abline(lm(d$Y~d$X),col="black",lty=2,lwd=2)
    }
    legend("topleft",bty="n",cex=1.2,
           legend=paste0("r = ",round(if(input$t21_ctrl) cor(resid(lm(d$X~d$Z)),resid(lm(d$Y~d$Z))) else cor(d$X,d$Y),2)))
    mtext("Illustrative simulated data",side=1,line=3.8,adj=1,cex=0.85,col="gray50")
  })
  output$t21_verdict <- renderUI({
    d<-t21_data(); r_raw<-cor(d$X,d$Y)
    rx<-resid(lm(d$X~d$Z)); ry<-resid(lm(d$Y~d$Z)); r_adj<-cor(rx,ry)
    if(input$t21_ctrl)
      HTML(paste0("Once we account for national wealth, the correlation drops to r = <b>",round(r_adj,2),"</b> - essentially nothing. The apparent link was never about chocolate; it was wealth driving both."))
    else
      HTML(paste0("Chocolate and Nobel laureates correlate at r = <b>",round(r_raw,2),"</b>. But wealthier countries simply have more of both. Tick the box to account for national wealth and watch the correlation collapse."))
  })
  
}  # end server

# ---- launch -----------------------------------------------------------------
shinyApp(ui = ui, server = server)