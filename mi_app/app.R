# =============================================================================
#  Shiny App: Bifurcación Saddle-Node  ·  v2
#  Ecuación: dx/dt = f(x) = r - x²
#
#  Pestaña 1: Gráfica x vs f(x)  +  x vs t (apiladas)
#  Pestaña 2: Desarrollo analítico completo con MathJax
#
#  Convenciones de equilibrios:
#    ● Nodo estable   → círculo RELLENO NEGRO
#    ○ Silla inestable → círculo VACÍO (blanco con borde negro)
#    ◑ Bifurcación r=0 → mitad negro / mitad blanco
#
#  Instalar:
#  install.packages(c("shiny","ggplot2","deSolve","shinythemes",
#                     "shinyjs","gridExtra"))
# =============================================================================

library(shiny)
library(ggplot2)
library(deSolve)
library(shinyjs)

# ── Colores ──────────────────────────────────────────────────────────────────
C_CURVE  <- "#1a237e"   # curva f(x)
C_ZERO   <- "#546e7a"   # eje y=0
C_TRAJ   <- "#c62828"   # trayectoria x(t)
C_EQ_S   <- "black"     # equilibrio estable
C_EQ_U   <- "white"     # equilibrio inestable (relleno)
C_BORDER <- "black"     # borde de todos los puntos

# ── Helper: dibuja medio círculo (SVG embebido via annotation) ───────────────
# No existe en ggplot2 nativo; usamos patchwork + dos puntos superpuestos.

half_circle_left  <- function(x, y, r = 0.07) {
  # returns a data.frame para geom_polygon (semicírculo izquierdo negro)
  theta <- seq(pi/2, 3*pi/2, length.out = 60)
  data.frame(px = x + r*cos(theta), py = y + r*sin(theta), grp = "L")
}
half_circle_right <- function(x, y, r = 0.07) {
  theta <- seq(-pi/2, pi/2, length.out = 60)
  data.frame(px = x + r*cos(theta), py = y + r*sin(theta), grp = "R")
}

# =============================================================================
# UI
# =============================================================================
ui <- fluidPage(
  useShinyjs(),
  tags$head(
    tags$script(src = "https://cdn.jsdelivr.net/npm/mathjax@3/es5/tex-chtml.js",
                async = NA, id = "MathJax-script"),
    tags$style(HTML("
      @import url('https://fonts.googleapis.com/css2?family=IBM+Plex+Serif:ital,wght@0,400;0,600;1,400&family=IBM+Plex+Mono:wght@400;600&display=swap');

      * { box-sizing: border-box; }
      body {
        font-family: 'IBM Plex Serif', serif;
        background: #f5f4f0;
        color: #1a1a2e;
      }
      .navbar, .well { display: none; }

      /* ── Header ── */
      #app-header {
        background: #1a237e;
        color: white;
        padding: 18px 32px 14px;
        margin-bottom: 0;
      }
      #app-header h1 {
        font-size: 1.55rem;
        font-weight: 600;
        margin: 0 0 2px;
        letter-spacing: .5px;
      }
      #app-header p {
        font-size: .9rem;
        margin: 0;
        opacity: .75;
        font-family: 'IBM Plex Mono', monospace;
      }

      /* ── Layout ── */
      #main-layout {
        display: flex;
        min-height: calc(100vh - 70px);
      }

      /* ── Sidebar ── */
      #sidebar {
        width: 230px;
        min-width: 230px;
        background: #e8e6df;
        padding: 20px 16px;
        border-right: 1px solid #ccc;
      }
      #sidebar h3 {
        font-size: .8rem;
        text-transform: uppercase;
        letter-spacing: 1.5px;
        color: #555;
        margin: 0 0 14px;
        font-family: 'IBM Plex Mono', monospace;
      }
      .slider-label {
        font-size: .82rem;
        color: #333;
        margin-bottom: 4px;
        font-family: 'IBM Plex Mono', monospace;
      }
      #sidebar hr { border: none; border-top: 1px solid #ccc; margin: 18px 0; }
      .legend-item {
        display: flex;
        align-items: center;
        gap: 10px;
        font-size: .8rem;
        margin-bottom: 6px;
        font-family: 'IBM Plex Mono', monospace;
      }
      .dot-black  { width:13px;height:13px;border-radius:50%;background:black;border:2px solid black;flex-shrink:0; }
      .dot-white  { width:13px;height:13px;border-radius:50%;background:white;border:2px solid black;flex-shrink:0; }
      .dot-half   {
        width:13px;height:13px;border-radius:50%;flex-shrink:0;
        background: linear-gradient(to right, black 50%, white 50%);
        border:2px solid black;
      }

      /* ── Content ── */
      #content {
        flex: 1;
        display: flex;
        flex-direction: column;
      }

      /* ── Tabs ── */
      #tab-bar {
        display: flex;
        border-bottom: 2px solid #1a237e;
        background: #edecea;
        padding: 0 24px;
      }
      .tab-btn {
        padding: 10px 20px;
        font-size: .85rem;
        font-family: 'IBM Plex Mono', monospace;
        border: none;
        background: transparent;
        cursor: pointer;
        color: #555;
        border-bottom: 3px solid transparent;
        margin-bottom: -2px;
        transition: all .15s;
      }
      .tab-btn.active {
        color: #1a237e;
        border-bottom-color: #1a237e;
        font-weight: 600;
      }
      .tab-btn:hover { color: #1a237e; }

      /* ── Plots panel ── */
      #panel-plots {
        padding: 20px 28px;
        display: flex;
        flex-direction: column;
        gap: 10px;
      }
      .plot-title {
        font-family: 'IBM Plex Mono', monospace;
        font-size: .75rem;
        text-transform: uppercase;
        letter-spacing: 1px;
        color: #888;
        margin-bottom: 4px;
      }
      .plot-wrap {
        background: white;
        border: 1px solid #ddd;
        border-radius: 3px;
        padding: 8px 12px;
      }
      .divider-label {
        text-align: center;
        font-family: 'IBM Plex Mono', monospace;
        font-size: .7rem;
        color: #aaa;
        letter-spacing: 2px;
        margin: 4px 0;
      }

      /* ── Analytic panel ── */
      #panel-analytic {
        padding: 28px 40px;
        max-width: 860px;
        display: none;
      }
      #panel-analytic h2 {
        font-size: 1.25rem;
        font-weight: 600;
        color: #1a237e;
        border-bottom: 2px solid #1a237e;
        padding-bottom: 6px;
        margin-top: 28px;
      }
      #panel-analytic h3 {
        font-size: 1rem;
        font-weight: 600;
        color: #333;
        margin-top: 20px;
      }
      .math-block {
        background: #f0f0f8;
        border-left: 3px solid #1a237e;
        padding: 12px 18px;
        border-radius: 2px;
        margin: 10px 0;
        font-size: .95rem;
        line-height: 1.7;
      }
      .result-box {
        background: #fff8e1;
        border: 1px solid #f9a825;
        border-radius: 3px;
        padding: 10px 16px;
        margin: 10px 0;
        font-size: .93rem;
      }
      .interp-box {
        background: #e8f5e9;
        border-left: 3px solid #388e3c;
        padding: 10px 16px;
        border-radius: 2px;
        margin: 10px 0;
        font-size: .9rem;
        line-height: 1.65;
      }
      table.stability-table {
        border-collapse: collapse;
        width: 100%;
        margin: 12px 0;
        font-family: 'IBM Plex Mono', monospace;
        font-size: .82rem;
      }
      table.stability-table th {
        background: #1a237e;
        color: white;
        padding: 7px 12px;
        text-align: left;
      }
      table.stability-table td {
        padding: 6px 12px;
        border-bottom: 1px solid #ddd;
      }
      table.stability-table tr:nth-child(even) td { background: #f5f5ff; }
    "))
  ),

  # ── Header ──
  div(id = "app-header",
    h1("Bifurcación Saddle-Node"),
    p("dx/dt = f(x) = r − x²")
  ),

  div(id = "main-layout",

    # ── Sidebar ──
    div(id = "sidebar",
      h3("Parámetros"),

      div(class = "slider-label", HTML("r (bifurcación)")),
      sliderInput("r_val", NULL,
                  min = -2, max = 2, value = 0.8, step = 0.05,
                  width = "100%"),

      div(class = "slider-label", HTML("x₀ (cond. inicial)")),
      sliderInput("x0", NULL,
                  min = -3, max = 3, value = 0.2, step = 0.1,
                  width = "100%"),

      div(class = "slider-label", "Tiempo máx."),
      sliderInput("t_max", NULL,
                  min = 5, max = 60, value = 20, step = 1,
                  width = "100%"),

      hr(),
      h3("Leyenda"),
      div(class = "legend-item", div(class="dot-black"),  "Estable (nodo)"),
      div(class = "legend-item", div(class="dot-white"),  "Inestable (silla)"),
      div(class = "legend-item", div(class="dot-half"),   "Semi-estable (r = 0)"),

      hr(),
      # Estado informativo
      uiOutput("status_box")
    ),

    # ── Content ──
    div(id = "content",

      # Tab bar
      div(id = "tab-bar",
        tags$button("① Fase + Tiempo", class = "tab-btn active",
                    id = "btn-plots",
                    onclick = "switchTab('plots')"),
        tags$button("② Análisis Analítico", class = "tab-btn",
                    id = "btn-analytic",
                    onclick = "switchTab('analytic')")
      ),

      # Panel gráficos
      div(id = "panel-plots",
        div(class = "plot-title", "x  vs  f(x) = r − x²  ·  plano de fase"),
        div(class = "plot-wrap",
          plotOutput("phasePlot", height = "320px")
        ),
        div(class = "divider-label", "───  solución temporal  ───"),
        div(class = "plot-title", "x(t)  ·  serie de tiempo"),
        div(class = "plot-wrap",
          plotOutput("timePlot", height = "260px")
        )
      ),

      # Panel analítico
      div(id = "panel-analytic",
        h2("1. Forma Normal y Existencia de Equilibrios"),
        div(class = "math-block",
          HTML("La <em>forma normal</em> de la bifurcación saddle-node 1D es
          $$\\dot{x} = f(x,r) = r - x^2$$
          Los equilibrios satisfacen \\(f(x^*) = 0\\):
          $$r - (x^*)^2 = 0 \\quad\\Longrightarrow\\quad x^* = \\pm\\sqrt{r}$$
          Existen <strong>si y sólo si</strong> \\(r \\geq 0\\).")
        ),
        div(class = "result-box",
          HTML("\\(r > 0\\): dos equilibrios \\(\\;x^*_+ = +\\sqrt{r}\\) y \\(x^*_- = -\\sqrt{r}\\)<br>
               \\(r = 0\\): un equilibrio degenerado \\(\\;x^* = 0\\) (punto de bifurcación)<br>
               \\(r < 0\\): <em>ningún</em> equilibrio real")
        ),

        h2("2. Análisis de Estabilidad Lineal"),
        div(class = "math-block",
          HTML("Linearizamos alrededor de \\(x^*\\). La jacobiana (escalar) es:
          $$f'(x) = \\frac{\\partial f}{\\partial x} = -2x$$
          Evaluando en cada equilibrio:
          $$f'(x^*_+) = -2\\sqrt{r} < 0 \\quad (r>0) \\quad \\Rightarrow \\textbf{ estable}$$
          $$f'(x^*_-) = +2\\sqrt{r} > 0 \\quad (r>0) \\quad \\Rightarrow \\textbf{ inestable}$$
          $$f'(0)\\big|_{r=0} = 0 \\quad \\Rightarrow \\textbf{ semi-estable (no hiperbólico)}$$")
        ),
        tags$table(class = "stability-table",
          tags$thead(tags$tr(
            tags$th("r"), tags$th("Equilibrios"), tags$th("f'(x*)"), tags$th("Tipo")
          )),
          tags$tbody(
            tags$tr(tags$td("r > 0"),tags$td("x* = ±√r"),
                    tags$td("−2√r < 0 / +2√r > 0"),tags$td("Estable / Inestable")),
            tags$tr(tags$td("r = 0"),tags$td("x* = 0"),
                    tags$td("0"),tags$td("Semi-estable")),
            tags$tr(tags$td("r < 0"),tags$td("—"),
                    tags$td("—"),tags$td("Sin equilibrios"))
          )
        ),

        h2("3. Solución Exacta por Cuadratura"),
        div(class = "math-block",
          HTML("Separando variables con \\(r > 0\\), sea \\(a = \\sqrt{r}\\):
          $$\\frac{dx}{a^2 - x^2} = dt$$
          Descomposición en fracciones parciales:
          $$\\frac{1}{a^2-x^2} = \\frac{1}{2a}\\left(\\frac{1}{a+x}+\\frac{1}{a-x}\\right)$$
          Integrando:
          $$\\frac{1}{2a}\\ln\\left|\\frac{a+x}{a-x}\\right| = t + C$$
          Invirtiendo, si \\(|x_0| < a\\):
          $$\\boxed{x(t) = a\\,\\tanh\\!\\left(a\\,t + \\tanh^{-1}\\!\\frac{x_0}{a}\\right)}$$
          Comportamiento asintótico:
          $$\\lim_{t\\to\\infty} x(t) = a = \\sqrt{r} \\qquad \\text{(convergencia al nodo estable)}$$")
        ),

        h2("4. Caso Crítico r = 0"),
        div(class = "math-block",
          HTML("Con \\(r=0\\): \\(\\dot x = -x^2\\). Separando:
          $$\\int x^{-2}\\,dx = -\\int dt \\quad\\Rightarrow\\quad -x^{-1} = -t + C$$
          Con \\(x(0)=x_0 \\neq 0\\):
          $$\\boxed{x(t) = \\frac{x_0}{1 + x_0 t}}$$
          Decaimiento <strong>algebraico</strong> \\(\\sim t^{-1}\\) (lento), no exponencial.<br>
          El equilibrio \\(x^*=0\\) es semi-estable: atractivo desde \\(x>0\\), repulsivo desde \\(x<0\\).")
        ),

        h2("5. Caso r < 0: Escape en Tiempo Finito"),
        div(class = "math-block",
          HTML("Con \\(r < 0\\), sea \\(b = \\sqrt{|r|}\\). La ecuación \\(\\dot x = -b^2 - x^2\\) da:
          $$x(t) = b\\,\\tan\\!\\left(\\arctan\\frac{x_0}{b} - b\\,t\\right)$$
          La solución diverge en el <strong>tiempo de escape</strong>:
          $$t_{\\text{esc}} = \\frac{1}{b}\\!\\left(\\frac{\\pi}{2} + \\arctan\\frac{x_0}{b}\\right)$$
          Esto confirma que no hay equilibrios reales y toda trayectoria diverge.")
        ),

        h2("6. Solución Asintótica cerca de x*₊"),
        div(class = "math-block",
          HTML("Perturbamos \\(x = \\sqrt{r} + \\xi(t)\\) con \\(|\\xi|\\ll 1\\):
          $$\\dot\\xi = f(\\sqrt{r}+\\xi) = r-(\\sqrt{r}+\\xi)^2 = -2\\sqrt{r}\\,\\xi - \\xi^2$$
          Al orden lineal:
          $$\\dot\\xi \\approx -2\\sqrt{r}\\,\\xi \\quad\\Rightarrow\\quad \\xi(t) = \\xi_0\\,e^{-2\\sqrt{r}\\,t}$$
          $$\\boxed{x(t) \\approx \\sqrt{r} + (x_0 - \\sqrt{r})\\,e^{-2\\sqrt{r}\\,t}}$$
          La <strong>escala de tiempo de relajación</strong> es \\(\\tau = (2\\sqrt{r})^{-1}\\).
          Diverge al acercarnos a la bifurcación (\\(r\\to 0^+\\)): <em>critical slowing down</em>.")
        ),

        h2("7. Diagrama de Bifurcación y Normal Form"),
        div(class = "math-block",
          HTML("El diagrama en el plano \\((r,\\,x^*)\\) es una <strong>parábola</strong>:
          $$x^{*2} = r$$
          La rama superior es estable, la inferior inestable. El vértice \\((0,0)\\)
          es el punto de bifurcación saddle-node (o fold).<br><br>
          <strong>Universalidad:</strong> cualquier ODE 1D con un equilibrio no hiperbólico
          de codimensión 1 es localmente equivalente, por un cambio de coordenadas suave,
          a \\(\\dot x = r - x^2\\).")
        ),

        h2("8. Interpretación Física"),
        div(class = "interp-box",
          HTML("<strong>🌡 Clima (tipping points):</strong>
          La temperatura de equilibrio de un planeta con retroalimentación hielo-albedo
          satisface ecuaciones de tipo saddle-node. Cuando el forzamiento cae por debajo
          de \\(r_c\\), los dos estados (cálido/glacial) se fusionan y el sistema cae
          irreversiblemente al estado frío.<br><br>
          <strong>⚡ Oscilador cuasi-estático (snapping):</strong>
          Una viga elástica bajo carga axial colapsa via saddle-node: la carga
          crítica es el valor de \\(r_c\\) donde el equilibrio estable desaparece.<br><br>
          <strong>🧬 Efecto Allee (biología):</strong>
          Poblaciones con cooperación mínima: por debajo de cierta tasa de reproducción
          (análoga a \\(r_c\\)) la población colapsa. La rama inestable es el
          <em>umbral de extinción</em>.<br><br>
          <strong>🧠 Neuronas excitables:</strong>
          El modelo FitzHugh-Nagumo reduce, cerca del umbral de disparo,
          a una bifurcación saddle-node en la variable de voltaje rápida.")
        )
      )
    )
  ),

  # JS para cambiar tabs
  tags$script(HTML("
    function switchTab(name) {
      document.getElementById('panel-plots').style.display    = name==='plots'    ? 'flex' : 'none';
      document.getElementById('panel-analytic').style.display = name==='analytic' ? 'block': 'none';
      document.getElementById('btn-plots').classList.toggle('active',    name==='plots');
      document.getElementById('btn-analytic').classList.toggle('active', name==='analytic');
      if(name==='analytic' && window.MathJax) MathJax.typesetPromise();
    }
    // init
    document.getElementById('panel-plots').style.display    = 'flex';
    document.getElementById('panel-analytic').style.display = 'none';
  "))
)

# =============================================================================
# SERVER
# =============================================================================
server <- function(input, output, session) {

  # ── ODE ──────────────────────────────────────────────────────────────────
  solve_ode <- reactive({
    r  <- input$r_val
    x0 <- input$x0
    ts <- seq(0, input$t_max, length.out = 600)
    ode_fn <- function(t, state, p) list(p$r - state["x"]^2)
    tryCatch(
      as.data.frame(ode(c(x = x0), ts, ode_fn, list(r = r), method = "rk4")),
      error = function(e) data.frame(time = ts, x = NA_real_)
    )
  })

  # ── Status box ────────────────────────────────────────────────────────────
  output$status_box <- renderUI({
    r <- input$r_val
    if (r > 0) {
      HTML(sprintf(
        "<div style='font-family:IBM Plex Mono,monospace;font-size:.75rem;
         background:#e3f2fd;border-radius:3px;padding:10px;border:1px solid #90caf9'>
         <b>r = %.2f &gt; 0</b><br>
         x*₊ = +%.3f &nbsp;●<br>
         x*₋ = −%.3f &nbsp;○
         </div>", r, sqrt(r), sqrt(r)))
    } else if (r == 0) {
      HTML("<div style='font-family:IBM Plex Mono,monospace;font-size:.75rem;
            background:#fff3e0;border-radius:3px;padding:10px;border:1px solid #ffcc02'>
            <b>r = 0</b><br>
            x* = 0 &nbsp;◑<br>
            <em>Punto de bifurcación</em>
            </div>")
    } else {
      HTML(sprintf(
        "<div style='font-family:IBM Plex Mono,monospace;font-size:.75rem;
         background:#fce4ec;border-radius:3px;padding:10px;border:1px solid #f48fb1'>
         <b>r = %.2f &lt; 0</b><br>
         Sin equilibrios reales
         </div>", r))
    }
  })

  # ── Gráfica de fase: x vs f(x) ────────────────────────────────────────────
  output$phasePlot <- renderPlot({
    r    <- input$r_val
    xlim <- c(-3, 3)
    xs   <- seq(xlim[1], xlim[2], length.out = 500)
    df_f <- data.frame(x = xs, fx = r - xs^2)

    DOT_SIZE  <- 4.5
    DOT_STROKE <- 1.3
    HALF_R    <- 0.045   # radio semicírculo en unidades del eje y

    p <- ggplot() +
      # Área bajo/sobre cero (orientación del flujo)
      geom_ribbon(data = df_f,
                  aes(x = x, ymin = pmin(fx, 0), ymax = 0),
                  fill = "#ffcdd2", alpha = 0.35) +
      geom_ribbon(data = df_f,
                  aes(x = x, ymin = 0, ymax = pmax(fx, 0)),
                  fill = "#c8e6c9", alpha = 0.35) +
      # Eje horizontal
      geom_hline(yintercept = 0, color = C_ZERO, size = 0.7, linetype = "solid") +
      # Curva f(x)
      geom_line(data = df_f, aes(x, fx), color = C_CURVE, size = 1.4) +
      labs(x = "x", y = "f(x) = r − x²",
           title = NULL) +
      theme_minimal(base_size = 13) +
      theme(
        panel.grid.minor = element_blank(),
        panel.grid.major = element_line(color = "#e0e0e0"),
        axis.title = element_text(family = "mono", size = 11),
        plot.margin = margin(12, 20, 8, 12)
      )

    # ── Equilibrios ──
    if (r > 0) {
      a <- sqrt(r)

      # Nodo estable x*=+a: punto relleno negro
      p <- p +
        geom_point(aes(x = a, y = 0),
                   shape = 21, size = DOT_SIZE, stroke = DOT_STROKE,
                   fill = "black", color = "black") +
        # Silla inestable x*=-a: círculo vacío (blanco)
        geom_point(aes(x = -a, y = 0),
                   shape = 21, size = DOT_SIZE, stroke = DOT_STROKE,
                   fill = "white", color = "black") +
        # Etiquetas
        annotate("text", x = a,  y = -0.22, color = "black",
                 label = sprintf("x*₊=+%.2f\n(estable)", a),
                 size = 3, family = "mono", vjust = 1) +
        annotate("text", x = -a, y = -0.22, color = "black",
                 label = sprintf("x*₋=−%.2f\n(inestable)", a),
                 size = 3, family = "mono", vjust = 1)

    } else if (r == 0) {
      # Semi-estable: mitad negro / mitad blanco
      # Truco: dos medios círculos superpuestos
      hc_r <- half_circle_right(0, 0, r = HALF_R * 2.5)
      hc_l <- half_circle_left (0, 0, r = HALF_R * 2.5)

      p <- p +
        geom_polygon(data = hc_l, aes(px, py), fill = "black", color = NA) +
        geom_polygon(data = hc_r, aes(px, py), fill = "white", color = NA) +
        geom_point(aes(x = 0, y = 0),
                   shape = 21, size = DOT_SIZE, stroke = DOT_STROKE,
                   fill = NA, color = "black") +
        annotate("text", x = 0.1, y = -0.22, color = "#555",
                 label = "x*=0\n(semi-estable)", size = 3, family = "mono", vjust = 1)
    }

    # Flechas de flujo sobre el eje
    arrow_x <- seq(xlim[1] + 0.3, xlim[2] - 0.3, by = 0.6)
    for (ax in arrow_x) {
      fval <- r - ax^2
      dx   <- sign(fval) * 0.22
      if (abs(fval) < 0.03) next
      col_arr <- ifelse(fval > 0, "#2e7d32", "#b71c1c")
      p <- p + annotate("segment",
                         x = ax - dx/2, xend = ax + dx/2, y = 0, yend = 0,
                         arrow = arrow(length = unit(0.16, "cm"), type = "closed"),
                         color = col_arr, size = 0.7, alpha = 0.7)
    }
    p
  }, res = 96)

  # ── Gráfica x(t) ──────────────────────────────────────────────────────────
  output$timePlot <- renderPlot({
    r  <- input$r_val
    df <- solve_ode()

    p <- ggplot(df, aes(time, x)) +
      geom_line(color = C_TRAJ, size = 1.3) +
      labs(x = "t", y = "x(t)") +
      theme_minimal(base_size = 13) +
      theme(
        panel.grid.minor = element_blank(),
        panel.grid.major = element_line(color = "#e0e0e0"),
        axis.title = element_text(family = "mono", size = 11),
        plot.margin = margin(8, 20, 10, 12)
      )

    if (r > 0) {
      a <- sqrt(r)
      p <- p +
        geom_hline(yintercept = +a, linetype = "dashed",
                   color = "#1565c0", size = 0.9, alpha = 0.8) +
        geom_hline(yintercept = -a, linetype = "dashed",
                   color = "#c62828", size = 0.9, alpha = 0.7) +
        annotate("text", x = input$t_max * 0.97, y = a + 0.13,
                 label = sprintf("x*₊ = %.3f", a),
                 color = "#1565c0", size = 3, family = "mono", hjust = 1) +
        annotate("text", x = input$t_max * 0.97, y = -a - 0.18,
                 label = sprintf("x*₋ = −%.3f", a),
                 color = "#c62828", size = 3, family = "mono", hjust = 1)
    } else if (r == 0) {
      p <- p +
        geom_hline(yintercept = 0, linetype = "dashed",
                   color = "#555", size = 0.8)
    }
    p
  }, res = 96)
}

# =============================================================================
shinyApp(ui = ui, server = server)

#shinylive::export("mi_app", "docs")
