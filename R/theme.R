library(shiny)

zentra_head <- function() {
  tags$head(
    tags$meta(name = "viewport", content = "width=device-width, initial-scale=1, maximum-scale=1, user-scalable=no"),
    tags$meta(name = "theme-color", content = "#1e293b"),
    tags$meta(name = "mobile-web-app-capable", content = "yes"),
    tags$meta(name = "apple-mobile-web-app-capable", content = "yes"),
    tags$meta(name = "apple-mobile-web-app-status-bar-style", content = "black-translucent"),
    tags$link(rel = "manifest", href = "manifest.json"),
    tags$link(rel = "icon", type = "image/png", sizes = "192x192", href = "icon-192.png"),
    tags$link(rel = "apple-touch-icon", href = "icon-192.png"),
    tags$link(
      rel = "stylesheet",
      href = "https://fonts.googleapis.com/css2?family=Inter:wght@400;500;600;700&display=swap"
    ),
    tags$link(rel = "stylesheet", href = "custom.css"),
    tags$title("ANWS • Ariviyal Nagar Weather"),
    tags$script(HTML("
      if ('serviceWorker' in navigator) {
        window.addEventListener('load', () => {
          navigator.serviceWorker.register('sw.js').catch(err => console.log('SW registration failed:', err));
        });
      }

      let deferredPrompt;
      window.addEventListener('beforeinstallprompt', (e) => {
        e.preventDefault();
        deferredPrompt = e;
        const btn = document.getElementById('pwa-install-btn');
        if (btn) btn.style.display = 'inline-flex';
      });

      function installPWA() {
        if (!deferredPrompt) return;
        deferredPrompt.prompt();
        deferredPrompt.userChoice.then(() => {
          deferredPrompt = null;
          const btn = document.getElementById('pwa-install-btn');
          if (btn) btn.style.display = 'none';
        });
      }

      function switchMobileTab(tabName) {
        var link = document.querySelector('.sidebar-menu a[data-value=\"' + tabName + '\"]');
        if (link) { link.click(); }
        document.querySelectorAll('.mobile-nav-btn').forEach(btn => {
          btn.classList.toggle('active', btn.dataset.tab === tabName);
        });
        window.scrollTo({ top: 0, behavior: 'smooth' });
      }
    "))
  )
}

mobile_nav_bar <- function() {
  tags$nav(
    class = "mobile-bottom-nav",
    tags$button(class = "mobile-nav-btn active", `data-tab` = "dash",
                onclick = "switchMobileTab('dash')",
                tags$i(class = "fa fa-home"), tags$span("Today")),
    tags$button(class = "mobile-nav-btn", `data-tab` = "charts",
                onclick = "switchMobileTab('charts')",
                tags$i(class = "fa fa-chart-line"), tags$span("Charts")),
    tags$button(class = "mobile-nav-btn", `data-tab` = "analytics",
                onclick = "switchMobileTab('analytics')",
                tags$i(class = "fa fa-chart-area"), tags$span("Analytics")),
    tags$button(class = "mobile-nav-btn", `data-tab` = "raw",
                onclick = "switchMobileTab('raw')",
                tags$i(class = "fa fa-table"), tags$span("Data")),
    tags$button(class = "mobile-nav-btn", `data-tab` = "config",
                onclick = "switchMobileTab('config')",
                tags$i(class = "fa fa-cog"), tags$span("Settings"))
  )
}

hex_to_rgba <- function(hex, alpha = 0.2) {
  rgb_vals <- grDevices::col2rgb(hex)
  sprintf("rgba(%d, %d, %d, %.2f)", rgb_vals[1], rgb_vals[2], rgb_vals[3], alpha)
}

plot_theme <- function(p) {
  p |>
    config(
      displaylogo = FALSE,
      responsive = TRUE,
      modeBarButtonsToRemove = c("select2d", "lasso2d", "autoScale2d", "toggleSpikelines")
    ) |>
    layout(
      paper_bgcolor = "rgba(0,0,0,0)",
      plot_bgcolor  = "rgba(0,0,0,0)",
      font = list(color = "#cbd5e1", family = "Inter, sans-serif", size = 12),
      xaxis = list(
        gridcolor = "rgba(51, 65, 85, 0.45)",
        gridwidth = 1,
        zeroline = FALSE,
        showspikes = TRUE,
        spikecolor = "#64748b",
        spikethickness = 1,
        spikedash = "dot",
        spikemode = "across"
      ),
      yaxis = list(
        gridcolor = "rgba(51, 65, 85, 0.45)",
        gridwidth = 1,
        zeroline = FALSE
      ),
      margin = list(l = 50, r = 18, t = 45, b = 45),
      hovermode = "x unified",
      hoverlabel = list(
        bgcolor = "#0f172a",
        bordercolor = "#334155",
        font = list(family = "Inter, sans-serif", size = 12, color = "#f8fafc")
      ),
      legend = list(
        orientation = "h",
        y = -0.22,
        bgcolor = "rgba(0,0,0,0)"
      )
    )
}

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0) b else a
