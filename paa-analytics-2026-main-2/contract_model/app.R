library(shiny)
library(shinyjs)
library(tidyverse)
library(jsonlite)

source("predict_earnings.R")

all_players <-
  cfbd_stats_season_player(year = 2025) %>%
  mutate(player = stringr::str_to_title(clean_name(player))) %>%
  distinct(player) %>%
  arrange(player) %>%
  pull(player)


ui <- fluidPage(
  useShinyjs(),
  title = "NFL Second Contract Predictor",
  
  tags$head(
    tags$link(rel = "preconnect", href = "https://fonts.googleapis.com"),
    tags$link(
      href = "https://fonts.googleapis.com/css2?family=Archivo:wght@400;500;600;700;900&display=swap",
      rel = "stylesheet"
    ),
    tags$style(HTML("

      :root {
        --accent-green: #b7ff30;
        --accent-green-dim: #8fd91f;
        --accent-green-tint: rgba(183, 255, 48, 0.08);
        --accent-green-tint-strong: rgba(183, 255, 48, 0.14);
      }

      body {
        background-color: #0a0a0a;
        color: #f2f2f2;
        font-family: 'Archivo', -apple-system, BlinkMacSystemFont, sans-serif;
      }

      /* Logo, pinned top-left */
      .logo-corner {
        position: fixed;
        top: 22px;
        left: 24px;
        width: 34px;
        height: 34px;
        z-index: 100;
      }

      .app-wrap {
        max-width: 760px;
        margin: 0 auto;
        padding: 48px 20px 80px 20px;
      }

      .app-title {
        text-align: center;
        font-size: 28px;
        font-weight: 900;
        letter-spacing: 3px;
        text-transform: uppercase;
        color: #f5f5f5;
        margin-bottom: 36px;
        line-height: 1.3;
      }

      .app-subtitle {
        text-align: center;
        font-size: 12px;
        letter-spacing: 2px;
        text-transform: uppercase;
        color: var(--accent-green);
        font-weight: 700;
        margin-bottom: 8px;
      }

      /* Search row */
      .search-row {
        display: flex;
        gap: 10px;
        align-items: flex-start;
        margin-bottom: 28px;
      }

      .search-input-wrap {
        position: relative;
        flex: 1;
      }

      #player_name {
        background-color: #161616 !important;
        border: 1px solid #2a2a2a !important;
        border-radius: 10px !important;
        color: #f2f2f2 !important;
        padding: 12px 14px !important;
        box-shadow: none !important;
        font-size: 15px !important;
        width: 100%;
        height: 46px;
        transition: border-color 0.15s ease;
      }
      #player_name:focus {
        border-color: var(--accent-green) !important;
        outline: none;
      }
      #player_name::placeholder {
        color: #777;
      }

      .autocomplete-list {
        position: absolute;
        top: 52px;
        left: 0;
        right: 0;
        background-color: #161616;
        border: 1px solid #2a2a2a;
        border-radius: 10px;
        overflow: hidden;
        z-index: 50;
        max-height: 240px;
        overflow-y: auto;
        display: none;
      }

      .autocomplete-item {
        padding: 10px 14px;
        font-size: 14px;
        color: #f2f2f2;
        cursor: pointer;
      }

      .autocomplete-item:hover,
      .autocomplete-item.active {
        background-color: var(--accent-green-tint-strong);
        color: var(--accent-green);
      }

      /* Search button: dark with thin green border */
      #search_btn {
        background-color: #141414;
        border: 1px solid var(--accent-green);
        color: var(--accent-green);
        font-weight: 700;
        letter-spacing: 0.5px;
        text-transform: uppercase;
        font-size: 13px;
        padding: 12px 22px;
        border-radius: 10px;
        transition: background-color 0.15s ease, color 0.15s ease;
        white-space: nowrap;
      }
      #search_btn:hover {
        background-color: var(--accent-green-tint);
        border-color: var(--accent-green);
        color: var(--accent-green);
      }
      #search_btn:active {
        background-color: var(--accent-green-tint-strong);
      }
      #search_btn:focus {
        box-shadow: 0 0 0 2px var(--accent-green-tint-strong) !important;
      }

      /* Cards */
      .card {
        background-color: #141414;
        border: 1px solid #262626;
        border-radius: 14px;
        padding: 22px 26px;
        margin-bottom: 20px;
      }

      .player-name {
        font-size: 22px;
        font-weight: 700;
        color: #f5f5f5;
        margin-bottom: 2px;
      }

      .player-position {
        font-size: 13px;
        letter-spacing: 1px;
        text-transform: uppercase;
        color: #9a9a9a;
      }

      .stat-row {
        display: flex;
        gap: 20px;
      }

      .stat-card {
        flex: 1;
        text-align: center;
      }

      .stat-title {
        font-size: 12px;
        letter-spacing: 1.5px;
        text-transform: uppercase;
        color: #9a9a9a;
        font-weight: 600;
        margin-bottom: 14px;
      }

      .stat-value {
        font-size: 36px;
        font-weight: 900;
        color: var(--accent-green);
      }

      .error-card {
        background-color: #1c1414;
        border: 1px solid #3a2323;
        border-radius: 14px;
        padding: 18px 22px;
        color: #e08080;
        font-size: 14px;
      }

      @media (max-width: 480px) {
        .stat-row { flex-direction: column; }
        .logo-corner { top: 16px; left: 16px; width: 28px; height: 28px; }
      }
    "))
  ),
  
  tags$img(src = "logo.png", class = "logo-corner"),
  
  div(
    class = "app-wrap",
    
    div(class = "app-subtitle", "Premier Athlete Agency"),
    div(class = "app-title", "NFL Second Contract Predictor"),
    
    div(
      class = "search-row",
      div(
        class = "search-input-wrap",
        textInput(
          "player_name",
          label = NULL,
          placeholder = "Enter current college player",
          width = "100%"
        ),
        div(id = "autocomplete_list", class = "autocomplete-list")
      ),
      actionButton("search_btn", "Search")
    ),
    
    uiOutput("results_ui")
  )
)


server <- function(input, output, session) {
  
  runjs("
    Shiny.addCustomMessageHandler('init_players', function(players) {

      var input = $('#player_name');
      var list  = $('#autocomplete_list');
      var activeIndex = -1;

      function renderMatches(matches) {
        list.empty();
        activeIndex = -1;
        if (matches.length === 0) {
          list.hide();
          return;
        }
        matches.slice(0, 8).forEach(function(name) {
          var item = $('<div class=\"autocomplete-item\"></div>').text(name);
          item.on('mousedown', function(e) {
            e.preventDefault();
            input.val(name).trigger('change');
            list.hide();
          });
          list.append(item);
        });
        list.show();
      }

      input.on('input', function() {
        var q = input.val().trim().toLowerCase();
        if (q.length === 0) {
          list.hide();
          return;
        }
        var matches = players.filter(function(name) {
          return name.toLowerCase().indexOf(q) !== -1;
        });
        renderMatches(matches);
      });

      input.on('keydown', function(e) {
        var items = list.find('.autocomplete-item');

        if (e.key === 'ArrowDown') {
          e.preventDefault();
          if (items.length === 0) return;
          activeIndex = (activeIndex + 1) % items.length;
          items.removeClass('active').eq(activeIndex).addClass('active');
        } else if (e.key === 'ArrowUp') {
          e.preventDefault();
          if (items.length === 0) return;
          activeIndex = (activeIndex - 1 + items.length) % items.length;
          items.removeClass('active').eq(activeIndex).addClass('active');
        } else if (e.key === 'Enter') {
          e.preventDefault();
          if (activeIndex >= 0 && items.length > 0) {
            input.val(items.eq(activeIndex).text()).trigger('change');
          }
          list.hide();
          $('#search_btn').trigger('click');
        } else if (e.key === 'Escape') {
          list.hide();
        }
      });

      $(document).on('click', function(e) {
        if (!$(e.target).closest('.search-input-wrap').length) {
          list.hide();
        }
      });
    });
  ")
  
  session$sendCustomMessage("init_players", all_players)
  
  prediction <- eventReactive(input$search_btn, {
    req(input$player_name)
    tryCatch(
      predict_player(input$player_name),
      error = function(e) NULL
    )
  })
  
  output$results_ui <- renderUI({
    result <- prediction()
    
    if (is.null(input$search_btn) || input$search_btn == 0) {
      return(NULL)
    }
    
    # Player not found
    if (is.null(result)) {
      return(
        div(
          class = "error-card",
          strong("Player not found. "),
          "Check the spelling or try selecting a name from the dropdown."
        )
      )
    }
    
    tagList(
      div(
        class = "card",
        div(class = "player-name", result$player_name),
        div(class = "player-position", result$position)
      ),
      div(
        class = "stat-row",
        div(
          class = "card stat-card",
          div(class = "stat-title", "Second Contract Probability"),
          div(
            class = "stat-value",
            paste0(round(result$predictions$pred_contract_prob * 100, 1), "%")
          )
        ),
        div(
          class = "card stat-card",
          div(class = "stat-title", "Projected APY"),
          div(
            class = "stat-value",
            paste0("$", round(result$predictions$pred_second_contract_apy, 2), "M")
          )
        )
      )
    )
  })
}

shinyApp(ui, server)