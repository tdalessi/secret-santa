# Secret Santa Shiny app
# - Nobody draws themselves
# - Nobody draws their partner (or anyone else from their own group/household)
# - A seed makes the draw reproducible: same names + same seed = same result
#   on any computer (R >= 3.6)
#
# Run: install.packages("shiny"), then open this file in RStudio and click
# "Run App", or run shiny::runApp("secret_santa_app.R")

library(shiny)

# ---------------------------------------------------------------------------
# Helpers
# ---------------------------------------------------------------------------

# One line per person or couple/household. Names on the same line,
# separated by commas, never draw each other.
#   Anna, Ben      -> Anna and Ben are partners
#   Clara          -> Clara is single
parse_people <- function(txt) {
  lines  <- trimws(strsplit(txt, "\n", fixed = TRUE)[[1]])
  lines  <- lines[lines != ""]
  groups <- lapply(lines, function(l) {
    n <- trimws(strsplit(l, ",", fixed = TRUE)[[1]])
    n[n != ""]
  })
  data.frame(
    name  = unlist(groups),
    group = rep(seq_along(groups), lengths(groups)),
    stringsAsFactors = FALSE
  )
}

draw_santa <- function(people, seed, max_tries = 10000) {
  # Sort names so the result doesn't depend on the order they were typed in.
  # method = "radix" sorts the same way on every computer (ignores locale).
  people <- people[order(people$name, method = "radix"), ]
  n <- nrow(people)
  
  # Fix every part of the random number generator, so other R versions
  # and settings give the same draw
  set.seed(seed, kind = "Mersenne-Twister", normal.kind = "Inversion",
           sample.kind = "Rejection")
  
  # Shuffle until nobody has someone from their own group
  # (that also rules out drawing yourself)
  for (i in seq_len(max_tries)) {
    perm <- sample.int(n)
    if (all(people$group[perm] != people$group)) {
      return(data.frame(Giver = people$name,
                        Receiver = people$name[perm],
                        stringsAsFactors = FALSE))
    }
  }
  NULL
}

# ---------------------------------------------------------------------------
# UI
# ---------------------------------------------------------------------------
ui <- fluidPage(
  titlePanel("Secret Santa"),
  sidebarLayout(
    sidebarPanel(
      textAreaInput(
        "people", "Participants",
        value = "Anna, Ben\nClara\nDavid, Emma\nFelix\nGreta, Hannes",
        rows = 10,
        placeholder = "One person per line.\nPartners on the same line, separated by commas."
      ),
      helpText("Put partners on the same line (e.g. 'Anna, Ben').",
               "People on the same line never draw each other."),
      numericInput("seed", "Seed", value = 2026, min = 1, step = 1),
      helpText("Share the seed and the exact name list:",
               "anyone re-running the app gets the same result."),
      actionButton("draw", "Draw names", class = "btn-primary"),
      hr(),
      checkboxInput("show_all", "Show all assignments (organizer only)", FALSE),
      downloadButton("download", "Download CSV")
    ),
    mainPanel(
      h4("Find out who you're buying for"),
      selectInput("me", "I am:", choices = NULL),
      uiOutput("my_result"),
      hr(),
      conditionalPanel(
        "input.show_all == true",
        h4("All assignments"),
        tableOutput("all_results")
      ),
      textOutput("status")
    )
  )
)

# ---------------------------------------------------------------------------
# Server
# ---------------------------------------------------------------------------
server <- function(input, output, session) {
  
  result <- eventReactive(input$draw, {
    people <- parse_people(input$people)
    n <- nrow(people)
    
    validate(
      need(n >= 3, "Enter at least 3 people."),
      need(!anyDuplicated(people$name),
           paste("Duplicate names:",
                 paste(unique(people$name[duplicated(people$name)]), collapse = ", "))),
      need(!is.na(input$seed), "Enter a seed (a whole number).")
    )
    
    # It is only possible if no group is bigger than everyone else combined
    biggest <- max(table(people$group))
    validate(need(biggest <= n - biggest,
                  "Impossible: one group is too large for everyone to draw someone outside it."))
    
    res <- draw_santa(people, as.integer(input$seed))
    validate(need(!is.null(res),
                  "No valid draw found. Try a different seed."))
    res
  })
  
  # Fill the "I am" dropdown after each draw
  observeEvent(result(), {
    updateSelectInput(session, "me",
                      choices = c("Choose your name" = "", result()$Giver))
  })
  
  output$my_result <- renderUI({
    req(result(), input$me)
    receiver <- result()$Receiver[result()$Giver == input$me]
    tags$div(
      style = "font-size: 1.4em; padding: 15px; background: #f3f8f3; border-radius: 8px;",
      "🎁 ", tags$b(input$me), " buys a gift for ", tags$b(receiver)
    )
  })
  
  output$all_results <- renderTable({
    req(input$show_all)
    result()
  })
  
  output$status <- renderText({
    res <- result()
    paste0("Drawn for ", nrow(res), " people with seed ", input$seed, ".")
  })
  
  output$download <- downloadHandler(
    filename = function() paste0("secret_santa_seed_", input$seed, ".csv"),
    content  = function(file) write.csv(result(), file, row.names = FALSE)
  )
}

shinyApp(ui, server)