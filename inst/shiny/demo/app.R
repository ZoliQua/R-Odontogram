# A browsable demonstration of the package, not a clinical tool.
#
# The app exists to make three things visible that a console session hides:
# what a chart looks like once drawn, how the same mouth scores under indices
# that disagree with each other, and what the reader had to discard to build
# the chart. It computes nothing of its own -- every number on screen comes
# from an exported function, so a figure that is wrong here is wrong in the
# package, not in the app.
#
# Absence is displayed, never defaulted. `NA` means unexamined and is printed
# as "NA"; a zero on this screen is always a reading of health. The two are not
# interchangeable and the app must not make them look alike.

library(shiny)
library(odontogram)

# The bundled records. `system.file()` is resolved once at startup: an empty
# string here means a broken installation, and the app says so rather than
# offering a selector that silently yields nothing.
examples <- c(
  "Parodontális lelet" = "periodontal-record.json",
  "Helyreállított fogazat" = "restored-mouth.json",
  "Parodontális lelet (FHIR R4)" = "periodontal-record-fhir.json"
)
example_paths <- vapply(
  examples,
  function(f) system.file("extdata", f, package = "odontogram"),
  character(1)
)
examples <- examples[nzchar(example_paths)]

# Which reader a document needs, decided from the document itself.
#
# `read_odontogram()` does not refuse a FHIR bundle -- it reads it as a payload
# that happens to be missing every required key, and returns a chart with no
# teeth. Every index then reports `NA`, which on this screen means "not
# examined". A misread file and an unexamined mouth must never look alike, so
# the format is settled before a reader is chosen, not after.
document_format <- function(path) {
  parsed <- tryCatch(
    jsonlite::fromJSON(path, simplifyVector = FALSE),
    error = function(e) NULL
  )
  if (is.null(parsed)) {
    return("unparseable")
  }
  if (identical(parsed[["resourceType"]], "Bundle")) {
    return("fhir")
  }
  "payload"
}

# A named vector is the package's usual return shape for a scalar index. Two
# columns read better than a wide one-row table, and keeping the conversion in
# one place means every index tab formats identically.
named_table <- function(x, measure = "Mérőszám", value = "Érték") {
  if (is.null(x) || length(x) == 0L) {
    return(data.frame(Üzenet = "Nincs adat", stringsAsFactors = FALSE))
  }
  out <- data.frame(
    measure = names(x),
    value = format(unname(x), nsmall = 0L, trim = TRUE),
    stringsAsFactors = FALSE
  )
  names(out) <- c(measure, value)
  out
}

ui <- fluidPage(
  titlePanel("odontogram — demó"),
  sidebarLayout(
    sidebarPanel(
      width = 3,
      radioButtons(
        "source", "Forrás",
        choices = c("Mellékelt példa" = "example", "Saját fájl" = "upload"),
        selected = "example"
      ),
      conditionalPanel(
        "input.source == 'example'",
        selectInput("example", "Példa", choices = examples)
      ),
      conditionalPanel(
        "input.source == 'upload'",
        fileInput(
          "file", "Lelet JSON (motor vagy FHIR R4)",
          accept = c(".json", "application/json"),
          buttonLabel = "Tallózás", placeholder = "Nincs fájl"
        )
      ),
      tags$hr(),
      checkboxInput("third_molars", "Bölcsességfogak beszámítása", TRUE),
      selectInput(
        "threshold", "Caries-küszöb",
        choices = c("cavitated", "any", "dentine"), selected = "cavitated"
      ),
      selectInput(
        "missing", "Hiányzó fog a DMFT-ben",
        choices = c("caries", "exclude"), selected = "caries"
      ),
      tags$hr(),
      tags$p(
        tags$strong("NA ≠ 0."),
        "Az NA azt jelenti, hogy nem vizsgálták; a 0 azt, hogy egészségesnek",
        "találták. Ez a demó egyiket sem írja át a másikra."
      )
    ),
    mainPanel(
      width = 9,
      uiOutput("status"),
      tabsetPanel(
        id = "tabs",
        tabPanel(
          "Odontogram",
          br(),
          fluidRow(
            column(4, selectInput("view", "Nézet",
              choices = c("front", "occlusal"))),
            column(4, selectInput("side", "Oldal",
              choices = c("status", "plan", "both")))
          ),
          plotOutput("chart", height = "560px")
        ),
        tabPanel(
          "Parodontális lelet",
          br(),
          selectInput("arch", "Fogív", choices = c("both", "upper", "lower")),
          plotOutput("perio", height = "620px")
        ),
        tabPanel(
          "Indexek",
          br(),
          h4("Parodontális osztályozás (2017 World Workshop)"),
          tableOutput("perio_class"),
          h4("CPI — a két generáció nem összemérhető"),
          tags$p(
            tags$em(
              "Ugyanazon a 6 mm-es tasakon az 1982-es index 4-et ad, a 2013-as",
              "2-t. A kisebb szám a rosszabb lelet. Ne tedd őket egy oszlopba."
            )
          ),
          h5("cpi_sextants() — WHO 1982, szextánsonként"),
          tableOutput("cpi_1982"),
          h5("cpi_modified() — WHO 2013, fogankénti (csak a pontozott fogak)"),
          tableOutput("cpi_2013"),
          h5("cpi_attachment_loss() — WHO 2013, tapadásveszteség"),
          tableOutput("cpi_cal"),
          h4("Egyéb parodontális mérőszámok"),
          fluidRow(
            column(6, h5("BOP"), tableOutput("bop")),
            column(6, h5("Plakk-kontroll (O'Leary)"), tableOutput("pcr"))
          ),
          h4("Caries"),
          fluidRow(
            column(6, h5("DMFT"), tableOutput("dmft")),
            column(6, h5("Kezelési igény"), tableOutput("need"))
          ),
          h4("Okkluzális funkció"),
          fluidRow(
            column(4, h5("Eichner"), tableOutput("eichner")),
            column(4, h5("Okkluzális egységek"), tableOutput("ou")),
            column(4, h5("Funkcionális fogazat"), tableOutput("fd"))
          )
        ),
        tabPanel(
          "Táblázat",
          br(),
          selectInput(
            "level", "Szint",
            choices = c("tooth", "surface", "site"), selected = "tooth"
          ),
          tableOutput("tidy")
        ),
        tabPanel(
          "A rekord minősége",
          br(),
          h4("Forrás"),
          verbatimTextOutput("src"),
          h4("Eltérések a publikált sémától"),
          verbatimTextOutput("problems"),
          h4("Eldobott kulcsok (nem FDI-számok)"),
          verbatimTextOutput("dropped"),
          h4("Beolvasási figyelmeztetések"),
          verbatimTextOutput("warnings")
        )
      )
    )
  )
)

server <- function(input, output, session) {

  # One reactive owns reading, and it keeps the warnings instead of letting
  # them vanish into the console the user cannot see. A failure returns the
  # condition rather than NULL, so the UI can name what went wrong.
  loaded <- reactive({
    path <- if (identical(input$source, "upload")) {
      req(input$file)
      input$file$datapath
    } else {
      req(input$example)
      system.file("extdata", input$example, package = "odontogram")
    }
    if (!nzchar(path) || !file.exists(path)) {
      return(list(chart = NULL, warnings = character(0),
                  error = "A fájl nem található."))
    }
    format <- document_format(path)
    if (identical(format, "unparseable")) {
      return(list(chart = NULL, warnings = character(0), format = format,
                  error = "A fájl nem érvényes JSON."))
    }
    reader <- if (identical(format, "fhir")) read_fhir else read_odontogram
    warnings <- character(0)
    chart <- withCallingHandlers(
      tryCatch(reader(path), error = function(e) e),
      warning = function(w) {
        warnings <<- c(warnings, conditionMessage(w))
        invokeRestart("muffleWarning")
      }
    )
    if (inherits(chart, "error")) {
      return(list(chart = NULL, warnings = warnings, format = format,
                  error = conditionMessage(chart)))
    }
    # A chart with no teeth is not an unexamined mouth; it is a document this
    # reader could make nothing of. Saying so is the whole point, because every
    # index below would otherwise report `NA` and look merely incomplete.
    if (length(chart$teeth) == 0L) {
      return(list(
        chart = NULL, warnings = warnings, format = format,
        error = paste(
          "A dokumentum beolvasható, de egyetlen fogat sem tartalmaz.",
          "Üres leletből minden index NA-t ad, ami nem vizsgálatlan szájat",
          "jelent, hanem félreolvasott fájlt."
        )
      ))
    }
    list(chart = chart, warnings = warnings, format = format, error = NULL)
  })

  chart <- reactive({
    state <- loaded()
    validate(need(is.null(state$error), state$error))
    validate(need(is_odontogram_chart(state$chart),
                  "A fájl beolvasható, de nem odontogram-lelet."))
    state$chart
  })

  output$status <- renderUI({
    state <- loaded()
    if (!is.null(state$error)) {
      return(div(class = "alert alert-danger",
                 tags$strong("Nem olvasható: "), state$error))
    }
    if (length(state$warnings) > 0L) {
      return(div(
        class = "alert alert-warning",
        tags$strong(sprintf(
          "%d figyelmeztetés a beolvasáskor. ", length(state$warnings)
        )),
        "Részletek „A rekord minősége” fülön."
      ))
    }
    NULL
  })

  output$chart <- renderPlot({
    plot_chart(chart(), view = input$view, side = input$side)
  })

  output$perio <- renderPlot({
    plot_perio(chart(), arch = input$arch, third_molars = input$third_molars)
  })

  output$perio_class <- renderTable({
    pc <- perio_classification(chart())
    data.frame(
      Mező = c("Diagnózis", "Stádium", "Fokozat", "Kiterjedés"),
      Érték = c(pc$diagnosis, pc$stage, pc$grade, pc$extent),
      `Felülírva` = ifelse(pc$overridden, "igen", "nem"),
      check.names = FALSE, stringsAsFactors = FALSE
    )
  }, na = "NA")

  output$cpi_1982 <- renderTable(
    cpi_sextants(chart(), third_molars = input$third_molars),
    na = "NA", digits = 1
  )

  output$cpi_2013 <- renderTable({
    scores <- cpi_modified(chart(), third_molars = input$third_molars)
    scored <- scores[!is.na(scores$pocket_code), , drop = FALSE]
    if (nrow(scored) == 0L) {
      return(data.frame(
        Üzenet = "Egy index-fogon sincs szondázási adat.",
        stringsAsFactors = FALSE
      ))
    }
    scored
  }, na = "NA", digits = 1)

  output$cpi_cal <- renderTable(
    cpi_attachment_loss(chart(), third_molars = input$third_molars),
    na = "NA", digits = 1
  )

  output$bop <- renderTable(named_table(bop_percent(chart())), na = "NA")
  output$pcr <- renderTable(
    named_table(plaque_control_record(chart())), na = "NA"
  )

  output$dmft <- renderTable({
    named_table(dmft(
      chart(), missing = input$missing, threshold = input$threshold,
      third_molars = input$third_molars
    ))
  }, na = "NA")

  output$need <- renderTable({
    named_table(treatment_need(
      chart(), threshold = input$threshold, third_molars = input$third_molars
    ))
  }, na = "NA")

  output$eichner <- renderTable(named_table(eichner_index(chart())), na = "NA")
  output$ou <- renderTable(named_table(occlusal_units(chart())), na = "NA")
  output$fd <- renderTable(
    named_table(functional_dentition(chart())), na = "NA"
  )

  output$tidy <- renderTable(
    odontogram_table(chart(), level = input$level), na = "NA", digits = 1
  )

  output$src <- renderPrint({
    state <- loaded()
    cat("Formátum: ", switch(state$format,
      fhir = "HL7 FHIR R4 bundle (read_fhir)",
      payload = "motor-payload (read_odontogram)",
      state$format), "\n", sep = "")
    cat("Fogak: ", length(chart()$teeth), "\n", sep = "")
    cat("Forrás: ", chart_source(chart()), "\n", sep = "")
  })

  output$problems <- renderPrint({
    problems <- chart_problems(chart())
    if (length(problems) == 0L) {
      cat("Nincs eltérés a publikált sémától.\n")
    } else {
      cat(problems, sep = "\n")
    }
  })

  output$dropped <- renderPrint({
    dropped <- chart_dropped(chart())
    if (length(dropped) == 0L) {
      cat("Nem volt eldobott kulcs.\n")
    } else {
      cat(dropped, sep = "\n")
    }
  })

  output$warnings <- renderPrint({
    warnings <- loaded()$warnings
    if (length(warnings) == 0L) {
      cat("Nem volt figyelmeztetés.\n")
    } else {
      cat(warnings, sep = "\n")
    }
  })
}

shinyApp(ui, server)
