# Models step: a sub-navigation, the hub (sources, statuses, fit queue) and one
# detail page per model (mod_model.R), switched with a hidden navset.

source_choices <- function(id, has_sheet, census = FALSE, species = "nereo") {
  options <- model_sources(id, census, species)
  labels <- vapply(options, source_label, character(1))
  if (!has_sheet) {
    labels[fits_here(options)] <- paste(
      labels[fits_here(options)],
      "(no sheet)"
    )
  }
  stats::setNames(options, labels)
}

source_select <- function(input_id, id) {
  if (length(components[[id]]$sources) == 1) {
    return(span(source_label(components[[id]]$sources)))
  }
  initial <- default_source(id, FALSE)
  selectInput(
    input_id,
    NULL,
    choices = source_choices(id, FALSE),
    selected = initial,
    selectize = FALSE,
    width = "14rem"
  ) |>
    tagAppendAttributes(class = "mb-0") |>
    tagAppendAttributes(
      .cssSelector = "select",
      `aria-label` = sprintf("Source of the %s model", lower_label(id))
    )
}

# Keeps a source select and the store in step, in both directions. A change that
# would discard fits asks first; Cancel puts the select back.
#
# Each model has two selects, on the hub and on its page (`view`). A select
# reports a value set from the server as if the user had chosen it, and over a
# slow connection that echo can cross a later choice; taken as a choice, it sends
# the two selects back and forth without end. So only the select in the open
# view takes choices, and it is sent only this model's source and only when it
# differs from what the select reported; the other select is sent every change,
# in order, and its echoes are ignored.
sync_source_select <- function(input, session, input_id, id, store, view) {
  if (length(components[[id]]$sources) == 1) {
    return()
  }
  source <- dedupe(reactive(store$sources()[[id]]))
  shown <- function() identical(isolate(store$open()), view)
  send <- function(choices = NULL) {
    updateSelectInput(
      session,
      input_id,
      choices = choices,
      selected = isolate(source())
    )
  }
  observeEvent(
    input[[input_id]],
    {
      value <- input[[input_id]]
      if (shown() && !identical(value, isolate(source()))) {
        store$confirm_reset(id, function() store$set_source(id, value), send)
      }
    },
    ignoreInit = TRUE
  )
  observeEvent(
    source(),
    {
      if (!shown() || !identical(source(), isolate(input[[input_id]]))) send()
    },
    ignoreInit = TRUE
  )
  observe({
    has_sheet <- !is.null(store$sheets()[[components[[id]]$sheet]])
    send(source_choices(id, has_sheet, store$census(), store$species()))
  })
}

mod_models_ui <- function(id) {
  ns <- NS(id)

  # The size row shows only while the run is not a census (output.census), by
  # the attribute conditionalPanel() uses, as a row cannot sit in its div.
  rows <- lapply(component_ids, function(cid) {
    tags$tr(
      `data-display-if` = if (cid == "size") "!output.census",
      `data-ns-prefix` = if (cid == "size") ns(""),
      tags$td(
        class = "ps-4",
        actionLink(
          ns(paste0("open_", cid)),
          label_of(cid),
          class = "fw-medium link-body-emphasis link-underline-opacity-0 link-underline-opacity-100-hover"
        )
      ),
      # Phones show only the model and its status; the model page has the
      # source and the fit control.
      tags$td(
        class = "d-none d-sm-table-cell",
        source_select(ns(paste0("source_", cid)), cid)
      ),
      tags$td(uiOutput(ns(paste0("status_", cid)))),
      # The fit control, then a chevron that opens the model's page.
      tags$td(
        class = "pe-4 text-end text-nowrap d-none d-sm-table-cell",
        uiOutput(ns(paste0("fit_", cid)), inline = TRUE),
        actionLink(
          ns(paste0("chevron_", cid)),
          lucide("chevron-right"),
          class = "text-body-secondary ms-2 align-middle",
          `aria-label` = sprintf("Open the %s model", lower_label(cid))
        )
      )
    )
  })
  # The models in their groups (model_groups), each under a row naming what it is for.
  names(rows) <- component_ids
  rows <- unlist(
    lapply(model_groups, function(group) {
      title <- tags$tr(tags$td(
        colspan = 4,
        class = "ps-4 py-2 bg-body-tertiary small text-body-secondary",
        span(class = "fw-medium text-body", group$label)
      ))
      c(list(title), unname(rows[group$ids]))
    }),
    recursive = FALSE
  )
  head_cell <- function(...) tags$th(class = "text-body-secondary small", ...)

  hub <- tagList(
    page_header(
      "Models",
      "Fit each model to your data, your data appended to a public dataset, or use a model pre-fit to a public dataset. Each fit runs in the background and can take several minutes, depending on data size.",
      uiOutput(ns("fit_all_ui"), inline = TRUE)
    ),
    # While fits run: the model fitting, a full-width bar and the fits queued.
    # The banner is part of the page; only its text and bar update.
    conditionalPanel(
      "output.fitting_active",
      fit_progress(
        textOutput(ns("progress_title"), inline = TRUE),
        textOutput(ns("progress_detail"), inline = TRUE),
        uiOutput(ns("progress_bar"))
      )
    ),
    conditionalPanel(
      "!output.has_data",
      ns = ns,
      empty_state(
        "file-spreadsheet",
        "Add data first",
        "Upload a workbook or use the example workbook.",
        div(
          class = "mt-2",
          button(ns("to_data"), "Go to data", variant = "outline")
        )
      )
    ),
    conditionalPanel(
      "output.has_data",
      ns = ns,
      uiOutput(ns("skipped")),
      card(
        class = "overflow-hidden",
        card_body(
          padding = 0,
          div(
            class = "table-responsive",
            tags$table(
              class = "table table-hover align-middle mb-0",
              # Fixed widths, so the columns stay put as the status badges change.
              tags$thead(tags$tr(
                head_cell(class = "ps-4", "Model"),
                head_cell(
                  class = "d-none d-sm-table-cell",
                  style = "width: 15rem",
                  with_help("Source", "prefit")
                ),
                head_cell(style = "width: 13rem", "Status"),
                head_cell(
                  class = "pe-4 d-none d-sm-table-cell",
                  style = "width: 9rem",
                  span(class = "visually-hidden", "Fit")
                )
              )),
              tags$tbody(rows)
            )
          )
        )
      ),
      uiOutput(ns("readiness"))
    )
  )

  pages <- unname(lapply(component_ids, function(cid) {
    nav_panel_hidden(cid, mod_model_ui(ns(cid), cid))
  }))

  step_layout(
    card(card_body(padding = "0.5rem", uiOutput(ns("subnav")))),
    do.call(
      navset_hidden,
      c(list(id = ns("view"), nav_panel_hidden("hub", hub)), pages)
    )
  )
}

mod_models_server <- function(id, store) {
  moduleServer(id, function(input, output, session) {
    for (cid in component_ids) {
      mod_model_server(cid, store)
    }

    observe(nav_select("view", store$open(), session = session))

    output$has_data <- reactive(store$has_data())
    outputOptions(output, "has_data", suspendWhenHidden = FALSE)
    output$census <- reactive(store$census())
    outputOptions(output, "census", suspendWhenHidden = FALSE)

    observeEvent(input$hub, store$open("hub"))
    observeEvent(input$to_data, store$go_to("data"))
    observeEvent(input$fit_all, store$fit_all())
    observeEvent(input$cancel, store$cancel_fits())
    observeEvent(input$continue, store$go_to("estimates"))

    lapply(component_ids, function(cid) {
      observeEvent(input[[paste0("open_", cid)]], store$open(cid))
      observeEvent(input[[paste0("chevron_", cid)]], store$open(cid))
      observeEvent(input[[paste0("nav_", cid)]], store$open(cid))
      observeEvent(input[[paste0("fit_model_", cid)]], store$queue_fits(cid))
      observeEvent(input[[paste0("cancel_", cid)]], store$cancel_fit(cid))
      sync_source_select(
        input,
        session,
        paste0("source_", cid),
        cid,
        store,
        view = "hub"
      )
      # Routed through dedupe(), so a change to one model re-renders only its
      # own row, not every model's.
      model_status <- dedupe(reactive(store$statuses()[[cid]]))
      invalid <- dedupe(reactive(cid %in% store$invalid()))
      # The badge, then a link only when the model needs action (status_next()).
      # An error is in full on the Data step and the model's page, so a long
      # message does not crowd the column.
      output[[paste0("status_", cid)]] <- renderUI({
        status <- model_status()
        step <- status_next(status)
        tagList(
          status_badge(status),
          if (!is.null(step)) {
            div(
              class = "small mt-1",
              actionLink(session$ns(paste0("next_", cid)), step$label)
            )
          }
        )
      })
      observeEvent(input[[paste0("next_", cid)]], {
        status <- store$statuses()[[cid]]
        step <- status_next(status)
        if (identical(step$target, "data")) {
          if (status$kind == "data-error") {
            store$view_sheet(components[[cid]]$sheet)
          } else {
            store$go_to("data")
          }
        } else {
          store$open_tab(cid, step$target)
        }
      })
      output[[paste0("fit_", cid)]] <- renderUI({
        fit_control(
          session$ns(paste0("fit_model_", cid)),
          session$ns(paste0("cancel_", cid)),
          model_status(),
          invalid(),
          variant = "soft",
          size = "sm",
          model = cid
        )
      })
    })

    output$fit_all_ui <- renderUI({
      if (!store$has_data()) {
        return(NULL)
      }
      if (!is.null(store$fitting())) {
        return(button(session$ns("cancel"), "Cancel", "x", "outline"))
      }
      plan <- store$fit_plan()
      if (length(plan$ids) > 0) {
        return(button(session$ns("fit_all"), "Fit all", "play"))
      }
      # Nothing left to fit: the next step is the estimates, as on the Data step.
      # With no estimate yet, say why Fit all has nothing to fit.
      if (store$any_estimate()) {
        return(button(
          session$ns("continue"),
          span("Continue to estimates ", lucide("arrow-right"))
        ))
      }
      span(
        class = "small text-body-secondary",
        fit_all_reason(store$statuses(), plan)
      )
    })

    output$progress_title <- renderText(sprintf(
      "Fitting the %s model",
      lower_label(req(store$fitting()))
    ))
    output$progress_detail <- renderText({
      req(store$fitting())
      queued <- sum(record_status(store$records()) == "queued")
      paste0(
        percent_text(store$progress()),
        if (queued > 0) sprintf(" \u00b7 %d queued", queued)
      )
    })
    output$progress_bar <- renderUI(progress_bar(store$progress()))

    output$skipped <- renderUI({
      skipped <- store$fit_plan()$skipped
      if (length(skipped) > 0) {
        notice(
          "sliders-horizontal",
          "Fit all skips some models",
          sprintf(
            "%s: a prior or sampler setting is invalid. Correct it on the model's Settings tab.",
            and_list(vapply(skipped, label_of, ""))
          ),
          tone = "muted"
        ) |>
          tagAppendAttributes(class = "mb-3")
      }
    })

    # The Status column says what each model needs, so only a problem across
    # models shows here.
    output$readiness <- renderUI({
      mismatches <- store$mismatches()
      overlaps <- Filter(length, store$overlaps())
      sources <- store$sources()
      notices <- c(
        if (length(mismatches) > 0) {
          list(notice(
            "alert-triangle",
            warning_help$mismatch$title,
            sprintf(
              "%s. %s",
              and_list(sprintf("\"%s\"", mismatches)),
              mismatch_advice
            ),
            tone = "warning"
          ))
        },
        lapply(names(overlaps), function(id) {
          overlap_notice(id, sources[[id]], overlaps[[id]])
        })
      )
      if (length(notices) > 0) div(class = "d-flex flex-column gap-2", notices)
    })

    output$subnav <- renderUI({
      open <- store$open()
      statuses <- store$statuses()
      tags$nav(
        class = "nav nav-pills flex-column gap-1",
        `aria-label` = "Models",
        subnav_link(
          session$ns("hub"),
          open == "hub",
          lucide("layout-list", "text-body-secondary"),
          "All models"
        ),
        tags$hr(class = "my-1"),
        lapply(seq_along(model_groups), function(i) {
          tagList(
            if (i > 1) tags$hr(class = "my-1"),
            lapply(
              intersect(model_groups[[i]]$ids, store$shown_models()),
              function(cid) {
                subnav_link(
                  session$ns(paste0("nav_", cid)),
                  open == cid,
                  status_icon(statuses[[cid]]),
                  label_of(cid),
                  status_hidden(statuses[[cid]])
                )
              }
            )
          )
        })
      )
    })
  })
}

# The action a model in the Models list needs, by its status: data to correct,
# warnings to review or a failed fit to look at. Other statuses need none: the
# defaults suit most runs, and the model's page (its name, the chevron) holds
# its settings and diagnostics for those who want them.
status_next <- function(status) {
  if (has_warning(status)) {
    return(list(label = "View warnings", target = "diagnostics"))
  }
  switch(
    status$kind,
    "data-error" = list(label = "View data", target = "data"),
    "no-data" = list(label = "Go to data", target = "data"),
    "failed" = list(label = "Details", target = "diagnostics"),
    NULL
  )
}

# Why Fit all has nothing to fit.
fit_all_reason <- function(statuses, plan) {
  if (length(plan$skipped) > 0) {
    return("Fix the settings marked in red")
  }
  own <- Filter(function(status) fits_here(status$source), statuses)
  if (all(vapply(own, function(status) status$kind == "ready", logical(1)))) {
    return("All models are fitted")
  }
  "No model can be fitted yet"
}
