# Small UI building blocks. They compose Bootstrap utility classes; the few
# app classes they use (kb-*) are styled in inst/app/www/styles.css.

# A step's title and description, with its action on the right. The text
# wraps within its own block, so the action stays on the right on any width
# but a narrow screen, where it drops below.
page_header <- function(title, description = NULL, action = NULL) {
  div(
    class = "d-flex flex-wrap align-items-end justify-content-between gap-3 mb-4",
    div(
      class = "kb-page-header-text",
      h1(class = "kb-page-title", title),
      if (!is.null(description)) {
        div(class = "kb-lead text-body-secondary", description)
      }
    ),
    if (!is.null(action)) div(class = "flex-shrink-0", action)
  )
}

# A card with a shadcn-style heading (title, muted description, optional action).
panel <- function(
  title,
  ...,
  description = NULL,
  action = NULL,
  class = NULL,
  id = NULL
) {
  card(
    id = id,
    class = class,
    card_body(
      gap = "1rem",
      div(
        class = "d-flex align-items-start justify-content-between gap-3",
        div(
          h2(class = "kb-card-title mb-0", title),
          if (!is.null(description)) {
            div(class = "small text-body-secondary mt-1", description)
          }
        ),
        if (!is.null(action)) div(class = "flex-shrink-0", action)
      ),
      ...
    )
  )
}

# A step's numbered circle, as in the navbar: its number until the step is done,
# then a check mark (or a warning, error or busy icon). Screen readers get the state as
# hidden text; the number is hidden from them, as the step order is the tab order.
step_marker <- function(
  number,
  state = c("todo", "done", "warning", "error", "busy"),
  class = NULL
) {
  state <- match.arg(state)
  add <- function(x) paste(c("kb-step-marker", x, class), collapse = " ")
  hidden <- function(text) span(class = "visually-hidden", text)
  switch(
    state,
    # A filled disc with a tick, as in a stepper: the accent on the page, gold
    # in the navbar (.kb-step-title).
    done = span(
      class = add("kb-step-done"),
      lucide("check"),
      hidden("complete")
    ),
    warning = span(
      class = add("bg-warning text-white"),
      lucide("alert-triangle"),
      hidden("complete with warnings")
    ),
    error = span(
      class = add("bg-danger text-white"),
      lucide("x"),
      hidden("has errors")
    ),
    busy = span(
      class = add("bg-primary-subtle text-primary-emphasis"),
      lucide("loader-2", "kb-spin"),
      hidden("fitting")
    ),
    todo = span(class = add("kb-step-todo"), `aria-hidden` = "true", number)
  )
}

# One step as a row: its marker beside the step name and description, with any
# detail below them. The welcome card and the user guide list the steps this way.
step_item <- function(value, ..., small = TRUE) {
  div(
    class = "d-flex align-items-start gap-3",
    step_marker(match(value, names(steps)), class = "flex-shrink-0 mt-1"),
    div(
      class = "flex-grow-1 d-flex flex-column gap-2",
      div(
        div(class = "fw-medium", steps[[value]]),
        div(
          class = paste(
            c("text-body-secondary", if (small) "small"),
            collapse = " "
          ),
          step_description(value)
        )
      ),
      ...
    )
  )
}

# A step page: the aside (choices and statuses) beside the main content on large
# screens, and below it on small ones, so a phone shows the content first; a
# setup aside (`aside_first`) stays above it.
step_layout <- function(aside, main, aside_first = FALSE) {
  div(
    class = "row g-4",
    div(
      class = paste("col-lg-3", if (!aside_first) "order-last order-lg-first"),
      div(class = "kb-aside", aside)
    ),
    div(class = "col-lg-9", main)
  )
}

# `id` names the title, so a radio group below can be labelled by it.
sidebar_section <- function(title, ..., id = NULL) {
  div(
    class = "d-flex flex-column gap-2 mb-4",
    div(id = id, class = "kb-eyebrow text-body-secondary", title),
    ...
  )
}

notice <- function(
  icon,
  title,
  ...,
  tone = c("info", "warning", "muted"),
  action = NULL
) {
  tone <- match.arg(tone)
  box <- switch(
    tone,
    info = "bg-info-subtle border-info-subtle",
    warning = "bg-warning-subtle border-warning-subtle",
    muted = "bg-body-tertiary"
  )
  icon_class <- switch(
    tone,
    info = "text-info",
    warning = "text-warning",
    muted = "text-body-secondary"
  )
  body <- Filter(Negate(is.null), list(...))
  # With a body, the icon sits beside the title; without, it is centred on the line.
  one_line <- length(body) == 0
  div(
    class = paste(
      "d-flex gap-3 rounded-3 border p-3 small",
      if (one_line) "align-items-center" else "align-items-start",
      box
    ),
    span(
      class = if (one_line) "d-inline-flex" else "mt-1",
      lucide(icon, icon_class)
    ),
    div(
      class = "flex-grow-1 d-flex flex-column gap-1",
      div(class = "fw-medium", title),
      if (length(body) > 0) div(class = "text-body-secondary", body)
    ),
    if (!is.null(action)) div(class = "flex-shrink-0", action)
  )
}

empty_state <- function(icon, title, description, ...) {
  card(card_body(
    class = "d-flex flex-column align-items-center text-center gap-2 py-5",
    div(
      class = "kb-empty-icon bg-primary-subtle text-primary-emphasis",
      lucide(icon)
    ),
    div(class = "fw-medium mt-1", title),
    div(class = "text-body-secondary", style = "max-width: 32rem", description),
    ...
  ))
}

# icon is a Lucide icon name, or an icon already drawn with lucide().
badge <- function(text, class, icon = NULL) {
  if (is.character(icon) && !inherits(icon, "html")) {
    icon <- lucide(icon)
  }
  span(
    class = paste("badge d-inline-flex align-items-center gap-1", class),
    icon,
    text
  )
}

success_badge <- function(text, icon = "check-circle-2") {
  badge(text, "bg-success-subtle text-success-emphasis", icon)
}
warning_badge <- function(text, icon = "alert-triangle") {
  badge(text, "bg-warning-subtle text-warning-emphasis", icon)
}

# Buttons: "btn-primary" is the default variant (the next step of the run, one
# per screen), "kb-btn-soft" the soft variant (a step still to do, such as a
# model's Fit in the Models list), "btn-light border" the outline variant (any
# other action) and "btn-light" the ghost variant (a small adjustment inside a
# panel); $light is white in the theme. Each non-primary variant carries
# btn-light, which keeps Shiny's btn-default styles off the button.
# With `download = TRUE`, a link styled as the button that downloads the file
# of the downloadHandler() output `id`.
button <- function(
  id,
  label,
  icon = NULL,
  variant = c("primary", "soft", "outline", "ghost"),
  size = NULL,
  download = FALSE,
  ...
) {
  variant <- match.arg(variant)
  class <- c(
    switch(
      variant,
      primary = "btn-primary",
      soft = "btn-light kb-btn-soft",
      outline = "btn-light border",
      ghost = "btn-light"
    ),
    if (!is.null(size)) paste0("btn-", size)
  )
  if (is.character(icon) && !inherits(icon, "html")) {
    icon <- lucide(icon)
  }
  label <- span(class = "d-inline-flex align-items-center gap-2", icon, label)
  if (download) {
    return(downloadLink(
      id,
      label,
      class = paste(c("btn btn-default", class), collapse = " "),
      ...
    ))
  }
  actionButton(id, label, class = paste(class, collapse = " "), ...)
}

# A file input drawn as one outline button, without fileInput()'s box of
# the chosen file's name or its progress bar: Shiny reads any file input, and
# the page says what was loaded. The input is visually hidden inside the
# button's label, so it stays in the tab order.
file_button <- function(id, label, accept, multiple = FALSE) {
  tags$label(
    class = "btn btn-light border mb-0 flex-shrink-0 kb-file-button",
    span(
      class = "d-inline-flex align-items-center gap-2",
      lucide("upload"),
      label
    ),
    tags$input(
      id = id,
      name = id,
      type = "file",
      accept = paste(accept, collapse = ","),
      multiple = if (multiple) NA,
      class = "visually-hidden"
    )
  )
}

# A folio: folder tabs (a navset_tab()) on a grey strip, the open one joined
# to a white sheet (folio_sheet()) framed by the strip's grey. The sheets of
# the Data step and of the Help tab's Data format.
folio <- function(navset) {
  div(class = "bg-body-tertiary border rounded-3 px-2 pt-2 pb-2", navset)
}
folio_sheet <- function(...) {
  div(
    class = "d-flex flex-column gap-3 p-3 bg-light border border-top-0 rounded-bottom",
    ...
  )
}

# A status in words: the badges, the hidden text beside status icons and the
# reasons biomass is locked all use it.
status_label <- function(status) {
  if (isTRUE(status$outdated)) {
    return("Settings changed")
  }
  if (status$kind == "ready" && has_warning(status)) {
    return("Ready with warnings")
  }
  if (status$kind == "ready" && status$source == "census") {
    return("Census")
  }
  switch(
    status$kind,
    "not-used" = "Not used",
    "no-data" = "Needs data",
    "data-error" = "Data error",
    "not-fitted" = "Not fitted",
    "queued" = "Queued",
    "fitting" = "Fitting",
    "ready" = "Ready",
    "failed" = "Failed"
  )
}

# The status after a model's name, for screen readers, where only an icon shows it.
status_hidden <- function(status) {
  span(
    class = "visually-hidden",
    paste0(", ", tolower(status_label(status))),
    .noWS = "before"
  )
}

status_icon <- function(status) {
  if (isTRUE(status$outdated)) {
    return(lucide("refresh-cw", "text-warning"))
  }
  if (has_warning(status)) {
    return(lucide("alert-triangle", "text-warning"))
  }
  switch(
    status$kind,
    "not-used" = lucide("minus-circle", "text-body-secondary"),
    "no-data" = lucide("x-circle", "text-danger"),
    "data-error" = lucide("x-circle", "text-danger"),
    "not-fitted" = lucide("circle", "text-body-secondary opacity-75"),
    "queued" = lucide("clock", "text-body-secondary"),
    "fitting" = lucide("loader-2", "kb-spin text-primary"),
    "ready" = lucide("check-circle-2", "text-success"),
    "failed" = lucide("x-circle", "text-danger")
  )
}

# A fit's progress shows in the Models list banner and on the model page, so
# the fitting badge carries no percentage and does not re-render as it moves.
status_badge <- function(status) {
  label <- status_label(status)
  switch(
    status$kind,
    "not-used" = badge(
      label,
      "bg-secondary-subtle text-secondary-emphasis",
      "minus-circle"
    ),
    "no-data" = badge(label, "text-bg-danger", "x-circle"),
    "data-error" = badge(label, "text-bg-danger", "x-circle"),
    "not-fitted" = badge(
      label,
      "bg-secondary-subtle text-secondary-emphasis",
      "circle-dashed"
    ),
    "queued" = badge(label, "border text-body", "clock"),
    "fitting" = span(
      class = "badge d-inline-flex align-items-center gap-1 border border-primary-subtle text-primary",
      lucide("loader-2", "kb-spin"),
      label
    ),
    "ready" = if (isTRUE(status$outdated)) {
      warning_badge(label, "refresh-cw")
    } else if (has_warning(status)) {
      warning_badge(label)
    } else {
      success_badge(label)
    },
    "failed" = badge(label, "text-bg-danger", "x-circle")
  )
}

# A link in a step's side navigation (Models, Estimates): an icon and a label,
# with any hidden status text after it, highlighted when active.
subnav_link <- function(input_id, active, icon, label, hidden = NULL) {
  actionLink(
    input_id,
    div(
      class = "d-flex align-items-center gap-2",
      icon,
      span(class = "flex-grow-1", label, hidden)
    ),
    class = paste("nav-link py-2 px-2", if (active) "active fw-medium")
  )
}

# A model's fit control: Fit (Refit once fitted or failed) while it uses your
# data, and Cancel while it is queued or fitting; none while it has no checked
# data. Fit is disabled until the model can be fitted and while a setting is
# invalid. `model`, when given, names the model for screen readers, where
# several controls share a page.
fit_control <- function(
  fit_id,
  cancel_id,
  status,
  invalid,
  fit_label = "Fit",
  variant = "primary",
  size = NULL,
  model = NULL
) {
  if (
    !fits_here(status$source) || status$kind %in% c("no-data", "data-error")
  ) {
    return(NULL)
  }
  aria <- function(label) {
    if (!is.null(model)) sprintf("%s the %s model", label, lower_label(model))
  }
  if (is_pending_status(status)) {
    return(button(
      cancel_id,
      "Cancel",
      "x",
      "outline",
      size = size,
      `aria-label` = aria("Cancel fitting")
    ))
  }
  refit <- status$kind %in% c("ready", "failed")
  label <- if (refit) "Refit" else fit_label
  # A fit whose settings have changed is a step still to do.
  refit_variant <- if (isTRUE(status$outdated)) "soft" else "outline"
  button(
    fit_id,
    label,
    "play",
    if (refit) refit_variant else variant,
    size = size,
    disabled = !can_fit(status) || invalid,
    `aria-label` = aria(if (refit) "Refit" else "Fit")
  )
}

# "weight, size and survey"
and_list <- function(x) {
  if (length(x) < 2) {
    return(x)
  }
  paste(paste(x[-length(x)], collapse = ", "), "and", x[length(x)])
}

block_reason <- function(status) tolower(status_label(status))

# A fit's progress as "45%", padded to three digits with figure spaces (as wide
# as a digit in tabular figures), so text around it does not shift as it grows.
percent_text <- function(value) {
  paste0(
    gsub(" ", "\u2007", formatC(floor(value), width = 3), fixed = TRUE),
    "%"
  )
}

# The banner of a fit in progress, on the Models list and a model's page: an
# icon and title, a detail on the right (the percentage, the fits queued) and
# the bar. A queued fit shows a clock and no bar.
fit_progress <- function(
  title,
  detail = NULL,
  bar = NULL,
  icon = lucide("loader-2", "kb-spin text-primary")
) {
  div(
    class = "kb-progress d-flex flex-column gap-2 border rounded-3 p-3 mb-3 bg-primary-subtle border-primary-subtle",
    div(
      class = "d-flex flex-wrap align-items-center justify-content-between gap-2",
      span(
        class = "d-inline-flex align-items-center gap-2 fw-medium",
        icon,
        title
      ),
      if (!is.null(detail)) {
        span(class = "small text-body-secondary kb-tabular", detail)
      }
    ),
    bar
  )
}

progress_bar <- function(value) {
  div(
    class = "progress",
    style = "height: 0.5rem",
    role = "progressbar",
    `aria-label` = "Fitting progress",
    `aria-valuenow` = floor(value),
    `aria-valuemin` = 0,
    `aria-valuemax` = 100,
    div(class = "progress-bar", style = sprintf("width: %.1f%%", value))
  )
}

# A figure and its table as two pills, so the table is one click away rather
# than below the figure. The first pill opens first: the figure, or the table
# where `table_first` (a sheet's data).
plot_table_nav <- function(
  id,
  plot,
  table,
  selected = NULL,
  table_first = FALSE
) {
  panels <- list(
    plot = nav_panel("Plot", value = "plot", div(class = "pt-3", plot)),
    table = nav_panel("Table", value = "table", div(class = "pt-3", table))
  )
  if (table_first) {
    panels <- rev(panels)
  }
  navset_pill(id = id, selected = selected, !!!unname(panels))
}

# A Plot and Table switch for an estimate's card header: Bootstrap's radio
# button group, which Shiny reads as a radio input (`input[[id]]` is "plot" or
# "table").
view_switch <- function(id, selected = NULL) {
  selected <- selected %||% "plot"
  option <- function(value, label) {
    option_id <- paste0(id, "_", value)
    tagList(
      tags$input(
        type = "radio",
        class = "btn-check",
        name = id,
        id = option_id,
        value = value,
        autocomplete = "off",
        checked = if (value == selected) NA
      ),
      tags$label(class = "btn btn-light border", `for` = option_id, label)
    )
  }
  div(
    id = id,
    class = "shiny-input-radiogroup btn-group btn-group-sm",
    role = "radiogroup",
    `aria-label` = "View",
    option("plot", "Plot"),
    option("table", "Table")
  )
}

# Figures render at more than the 96 dpi screen default, so their text is legible;
# figure_px() scales a height in pixels at 96 dpi to match.
figure_res <- 120
figure_px <- function(px) round(px * figure_res / 96)

# A ggplot from kelpbio drawn by render_figure(), with its caption. Until it is
# first drawn, its frame holds the figure's space, as a share of its width
# (`aspect`, as render_figure()'s) or a height in pixels (`height`), and shows a
# placeholder; without either it holds a set height. `overlay` sits over the
# figure, as the arrows of panel_nav_ui() do.
figure_plot <- function(
  output_id,
  caption = NULL,
  class = NULL,
  aspect = NULL,
  height = NULL,
  overlay = NULL
) {
  # Sized by its content box, so the border adds to the figure's size, as it
  # does once the figure is drawn.
  size <- if (!is.null(height)) {
    sprintf("box-sizing: content-box; min-height: %dpx;", round(height))
  } else if (!is.null(aspect)) {
    sprintf(
      "box-sizing: content-box; aspect-ratio: %s;",
      format(1 / aspect, digits = 4)
    )
  }
  tags$figure(
    class = paste(c("d-flex flex-column gap-2 mb-0", class), collapse = " "),
    # The plot fills the frame, so the spinner sits in the middle of where the
    # figure will be. A figure being redrawn fades under its spinner, as only
    # it is out of date.
    as_fillable_container(div(
      class = paste(
        c(
          "kb-figure-frame position-relative rounded-3 border bg-white overflow-hidden",
          if (is.null(size)) "kb-figure-unsized"
        ),
        collapse = " "
      ),
      style = size,
      busyIndicatorOptions(fade_opacity = 0.3),
      div(
        class = "kb-figure-skeleton position-absolute top-0 start-0 w-100 h-100 p-3",
        `aria-hidden` = "true",
        span(
          class = "kb-figure-placeholder placeholder d-block w-100 h-100 rounded-2 bg-secondary-subtle"
        )
      ),
      plotOutput(output_id, height = "auto"),
      overlay
    )),
    if (!is.null(caption)) {
      tags$figcaption(class = "small text-body-secondary", caption)
    }
  )
}

# Renders plot() in the app's figure theme (figure_theme()) at the figure's
# width, with a height in pixels or as a share of the width (aspect); either
# can be a function, to follow other inputs.
render_figure <- function(
  plot,
  output_id,
  aspect = 0.5,
  height = NULL,
  alt = NA,
  session = getDefaultReactiveDomain()
) {
  value <- function(x) if (is.function(x)) x() else x
  width <- function() {
    session$clientData[[paste0("output_", session$ns(output_id), "_width")]]
  }
  renderPlot(
    {
      figure <- plot()
      if (inherits(figure, "ggplot")) figure + figure_theme() else figure
    },
    res = figure_res,
    alt = alt,
    # A figure in a panel that is still opening has no width to draw at; it
    # is drawn once the panel is open.
    width = function() {
      req(isTRUE(width() > 0))
      width()
    },
    height = function() {
      if (!is.null(height)) {
        return(value(height))
      }
      if (isTRUE(width() > 0)) round(width() * value(aspect)) else 400
    }
  )
}

# Pages of panels. kb_plot_predictions() draws a panel per group of the grouping
# columns not on its x-axis (as kelpbio infers it), and at most `max_facets`,
# so a figure with more panels is shown a page at a time: panel_pages() splits
# the groups into pages of that many, page_rows() keeps the rows of one page,
# and panel_nav() pages through them with arrows over the figure.
max_panels <- function() default_arg(kb_plot_predictions, "max_facets")

panel_vars <- function(predictions) {
  group_vars <- attr(predictions, "kb_group_vars")
  predictor <- attr(predictions, "kb_predictor")
  varies <- !is.null(predictor) &&
    predictor %in% names(predictions) &&
    length(unique(predictions[[predictor]])) > 1
  if (varies) group_vars else utils::head(group_vars, -1)
}

panel_keys <- function(predictions, vars) {
  do.call(
    paste,
    c(lapply(vars, function(var) as.character(predictions[[var]])), sep = ", ")
  )
}

# Each page's panels, named by its first and last; one page of NULL (every row)
# for a figure without panels. `vars` are the columns that name the panels.
panel_pages <- function(predictions, vars = panel_vars(predictions)) {
  if (length(vars) == 0) {
    return(structure(list(NULL), vars = vars))
  }
  keys <- unique(panel_keys(predictions, vars))
  pages <- unname(split(keys, ceiling(seq_along(keys) / max_panels())))
  names(pages) <- vapply(
    pages,
    function(page) {
      if (length(page) == 1) {
        page
      } else {
        sprintf("%s to %s", page[[1]], page[[length(page)]])
      }
    },
    ""
  )
  structure(pages, vars = vars)
}

page_rows <- function(predictions, pages, page) {
  if (is.null(page)) {
    return(predictions)
  }
  predictions[panel_keys(predictions, attr(pages, "vars")) %in% page, ]
}

# What the panels are named by: "Site", or "Region and year".
panel_label <- function(pages) {
  paste(vapply(attr(pages, "vars"), column_label, ""), collapse = " and ")
}

# Previous and next arrows at the sides of a figure, with the panels shown
# between them at the foot, shown while the pointer is over the figure or an
# arrow has focus (always on a touch screen); panel_nav() fills it in.
panel_nav_ui <- function(id) uiOutput(id)

panel_arrow <- function(id, icon, label, side) {
  actionButton(
    id,
    lucide(icon),
    class = sprintf(
      "kb-panel-nav btn-light border rounded-circle shadow-sm p-2 position-absolute top-50 translate-middle-y %s",
      side
    ),
    `aria-label` = label,
    title = label
  )
}

# The page shown of a figure's panels (`pages`, a reactive of panel_pages()),
# moved by the arrows of panel_nav_ui(`id`) and reset to the first when the
# pages change.
#
# The pages come from kelpbio's estimates, which take seconds to compute, so
# only the outputs and a click read them: the page chosen is kept with the
# pages it was chosen in rather than reset by an observer, and the arrows are
# updated only while shown. Otherwise every change of source or data would
# compute the estimates while their step is closed.
panel_nav <- function(
  id,
  pages,
  input = getDefaultReactiveDomain()$input,
  output = getDefaultReactiveDomain()$output,
  session = getDefaultReactiveDomain()
) {
  ns <- session$ns
  prev_id <- paste0(id, "_prev")
  next_id <- paste0(id, "_next")
  chosen <- reactiveVal(list(pages = NULL, index = 1L))
  index <- reactive({
    pages <- pages()
    if (identical(chosen()$pages, pages)) {
      min(chosen()$index, length(pages))
    } else {
      1L
    }
  })
  move <- function(step) {
    pages <- pages()
    chosen(list(
      pages = pages,
      index = min(max(index() + step, 1L), length(pages))
    ))
  }
  observeEvent(input[[prev_id]], move(-1L))
  observeEvent(input[[next_id]], move(1L))
  hidden <- reactive(
    !isFALSE(session$clientData[[paste0("output_", ns(id), "_hidden")]])
  )
  output[[id]] <- renderUI({
    pages <- pages()
    if (length(pages) < 2) {
      return(NULL)
    }
    tagList(
      panel_arrow(
        ns(prev_id),
        "chevron-left",
        "Previous panels",
        "start-0 ms-2"
      ),
      panel_arrow(ns(next_id), "chevron-right", "Next panels", "end-0 me-2"),
      span(
        class = "kb-panel-nav badge rounded-pill text-bg-light border fw-normal position-absolute bottom-0 start-50 translate-middle-x mb-2",
        `aria-live` = "polite",
        textOutput(ns(paste0(id, "_count")), inline = TRUE)
      )
    )
  })
  output[[paste0(id, "_count")]] <- renderText({
    pages <- pages()
    shown <- min(index(), length(pages))
    first <- sum(lengths(pages[seq_len(shown - 1L)])) + 1L
    last <- first + length(pages[[shown]]) - 1L
    total <- sum(lengths(pages))
    vars <- attr(pages, "vars")
    if (first == last) {
      return(sprintf("%s %d of %d", panel_label(pages), first, total))
    }
    sprintf(
      "%s %d to %d of %d",
      if (length(vars) == 1) paste0(column_label(vars), "s") else "Panels",
      first,
      last,
      total
    )
  })
  # Run after the arrows are drawn, as they are drawn again with new pages.
  observe({
    if (hidden()) {
      return()
    }
    pages()
    updateActionButton(session, prev_id, disabled = index() <= 1L)
    updateActionButton(session, next_id, disabled = index() >= length(pages()))
  })
  reactive(pages()[[min(index(), length(pages()))]])
}

# One row per component: icon, label, a muted note on the right.
status_list <- function(statuses, notes, ids = component_ids) {
  tags$ul(
    class = "list-unstyled d-flex flex-column gap-2 small mb-0",
    lapply(ids, function(id) {
      tags$li(
        class = "d-flex align-items-center gap-2",
        status_icon(statuses[[id]]),
        span(
          class = "flex-grow-1",
          label_of(id),
          status_hidden(statuses[[id]])
        ),
        span(class = "text-body-secondary", notes[[id]])
      )
    })
  )
}

# Each warning's title and what to do about it, read by the notices, the fit
# messages and the User guide's warnings section. A note (`note`) flags
# something to check in a valid fit; a warning, a fit or data that cannot be
# relied on until it is fixed.
warning_help <- list(
  convergence = list(
    title = "Convergence warning",
    advice = "Some parameters have not converged. Increase thinning (nthin) on the Settings tab, for example to 2, and refit."
  ),
  divergence = list(
    title = "Divergent transitions",
    advice = "The sampler could not explore part of the posterior. Raise adapt_delta on the Settings tab, for example to 0.99, and refit."
  ),
  fit = list(
    title = "Warning from the fit",
    advice = "Check the data and settings the warning names, and refit if you change them."
  ),
  estimate = list(
    title = "Warning from the estimate",
    advice = "Check the data the warning names."
  ),
  prior = list(
    title = "Prior sensitivity",
    note = TRUE,
    advice = "If the flagged prior was not chosen on purpose, make it less informative on the Settings tab and refit."
  ),
  outdated = list(
    title = "Settings changed since the fit",
    advice = "The results and the R script use the settings the model was fitted with. Refit the model to use the new settings."
  ),
  failed = list(
    title = "The fit failed",
    advice = "Refit the model to see its results."
  ),
  data_check = list(
    title = "The data check failed",
    advice = "Correct the sheet and upload it again."
  ),
  mismatch = list(
    title = "Site names differ across sheets",
    advice = mismatch_advice
  ),
  overlap = list(
    title = "Site-years also in the reference data",
    advice = "If they are the same surveys, their plants are fitted twice and the estimates are too precise. Remove those site-years from your sheet and upload it again."
  )
)

# The warning for a model whose data share site-years with the reference data
# of its combined source (reference_overlap()), naming the first few.
overlap_notice <- function(id, source, shared) {
  shown <- utils::head(shared, 5)
  more <- length(shared) - length(shown)
  notice(
    "alert-triangle",
    sprintf("%s: %s", label_of(id), warning_help$overlap$title),
    sprintf(
      "The %s sheet and the %s data both hold %s.",
      sheet_name(id),
      prefit_info[[prefit_reference(source)]]$name,
      if (more > 0) {
        and_list(c(shown, sprintf("%d more site-years", more)))
      } else {
        and_list(shown)
      }
    ),
    warning_help$overlap$advice,
    tone = "warning"
  )
}

# The warnings of each model in `ids`, in words: "convergence", "divergent
# transitions" and "fit" (a warning kelpbio gave while fitting) for a ready
# model, "fit failed" for a failed one.
model_warnings <- function(statuses, ids = component_ids) {
  warnings <- lapply(ids, function(id) {
    status <- statuses[[id]]
    c(
      if (status$kind == "failed") "fit failed",
      if (isTRUE(status$convergence)) "convergence",
      if (isTRUE(status$divergence)) "divergent transitions",
      if (length(status$fit_warnings) > 0) "fit"
    )
  })
  Filter(length, stats::setNames(warnings, ids))
}

# A model's warnings as a phrase, for its own estimate page: "convergence and
# divergent transitions warnings", or "fit failed".
warnings_phrase <- function(warnings) {
  if ("fit failed" %in% warnings) {
    return("fit failed")
  }
  paste(and_list(warnings), if (length(warnings) > 1) "warnings" else "warning")
}

# One line naming the models in `ids` with warnings, for the steps after Models;
# the full warnings are on each model's page. On a model's own estimate page
# (`own`), it names only the warnings. Each link is ns("open_<id>"), observed by
# observe_warning_links().
warnings_summary <- function(ns, statuses, ids = component_ids, own = FALSE) {
  warnings <- model_warnings(statuses, ids)
  if (length(warnings) == 0) {
    return(NULL)
  }
  link <- function(id, label) {
    actionLink(ns(paste0("open_", id)), label, class = "fw-normal")
  }
  title <- if (own) {
    id <- names(warnings)[[1]]
    tagList(
      sentence_case(warnings_phrase(warnings[[id]])),
      span(class = "text-body-secondary", "\u00b7"),
      link(id, "View diagnostics")
    )
  } else {
    last <- names(warnings)[[length(warnings)]]
    tagList(
      "Warnings:",
      lapply(names(warnings), function(id) {
        span(
          class = "fw-normal",
          link(id, paste(label_of(id), "model")),
          sprintf(
            "(%s)%s",
            paste(warnings[[id]], collapse = ", "),
            if (id == last) "" else ";"
          )
        )
      })
    )
  }
  notice("alert-triangle", title, tone = "warning")
}

# Opens a model's diagnostics from a link of warnings_summary().
observe_warning_links <- function(input, store) {
  lapply(component_ids, function(cid) {
    observeEvent(
      input[[paste0("open_", cid)]],
      store$open_tab(cid, "diagnostics")
    )
  })
}

# How to make one prior less informative, from its family in the fit's priors
# list, as a phrase: "reduce its rate (for example from 1 to 0.5)". The example
# halves the rate or doubles the SD: a suggested setting for the prior editor,
# not a model estimate. With a parameter, the phrase names it, for a notice that
# flags several priors.
prior_advice <- function(prior, parameter = NULL) {
  its <- if (is.null(parameter)) "its" else "the"
  action <- if (inherits(prior, "kb_prior_exponential")) {
    sprintf(
      "reduce %s rate (for example from %s to %s)",
      its,
      as.character(prior$rate),
      as.character(prior$rate / 2)
    )
  } else if (inherits(prior, "kb_prior_normal")) {
    sprintf(
      "increase %s SD (for example from %s to %s)",
      its,
      as.character(prior$sd),
      as.character(prior$sd * 2)
    )
  } else if (inherits(prior, "kb_prior_lognormal")) {
    sprintf(
      "increase %s log-scale SD (for example from %s to %s)",
      its,
      as.character(prior$sdlog),
      as.character(prior$sdlog * 2)
    )
  } else {
    "use a wider prior"
  }
  if (is.null(parameter)) action else sprintf("for %s, %s", parameter, action)
}

# "The prior for sd_year is influencing the estimate.", from kb_sensitivity() rows
# whose prior is not weak.
prior_influence <- function(flagged) {
  many <- nrow(flagged) > 1
  sprintf(
    "The %s for %s %s influencing the %s.",
    if (many) "priors" else "prior",
    and_list(flagged$term),
    if (many) "are" else "is",
    if (many) "estimates" else "estimate"
  )
}

# Advice text with "the Settings tab" as a link that opens it (settings_id).
# Built as one HTML string, so no space appears around the link.
settings_link <- function(text, settings_id) {
  parts <- strsplit(text, "the Settings tab", fixed = TRUE)[[1]]
  if (length(parts) != 2) {
    return(text)
  }
  link <- actionLink(settings_id, "the Settings tab")
  HTML(paste0(
    htmltools::htmlEscape(parts[[1]]),
    as.character(link),
    htmltools::htmlEscape(parts[[2]])
  ))
}

# A convergence or divergence warning (`warning`), its advice linking to the
# Settings tab.
# A warning kelpbio gave while fitting, as kelpbio words it.
fit_warning_notice <- function(text) {
  notice(
    "alert-triangle",
    warning_help$fit$title,
    text,
    warning_help$fit$advice,
    tone = "warning"
  )
}

estimate_warning_notice <- function(text) {
  notice(
    "alert-triangle",
    warning_help$estimate$title,
    text,
    warning_help$estimate$advice,
    tone = "warning"
  )
}

convergence_notice <- function(settings_id, warning = "convergence") {
  notice(
    "alert-triangle",
    warning_help[[warning]]$title,
    settings_link(warning_help[[warning]]$advice, settings_id),
    tone = "warning"
  )
}

# Prior sensitivity: a note for parameters whose prior is influencing their
# estimate (sensitivity_flags()), its
# advice linking to the Settings tab. priors is the fit's priors list, whose
# entries the rows' term column names.
prior_notice <- function(rows, priors, settings_id) {
  if (!prior_flagged(rows)) {
    return(NULL)
  }
  flagged <- rows[rows$term %in% sensitivity_flags(rows)$influencing, ]
  many <- nrow(flagged) > 1
  advice <- vapply(
    seq_len(nrow(flagged)),
    function(i) {
      prior_advice(priors[[flagged$term[i]]], if (many) flagged$term[i])
    },
    ""
  )
  action <- if (many) {
    sprintf(
      "Unless they were chosen on purpose, make them less informative on the Settings tab and refit: %s.",
      paste(advice, collapse = "; ")
    )
  } else {
    sprintf(
      "Unless it was chosen on purpose, %s on the Settings tab and refit.",
      advice
    )
  }
  notice(
    "info",
    warning_help$prior$title,
    settings_link(paste(prior_influence(flagged), action), settings_id),
    tone = "info"
  )
}

# Above the prior sensitivity table: a note when no prior is influential and
# the data inform every parameter, or a caution for parameters with a weak
# prior that the data do not strongly inform, whose estimates then rest
# largely on the prior. The prior warning itself is in the model page header.
data_strength_notice <- function(rows) {
  flags <- sensitivity_flags(rows)
  weak_data <- flags$weak_data
  if (length(weak_data) == 0) {
    return(NULL)
  }
  # The Summary names the parameters; this gives what to do about them.
  many <- length(weak_data) > 1
  notice(
    "info",
    sprintf(
      "%s largely on %s prior. Check that the %s reasonable; more data would narrow %s.",
      if (many) "Their estimates depend" else "Its estimate depends",
      if (many) "their" else "its",
      if (many) "priors are" else "prior is",
      if (many) "them" else "it"
    ),
    tone = "info"
  )
}

sentence_case <- function(x) paste0(toupper(substr(x, 1, 1)), substring(x, 2))

# Estimates arrive from kelpbio rounded to 3 significant figures; show them at
# 3 significant figures, with trailing zeros, without scientific notation, and
# with thousands separators from 10,000.
number_text <- function(value) {
  if (is.na(value)) {
    return("")
  }
  text <- formatC(
    value,
    digits = 3,
    format = "fg",
    flag = "#",
    big.mark = if (abs(value) >= 10000) "," else ""
  )
  sub("\\.$", "", text)
}

# A predictor value, such as a diameter, as given.
value_text <- function(value) as.character(value)


# The column definitions for `data`, each at least as wide as its name and
# values (about 8 px a character and the cell padding, up to 160 px; numbers to
# 3 significant figures, as shown), so on a narrow screen a table scrolls
# sideways rather than wrapping short values. The first column stays in view as
# it scrolls. A width or sticky setting in `columns` is kept.
fit_columns <- function(data, columns = NULL) {
  lapply(stats::setNames(nm = names(data)), function(name) {
    def <- columns[[name]] %||% reactable::colDef()
    if (is.null(def$minWidth)) {
      values <- data[[name]]
      if (is.numeric(values)) {
        values <- formatC(values, digits = 3, format = "fg")
      }
      chars <- max(
        nchar(def$name %||% name),
        nchar(as.character(values)),
        na.rm = TRUE
      )
      def$minWidth <- min(8 * chars + 24, 160)
    }
    if (name == names(data)[[1]] && is.null(def$sticky)) {
      def$sticky <- "left"
    }
    def
  })
}

# A Copy button for the text of the element with id `target`. Once the text is on
# the clipboard it sets the `copied` input to `what`, and the server confirms
# with copied_messages[[what]].
copied_messages <- c(
  citation = "Citation copied to the clipboard.",
  script = "R script copied to the clipboard."
)

copy_button <- function(target, what, aria_label) {
  onclick <- sprintf(
    "navigator.clipboard.writeText(document.getElementById('%s').innerText).then(() => Shiny.setInputValue('copied', '%s', {priority: 'event'}))",
    target,
    what
  )
  tags$button(
    type = "button",
    class = "btn btn-light border btn-sm",
    onclick = onclick,
    `aria-label` = aria_label,
    span(
      class = "d-inline-flex align-items-center gap-2",
      lucide("copy"),
      "Copy"
    )
  )
}

# Shared reactable options, so every table reads the same.
app_table <- function(
  data,
  columns = NULL,
  page_size = 10,
  row_style = NULL,
  height = "auto",
  pagination = TRUE,
  ...
) {
  reactable::reactable(
    data,
    columns = fit_columns(data, columns),
    defaultPageSize = page_size,
    pagination = pagination,
    paginationType = "simple",
    showPageInfo = TRUE,
    height = height,
    rowStyle = row_style,
    highlight = TRUE,
    outlined = TRUE,
    theme = app_table_theme,
    ...,
    language = reactable::reactableLang(
      pageInfo = "Showing {rowStart} to {rowEnd} of {rows} rows",
      pagePrevious = "\u2039",
      pageNext = "\u203a",
      pagePreviousLabel = "Previous page",
      pageNextLabel = "Next page",
      pageNumbers = "Page {page} of {pages}"
    )
  )
}
