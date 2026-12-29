# ===================================================================== #
#  This open-source project is publicly available at:                   #
#  https://github.com/msberends/EpiSODIC                                #
#                                                                       #
#  Licensed as GPL-v2.0.                                                #
#                                                                       #
#  Developed at the University Medical Center Groningen, and non-profit #
#  organisation Certe Medical Diagnostics & Advice, in the Netherlands. #
#                                                                       #
#  This R package is free software; you can freely use and distribute   #
#  it for both personal and commercial purposes under the terms of the  #
#  GNU General Public License version 2.0 (GNU GPL-2), as published by  #
#  the Free Software Foundation.                                        #
#                                                                       #
#  We created this package for both routine data analysis and academic  #
#  research and it was publicly released in the hope that it will be    #
#  useful, but it comes WITHOUT ANY WARRANTY OR LIABILITY.              #
# ===================================================================== #

#' The application server
#'
#' @param db_path Path to the SQLite database.
#' @param lang Session language: `"en"`, `"ar"`, `"nl"`, `"fr"`, `"de"`,
#'   `"hi"`, `"zh"`, or `"es"`, or a regional variant of
#'   one (`"en-US"`, `"es-419"`). Defaults to the `EPISODIC_LANGUAGE`
#'   environment variable, falling back to `"en"` if that is unset.
#' @return A Shiny server function.
#' @keywords internal
#' @noRd
episodic_app_server_factory <- function(db_path,
                                        lang = Sys.getenv("EPISODIC_LANGUAGE")) {
  # The taxonomy the rail reads its short names from, and the AMR
  # package's first lookup, done once as the app starts rather than by
  # whoever opens the first page.
  episodic_ov_short_name("Escherichia coli")
  function(input, output, session) {
    con <- episodic_db_connect(db_path)

    # A browser drops the connection when the tab goes to the background
    # (Safari within seconds). Without this the page greys out and needs a
    # reload; with it, the page reconnects as a new session, sends every
    # input it had, and is redrawn where it was. "force" because plain
    # runApp(), without Shiny Server, is how EpiSODIC is served.
    session$allowReconnect("force")

    # Read once per session rather than per render: the access policy is
    # a property of the deployment, and re-reading the YAML on every
    # reactive invalidation would let it change under a session halfway
    # through.
    require_login <- episodic_app_require_login()
    resume_minutes <- episodic_auth_resume_minutes()

    # Set up before anything that reads it, because `access_granted()` is
    # the gate every output below gets its data past, and a gate defined
    # after the things it guards is a gate somebody eventually forgets to
    # close.
    current_user <- episodic_app_server_auth(
      input,
      output,
      session,
      con,
      lang = lang,
      require_login = require_login,
      resume_minutes = resume_minutes
    )
    # After the sign-in logic's own end-of-session record, which needs it:
    # session-end callbacks run in the order they are registered.
    session$onSessionEnded(function() {
      if (DBI::dbIsValid(con)) DBI::dbDisconnect(con)
    })

    # The one place the anonymous-access policy is decided. Everything
    # that would put surveillance data on the page is behind it, and what
    # it gates is whether that data is *computed and sent at all* - never
    # whether it is hidden once sent. See
    # `episodic_app_access_granted()`.
    access_granted <- shiny::reactive({
      episodic_app_access_granted(require_login, current_user())
    })

    view <- shiny::reactiveVal("outbreaks")
    # Checked against the screens that exist rather than trusted: any
    # client can set any input, and a view id naming no screen would
    # leave the shell showing none of them.
    shiny::observeEvent(input$nav_view, {
      if (!isTRUE(input$nav_view %in% episodic_app_views())) {
        return(invisible(NULL))
      }
      view(input$nav_view)
    })

    # Bumped by every write action (episodic_app_server_assessment_actions()'s
    # refresh()) so read models with no other reason to invalidate - the
    # rail's own open-cluster list, the Archief screen - notice a
    # classification, closure or mute happened even while the user never
    # leaves the view that triggered it.
    db_version <- shiny::reactiveVal(0)
    db_touch <- function() db_version(db_version() + 1)

    # Deliberately not gated on `view()`. A reactive is lazy, so this
    # costs nothing until the rail (or the selection observer below)
    # asks for it; gating it on the view as well made *leaving* the
    # outbreaks screen and coming back invalidate the whole open-cluster
    # list, so every return from the Archive or the Pathogen screen
    # rebuilt it from the database before anything could be drawn.
    open_clusters <- shiny::reactive({
      db_version()
      shiny::req(access_granted())
      episodic_app_open_clusters(con, lang = lang)
    })

    selected_cluster_id <- shiny::reactiveVal(NULL)
    # Bumped by `episodic_app_server_notes()` on a successful save, purely
    # to invalidate `output$notes_pane` below - the rest of the dossier
    # (several panels of which are plots) has no reason to redraw just
    # because a note changed, unlike a cluster selection change.
    notes_version <- shiny::reactiveVal(0L)
    # Fills the dossier pane on first load, and moves on when whatever was
    # selected has genuinely gone. "Not in the *open* list" is a
    # different and too-broad condition: the Pathogen screen links to
    # clusters by id and most of the ones it lists are closed, so that
    # rule would silently redirect every such link to the top of the
    # rail. A cluster that closes while you are reading it also has no
    # business disappearing out from under you - the state chip says it
    # closed, which is the answer you were looking for.
    #
    # Merged-away clusters are the real exception: their cases now belong
    # to the surviving cluster, so their dossier is stale rather than
    # merely closed, and that is what still forces a re-selection.
    #
    # The very first selection is made after the page has been sent
    # rather than inside the flush that builds it. Made inside it, the
    # shell and the rail wait for the first dossier - its density
    # baseline, its completion curve, its Rt fit - before anything at all
    # reaches the screen; made after it, they arrive at once and the
    # dossier fills in on the next flush. A selection that got there
    # first (a `?cluster=` link, or a click) is left alone.
    shiny::observeEvent(open_clusters(), {
      ids <- open_clusters()$cluster_id
      if (length(ids) == 0) {
        return()
      }
      current <- selected_cluster_id()
      if (is.null(current)) {
        session$onFlushed(
          function() {
            if (is.null(shiny::isolate(selected_cluster_id()))) {
              selected_cluster_id(ids[1])
            }
          },
          once = TRUE
        )
      } else if (!episodic_app_cluster_viewable(con, current)) {
        selected_cluster_id(ids[1])
      }
    })
    shiny::observeEvent(
      input$rail_select,
      selected_cluster_id(input$rail_select)
    )

    # Deep link from any cluster table (see `R/app_cluster_table.R`).
    # Setting the selection before the view means the dossier pane has
    # its cluster ready by the time the outbreaks view renders, and the
    # observer above will leave it alone whichever order the two land in.
    shiny::observeEvent(input$open_cluster, {
      requested <- as.integer(input$open_cluster)
      if (!episodic_app_cluster_viewable(con, requested)) {
        return(invisible(NULL))
      }
      cluster_scale <- episodic_app_cluster_scale(con, requested)
      if (identical(cluster_scale, "epidemic")) {
        selected_epidemic_id(requested)
        view("epidemics")
      } else {
        selected_cluster_id(requested)
        view("outbreaks")
      }
    })

    # The rail header's open-by-number box. Unlike every other way a
    # cluster is opened, this one is a number a person typed, so an id
    # that resolves to nothing is answered rather than ignored - they
    # are owed the difference between "no such cluster" and a dashboard
    # that did nothing when they pressed a button.
    shiny::observeEvent(input$rail_open_cluster, {
      shiny::req(access_granted())
      requested <- suppressWarnings(as.integer(input$rail_open_cluster))
      if (is.na(requested) || !episodic_app_cluster_viewable(con, requested)) {
        shiny::showNotification(
          episodic_tr(
            "rail.open_not_found",
            ref = episodic_object_ref(
              input$rail_open_cluster,
              "outbreak",
              lang = lang
            ),
            lang = lang
          ),
          type = "warning"
        )
        return(invisible(NULL))
      }
      cluster_scale <- episodic_app_cluster_scale(con, requested)
      if (identical(cluster_scale, "epidemic")) {
        selected_epidemic_id(requested)
        view("epidemics")
      } else {
        selected_cluster_id(requested)
        view("outbreaks")
      }
    })

    # The same deep link from outside the app: `?cluster=123` opens that
    # cluster's dossier on load. It is what makes the id in a
    # notification a link somebody can follow (see
    # `episodic_notify_cluster_url()`) rather than a reference they have
    # to go and find in the queue. An id that names nothing viewable is
    # ignored rather than blanking the screen - a link from an old email
    # to a cluster since merged away should land on the queue, not on an
    # error.
    session$onFlushed(
      function() {
        # onFlushed's callback runs outside any reactive consumer, but
        # clientData's fields are themselves reactive values - reading
        # url_search here needs isolate() or it throws "Can't access
        # reactive value ... outside of reactive consumer". isolate() is
        # also the right call, not observe(): this reads the query string
        # once on initial load (once = TRUE) and must not re-fire if it
        # changes later.
        requested <- shiny::isolate(episodic_app_url_cluster_id(
          session$clientData$url_search
        ))
        if (is.null(requested)) {
          return()
        }
        if (!episodic_app_cluster_viewable(con, requested)) {
          return()
        }
        cluster_scale <- episodic_app_cluster_scale(con, requested)
        if (identical(cluster_scale, "epidemic")) {
          selected_epidemic_id(requested)
          view("epidemics")
        } else {
          selected_cluster_id(requested)
          view("outbreaks")
        }
      },
      once = TRUE
    )

    streams_page <- shiny::reactiveVal(1L)
    shiny::observeEvent(
      input$streams_page_select,
      streams_page(input$streams_page_select)
    )
    # The Activity screen's category chips, held the same way the
    # archive's level chips are: the chip carries the next full
    # selection, the server holds it, and the next render redraws every
    # chip from it (see `episodic_ui_multi_picker()`).
    activity_categories <- shiny::reactiveVal(character(0))
    shiny::observeEvent(input$activity_category_filter, {
      v <- input$activity_category_filter
      activity_categories(
        if (!nzchar(v)) character(0) else strsplit(v, ",", fixed = TRUE)[[1]]
      )
    })

    # Pathogen screen selection. Held here rather than derived from the
    # inputs at render time so that switching away to a cluster dossier
    # and back does not silently reset the pathogen and period an
    # epidemiologist was part-way through reading.
    pathogen_selected <- shiny::reactiveVal(NULL)
    pathogen_period <- shiny::reactiveVal("year_current")
    pathogen_range <- shiny::reactiveVal(list(from = NULL, to = NULL))
    pathogen_curve_scale <- shiny::reactiveVal("linear")
    shiny::observeEvent(input$pathogen_curve_scale, {
      # The value comes from the browser: anything but a known scale is
      # refused here rather than handed to the chart to fail on.
      shiny::req(
        is.character(input$pathogen_curve_scale),
        length(input$pathogen_curve_scale) == 1,
        input$pathogen_curve_scale %in% episodic_chart_y_scales
      )
      pathogen_curve_scale(input$pathogen_curve_scale)
    })
    shiny::observeEvent(
      input$pathogen_select,
      pathogen_selected(input$pathogen_select)
    )
    shiny::observeEvent(input$pathogen_period, {
      pathogen_period(input$pathogen_period)
      if (!identical(input$pathogen_period, "custom")) {
        pathogen_range(list(from = NULL, to = NULL))
      }
    })
    shiny::observeEvent(input$pathogen_custom_range, {
      # Picking dates *is* the request to use them, so this selects the
      # custom period rather than requiring a separate click on it.
      pathogen_range(list(
        from = input$pathogen_custom_range$from,
        to = input$pathogen_custom_range$to
      ))
      pathogen_period("custom")
    })

    output$auth_control <- shiny::renderUI({
      episodic_ui_auth_control(current_user(), lang = lang)
    })

    # The navigation is a map of what there is to read, and the status
    # strip carries the last run's outcome and completeness. Neither is a
    # cluster, and both are withheld from a visitor who may see nothing.
    #
    # The five links are the same for every reader (the admin-only
    # Settings screen is reached from the Instance screen, which gates it
    # there), and which one is lit is not in this markup at all, so a
    # navigation never touches it. It renders again only when the open
    # outbreaks or epidemics change, for the counts beside their links:
    # the same two lists the rails are drawn from, so no extra read.
    output$nav_links <- shiny::renderUI({
      if (!access_granted()) {
        return(NULL)
      }
      episodic_ui_nav_links(
        lang = lang,
        counts = list(
          outbreaks = nrow(open_clusters()),
          epidemics = nrow(open_epidemics())
        )
      )
    })

    # The authoritative half of the navigation state. The click has
    # already moved the highlight and the screen with no round trip in
    # it; this says which view the server actually settled on, whether
    # that was the click's doing or a cluster table row, a `?cluster=`
    # link or the open-by-number box. Both go through the same function
    # in `episodic-nav.js` and this one lands last, so the two cannot
    # end up disagreeing.
    shiny::observeEvent(view(), {
      session$sendCustomMessage(
        "episodic_view",
        list(view = view(), nav = episodic_app_nav_group(view()))
      )
    })

    # The same contract for the rail's own highlight, which the
    # stylesheet cannot derive: a cluster id is not known when the
    # stylesheet is written. An id that names no row in the rail marks no
    # row, which is the honest answer for a closed cluster opened from
    # the Pathogen screen - `output$pane_label` is what names it.
    shiny::observeEvent(
      selected_cluster_id(),
      session$sendCustomMessage(
        "episodic_outbreak",
        list(outbreak = selected_cluster_id())
      ),
      ignoreNULL = FALSE
    )

    # Which cluster the phone-tier segmented control's other two segments
    # refer to. Gated in its own right, like every output that reads
    # surveillance data.
    output$pane_label <- shiny::renderUI({
      if (!access_granted()) {
        return(NULL)
      }
      cluster_id <- selected_cluster_id()
      if (is.null(cluster_id)) {
        return(NULL)
      }
      episodic_ui_pane_label(con, cluster_id, lang = lang)
    })

    output$status_strip <- shiny::renderUI({
      if (!access_granted()) {
        return(NULL)
      }
      episodic_ui_status_strip(episodic_app_status(con), lang = lang)
    })

    # Every screen is in the page all the time and one of them is shown
    # (see `episodic_app_ui()`); each is its own output so that Shiny can
    # suspend the ones that are hidden. That is what makes a navigation
    # cost nothing: a screen is built the first time it is looked at, and
    # coming back to it re-runs nothing unless its data changed in the
    # meantime.
    #
    # Each returns NULL to a visitor who may see nothing, so that the
    # reads below never happen and nothing they would return is
    # serialised into the page. `output$locked_screen` is what such a
    # visitor sees instead.
    output$locked_screen <- shiny::renderUI({
      if (access_granted()) {
        return(NULL)
      }
      episodic_ui_locked_screen(lang = lang)
    })

    # Which of the two states the page is in. The locked screen and the
    # screens it stands in for are both in the page; this is what says
    # which is shown. Server-owned because the access decision is, and
    # sent for the initial state as well as every change - a session
    # starts out showing the app, so a locked one has to be told.
    shiny::observeEvent(
      access_granted(),
      session$sendCustomMessage(
        "episodic_access",
        list(access = if (isTRUE(access_granted())) "open" else "locked")
      ),
      ignoreNULL = FALSE
    )

    output$streams_screen <- shiny::renderUI({
      if (!access_granted()) {
        return(NULL)
      }
      episodic_ui_streams_screen(
        episodic_app_streams_screen(con, page = streams_page(), lang = lang),
        lang = lang
      )
    })

    output$activity_screen <- shiny::renderUI({
      if (!access_granted()) {
        return(NULL)
      }
      episodic_ui_activity_screen(
        episodic_app_activity_log(
          con,
          lang = lang,
          user = current_user(),
          category = activity_categories()
        ),
        selected_categories = activity_categories(),
        lang = lang
      )
    })

    # Computed apart from the rendering, so switching the curve's y axis
    # redraws the screen without reading the pathogen's cases again.
    pathogen_screen_data <- shiny::reactive({
      range <- pathogen_range()
      episodic_app_pathogen_screen(
        con,
        pathogen = pathogen_selected(),
        period = pathogen_period(),
        from = range$from,
        to = range$to,
        lang = lang
      )
    })

    # The earlier Pathogen screen, read from the cases: shown in the main
    # pane until a run has summarised the pathogens.
    output$pathogen_screen <- shiny::renderUI({
      if (!access_granted()) {
        return(NULL)
      }
      episodic_ui_pathogen_screen(
        pathogen_screen_data(),
        lang = lang,
        curve_scale = pathogen_curve_scale()
      )
    })

    # -- Pathogens screen ---------------------------------------------------

    # Every pathogen the last run summarised, read once per database
    # change; `NULL` until a run has written the summaries, or when they
    # were written under another geography.
    pv_config <- tryCatch(episodic_config_resolve(), error = function(e) NULL)
    pathogens_data <- shiny::reactive({
      db_version()
      shiny::req(access_granted())
      episodic_app_pathogens(con, geography = episodic_geography_config(pv_config))
    })

    selected_pathogen_id <- shiny::reactiveVal(NULL)
    pathogen_view_period <- shiny::reactiveVal(NULL)
    shiny::observeEvent(pathogens_data(), {
      ids <- pathogens_data()$pathogens$stream_id
      if (!isTRUE(selected_pathogen_id() %in% ids)) {
        selected_pathogen_id(episodic_pv_default(pathogens_data()))
        pathogen_view_period(NULL)
      }
    })
    shiny::observeEvent(input$pathogen_view_select, {
      requested <- suppressWarnings(as.integer(input$pathogen_view_select))
      # Any client can send any value: only a summarised pathogen is
      # opened, and it opens on its own default period.
      if (isTRUE(requested %in% pathogens_data()$pathogens$stream_id) &&
        !identical(requested, selected_pathogen_id())) {
        selected_pathogen_id(requested)
        pathogen_view_period(NULL)
      }
    })
    shiny::observeEvent(
      selected_pathogen_id(),
      session$sendCustomMessage(
        "episodic_pathogen_view",
        list(pathogen = selected_pathogen_id())
      ),
      ignoreNULL = FALSE
    )
    shiny::observeEvent(input$pathogen_view_period, {
      p <- input$pathogen_view_period
      if (isTRUE(p$kind %in% names(episodic_pv_periods))) {
        pathogen_view_period(p)
      }
    })

    pv_model <- shiny::reactive({
      shiny::req(access_granted())
      id <- selected_pathogen_id()
      shiny::req(!is.null(id))
      episodic_pv_model(con, id, pathogens_data(), pathogen_view_period(), lang = lang, config = pv_config %||% episodic_config_resolve())
    })

    output$pathogen_rail_pane <- shiny::renderUI({
      if (!access_granted()) {
        return(NULL)
      }
      data <- pathogens_data()
      if (is.null(data)) {
        return(NULL)
      }
      episodic_ui_pv_rail(data, lang = lang)
    })

    output$pathogen_main_pane <- shiny::renderUI({
      if (!access_granted()) {
        return(NULL)
      }
      if (is.null(pathogens_data())) {
        return(shiny::tags$div(class = "episodic-pv-legacy", shiny::uiOutput("pathogen_screen")))
      }
      m <- pv_model()
      if (is.null(m)) {
        return(shiny::tags$p(class = "episodic-panel-empty", episodic_tr("pv.rail.empty", lang = lang)))
      }
      episodic_ui_pv_main(m, lang = lang)
    })

    output$pathogen_side_pane <- shiny::renderUI({
      if (!access_granted() || is.null(pathogens_data())) {
        return(NULL)
      }
      m <- pv_model()
      if (is.null(m)) {
        return(NULL)
      }
      episodic_ui_pv_side(m, lang = lang)
    })

    output$pathogen_pane_label <- shiny::renderUI({
      if (!access_granted()) {
        return(NULL)
      }
      p <- pathogens_data()$pathogens
      if (is.null(p)) {
        return(NULL)
      }
      episodic_pv_name_html(p$short[match(selected_pathogen_id(), p$stream_id)])
    })

    # Rt, the map, the tests and the detection settings are the earlier
    # screen's panels, read from the cases, so only when one is opened.
    pathogen_tab <- shiny::reactiveVal(NULL)
    shiny::observeEvent(input$pathogen_tab, {
      if (isTRUE(input$pathogen_tab %in% c("rt", "map", "tests", "settings"))) {
        pathogen_tab(input$pathogen_tab)
      }
    })
    pv_legacy <- shiny::reactive({
      m <- pv_model()
      shiny::req(!is.null(m))
      episodic_app_pathogen_screen(
        con,
        pathogen = m$pathogen$pathogen,
        period = m$period$id,
        from = m$period$from,
        to = m$period$to,
        lang = lang
      )
    })
    output$pathogen_tab_panel <- shiny::renderUI({
      tab <- pathogen_tab()
      shiny::req(!is.null(tab))
      screen <- pv_legacy()
      switch(tab,
        rt = episodic_ui_pathogen_rt_panel(screen, lang = lang),
        map = episodic_ui_pathogen_geo_panel(screen, lang = lang),
        tests = episodic_ui_pathogen_denominator_panel(screen, lang = lang),
        settings = episodic_ui_pathogen_config_panel(screen, lang = lang)
      )
    })

    output$performance_screen <- shiny::renderUI({
      if (!access_granted()) {
        return(NULL)
      }
      episodic_ui_performance_screen(
        episodic_app_performance(con, lang = lang),
        lang = lang
      )
    })

    output$info_screen <- shiny::renderUI({
      if (!access_granted()) {
        return(NULL)
      }
      episodic_ui_info_screen(
        con,
        current_user = current_user(),
        lang = lang
      )
    })

    output$instance_screen <- shiny::renderUI({
      if (!access_granted()) {
        return(NULL)
      }
      db_version()
      episodic_ui_instance_screen(
        episodic_app_instance(con, lang = lang),
        current_user = current_user(),
        lang = lang
      )
    })

    # Deliberately not dependent on selected_cluster_id(): the rail's own
    # HTML only needs to change when the open-cluster list itself changes,
    # not on every click. If it re-rendered on selection too, the whole
    # rail's DOM (and with it, its scroll position) would be replaced on
    # every click - the row's own `aria-current`, written client-side by
    # `episodic-nav.js`, carries the highlight instead.
    output$rail_pane <- shiny::renderUI({
      # Gated in its own right, not only through the clusters screen
      # being hidden: a hidden output is a suspended output rather than
      # an absent one, and a suspension is a performance property, not
      # an access one.
      if (!access_granted()) {
        return(NULL)
      }
      # current_user() deliberately not isolated (unlike selected_cluster_id()
      # above it): the bulk-select checkboxes and action bar are gated on
      # being signed in, so they need to appear/disappear immediately on
      # sign-in/out, matching dossier_pane's own choice below for the same
      # reason.
      episodic_ui_ov_rail(
        episodic_ov_rail_data(con, open_clusters()),
        lang = lang,
        current_user = current_user()
      )
    })

    # The expensive part of drawing a cluster, built once per selection
    # and handed to both panes that need it. The dossier, its own
    # settings panel and the assessment rail each used to build their
    # own, so opening one cluster ran the density baseline, the
    # denominator series, the demography baseline, the completion curve
    # and the Rt fit three times over. `db_version()` is read so the
    # object is rebuilt after any write, rather than serving a
    # classification or closure from before it.
    cluster_object <- shiny::reactive({
      shiny::req(access_granted())
      cluster_id <- selected_cluster_id()
      shiny::req(!is.null(cluster_id))
      db_version()
      episodic_cluster_object(con, cluster_id, lang = lang)
    })

    # What the Outbreaks screen shows of the selected outbreak, read in
    # one pass and shared by the main pane and the assessment pane. Not
    # `cluster_object()` above, which the panels in the other tabs still
    # need, and which is only built when one of those tabs is opened.
    ov_model <- shiny::reactive({
      shiny::req(access_granted())
      cluster_id <- selected_cluster_id()
      shiny::req(!is.null(cluster_id))
      db_version()
      episodic_ov_model(con, cluster_id, open = open_clusters(), lang = lang)
    })

    # The tab the main pane shows, beyond the two it draws itself. Back
    # to the overview for every outbreak opened.
    ov_tab <- shiny::reactiveVal("overview")
    shiny::observeEvent(selected_cluster_id(), ov_tab("overview"))
    shiny::observeEvent(input$ov_tab, ov_tab(input$ov_tab$tab))

    report_href <- episodic_app_report_href(
      session,
      con,
      current_user = current_user,
      lang = lang
    )

    output$dossier_pane <- shiny::renderUI({
      if (!access_granted()) {
        return(NULL)
      }
      cluster_id <- selected_cluster_id()
      current_user() # re-render on sign in/out (line list lock, classification form)
      if (is.null(cluster_id)) {
        return(shiny::tags$p(episodic_tr("rail.empty", lang = lang)))
      }
      episodic_ui_ov_main(ov_model(), lang = lang)
    })

    # The line list as a file: for whoever may see it on the screen.
    linelist_download <- function(extension, type, write) {
      shiny::downloadHandler(
        filename = function() {
          paste0("line-list-", episodic_object_ref(selected_cluster_id(), "outbreak", lang = lang), ".", extension)
        },
        contentType = type,
        content = function(file) {
          cluster_id <- selected_cluster_id()
          if (!access_granted() || is.null(current_user()) || is.null(cluster_id)) {
            stop("Sign in to download a line list.", call. = FALSE)
          }
          write(episodic_app_line_list_table(con, cluster_id), file)
        }
      )
    }
    output$linelist_xlsx <- linelist_download(
      "xlsx",
      "application/vnd.openxmlformats-officedocument.spreadsheetml.sheet",
      function(line_list, file) {
        if (!episodic_excel_available()) {
          stop(episodic_tr("panel.linelist.download_no_excel", lang = lang), call. = FALSE)
        }
        episodic_line_list_xlsx(line_list, file, lang = lang)
      }
    )
    output$linelist_csv <- linelist_download("csv", "text/csv", function(line_list, file) {
      utils::write.csv(line_list, file, row.names = FALSE, na = "", fileEncoding = "UTF-8")
    })

    # The tabs that hold the dossier's earlier panels, each built only
    # once it is opened: the panels need `cluster_object()`, which is
    # what made opening an outbreak slow.
    output$ov_tab_panel <- shiny::renderUI({
      if (!access_granted()) {
        return(NULL)
      }
      cluster_id <- selected_cluster_id()
      tab <- ov_tab()
      if (is.null(cluster_id) || tab %in% c("overview", "context")) {
        return(NULL)
      }
      user <- current_user()
      # A finished report render touches the database version: the
      # report tab then redraws with the new version listed.
      if (identical(tab, "report")) db_version()
      switch(tab,
        linelist = if (is.null(user)) {
          episodic_ui_linelist_locked_panel(lang = lang)
        } else {
          episodic_ui_linelist_panel(con, cluster_id, cluster_object(), lang = lang)
        },
        places = shiny::tagList(
          episodic_ui_geo_panel(cluster_object(), lang = lang),
          episodic_ui_places_panel(con, cluster_id, cluster_object(), lang = lang),
          episodic_ui_related_panel(con, cluster_id, lang = lang),
          episodic_ui_similar_clusters_panel(con, cluster_id, lang = lang)
        ),
        report = episodic_ui_report_panel(
          con,
          cluster_id,
          user,
          lang = lang,
          report_href = report_href
        ),
        settings = episodic_ui_settings_panel(con, cluster_id, lang = lang, obj = cluster_object()),
        NULL
      )
    })

    # The trend, Rt and positivity panels, at the end of the overview and
    # only once asked for, for the same reason.
    ov_more_open <- shiny::reactiveVal(FALSE)
    shiny::observeEvent(selected_cluster_id(), ov_more_open(FALSE))
    shiny::observeEvent(input$ov_more, ov_more_open(TRUE))
    output$ov_more <- shiny::renderUI({
      if (!access_granted() || is.null(selected_cluster_id())) {
        return(NULL)
      }
      if (!ov_more_open()) {
        return(shiny::tags$button(
          type = "button",
          class = "episodic-ov-add-note",
          onclick = "Shiny.setInputValue('ov_more', Date.now(), {priority: 'event'})",
          episodic_tr("ov.more.show", lang = lang)
        ))
      }
      obj <- cluster_object()
      shiny::tagList(
        episodic_ui_trend_panel(con, obj, lang = lang),
        episodic_ui_rt_panel(obj, lang = lang),
        episodic_ui_denominator_panel(obj, lang = lang)
      )
    })

    output$notes_pane <- shiny::renderUI({
      if (!access_granted()) {
        return(NULL)
      }
      cluster_id <- selected_cluster_id()
      notes_version() # invalidate on save, without touching dossier_pane
      user <- current_user()
      if (is.null(cluster_id)) {
        return(NULL)
      }
      episodic_ui_notes_panel(con, cluster_id, user, lang = lang)
    })

    output$assessment_pane <- shiny::renderUI({
      if (!access_granted()) {
        return(NULL)
      }
      cluster_id <- selected_cluster_id()
      user <- current_user()
      if (is.null(cluster_id)) {
        return(NULL)
      }
      notes_version()
      plugins_version()
      m <- ov_model()
      can_assess <- episodic_user_is_epidemiologist(user)
      plugins <- if (can_assess) {
        tryCatch(
          episodic_plugins_runnable(
            episodic_plugins(episodic_config_resolve(), episodic_plugin_dir()),
            "button",
            "outbreak"
          ),
          error = function(e) list()
        )
      } else {
        list()
      }
      episodic_ui_ov_assessment(
        m,
        episodic_ov_record(con, m, plugins = plugins, lang = lang),
        can_assess = can_assess,
        lang = lang
      )
    })

    # -- Epidemics screen --------------------------------------------------

    open_epidemics <- shiny::reactive({
      db_version()
      shiny::req(access_granted())
      episodic_app_open_epidemics(con, lang = lang)
    })

    selected_epidemic_id <- shiny::reactiveVal(NULL)
    shiny::observeEvent(open_epidemics(), {
      ids <- open_epidemics()$cluster_id
      if (length(ids) == 0) {
        return()
      }
      if (!isTRUE(selected_epidemic_id() %in% ids)) {
        selected_epidemic_id(ids[1])
      }
    })
    # One input for both ways an epidemic is opened: a row in the
    # epidemic rail, and a "During E-123" chip on an outbreak's dossier.
    # The view is set either way rather than only for the chip - from the
    # rail it is already "epidemics", so setting it again invalidates
    # nothing and sends nothing, and there is no second input, no second
    # attribute and no rule about which of them applies where.
    shiny::observeEvent(input$epidemic_select, {
      requested <- suppressWarnings(as.integer(input$epidemic_select))
      # An id naming nothing viewable leaves the screen as it is, for the
      # reason `open_cluster` above does: the dossier pane has no empty
      # state for an epidemic that is not there.
      if (!episodic_app_cluster_viewable(con, requested)) {
        return(invisible(NULL))
      }
      selected_epidemic_id(requested)
      view("epidemics")
    })

    # The epidemic rail's own highlight, and on the phone tier which
    # epidemic the segmented control's other two segments refer to. The
    # same contract as `episodic_outbreak` above, on an attribute of its
    # own: both screens hold a selection at once.
    shiny::observeEvent(
      selected_epidemic_id(),
      session$sendCustomMessage(
        "episodic_epidemic",
        list(epidemic = selected_epidemic_id())
      ),
      ignoreNULL = FALSE
    )

    output$epidemic_pane_label <- shiny::renderUI({
      if (!access_granted()) {
        return(NULL)
      }
      eid <- selected_epidemic_id()
      if (is.null(eid)) {
        return(NULL)
      }
      episodic_ui_pane_label(con, eid, lang = lang)
    })

    # What the Epidemics screen shows of the selected epidemic, read in
    # one pass and shared by the main pane, its tabs and the assessment
    # pane.
    ev_model <- shiny::reactive({
      shiny::req(access_granted())
      eid <- selected_epidemic_id()
      shiny::req(!is.null(eid))
      db_version()
      episodic_ev_model(con, eid, open = open_epidemics(), lang = lang)
    })

    # Deliberately not dependent on selected_epidemic_id(), for the
    # reason output$rail_pane is not dependent on selected_cluster_id():
    # the row's own `aria-current`, written client-side by
    # `episodic-nav.js`, carries the highlight, and re-rendering the rail
    # on every click would replace its DOM and its scroll position.
    output$epidemic_rail_pane <- shiny::renderUI({
      if (!access_granted()) {
        return(NULL)
      }
      episodic_ui_ov_rail(
        episodic_ev_rail_data(con, open_epidemics(), lang = lang),
        lang = lang,
        current_user = current_user(),
        kind = "epidemic"
      )
    })

    output$epidemic_dossier_pane <- shiny::renderUI({
      if (!access_granted()) {
        return(NULL)
      }
      eid <- selected_epidemic_id()
      if (is.null(eid)) {
        return(shiny::tags$p(
          class = "episodic-panel-empty",
          episodic_tr("epidemics.rail_empty", lang = lang)
        ))
      }
      episodic_ui_ev_main(ev_model(), lang = lang)
    })

    # The tab the main pane shows beyond the two it draws itself, back
    # to the overview for every epidemic opened; each is built only once
    # it is opened.
    ev_tab <- shiny::reactiveVal("overview")
    shiny::observeEvent(selected_epidemic_id(), ev_tab("overview"))
    shiny::observeEvent(input$ev_tab, ev_tab(input$ev_tab$tab))
    output$ev_tab_panel <- shiny::renderUI({
      if (!access_granted()) {
        return(NULL)
      }
      eid <- selected_epidemic_id()
      tab <- ev_tab()
      if (is.null(eid) || tab %in% c("overview", "seasons")) {
        return(NULL)
      }
      m <- ev_model()
      if (identical(tab, "report")) db_version()
      switch(tab,
        rt = shiny::tagList(
          episodic_ui_epidemic_rt_panel(m, lang = lang),
          episodic_ui_epidemic_outlook_panel(m, lang = lang),
          episodic_ui_epidemic_denominator_panel(m, lang = lang)
        ),
        map = shiny::tagList(
          episodic_ui_epidemic_geo_panel(m, lang = lang),
          episodic_ui_epidemic_care_line_panel(m, lang = lang),
          episodic_ui_epidemic_institutions_panel(m, lang = lang),
          episodic_ui_epidemic_during_panel(m, lang = lang)
        ),
        report = episodic_ui_report_panel(
          con,
          eid,
          current_user(),
          lang = lang,
          report_href = report_href
        ),
        settings = episodic_ui_settings_panel(
          con,
          eid,
          lang = lang,
          obj = m,
          scale = "epidemic"
        ),
        NULL
      )
    })

    output$epidemic_assessment_pane <- shiny::renderUI({
      if (!access_granted()) {
        return(NULL)
      }
      eid <- selected_epidemic_id()
      user <- current_user()
      if (is.null(eid)) {
        return(NULL)
      }
      notes_version()
      plugins_version()
      m <- ev_model()
      can_assess <- episodic_user_is_epidemiologist(user)
      plugins <- if (can_assess) {
        tryCatch(
          episodic_plugins_runnable(
            episodic_plugins(episodic_config_resolve(), episodic_plugin_dir()),
            "button",
            "epidemic"
          ),
          error = function(e) list()
        )
      } else {
        list()
      }
      episodic_ui_ov_assessment(
        m,
        episodic_ov_record(con, m, plugins = plugins, lang = lang),
        can_assess = can_assess,
        lang = lang
      )
    })

    # The epidemic form's submit. Its own input rather than
    # `assess_submit`, because the two forms are in the page together and
    # the refresh afterwards has to reselect the right one; the write
    # itself goes through the same `episodic_app_submit_assessment()`,
    # and is re-checked server-side here for the same reason every other
    # write handler re-checks it - the DOM is not a trust boundary.
    #
    # A season declaration is an event of its own. Written before the
    # classification, so that the classification stays the epidemic's
    # latest verdict, which is what the baseline feedback reads.
    shiny::observeEvent(input$epidemic_assess_submit, {
      user <- episodic_auth_refresh_user(con, current_user())
      shiny::req(episodic_user_is_epidemiologist(user))
      payload <- input$epidemic_assess_submit
      declaration <- payload$declaration %||% ""
      verdict <- payload$verdict %||% ""
      shiny::req(nzchar(declaration) || nzchar(verdict))
      if (nzchar(declaration)) {
        shiny::req(declaration %in% episodic_ev_declarations)
        episodic_app_submit_assessment(
          con,
          cluster_id = payload$cluster_id,
          user_id = user$user_id,
          verdict = declaration,
          rationale = if (nzchar(verdict)) "" else trimws(payload$rationale %||% ""),
          snooze_until = NA,
          close = !nzchar(verdict) && isTRUE(payload$close)
        )
      }
      if (nzchar(verdict)) {
        episodic_app_submit_assessment(
          con,
          cluster_id = payload$cluster_id,
          user_id = user$user_id,
          verdict = verdict,
          rationale = trimws(payload$rationale %||% ""),
          snooze_until = if (nzchar(payload$snooze %||% "")) payload$snooze else NA,
          close = isTRUE(payload$close)
        )
      }
      db_touch()
    })

    # -- Institutions screen -----------------------------------------------

    # Every institution with its counts, read once per database change;
    # the rail and the selected institution's panes both draw from it.
    institutions_data <- shiny::reactive({
      db_version()
      shiny::req(access_granted())
      episodic_app_institutions(con)
    })

    selected_institution_id <- shiny::reactiveVal(NULL)
    shiny::observeEvent(institutions_data(), {
      ids <- institutions_data()$institutions$institution_id
      if (!isTRUE(selected_institution_id() %in% ids)) {
        selected_institution_id(episodic_in_default(institutions_data()))
      }
    })
    shiny::observeEvent(input$institution_select, {
      requested <- suppressWarnings(as.integer(input$institution_select))
      # Any client can send any value: only an active institution is
      # opened, and anything else leaves the screen as it is.
      if (isTRUE(requested %in% institutions_data()$institutions$institution_id)) {
        selected_institution_id(requested)
      }
    })
    shiny::observeEvent(
      selected_institution_id(),
      session$sendCustomMessage(
        "episodic_institution",
        list(institution = selected_institution_id())
      ),
      ignoreNULL = FALSE
    )

    institution_period <- shiny::reactiveVal(list(kind = "all"))
    shiny::observeEvent(input$institution_period, {
      p <- input$institution_period
      if (isTRUE(p$kind %in% c("12m", "all", "custom"))) {
        institution_period(p)
      }
    })

    in_model <- shiny::reactive({
      shiny::req(access_granted())
      id <- selected_institution_id()
      shiny::req(!is.null(id))
      data <- institutions_data()
      p <- institution_period()
      episodic_in_model(
        con,
        id,
        data,
        episodic_in_period(p$kind, p, data),
        lang = lang
      )
    })

    # Not dependent on the selection, for the reason the other rails are
    # not: the browser marks the current row, and re-rendering the rail on
    # every click would replace it and its scroll position.
    output$institution_rail_pane <- shiny::renderUI({
      if (!access_granted()) {
        return(NULL)
      }
      episodic_ui_in_rail(institutions_data(), lang = lang)
    })

    output$institution_main_pane <- shiny::renderUI({
      if (!access_granted()) {
        return(NULL)
      }
      m <- in_model()
      if (is.null(m)) {
        return(shiny::tags$p(class = "episodic-panel-empty", episodic_tr("in.rail.empty", lang = lang)))
      }
      episodic_ui_in_main(m, lang = lang)
    })

    output$institution_side_pane <- shiny::renderUI({
      if (!access_granted()) {
        return(NULL)
      }
      m <- in_model()
      if (is.null(m)) {
        return(NULL)
      }
      episodic_ui_in_side(m, lang = lang)
    })

    output$institution_pane_label <- shiny::renderUI({
      if (!access_granted()) {
        return(NULL)
      }
      id <- selected_institution_id()
      inst <- institutions_data()$institutions
      inst$display_name[match(id, inst$institution_id)]
    })

    # -- Archive -----------------------------------------------------------

    # Typed text arrives per keystroke; the table follows it once typing
    # pauses, rather than being rebuilt for every letter of a word.
    archive_query <- shiny::debounce(
      shiny::reactive(input$archive_search %||% ""),
      300
    )
    archive_levels <- shiny::reactiveVal(character(0))
    shiny::observeEvent(input$archive_level_filter, {
      v <- input$archive_level_filter
      archive_levels(
        if (!nzchar(v)) character(0) else strsplit(v, ",", fixed = TRUE)[[1]]
      )
    })
    archive_page <- shiny::reactiveVal(1L)
    shiny::observeEvent(
      input$archive_page_select,
      archive_page(as.integer(input$archive_page_select))
    )
    # A new search or level selection starts from its first page.
    shiny::observeEvent(
      list(archive_query(), archive_levels()),
      archive_page(1L),
      ignoreInit = TRUE
    )

    # Every closed cluster, read once per database change. Searching and
    # the level chips filter these rows in memory
    # (`episodic_app_archive_filter()`), so neither reads the database.
    archive_rows <- shiny::reactive({
      shiny::req(access_granted())
      db_version()
      episodic_app_archive_load(con, lang = lang)
    })

    output$archive_controls <- shiny::renderUI({
      if (!access_granted()) {
        return(NULL)
      }
      episodic_ui_archive_controls(
        selected_levels = archive_levels(),
        query = shiny::isolate(archive_query()),
        lang = lang
      )
    })

    output$archive_screen <- shiny::renderUI({
      if (!access_granted()) {
        return(NULL)
      }
      episodic_ui_archive_table(
        episodic_app_archive_filter(
          archive_rows(),
          query = archive_query(),
          level = archive_levels()
        ),
        page = archive_page(),
        lang = lang
      )
    })

    # The Activity screen's per-run detail. Everything shown here is
    # already in the database; the point is that an epidemiologist reading
    # the log can see why a run failed without asking whoever schedules
    # them - and read the whole message, not the line the table had room
    # for.
    shiny::observeEvent(input$activity_run_detail, {
      # An observer, unlike an output, runs whenever the input arrives -
      # and any client can set any input. Without this the run detail,
      # error text and per-feed counts included, is one console line away
      # on an instance that shows an anonymous visitor nothing.
      shiny::req(access_granted())
      run <- episodic_db_run(con, as.integer(input$activity_run_detail))
      if (is.null(run)) {
        return(NULL)
      }
      shiny::showModal(episodic_ui_run_modal(con, run, lang = lang))
    })

    # A detector's name, clicked anywhere. Behind the same gate as the
    # screens the names are on: the modal states this instance's settings.
    shiny::observeEvent(input$detector_info, {
      shiny::req(access_granted())
      run_id <- suppressWarnings(as.integer(input$detector_info$run))
      shiny::showModal(episodic_ui_detectors_modal(
        tryCatch(episodic_config_resolve(), error = function(e) e),
        selected = input$detector_info$detector,
        run_id = if (length(run_id) == 1 && !is.na(run_id)) run_id,
        lang = lang
      ))
    })

    episodic_app_server_assessment_actions(
      input,
      output,
      session,
      con,
      current_user = current_user,
      selected_cluster_id = selected_cluster_id,
      db_touch = db_touch
    )
    episodic_app_server_report(
      input,
      output,
      session,
      con,
      db_path = db_path,
      lang = lang,
      current_user = current_user,
      db_touch = db_touch
    )
    episodic_app_server_notes(
      input,
      output,
      session,
      con,
      current_user = current_user,
      notes_version = notes_version,
      access_granted = access_granted,
      lang = lang
    )
    episodic_app_server_report_subscription(
      input,
      output,
      session,
      con,
      current_user = current_user,
      selected_cluster_id = selected_cluster_id,
      lang = lang
    )
    episodic_app_server_settings(
      input,
      output,
      session,
      con,
      db_path = db_path,
      lang = lang,
      current_user = current_user
    )
    episodic_app_server_import_export(
      input,
      output,
      session,
      con,
      lang = lang,
      current_user = current_user
    )
    plugins_version <- episodic_app_server_plugins(
      input,
      output,
      session,
      con,
      lang = lang,
      current_user = current_user,
      access_granted = access_granted,
      db_path = db_path,
      selected_cluster_id = selected_cluster_id,
      selected_epidemic_id = selected_epidemic_id
    )
    episodic_app_server_pathogen_names(
      input,
      output,
      session,
      con,
      lang = lang,
      current_user = current_user,
      access_granted = access_granted
    )
  }
}

#' @keywords internal
#' @noRd
episodic_ui_status_strip <- function(status,
                                     lang = Sys.getenv("EPISODIC_LANGUAGE")) {
  if (identical(status$status, "none")) {
    return(shiny::tags$div(
      class = "episodic-status-strip",
      episodic_tr("status.no_run", lang = lang)
    ))
  }
  pal <- episodic_palette()
  if (status$status %in% episodic_run_statuses_complete) {
    # A partial run completed and is safe to read from; it is flagged
    # rather than greened over, because rows of an optional feed were
    # skipped and somebody should go and look at why.
    dot_colour <- if (identical(status$status, "partial")) {
      pal$warning
    } else {
      pal$success
    }
    text <- episodic_tr(
      if (identical(status$status, "partial")) {
        "status.run_partial"
      } else {
        "status.run_ok"
      },
      lang = lang,
      time = episodic_ui_format_datetime(status$finished_at),
      streams_phrase = episodic_count_phrase(
        status$n_streams %||% 0,
        episodic_tr("unit.stream", lang = lang),
        episodic_tr("unit.streams", lang = lang),
        lang = lang
      ),
      clusters_phrase = episodic_count_phrase(
        status$n_clusters_open %||% 0,
        episodic_tr("unit.cluster", lang = lang),
        episodic_tr("unit.clusters", lang = lang),
        lang = lang
      )
    )
  } else {
    dot_colour <- pal$danger
    # A failed run is almost always an operator's own data, and the
    # reason for it is already recorded. Showing only "failed" sends
    # somebody looking through logs for a message the dashboard is
    # holding.
    reason <- episodic_ui_first_line(status$error_text)
    text <- episodic_tr(
      "status.run_failed",
      lang = lang,
      time = episodic_ui_format_datetime(status$finished_at)
    )
    # Appended rather than substituted into the template: the message is
    # the operator's own error text, and it belongs in the strip as it
    # was recorded.
    if (!is.null(reason)) {
      text <- paste0(text, " \u00b7 ", reason)
    }
  }
  shiny::tags$div(
    class = "episodic-status-strip",
    shiny::tags$span(
      shiny::tags$span(
        class = "episodic-status-dot",
        style = sprintf("background:%s;", dot_colour)
      ),
      text,
      if (!status$status %in% c("none", episodic_run_statuses_complete)) {
        shiny::tags$span(
          class = "episodic-status-hint",
          style = "margin-inline-start:8px;opacity:0.85;",
          episodic_tr("status.run_failed_hint", lang = lang)
        )
      }
    )
  )
}

#' The first line of a recorded error, short enough for one strip
#'
#' A validation failure is deliberately a long, multi-line message: it
#' names every offending column and how to fix each. Its first line is the
#' summary, and the whole message is on the activity screen.
#' @keywords internal
#' @noRd
episodic_ui_first_line <- function(text, max_chars = 160L) {
  if (
    is.null(text) || length(text) == 0 || is.na(text[1]) || !nzchar(text[1])
  ) {
    return(NULL)
  }
  first <- strsplit(as.character(text[1]), "\n", fixed = FALSE)[[1]][1]
  first <- trimws(first)
  if (is.na(first) || !nzchar(first)) {
    return(NULL)
  }
  if (nchar(first) > max_chars) {
    first <- paste0(substr(first, 1, max_chars - 1L), "\u2026")
  }
  first
}

#' Format a UTC-stored ISO timestamp for display, converted to local time
#'
#' Every timestamp in the database is stored as UTC (`episodic_now()`),
#' deliberately - a single unambiguous instant, independent of server or
#' viewer timezone. Display is the other half of that deal: this always
#' converts to `Sys.timezone()` before formatting, so a viewer never sees
#' a bare UTC/"Z" timestamp. `Sys.timezone()` rather than
#' `as.POSIXlt(Sys.time())$zone`, since it returns the IANA zone name
#' `format()`'s own `tz` argument expects and handles DST transitions
#' correctly for any instant, not just "now" - `as.POSIXlt(x)$zone` gives
#' only the abbreviation for one already-resolved instant.
#'
#' Note that `as.POSIXct(iso, tz = "UTC")` alone is not enough: the
#' resulting object's own `tzone` attribute stays `"UTC"`, and
#' `format()` without an explicit `tz` argument formats in *that* stored
#' zone, not the system's - a common source of times being silently
#' displayed as if they were local when they are not.
#'
#' @param iso An ISO-8601 UTC string (`episodic_now()`'s format), or `NA`.
#' @param fmt A `format()`/`strftime()` format string.
#' @param tz Target IANA timezone. Defaults to `Sys.timezone()`; exposed as
#'   an argument (rather than hardcoded) mainly so tests can pass a fixed
#'   zone - `Sys.timezone()` caches its result for the R session, so
#'   `Sys.setenv(TZ = ...)` after that first call has no effect on it.
#' @return A character string in local time, or `episodic_tr("misc.unknown")`
#'   for `NA`/`NULL`, or `iso` itself if it does not parse.
#' @keywords internal
#' @noRd
episodic_ui_format_datetime <- function(iso,
                                        fmt = "%H:%M",
                                        tz = Sys.timezone()) {
  if (is.null(iso) || is.na(iso)) {
    return(episodic_tr("misc.unknown"))
  }
  parsed <- tryCatch(
    as.POSIXct(iso, format = "%Y-%m-%dT%H:%M:%OSZ", tz = "UTC"),
    error = function(e) NA
  )
  if (is.na(parsed)) {
    return(iso)
  }
  format(parsed, fmt, tz = tz)
}

#' A stored timestamp as a date in the session's language, plus the time
#'
#' `episodic_ui_format_datetime()` takes a `strftime` format, and every
#' call site that wanted a date passed `"%d-%m-%Y %H:%M"` - day-month-year
#' with hyphens, which is one country's convention written into a
#' dashboard shipped in eight languages. The date half goes through
#' `episodic_format_date()` instead, which spells the month out of the
#' same translation table the charts and the date ranges already use, so
#' "9 Sep 2026" reads as itself in English and as its own wording in
#' Arabic, Hindi or Chinese. The clock half is the same everywhere and
#' stays `%H:%M`.
#'
#' The conversion to local time happens first and once: the *date* a
#' timestamp falls on is itself timezone-dependent, so formatting the
#' date from UTC and the time from local time would put the two halves
#' on different days for anything near midnight.
#'
#' @param iso An ISO-8601 UTC string (`episodic_now()`'s format), or `NA`.
#' @param lang Session language.
#' @param with_time Whether to append the local `%H:%M`.
#' @param tz Target IANA timezone; see `episodic_ui_format_datetime()`.
#' @return A single string, `episodic_tr("misc.unknown")` for `NA`/`NULL`,
#'   or `iso` itself if it does not parse.
#' @keywords internal
#' @noRd
episodic_ui_format_stamp <- function(iso,
                                     lang = Sys.getenv("EPISODIC_LANGUAGE"),
                                     with_time = TRUE,
                                     tz = Sys.timezone()) {
  local <- episodic_ui_format_datetime(iso, fmt = "%Y-%m-%d %H:%M", tz = tz)
  if (!grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2} [0-9]{2}:[0-9]{2}$", local)) {
    # Either the "unknown" label or the unparseable input itself, both of
    # which episodic_ui_format_datetime() has already decided on.
    return(local)
  }
  parts <- strsplit(local, " ", fixed = TRUE)[[1]]
  date <- episodic_format_date(parts[1], lang = lang)
  if (!isTRUE(with_time)) {
    return(date)
  }
  paste(date, parts[2])
}

#' The cluster id a `?cluster=` deep link asks for
#'
#' Parsed rather than trusted: the query string is whatever a reader's
#' browser was pointed at, so anything that is not a single positive
#' integer is no request at all. Refusing to guess is the point - a
#' malformed link must leave the app where it would have been, never
#' select some other cluster.
#'
#' @param search A URL query string including its leading `"?"`
#'   (`session$clientData$url_search`), or `NULL`.
#' @return A single integer, or `NULL` when no usable `cluster` parameter
#'   is present.
#' @keywords internal
#' @noRd
episodic_app_url_cluster_id <- function(search) {
  if (is.null(search) || length(search) != 1 || is.na(search)) {
    return(NULL)
  }
  parsed <- shiny::parseQueryString(search)
  value <- parsed$cluster
  if (is.null(value) || length(value) != 1 || !grepl("^[0-9]+$", value)) {
    return(NULL)
  }
  id <- suppressWarnings(as.integer(value))
  if (is.na(id) || id <= 0L) {
    return(NULL)
  }
  id
}

#' The open-cluster rail, with an optional bulk-assessment bar
#'
#' "Often they are artefacts": a signed-in user can check several
#' clusters and classify all of them in one submit, rather than opening
#' each dossier in turn for what is frequently the same verdict
#' (`artefact`) and a shared rationale. Selection itself is tracked
#' entirely client-side - a checkbox's own `checked` state, counted by
#' `episodic-nav.js` and read from the DOM when Apply is pressed -
#' rather than in a Shiny reactive, because the rail's own render is
#' deliberately decoupled from `selected_cluster_id()` so a click does
#' not replace the whole list and lose scroll position (see
#' `output$rail_pane`'s own comment); round-tripping every checkbox
#' toggle through the server would recreate exactly that problem.
#' `episodic_app_server_assessment_actions()`'s `bulk_assess_submit`
#' observer is the write side.
#'
#' @param open A data frame from `episodic_app_open_clusters()`.
#' @param selected_id The rail's current single-cluster selection (for
#'   the "active" highlight), or `NULL`.
#' @param lang Session language.
#' @param current_user The session's signed-in user row, or `NULL` -
#'   bulk selection is a write action, so checkboxes and the action bar
#'   only render for a signed-in epidemiologist, same gate as the single-cluster
#'   assessment form. A signed-in viewer sees the rail exactly as a
#'   signed-out visitor does.
#' @return A `shiny::tagList` of the rail's contents. The rail's own box
#'   is `output$rail_pane`'s container - see `episodic_app_ui()`.
#' @keywords internal
#' @noRd
episodic_ui_rail <- function(open,
                             selected_id,
                             lang = Sys.getenv("EPISODIC_LANGUAGE"),
                             current_user = NULL) {
  pal <- episodic_palette()
  verdicts <- c(
    "artefact",
    "expected_variation",
    "cluster_not_yet",
    "possible_epidemic",
    "confirmed_epidemic"
  )
  verdict_options <- c(
    list(list(
      value = "",
      label = episodic_tr("assessment.verdict_none", lang = lang),
      colour = pal$muted
    )),
    lapply(verdicts, function(v) {
      list(
        value = v,
        # No `level`: this one dropdown applies to whatever mix of
        # clusters is checked in the rail, which can span several
        # levels at once - so it deliberately keeps the general
        # "epidemic" wording rather than guessing one.
        label = episodic_verdict_label(v, lang = lang),
        colour = episodic_ui_verdict_colour(v)
      )
    })
  )

  bulk_bar <- if (episodic_user_is_epidemiologist(current_user)) {
    shiny::tags$div(
      id = "episodic-bulk-bar",
      # `hidden`, not an inline display style: `episodic-nav.js` toggles
      # the property rather than writing a style string, and a media
      # query can still reach the class without fighting an inline rule.
      hidden = NA,
      class = "episodic-panel-body",
      shiny::tags$div(
        style = "font-size:12.5px;font-weight:600;margin-bottom:6px;",
        shiny::tags$span(id = "episodic-bulk-count"),
        " ",
        episodic_tr("rail.bulk_selected", lang = lang)
      ),
      shiny::tags$div(
        class = "episodic-form-group",
        shiny::tags$label(
          class = "episodic-form-label",
          episodic_tr("assessment.verdict_label", lang = lang)
        ),
        episodic_ui_picker("bulk_assess_verdict", verdict_options)
      ),
      shiny::tags$div(
        class = "episodic-form-group",
        shiny::tags$label(
          class = "episodic-form-label",
          episodic_tr("assessment.rationale_label", lang = lang)
        ),
        shiny::tags$textarea(
          id = "bulk_assess_rationale",
          rows = 2,
          placeholder = episodic_tr(
            "assessment.rationale_placeholder",
            lang = lang
          )
        )
      ),
      shiny::tags$div(
        style = "display:flex;gap:8px;",
        shiny::tags$button(
          class = "episodic-btn",
          type = "button",
          `data-episodic-action` = "bulk-apply",
          episodic_tr("rail.bulk_apply", lang = lang)
        ),
        shiny::tags$button(
          class = "episodic-btn",
          type = "button",
          `data-episodic-action` = "bulk-clear",
          episodic_tr("rail.bulk_clear", lang = lang)
        )
      )
    )
  }

  # A tagList rather than a div of its own: the rail's geometry is on
  # `output$rail_pane`'s own container (see `episodic_app_ui()`), which is
  # the element `.episodic-body` actually lays out.
  shiny::tagList(
    shiny::tags$div(
      class = "episodic-rail-header",
      shiny::tags$div(
        class = "episodic-rail-title",
        episodic_tr("rail.title", lang = lang)
      ),
      shiny::tags$div(
        class = "episodic-rail-count",
        episodic_count_phrase(
          nrow(open),
          episodic_tr("unit.cluster", lang = lang),
          episodic_tr("unit.clusters", lang = lang),
          lang = lang
        ),
        " ",
        episodic_tr("rail.count_suffix", lang = lang)
      ),
      # An epidemiologist who has a cluster number - from a
      # notification, a report, a colleague's email - can open it here
      # rather than searching the archive for a cluster they can already
      # name. Any cluster the instance will show, not only the ones in
      # the list below it: a number that resolves to a closed or
      # archived cluster is exactly the case this exists for. The server
      # decides whether it resolves at all (`rail_open_cluster` in
      # app_server.R), since a number nobody typed a cluster for has to
      # say so rather than blank the dossier.
      shiny::tags$div(
        class = "episodic-rail-open",
        # No `id`, deliberately: Shiny binds every `input[type=number]`
        # that carries one, which would make this a reactive input
        # sending a round trip on each keystroke of a number nothing
        # reads until Open is pressed. Found by class instead, by
        # `episodic-nav.js`.
        shiny::tags$input(
          type = "number",
          min = "1",
          step = "1",
          class = "episodic-rail-open-input",
          `aria-label` = episodic_tr("rail.open_label", lang = lang),
          placeholder = episodic_tr("rail.open_placeholder", lang = lang)
        ),
        shiny::tags$button(
          type = "button",
          class = "episodic-btn episodic-rail-open-btn",
          `data-episodic-action` = "rail-open",
          episodic_tr("rail.open_button", lang = lang)
        )
      )
    ),
    bulk_bar,
    if (nrow(open) == 0) {
      shiny::tags$div(
        style = "padding:14px;font-size:12.5px;color:var(--episodic-muted);",
        episodic_tr("rail.empty", lang = lang)
      )
    } else {
      lapply(seq_len(nrow(open)), function(i) {
        row <- open[i, ]
        # `care_line`/`priority_score` are absent from some older test
        # fixtures that predate them; a bare `row$care_line` on such a
        # frame returns NULL rather than NA, and `is.na(NULL)` errors
        # ("argument is of length zero") rather than returning FALSE.
        row$care_line <- row$care_line %||% NA_character_
        row$priority_score <- row$priority_score %||% NA_real_
        active <- identical(row$cluster_id, selected_id)
        selectable <- episodic_user_is_epidemiologist(current_user)
        # The row is a container; what opens the cluster is a real
        # <button> inside it, covering everything but the bulk-select
        # checkbox. The checkbox is the reason for the split: a form
        # control nested inside a button is invalid, and browsers differ
        # on whether it can be ticked at all. As siblings, each is
        # exactly what it is - one opens a dossier, the other selects a
        # cluster for a bulk verdict - and neither has to stop the
        # other's event to say so.
        shiny::tags$div(
          class = if (selectable) {
            "episodic-rail-item episodic-rail-item-selectable"
          } else {
            "episodic-rail-item"
          },
          # Which row is marked is `aria-current`, written only by
          # `episodic-nav.js` (from a click here, and from the server's
          # own selection whichever route it came by) and read by the
          # stylesheet. One attribute is both the accessible state and
          # the styling hook, so there is no class beside it saying the
          # same thing and no way for the two to disagree.
          `aria-current` = if (active) "true",
          # The id every other place that opens a cluster - a table row,
          # a linked-cluster chip - reads back to find and mark this row.
          `data-cluster-id` = row$cluster_id,
          if (selectable) {
            shiny::tags$input(
              type = "checkbox",
              class = "episodic-rail-select",
              `aria-label` = episodic_tr("rail.bulk_select", lang = lang),
              value = row$cluster_id
            )
          },
          shiny::tags$button(
            type = "button",
            class = "episodic-rail-item-open",
            `data-episodic-outbreak` = row$cluster_id,
            shiny::tags$div(
              class = "episodic-rail-pathogen",
              shiny::HTML(episodic_ui_italicise_taxon(row$pathogen)),
              shiny::tags$span(
                class = "episodic-rail-id",
                episodic_object_ref(row$cluster_id, "outbreak", lang = lang)
              ),
              episodic_ui_care_line_chip(row$care_line, lang = lang)
            ),
            shiny::tags$div(class = "episodic-rail-meta", row$level_label),
            shiny::tags$div(
              class = "episodic-rail-meta",
              episodic_format_date_range(
                row$first_day,
                row$last_day,
                lang = lang
              )
            ),
            shiny::tags$div(
              class = "episodic-rail-meta",
              paste(
                c(
                  episodic_count_phrase(
                    row$n_cases,
                    episodic_tr("unit.case", lang = lang),
                    episodic_tr("unit.cases", lang = lang),
                    lang = lang
                  ),
                  if (!is.na(row$priority_score)) {
                    episodic_tr(
                      "rail.priority",
                      score = episodic_format_number(
                        row$priority_score,
                        digits = 0,
                        lang = lang
                      ),
                      lang = lang
                    )
                  }
                ),
                collapse = " \u00b7 "
              )
            ),
            shiny::tags$div(
              class = "episodic-rail-state",
              episodic_ui_state_dot(row$state),
              row$state_label
            )
          )
        )
      })
    }
  )
}
