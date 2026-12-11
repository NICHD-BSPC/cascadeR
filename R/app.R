#' Cascade
#'
#' Interactive shiny dashboard for exploring single-cell or spatial RNA-Seq data.
#'
#' @param credentials path to encrypted sqlite db with user credentials.
#' @param passphrase passphrase for credentials db.
#' @param enable_admin if TRUE, admin view is shown. Note, this is only available
#'        if credentials have sqlite backend.
#' @param ... parameters passed to shinyApp() call
#'
#' @return Shiny app object
#'
#' @examplesIf interactive()
#' shiny::runApp(
#'   run_cascade()
#' )
#'
#' @export
run_cascade <- function(credentials=NULL, passphrase=NULL, enable_admin=TRUE, ...){

  ## read config yaml
  cfg <- get_config()

  oopt <- options(spinner.type = 4)

  # reset to previous options on exit
  on.exit(options(oopt))

  if(!is.null(credentials)){
    # check to see if shinymanager is available
    if(!requireNamespace('shinymanager', quietly=TRUE)){
      stop(
        'Login functionality using SQL/sqlite credentials requires "shinymanager".',
        'Please install using "install.packages(\'shinymanager\')"',
        .call=FALSE
      )
    } else if(!file.exists(credentials)){
      stop(
        'Credentials specified, but file not found: "',
        credentials, '"'
      )
    }
  }

  ui <- fluidPage(
    useShinyjs(),
    introjsUI(),
    theme=shinythemes::shinytheme('united'),

    # custom CSS styles
    tags$head(
      tags$style(
        HTML(cfg$style$global)
      )  # tags$style
    ), # tags$head

    titlePanel(
      fluidRow(
        column(1, span()),
        column(9,

          tags$div(
            HTML(
              paste0(
                'ca',

                # using primary color from united theme
                span('sc', style='color: #e95420; font-weight: bold;'),

                'ade'
              ) # paste
            ), # HTML

            align='center',
            style='font-family: Helvetica; font-size: 40px; margin-top: 20px;'

          ) # tags$div

        ), # column

        column(2,
          actionButton('intro', 'Take a tour',
                       style='margin-top: 20px;',
                       class='btn-primary')
        ) # column
      ), # fluidRow
      windowTitle='Cascade'
    ), # titlePanel

    sidebarPanel(width=1, id='sidebar',
      fluidRow(align='center',
        introBox(
          dropdownButton(
            tagList(

              fluidRow(
                column(12, align='right',
                  helpButtonUI('global_help')
                ) # column
              ), # fluidRow
              div(id='assay_menu',
                selectInput('assay', label='Assay',
                            choices=NULL,
                            selected=NULL)
              ), # div

              selectInput('dimred', label='Reductions',
                          choices=NULL,
                          selected=NULL),

              selectInput('grp_by', label='Cluster by',
                          choices=NULL,
                          selected=NULL),

              conditionalPanel("input.mode == 'Cell Markers'",
                markerTableUI('marker_tbl_tab', panel='global')
              ), # conditionalPanel

              fluidRow(align='center',
                column(12,
                  actionButton('plt_do', 'Reload',
                               class='btn-primary',
                               style='margin-bottom: 10px;')
                ) # column
              ) # fluidRow

            ),


            icon = icon("sliders-h"), width = "400px",
            size='sm',

            tooltip = tooltipOptions(title = "Global settings")

          ), # dropdownButton

          data.step=6,
          data.intro='Click this button to access global settings'
        ), # introBox
        br(),

        introBox(
          dropdownButton(
            tagList(

              conditionalPanel('input.mode == "Summary"',

                summaryUI('summ_tab', panel='sidebar')

              ),

              conditionalPanel('input.mode == "Metadata Viewer"',

                clustSummaryUI('clust_summ_tab', panel='sidebar')

              ), # conditionalPanel


              conditionalPanel('input.mode == "Cluster Tree"',

                clustreeUI('clustree', panel='sidebar')

              ), # conditionalPanel

              conditionalPanel('input.mode == "Cell Markers"',

                markerTableUI('marker_tbl_tab', panel='sidebar')

              ), # conditionalPanel

              conditionalPanel('input.mode == "Marker Plots"',

                markerPlotUI('mrkrplt_tab', panel='sidebar')

              ), # conditionalPanel

              conditionalPanel('input.mode == "Cell Embeddings"',

                dimredUI('dimred_tab', panel='sidebar')

              ), # conditionalPanel

              conditionalPanel(condition = "input.mode == 'Settings'",
                uiOutput('settings_sidebar')
              ) # conditionalPanel

            ), # tagList

            icon = icon("gear"), width = "400px",
            size='sm',

            tooltip = tooltipOptions(title = "Settings")

          ), # dropdownButton

          data.step=7,
          data.intro='Click this button to access tab-specific settings'
        ), # introBox
        br(),

        introBox(
          dropdownButton(
            tagList(

              subsetUI('subset_tab')

            ), # tagList

            icon = icon("filter"), width = "450px",

            size='sm',
            tooltip = tooltipOptions(title = "Filters")
          ), # dropdownButton
          data.step=8,
          data.intro='Click this button to access filter menu'
        ), # introBox

        br(),

        introBox(
          dropdownButton(
            tagList(

              fluidRow(
                 column(6, strong('Gene scratchpad')),
                 column(6, align='right',
                  helpButtonUI('gene_scratchpad_help')
                ) # column
              ), # fluidRow

              selectizeInput('gene.to.plot',
                           label=NULL,
                           choices=NULL, selected=NULL,
                           options=list(create=TRUE),
                           multiple=TRUE
              ), # selectizeInput

              actionButton('reset.genes', label='Reset',
                           class='btn-primary'
              ) # actionButton

            ), # tagList

            icon = icon("clipboard"), width = "400px",

            size='sm',
            tooltip = tooltipOptions(title = "Gene scratchpad")

          ), # dropdownButton
          data.step=9,
          data.intro='Keep track of your favorite genes with the "Gene scratchpad" here'
        ), # introBox
        br(),

        introBox(
          dropdownButton(
            tagList(
              conditionalPanel("input.mode == 'Cell Embeddings' | input.mode == 'Marker Plots'",
                fluidRow(
                  column(6,
                    strong('Point selection')
                  ), # column
                  column(6, align='right',
                    helpButtonUI('ptselect_help')
                  ) # column
                ), # fluidRow

                uiOutput('pt_selected'),

                fluidRow(
                  column(12,
                    align='center',
                    style='margin-bottom: 10px; margin-top: 10px;',
                    actionButton('show_selection',
                                 label='Show/Hide selection')
                  ),
                  column(12,
                    align='center',
                    style='margin-bottom: 10px;',
                    selectionUI('dload_clicks_ui')
                  ),
                  column(12,
                    align='center',
                    style='margin-bottom: 10px;',
                    actionButton('reset_clicks',
                                 label='Reset selection',
                                 class='btn-primary')
                  )
                ) # fluidRow
              ), # conditionalPanel

              conditionalPanel("input.mode == 'Cell Markers'",
                markerTableUI('marker_tbl_tab', panel='selection')
              ), # conditionalPanel

              conditionalPanel("input.mode != 'Cell Embeddings' && input.mode != 'Cell Markers' && input.mode != 'Marker Plots'",
                'No selection settings available for this tab'
              ) # conditionalPanel
            ), # tagList

            icon = icon("hand-pointer", class='fa-solid'), width = "400px",

            size='sm',
            tooltip = tooltipOptions(title = "Selection settings")
          ), # dropdownButton
          data.step=10,
          data.intro='Settings for selecting points on UMAP/spatial plots or marker tables can be found here.'
        ) # introBox

      ) # fluidRow
    ), # sidebarPanel

    mainPanel(width=11, id='mainpanel',
      tabsetPanel(type='tabs',
                  id='mode',

        tabPanel('Load data',
          fluidRow(
            column(2, style='margin-top: 20px',
              introBox(
                selectizeInput('proj',
                               label=h5('Available projects'),
                               choices=NULL,
                               selected=NULL),
                data.step=1,
                data.intro='First, select a project from this menu'
              ), # introBox
              introBox(
                selectizeInput('analysis',
                               label=h5('Available analyses'),
                               choices=NULL,
                               selected=NULL),
                data.step=3,
                data.intro='Next, choose an analysis here. If there is only one analysis for the selected project, it is selected automatically.'
              ), # introBox
              introBox(
                actionButton('load_do', label='Go!',
                             class='btn-primary'),
                data.step=5,
                data.intro='Finally, click this button to load the data.'
              ), # introBox

              br(), br(),
              uiOutput('current_obj')
            ), # column
            column(10, style='margin-top: 20px',
              fluidRow(
                column(5,
                  introBox(
                    tags$div(
                      DTOutput('project_desc')
                    ),

                    data.step=2,
                    data.intro='Alternatively, use this table to review available projects and click a row to update the project dropdown.'
                  ) # introBox
                ), # column
                conditionalPanel('input.proj != "" & input.proj != "Choose one"',
                  column(7,

                    introBox(
                      tags$div(
                        DTOutput('analysis_desc')
                      ),

                      data.step=4,
                      data.intro='Or, use this table to review analyses for the selected project and click a row to populate the analysis dropdown.'
                    ) # introBox
                  )
                )
              )
            )
          ) # fluidRow

        ), #tabPanel

        tabPanel('Summary',
          summaryUI('summ_tab', panel='main')
        ), # tabPanel

        tabPanel('Cell Embeddings',

          dimredUI('dimred_tab', panel='main')

        ), # tabPanel

        tabPanel('Metadata Viewer',

          clustSummaryUI('clust_summ_tab', panel='main')

        ), #tabPanel

        tabPanel('Cluster Tree',

          clustreeUI('clustree', panel='main')

        ), # tabPanel

        tabPanel('Cell Markers',

          markerTableUI('marker_tbl_tab', panel='main')

        ), # tabPanel

        tabPanel('Marker Plots',

          markerPlotUI('mrkrplt_tab', panel='main')

        ), # tabPanel

        tabPanel('Settings',
          uiOutput('settings_main')
        ) # tabPanel settings

      ) # tabsetPanel
    ) # mainPanel
  ) # ui

  # add custom login page, shown only if credentials are specified
  if(!is.null(credentials)){
    ui <- shinymanager::secure_app(
            ui,

            # customize login page
            tags_top =
              tags$div(
                HTML(
                  paste0(
                  'ca',
                  span('sc', style='color: #e95420;'), # primary color from united theme
                  'ade'
                  ) # paste0
                ), # HTML
                align='center',
                style='font-family: Helvetica; font-size: 40px;'
              ), # tags$div

            # add information on bottom ?
            tags_bottom = tags$div(
              tags$p(
                "For any question, please  contact cascade authors",
              )
            ),

            enable_admin=enable_admin,
            theme=shinytheme('united')
          )
  }


  server <- function(input, output, session){

    #################### authentication ####################

    # check_credentials directly on sqlite db
    if(!is.null(credentials)){
      res_auth <- shinymanager::secure_server(
        check_credentials = shinymanager::check_credentials(
            db=credentials,
            passphrase=passphrase
        )
      )
    } else {
      res_auth <- NULL
    }

    user_details <- reactiveValues(username=NULL, admin=FALSE)

    observeEvent(res_auth, {

      req(res_auth$user)

      user_details$username <- res_auth$user
      user_details$admin <- res_auth$user_info
    })

    ######################### Intro #########################

    observeEvent(input$intro, {

      introjs(session,
              options = list("nextLabel"="Next",
                             "prevLabel"="Back")
              )

    }) # observeEvent

    observeEvent(input$intro_done, {
      showModal(
        modalDialog(
          "Good luck!",
          easyClose=TRUE
        )
      )

      Sys.sleep(3)
      removeModal()
    })

    ################## Admin panel ##########################

    settings <- settingsServer('settings',
                               details=reactive({
                                 list(
                                   username=user_details$username,
                                   where=input$shinymanager_where
                                  )
                               }),
                               depth=3,
                               end_offset=1,
                               assay_fun=function(x) basename(dirname(x)),
                               config
                               )

    assay_list <- reactiveValues(l=NULL, info=NULL)
    load_time <- reactiveValues(t=NULL)

    # update assay list
    observeEvent(settings(), {
      l <- settings()

      assay_list$l <- l$assay_list
      assay_list$info <- l$assay_info
      project_info$descriptions <- l$project_descriptions
      project_info$df <- l$proj_df

      validate(
         need(!is.null(l$assay_list), 'No projects found')
      )
      # arrange in alphabetical order to list in menu
      order_idx <- order(names(assay_list$l))

      updateSelectizeInput(session, 'proj',
                           choices=c('Choose one', names(l$assay_list)[order_idx]))

      if(l$reload_parent) session$reload()

      # hide admin tab if user not in admin group
      if(!l$is_admin){
          hideTab(inputId = 'mode', target='Settings')
      }
      load_time$t <- Sys.time()
    })

    output$settings_main <- renderUI({
      settingsUI('settings', panel='main', username=reactive({ user_details$username }))
    })

    output$settings_sidebar <- renderUI({
      settingsUI('settings', panel='sidebar', username=reactive({ user_details$username }))
    })


    ################# Set up internal tracking vars ##################

    # reactive values to save app object
    app_object <- reactiveValues(rds=NULL,
                                 anndata_proc=NULL,
                                 obj_type=NULL,
                                 metadata=NULL,
                                 metadata_levels=list(all=NULL, filtered=NULL),
                                 metadata_numeric=list(all=NULL, filtered=NULL),
                                 spatial_coords=NULL,
                                 imagerow_max=list(),
                                 imagerow_min=list(),
                                 allmarkers=NULL,
                                 consmarkers=NULL,
                                 demarkers=NULL,
                                 cluster_colors=NULL,
                                 grouping_vars=NULL)

    session$onSessionEnded(function(){
      proc <- shiny::isolate(app_object$anndata_proc)
      if(!is.null(proc)) basilisk::basiliskStop(proc)
    })

    # save selected points
    selected_points <- reactiveValues(bc=list())

    # var to stop app flow
    stop_flow <- reactiveVal(FALSE)

    # var to store config
    config <- reactiveVal(cfg)

    # list to hold project/analysis descriptions
    project_info <- reactiveValues(descriptions=list(), current=NULL, df=NULL)
    analysis_desc_df <- reactiveVal(NULL)

    # reactive values to hold currently loaded project
    current <- reactiveValues(proj=NULL, analysis=NULL)

    # reactive values to keep track of genes
    all_genes <- reactiveValues(choices=NULL)

    reset_data <- function(){
      proc <- app_object$anndata_proc
      if(!is.null(proc)){
        basilisk::basiliskRun(
          proc,
          evalq(function(store){
            if(!is.null(store$adata)){
              store$adata$file$close()
              store$adata <- NULL
            }
            invisible(NULL)
          }, envir=baseenv()),
          persist=TRUE
        )
      }

      # reset data
      app_object$rds <- NULL
      app_object$obj_type <- NULL
      app_object$metadata <- NULL
      app_object$metadata_levels <- list(all=NULL, filtered=NULL)
      app_object$metadata_numeric <- list(all=NULL, filtered=NULL)
      app_object$spatial_coords <- NULL
      app_object$imagerow_max <- list()
      app_object$imagerow_min <- list()
      app_object$allmarkers <- NULL
      app_object$consmarkers <- NULL
      app_object$demarkers <- NULL
      app_object$cluster_colors <- NULL
      app_object$grouping_vars <- NULL
      selected_points$bc <- list()

      # reset gene choices
      all_genes$choices <- NULL

      # reset current loaded dataset display
      current$proj <- NULL
      current$analysis <- NULL

      # reset gene scratchpad
      updateSelectizeInput(session,
                           'gene.to.plot',
                           choices=NULL,
                           selected=NULL)

      removeNotification('metadata_notify')

    }

    #################### global project summary ####################

    output$project_desc <- renderDT({
      req(project_info$df)

      datatable(project_info$df,
                rownames=FALSE,
                selection='single',
                caption=tags$caption(style='font-weight: bold; font-size: 15px;',
                                     'Summary of available projects'),
                options=list(dom='tfip', stateSave=TRUE))
    })

    # proxy for project table
    project_desc_proxy <- dataTableProxy('project_desc')

    # return 'group/project' from table selection
    proj_from_tbl <- eventReactive(input$project_desc_rows_selected, {
      req(project_info$df)

      tbl <- project_info$df
      sel <- input$project_desc_rows_selected

      req(length(sel) > 0)

      paste(tbl[['group']][sel], tbl[['project']][sel], sep=.Platform$file.sep)
    }) # eventReactive

    # update 'proj' input based on table selection
    observeEvent(proj_from_tbl(), {
      if(input$proj != proj_from_tbl()){
        updateSelectizeInput(session, 'proj',
                             selected=proj_from_tbl())
      }
    })

    observeEvent(input$proj, {
      validate(
        need(input$proj != 'Choose one' & input$proj != '', 'Waiting for selection')
      )

      l <- assay_list$l

      assay_choices <- l[[input$proj]]

      # if project description exists, order assay choices by description names
      proj_desc <- project_info$descriptions[[ input$proj ]]
      if(!is.null(proj_desc)){
        # names from proj desc, that are in assay choices
        # are moved to the front
        pnames <- intersect(names(proj_desc), names(assay_choices))

        if(length(pnames) != length(proj_desc)){
          pmissing <- setdiff(names(proj_desc), names(assay_choices))

          # try again after adding staging_dir prefix
          missing <- which(!file.path(config()$server$staging_dir, pmissing) %in% names(assay_choices))
          if(length(missing) > 0){
            showNotification(
              paste0("Warning - Some datasets in project description not found in 'Available analyses': ",
                     paste(pmissing[missing], collapse=', ')),
              type='warning'
            )
          }
        }
        anames <- c(pnames, setdiff(names(assay_choices), pnames))
        assay_choices <- assay_choices[anames]
      }

      # reorder assay list
      assay_list$l[[ input$proj ]] <- assay_choices

      if(length(assay_choices) == 1){
        updateSelectizeInput(session, 'analysis',
                             choices=assay_choices)
      } else {
        updateSelectizeInput(session, 'analysis',
                             choices=c('choose one', assay_choices))
      }

      # parse project name and update global table selection
      tbl <- project_info$df
      if(!is.null(tbl) && all(c('group', 'project') %in% colnames(tbl))){
        parsed_name <- strsplit(input$proj, .Platform$file.sep, fixed=TRUE)[[1]]

        if(length(parsed_name) >= 2){
          proj_name <- paste(parsed_name[-1], collapse=.Platform$file.sep)
          proj_info_idx <- which(
            as.character(tbl[['group']]) == parsed_name[1] &
              as.character(tbl[['project']]) == proj_name
          )

          if(length(proj_info_idx) > 0){
            project_desc_proxy %>% selectRows(NULL) %>%
              selectRows(proj_info_idx[1])

            current_idx <- which(input$project_desc_rows_all == proj_info_idx[1])
            if(length(current_idx) > 0){
              page_length <- input$project_desc_state$length
              if(is.null(page_length) || !is.numeric(page_length) || page_length < 1){
                page_length <- 10
              }
              page_idx <- floor((current_idx[1] - 1) / page_length) + 1
              DT::selectPage(project_desc_proxy, page_idx)
            }
          }
        }
      }

      stop_flow(TRUE)
    }) # observeEvent

    # this observer stops app flow if analysis input is changed
    # - this way the app updates *only* when 'Go' is clicked
    observeEvent(input$analysis, {

      stop_flow(TRUE)

    })

    output$analysis_desc <- renderDT({
      req(input$proj)

      proj_desc <- project_info$descriptions[[ input$proj ]]

      assay_choices <- names(assay_list$l[[ input$proj ]])

      # get assay info, order by choices
      assay_info <- assay_list$info[[ input$proj ]]
      assay_info <- assay_info[ unname(assay_list$l[[ input$proj ]]), ]

      # check fields present in descriptions
      field_names <- unique(unlist(lapply(proj_desc, names)))

      if(is.null(field_names)){
        # here entries are a single string description
        df <- data.frame(
                row.names=assay_choices,
                analysis_name=assay_choices,
                description=NA
              )

        all_present <- NULL
        all_present_tbl <- NULL
        if(any(names(proj_desc) %in% rownames(df))){
          # indices of proj_desc names present in df
          names_present <- which(names(proj_desc) %in% rownames(df))

          # corresponding rownames in tbl
          names_present_tbl <- names(proj_desc)[names_present]

          all_present <- names_present
          all_present_tbl <- names_present_tbl
        }

        # also try with staging prefix
        names_missing <- setdiff(seq_len(length(proj_desc)), all_present)
        if(length(names_missing) > 0){
          names_missing_staged <- file.path(config()$server$staging_dir, names(proj_desc))

          # these 'staged' datasets exist in df
          # indices of staged data present in df
          staged_present <- which(names_missing_staged %in% rownames(df))

          # corresponding rownames in tbl
          staged_present_tbl <- names_missing_staged[staged_present]

          all_present <- c(all_present, staged_present)
          all_present_tbl <- c(all_present_tbl, staged_present_tbl)
        }

        # combine and attach to tbl
        desc_present <- unlist(proj_desc)[ all_present ]

        df[ all_present_tbl, 'description' ] <- unname(desc_present)

        df <- cbind(df, assay_info)

      } else {
        # here we handle multiple fields for each entry
        df.i <- lapply(proj_desc, function(x){
                 if(all(field_names %in% names(x))) x
                 else {
                   # check for missing fields and add NAs
                   ff <- setdiff(field_names, names(x))
                   ff <- c(x, setNames(rep(NA, length(ff)), ff))

                   # reorder
                   ff <- ff[ field_names ]
                 }
               })
        df <- as.data.frame(do.call('rbind', df.i))
        cnames <- colnames(df)
        df$analysis_name <- rownames(df)
        df <- df[, c('analysis_name', cnames)]
      }

      # sort by modified_at
      df <- df[order(df[, 'modified_at'], decreasing=TRUE),]

      # cache state
      analysis_desc_df(df)

      datatable(df,
                rownames=FALSE,
                selection='single',
                caption=tags$caption(style='font-weight: bold; font-size: 15px;',
                                     'Summary of available analyses'),
                options=list(dom='tp', stateSave=TRUE)) %>%
        formatStyle(columns="size", "white-space"="nowrap")
    })

    # proxy for analysis description table
    analysis_desc_proxy <- dataTableProxy('analysis_desc')

    # return selected analysis path from table selection
    analysis_from_tbl <- eventReactive(input$analysis_desc_rows_selected, {
      req(input$proj)

      # row index of analysis tbl selection
      sel <- input$analysis_desc_rows_selected

      req(length(sel) > 0)

      # current analysis table
      df <- analysis_desc_df()

      all_analysis <- rownames(df)

      # these are the analyses for the current project
      current_assays <- assay_list$l[[ input$proj ]]

      # match the selected name to the current assays
      # since the order might be different due to sorting
      idx <- which(names(current_assays) %in% all_analysis[sel])

      req(length(idx) > 0)

      current_assays[idx[1]]
    }) # eventReactive

    # update 'analysis' input based on table selection
    observeEvent(analysis_from_tbl(), {
      if(input$analysis != analysis_from_tbl()){
        updateSelectizeInput(session, 'analysis',
                             selected=analysis_from_tbl())
      }
    })

    # update analysis table selection based on 'analysis'
    observeEvent(input$analysis, {
      validate(
        need(!is.null(input$analysis) & input$analysis != '' & input$analysis != 'choose one',
             'No analysis selected!')
      )

      # get index for current analysis selection
      current_assays <- assay_list$l[[ input$proj ]]
      analysis_idx <- which(unname(current_assays) %in% input$analysis)

      # if nothing selected, return NULL
      if(length(analysis_idx) == 0){
        analysis_desc_proxy %>% selectRows(NULL)
        return()
      }

      # now get index frm current analysis tbl
      analysis_tbl <- analysis_desc_df()
      analysis_name <- names(current_assays)[analysis_idx[1]]
      current_idx <- which(rownames(analysis_tbl) %in% analysis_name)

      # if something is selected, go to that page to show it
      if(length(current_idx) > 0){
        if(!is.null(input$analysis_desc_rows_all))
          visual_idx <- match(current_idx[1], input$analysis_desc_rows_all)
        else visual_idx <- current_idx[1]

        page_length <- input$analysis_desc_state$length
        if(is.null(page_length) || !is.numeric(page_length) || page_length < 1){
          page_length <- 10
        }
        page_idx <- ceiling(visual_idx / page_length)
        DT::selectPage(analysis_desc_proxy, page_idx)
      }
    })

    ############################## Load data #######################################

    observeEvent(input$load_do, {
      validate(
          need(input$analysis != '' & input$analysis != 'choose one',
               'Waiting for selection')
      )

      stop_flow(FALSE)

      # switch to summary tab
      updateTabsetPanel(session, inputId='mode',
                        selected='Summary')

      reset_data()

      # get file size for message
      fs <- file.size(input$analysis)
      if(is.na(fs)){
        fs_human <- ''
      } else if(fs < (1024**3)){
        fs_human <- paste0('(', round(fs/(1024**2), digits=1), ' MB)')
      } else {
        fs_human <- paste0('(', round(fs/(1024**3), digits=1), ' GB)')
      }

      showModal(
        modalDialog(
          span(paste('Loading data', fs_human, 'please wait')),
          footer=NULL
        )
      )

      assay_base <- dirname(input$analysis)

      # handle the case where an RDS doesn't exist on file
      # e.g. when a project analysis has been deployed
      if(!file.exists(input$analysis)){
        showModal(
          modalDialog(
            'Selected analysis does not exist on file any more. Reloading app',
            footer=NULL
          )
        )
        session$reload()
      }

      # only show assay menu for seurat objects
      if(regexpr('\\.(R|r)ds$', input$analysis) > 0){
        obj<- readRDS(input$analysis)
        if(inherits(obj, 'Seurat')) app_object$obj_type <- 'seurat'
        else if(inherits(obj, 'SingleCellExperiment')) app_object$obj_type <- 'SingleCellExperiment'
        else {
          showModal(
            modalDialog(
              paste('This does not appear to be a Seurat or SingleCellExperiment object.',
                    'Please choose different analysis'),
              easyClose=TRUE
            )
          )

          validate(
            need(inherits(obj, 'Seurat') | inherits(obj, 'SingleCellExperiment'),
                 'Not a Seurat or SingleCellExperiment object')
          )
        }
        shinyjs::show('assay_menu')
      } else {
        app_object$obj_type <- 'anndata'
        shinyjs::hide('assay_menu')
      }

      if(app_object$obj_type == 'seurat'){

        all_assays <- names(obj@assays)
        if('SCT' %in% all_assays) selected <- 'SCT'
        else selected <- all_assays[1]

        updateSelectInput(session, 'assay',
                          choices=all_assays,
                          selected=selected)

        # set DefaultAssay to non-integrated
        if(DefaultAssay(obj) == 'integrated'){
          other_assays <- setdiff(names(obj@assays), 'integrated')

          if(length(other_assays) > 0){
           if('SCT' %in% other_assays){
              DefaultAssay(obj) <- 'SCT'
            } else {
              # only switch to assay if not Assay5 object
              if(inherits(obj@assays[[ other_assays[1] ]], 'Assay5')){
                DefaultAssay(obj) <- other_assays[1]
              }
           }
          }
        }

        # get reductions & update menu
        dimred <- names(obj@reductions)
        idx <- grep('umap', dimred)
        if(length(idx) > 0) selected <- dimred[idx[1]]
        else selected <- dimred[1]
        updateSelectInput(session, 'dimred',
                          choices=dimred,
                          selected=selected)

        # add Idents() to obj metadata
        if(!is.null(Idents(obj))) obj@meta.data <- cbind(obj@meta.data, idents=Idents(obj))
        mdata <- obj@meta.data

        # save spatial object height min/max to flip plots
        # and spatial coordinates
        if(any(grepl('Spatial', names(obj@assays)))){
          if(inherits(obj@images[[1]], 'VisiumV2')){
            app_object$imagerow_max <- lapply(obj@images, function(x){
                                          x@boundaries$centroids@bbox['y', 'max']
                                        })
            app_object$imagerow_min <- lapply(obj@images, function(x){
                                          x@boundaries$centroids@bbox['y', 'min']
                                        })
            coords_list <- lapply(names(obj@images), function(x){
                             coords <- obj@images[[ x ]]@boundaries$centroids@coords
                             tmp <- data.table::as.data.table(coords)
                             # NOTE: imagerow & imagecol are flipped in Seurat v5.4 objects
                             colnames(tmp) <- c('imagecol', 'imagerow')
                             tmp$slice <- x
                             tmp$rn <- obj@images[[ x ]]@boundaries$centroids@cells
                             tmp
                           })
            app_object$spatial_coords <- data.table::rbindlist(coords_list)
          } else {
            app_object$imagerow_max <- lapply(obj@images, function(x){
                                          max(x@coordinates$imagerow)
                                        })
            app_object$imagerow_min <- lapply(obj@images, function(x){
                                          min(x@coordinates$imagerow)
                                        })
            coords_list <- lapply(names(obj@images), function(x){
                             coords <- obj@images[[ x ]]@coordinates
                             tmp <- data.table::as.data.table(coords, keep.rownames=TRUE)
                             tmp$slice <- x
                             tmp
                           })
            app_object$spatial_coords <- data.table::rbindlist(coords_list)
          }
        } else if(any(grepl('Xenium', names(obj)))){
          app_object$imagerow_max <- lapply(obj@images, function(x){
                                        x$centroids@bbox['y', 'max']
                                      })
          app_object$imagerow_min <- lapply(obj@images, function(x){
                                        x$centroids@bbox['y', 'min']
                                      })
          coords_list <- lapply(names(obj@images), function(x){
                           coords <- obj@images[[ x ]]@boundaries$centroids@coords
                           tmp <- data.table::as.data.table(coords)
                           colnames(tmp) <- c('imagecol', 'imagerow')
                           tmp$slice <- x
                           tmp$rn <- obj@images[[ x ]]@boundaries$centroids@cells
                           tmp
                         })
          app_object$spatial_coords <- data.table::rbindlist(coords_list)
        }
      } else if(app_object$obj_type == 'SingleCellExperiment'){
        mdata <- colData(obj)

        # SingleCellExperiment 'altExps' and 'mainExpName' are equivalent to Seurat 'assays'
        assay_names <- mainExpName(obj)
        if(length(altExpNames(obj)) > 0){
          assay_names <- c(assay_names, altExpNames(obj))
        }

        if(length(assay_names) == 0){
          showModal(
            modalDialog(
              paste('No experiments found in SingleCellExperiment object.',
                    'Please choose different dataset and retry'),
              easyClose=TRUE
            )
          )

          validate(
            need(length(assay_names) > 0, 'no assays in sce object')
          )
        }

        updateSelectInput(session, 'assay',
                          choices=assay_names,
                          selected=assay_names[1])

        # get reductions from all assays
        dimred <- reducedDimNames(obj)
        if(length(altExpNames(obj)) > 0){
          altexp_dimred <- lapply(altExpNames(obj),
                             function(x) reducedDimNames(altExp(obj, x))
                           )
          names(altexp_dimred) <- altExpNames(obj)

          tmp_dimred <- c(dimred,
                          unlist(unname(altexp_dimred)))

          # if any reducedDimNames are non-unique show warning and keep one
          if(any(duplicated(tmp_dimred))){
            showNotification(
              'No dimension reductions found in SingleCellExperiment object',
              type='warning'
            )
          }
          dimred <- unique(tmp_dimred)
        }

        if(length(dimred) > 0){
          idx <- grep('umap', tolower(dimred))
          if(length(idx) > 0) selected <- dimred[idx[1]]
          else selected <- dimred[1]
        } else {
          showNotification(
            'No dimension reductions found in SingleCellExperiment object',
            type='warning'
          )
          selected <- dimred
        }

        updateSelectInput(session, 'dimred',
                          choices=dimred,
                          selected=selected)

      } else if(app_object$obj_type == 'anndata'){
        # if no open basilisk process, spin up new one
        if(is.null(app_object$anndata_proc)){
          setup_notice <- NULL
          if(!basilisk::useSystemDir()){
            # Mirror basilisk's cache path for the notice. Startup handles locking.
            env_path <- file.path(basilisk::getExternalDir(), 'cascadeR',
                                  utils::packageVersion('cascadeR'), 'cascade_env')

            # show notification for first time env build
            if(!dir.exists(env_path)){
              setup_notice <- showNotification(
                'Preparing the Python environment. First-time setup can take a few minutes.',
                duration=NULL, closeButton=FALSE, type='message', session=session
              )
            }
          }

          # start basilisk environment
          app_object$anndata_proc <- tryCatch(
            basilisk::basiliskStart(cascade_env, shared=FALSE, fork=FALSE),
            finally={
              if(!is.null(setup_notice)) removeNotification(setup_notice, session=session)
            }
          )
        }

        # NOTE: this is how to read the h5ad file with anndataR
        #obj <- anndataR::read_h5ad(input$analysis, as='HDF5AnnData', backed=TRUE)

        # now read the backed object
        obj <- tryCatch(
          basilisk::basiliskRun(
            app_object$anndata_proc,
            evalq(function(store, path){
              adata <- anndata::read_h5ad(path, backed='r')
              on.exit(try(adata$file$close(), silent=TRUE))

              # this is the stuff to keep handy in the app object
              metadata <- list(obs=adata$obs, var=adata$var,
                               obsm=adata$obsm, isbacked=adata$isbacked)
              if(!isTRUE(metadata$isbacked) || !is.data.frame(metadata$obs) ||
                 !is.data.frame(metadata$var) || !is.list(metadata$obsm)){
                stop('Could not read backed AnnData metadata from the file')
              }

              # Check the backed matrix dimensions without reading its values.
              if(!isTRUE(adata$file$`__contains__`('X'))){
                stop('The H5AD file does not contain an X expression matrix')
              }
              x <- reticulate::py_get_attr(adata, 'X')
              x_shape <- as.numeric(x$shape)
              if(!identical(x_shape, as.numeric(c(nrow(metadata$obs), nrow(metadata$var))))){
                stop('The X matrix dimensions do not match the cell and gene metadata')
              }

              # this is the open file handle
              store$adata <- adata

              # cancel cleanup since everything worked
              on.exit(NULL)

              # return the metadata list
              metadata
            }, envir=baseenv()),
            path=input$analysis,
            persist=TRUE
          ),
          error=identity
        )

        if(inherits(obj, 'error')){
          app_object$obj_type <- NULL
          stop_flow(TRUE)
          showModal(
            modalDialog(
              title='Could not load the H5AD file',
              tags$p(conditionMessage(obj)),
              easyClose=TRUE
            )
          )
          return(invisible(NULL))
        }

        mdata <- obj$obs

        updateSelectInput(session, 'assay',
                          choices=NULL,
                          selected=NULL)

        # get reductions & update menu
        dimred <- names(obj$obsm)
        names(dimred) <- sub('X_', '', dimred)

        idx <- grep('umap', dimred)
        if(length(idx) > 0) selected <- dimred[idx[1]]
        else selected <- dimred[1]
        updateSelectInput(session, 'dimred',
                          choices=dimred,
                          selected=selected)

        if('spatial' %in% names(obj$obsm)){
          app_object$imagerow_max <- list(slice=max(obj$obsm$spatial[,2]))
          app_object$imagerow_min <- list(slice=min(obj$obsm$spatial[,2]))

          tmp <- data.table::as.data.table(obj$obsm$spatial)
          colnames(tmp) <- c('imagecol', 'imagerow')
          tmp$slice <- 'slice'
          tmp$rn <- rownames(obj$obs)
          app_object$spatial_coords <- tmp
        }

      }

      app_object$rds <- obj

      # handle NA values in metadata &
      # save factor column names & levels
      factor_cols <- NULL
      num_cols <- NULL
      all_same <- NULL
      dropped <- list(toosmall=NULL, toobig=NULL)
      for(mc in colnames(mdata)){
        tmp <- mdata[, mc]

        if(!is.numeric(tmp)){
          if(is.factor(tmp) | is.logical(tmp)){

            if(is.factor(tmp)){
              tmp <- droplevels(tmp)
              lvls <- levels(tmp)
            } else {
              lvls <- as.character(unique(tmp))
              lvls <- lvls[order(lvls)]
            }

            if(any(is.na(tmp))){
              na_idx <- is.na(tmp)

              tmp <- as.character(tmp)
              tmp[na_idx] <- 'NA'

              tmp <- factor(tmp,
                        levels=c(lvls[!is.na(lvls)], 'NA'))
            }

            mdata[, mc] <- tmp

            lvls <- levels(mdata[, mc])

            # only keep levels that are actually present
            lvls <- lvls[lvls %in% mdata[, mc]]
          } else if(is.character(tmp)){
            lvls <- unique(tmp[!is.na(tmp)])
            lvls <- lvls[order(lvls)]
            if(any(is.na(tmp))){
              # add 'NA' level if not already present
              if(!'NA' %in% lvls) lvls <- c(lvls, 'NA')
              na_idx <- is.na(tmp)
              tmp[na_idx] <- 'NA'

              mdata[, mc] <- factor(tmp, levels=lvls)
            }
          }

          if(length(lvls) < 2){
            dropped$toosmall <- c(dropped$toosmall, mc)
          } else if(length(lvls) == nrow(mdata)){
            # this handles 'barcode' or 'cellid' columns
            dropped$toobig <- c(dropped$toobig, mc)
          } else {
            factor_cols <- c(factor_cols, mc)
            app_object$metadata_levels$all[[ mc ]] <- lvls
            app_object$metadata_levels$filtered[[ mc ]] <- lvls
          }
        } else {
          if(length(unique(tmp)) == 1){
            all_same <- c(all_same, mc)
          } else {
            num_cols <- c(num_cols, mc)
          }

          # get distribution of numeric metadata column
          tmp <- tmp[!is.na(tmp)]
          if(length(tmp) > 0){
            hh <- hist(tmp, breaks=20, plot=FALSE)
            hist_df <- data.frame(mids=hh$mids, counts=hh$counts)
            app_object$metadata_numeric$all[[ mc ]] <- hist_df
          }
        }
      }

      # if any factor columns are dropped show notification
      if(!all(unlist(lapply(dropped, is.null)))){
        msg <- ''
        if(!is.null(dropped$toosmall)){
          msg <- paste(paste(dropped$toosmall, collapse=', '), '(# levels < 2)')
        }

        if(!is.null(dropped$toobig)){
          tmp <- paste(paste(dropped$toobig, collapse=', '),
                       '(# levels > ',
                       config()$server$max_col_levels, ')')
          if(msg != '') msg <- paste0(msg, ', ', tmp)
          else msg <- tmp
        }
        showNotification(
          paste0('Warning: The following metadata columns will not be shown as grouping options: ', msg),
          type='warning',
          duration=20,
          id='metadata_notify'
        )
      }

      # if any numeric columns ignored, show notification
      if(length(all_same) > 0){
        showNotification(
          paste0('Warning: The following numeric metadata columns have a single value and will be skipped: ',
                 paste(all_same, collapse=', ')),
          type='warning',
          duration=20
        )
      }

      # convert to data frame if SingleCellExperiment object
      if(app_object$obj_type == 'SingleCellExperiment') mdata <- as.data.frame(mdata)
      app_object$metadata <- mdata

      meta_cols <- colnames(mdata)

      # read marker tables
      for(marker_type in c('allmarkers', 'consmarkers', 'demarkers')){
        # search in dataset root for marker tsvs
        f <- list.files(assay_base,
                        pattern=paste0(marker_type, '.*\\.(t|c)sv$'),
                        full.names=TRUE, ignore.case=TRUE)

        if(length(f) > 0){
            # if only one found, read it
            if(length(f) == 1)
              df <- readr::read_tsv(f)
            else {
              showNotification(
                paste('Multiple "', marker_type, '" files found!',
                      'Attempting to combine using "group" column'),
                type='warning'
              )
              # if multiple found, concatenate after adding additional 'group' column
              df_list <- lapply(f, function(x){
                           label <- tolower(basename(x))
                           if(grepl('\\.tsv$', label)) df <- readr::read_tsv(x)
                           else if(grepl('\\.csv$', label)) df <- readr::read_csv(x)

                           df$group <- sub('\\.(t|c)sv$', '', label)
                           df
                         })

              # handle column name mismatches
              col_list <- lapply(df_list, colnames)
              names(col_list) <- basename(f)

              # find common set of columns
              common_cols <- Reduce(intersect, col_list)

              # if not common columns found, skip
              if(length(common_cols) == 0){
                showNotification(
                  paste0('No common columns between "', marker_type, '" files! Skipping'),
                  type='error', duration=7
                )
                next
              }

              # common columns must have gene, lfc, padj columns
              all_cols <- c('gene_column', 'padj', 'lfc')
              cols_missing <- NULL
              for(cl in all_cols){
                idx <- which(common_cols %in% config()$server$markers[[ cl ]])
                if(length(idx) == 0) cols_missing <- c(cols_missing, cl)
              }

              # if required columns missing after join, show warning and/or skip
              # gene columns are required and must match
              if('gene_column' %in% cols_missing){
                showNotification(
                  paste0('Identical gene columns not found in all "', marker_type, '" files! Skipping'),
                  type='error', duration=7
                )
                next
              } else if(length(cols_missing) > 0){
                # show warning if some important column types are missing
                showNotification(
                  paste0('Required column types (', paste(cols_missing, collapse=','), ') not matching in "',
                         marker_type, '" files!'),
                  type='warning', duration=7
                )
              } else if(length(cols_missing) == 3){
                # all required column types cannot be missing
                showNotification(
                  'No required column types common between "', marker_type, '" files! Skipping',
                  type='error', duration=7
                )
                next
              }

              # check if any files have extra columns and show warning
              extra_cols <- lapply(col_list, function(x) setdiff(x, common_cols))
              extra_cols_num <- unlist(lapply(extra_cols, length))
              extra_cols_uniq <- unique(unname(unlist(extra_cols)))
              if(any(extra_cols_num > 0)){
                showNotification(
                  paste0('Columns are not identical between "', marker_type, '" files.',
                        'Extra columns (', paste(extra_cols_uniq, collapse=','), ') will be dropped from: ',
                        paste(names(extra_cols_num)[which(extra_cols_num > 0)], collapse=', ')),
                  type='warning'
                )
              }
              # join using common columns
              df <- do.call('rbind', lapply(df_list, function(x) x[, common_cols]))
            }

            # add dummy 'cluster' column if no cluster column present
            if(!'cluster' %in% colnames(df)) df[['cluster']] <- 'none'

            app_object[[ marker_type ]] <- df
        }
      }

      # hide 'Cell Markers' tab if no marker tables uploaded
      if(all(is.null(app_object$allmarkers),
             is.null(app_object$consmarkers),
             is.null(app_object$demarkers))){

        hideTab(inputId='mode', target='Cell Markers')
      } else {
        showTab(inputId='mode', target='Cell Markers')

      }

      # get important grouping vars
      grp_col_opts <- config()$server$grouping_column$cols

      grouping_vars <- intersect(grp_col_opts, meta_cols)

      # handle multiple regex patterns
      grp_idx <- unique(
                    unlist(
                      lapply(config()$server$grouping_column$regex,
                        function(x) grep(x, meta_cols)
                      )
                    )
                  )
      grouping_vars <- unique(c(grouping_vars, meta_cols[grp_idx]))

      # move important grouping vars to beginning
      grouping_vars <- c(grouping_vars, setdiff(factor_cols, grouping_vars))

      # add number of levels to grouping var name
      grp_var_names <-
        unlist(lapply(grouping_vars,
            function(x){
              nlevels <- length(app_object$metadata_levels$all[[ x ]])
              paste0(x, ' (n = ', nlevels, ')')
            }
        ))
      names(grouping_vars) <- grp_var_names

      # here we check the number of levels of grouping variables
      # and if the first variable has > 25 levels, we find the next variable
      # with fewer levels and move it to the first position
      #
      # - This prevents the default selection of grouping variable to be too high
      #   on first load
      grp_sizes <- unname(unlist(lapply(grouping_vars, function(x) length(app_object$metadata_levels$all[[ x ]]))))
      if(grp_sizes[1] > 25){
        idx <- which(grp_sizes <= 25)
        if(length(idx) > 0){
          top_var <- names(grouping_vars)[idx[1]]
          grouping_vars <- grouping_vars[c(top_var, setdiff(names(grouping_vars), top_var))]
        }
      }

      if(length(grouping_vars) == 0){
        showNotification(
          'No suitable grouping columns found in metadata!'
        )
      } else {
        app_object$grouping_vars <- grouping_vars
      }
      updateSelectInput(session, 'grp_by',
                        choices=grouping_vars)

      # get label columns
      color_column <- grouping_vars
      names(color_column) <- color_column

      # get colors for levels of the label columns
      label_cols_all <- lapply(color_column, function(x){
                          if(x %in% names(app_object$metadata_levels$all)){
                            lvls <- app_object$metadata_levels$all[[ x ]]

                            if(any(lvls %in% 'NA')){
                              idx <- lvls %in% 'NA'
                              cols <- scales::hue_pal()(length(lvls) - sum(idx))
                              nona <- lvls[!idx]

                              # get gray colors for none values
                              gray <- paste0('gray', seq(20, 80, by=round(60/sum(idx))))
                              grayhex <- unlist(lapply(gray, function(x){
                                           tmp <- as.vector(col2rgb(x))
                                           rgb(tmp[1], tmp[2], tmp[3], maxColorValue=255)
                                         }))
                              cols <- c(cols, grayhex[seq_len(sum(idx))])

                              if(sum(idx) > 1) names(cols) <- c(nona, paste0('NA', seq_len(sum(idx))))
                              else names(cols) <- c(nona, 'NA')
                            } else {
                              cols <- scales::hue_pal()(length(lvls))
                              names(cols) <- lvls
                            }
                            cols
                          }
                        })
      app_object$cluster_colors <- label_cols_all

      # update current project
      current$proj <- input$proj

      analysis_label <- basename(input$analysis)
      al <- assay_list$l[[ input$proj ]]
      idx <- which(unname(al) == input$analysis)
      if(length(idx) > 0 && !is.null(names(al)) && names(al)[idx[1]] != ''){
        analysis_label <- names(al)[idx[1]]
      }
      current$analysis <- analysis_label

      removeModal()
    }) # observeEvent

    # show loaded dataset
    output$current_obj <- renderUI({
      req(current$proj)

      tags$div(
        class='div-stats-card',
        tags$p('Currently loaded:'),
        tags$p('  - Project: ', tags$i(current$proj)),
        tags$p('  - Analysis: ', tags$i(current$analysis))
      )
    })

    # update gene scratchpad choices
    observeEvent(app_object$rds, {
      validate(
        need(!is.null(app_object$rds), '')
      )

      if(app_object$obj_type == 'seurat'){
        tmp_genes <- NULL
        for(assay in names(app_object$rds@assays)){
          if(inherits(app_object$rds@assays[[ assay ]], 'Assay5')){
            tmp_genes <- c(tmp_genes, rownames(app_object$rds@assays[[ assay ]]@features))
          } else {
            tmp_genes <- c(tmp_genes, rownames(app_object$rds@assays[[ assay ]]))
          }
        }
        all_genes$choices <- unique(tmp_genes)
      } else if(app_object$obj_type == 'SingleCellExperiment'){
        tmp_genes <- rownames(app_object$rds)
        for(altexp in altExpNames(app_object$rds)){
          tmp_genes <- c(tmp_genes, rownames(altExp(app_object$rds, altexp)))
        }
        all_genes$choices <- unique(tmp_genes)
      } else if(app_object$obj_type == 'anndata'){
        all_genes$choices <- rownames(app_object$rds$var)
      }

    }) # observeEvent

    reload_global <- reactive({
      input$plt_do

      # isolated flag to see if data is present
      # - this prevents this notif when app is first opened
      isolate({
        loaded <- !is.null(app_object$rds)
      })

      if(loaded){
        showNotification(
          'Refreshed global settings! Reload marker plots, metadata plots & cluster tree overlay to see effect',
          type='warning', duration=20
        )
      }
    })

    ##################### Filter controls ########################

    subset_args <- reactive({
      validate(
        need(!stop_flow(), '')
      )

      if(app_object$obj_type == 'seurat' | app_object$obj_type == 'SingleCellExperiment'){
        validate(
          need(input$assay != '', '')
        )
      }

      list(
        assay=input$assay
      )
    })

    metadata_args <- reactive({
      list(
        factor_levels=app_object$metadata_levels$all,
        numeric_dist=app_object$metadata_numeric$all
      )
    })

    apply_filters <- subsetServer('subset_tab',
                                  app_object,
                                  subset_args,
                                  metadata_args,
                                  reactive({ all_genes$choices }),
                                  reactive({ selected_points$bc }))

    observeEvent(apply_filters(), {
      bc <- apply_filters()

      validate(
        need(all(bc %in% rownames(app_object$metadata)), '')
      )

      # subset metadata levels
      idx <- which(rownames(app_object$metadata) %in% bc)
      mdata.dt <- data.table::as.data.table(app_object$metadata, keep.rownames=TRUE)
      mdata.dt <- mdata.dt[idx,]
      for(mc in names(app_object$metadata_levels$all)){
        lvls <- t(unique(mdata.dt[[ mc ]]))
        app_object$metadata_levels$filtered[[ mc ]] <- intersect(app_object$metadata_levels$all[[ mc ]], lvls)
      }

      # update numeric metadata
      for(mc in names(app_object$metadata_numeric$all)){
        tmp <- mdata.dt[[ mc ]]
        tmp <- tmp[!is.na(tmp)]
        if(length(tmp) > 0 && !all(is.na(tmp))){
          hh <- hist(tmp, breaks=20, plot=FALSE)
          hist_df <- data.frame(mids=hh$mids, counts=hh$counts)
          app_object$metadata_numeric$filtered[[ mc ]] <- hist_df
        }
      }
    })

    #################### Summary table ####################

    summary_args <- reactive({
      list(
        project=input$proj,
        analysis=input$analysis
      )
    })

    summaryServer('summ_tab', app_object, summary_args)

    ############################## Clustering Summary #######################################

    clust_summary_args <- reactive({
      list(
        dimred=input$dimred,
        grp_by=input$grp_by
      )
    })

    clustSummaryServer('clust_summ_tab', app_object,
                       apply_filters,
                       clust_summary_args, reload_global, config)

    ####################### Cluster Tree #########################################

    clustree_args <- reactive({
      list(
        dimred=input$dimred,
        grp_by=input$grp_by
      )
    })

    clustreeServer('clustree', app_object,
                   apply_filters,
                   clustree_args, reload_global, config)

    ############################## Markers #######################################

    marker_tbl_data <- markerTableServer('marker_tbl_tab',
                                         app_object,
                                         gene_scratchpad,
                                         reactive({ input$reset.genes }),
                                         reload_global,
                                         config)

    observeEvent(marker_tbl_data(), {
      ll <- marker_tbl_data()

      g <- ll$g

      updateSelectizeInput(session, 'gene.to.plot',
                           choices=all_genes$choices,
                           selected=g,
                           server=TRUE)

    })

    ############################## Gene scratchpad #######################################

    gene_scratchpad <- reactive({
      validate(
        need(!is.null(all_genes$choices), 'data not loaded')
      )

      g <- input$gene.to.plot
      if(!all(g %in% all_genes$choices)){
        g.diff <- g[!g %in% all_genes$choices]

        if(!is.null(all_genes$choices)){
          showNotification(
            paste('Warning: Skipping some genes not found in data set -',
                   paste(g.diff, collapse=', ')),
            type='warning', duration=5
          )
        }
        g <- setdiff(g, g.diff)

        updateSelectizeInput(session, 'gene.to.plot',
                             choices=all_genes$choices,
                             selected=g,
                             server=TRUE)
      } else if(is.null(g)){
        g <- ''
      }
      g
    })

    # observer to reset gene scratchpad
    observeEvent(input$reset.genes, {
      validate(
        need(!is.null(all_genes$choices), 'Loading ...')
      )

      updateSelectizeInput(session, 'gene.to.plot',
                           choices=all_genes$choices,
                           selected='',
                           server=TRUE)

    }) # observeEvent

    # observer to update gene scratchpad choices
    observeEvent(all_genes$choices, {
      # update gene selector with genes in object
      updateSelectizeInput(session, 'gene.to.plot',
                           choices=all_genes$choices,
                           selected='',
                           server=TRUE)
    }) # observeEvent

    ##################### UMAP plot ########################

    dimred_args <- reactive({
      list(
        dimred=input$dimred,
        grp_by=input$grp_by
      )
    })

    dimred_selected <- dimredServer('dimred_tab', app_object,
                                    apply_filters,
                                    dimred_args,
                                    reactive({ selected_points$bc }),
                                    reactive({ input$show_selection }),
                                    reactive({ input$reset_clicks_do }),
                                    reload_global,
                                    config)

    ##################### Marker Plots ########################

    plot_args <- reactive({
      list(
        assay=input$assay,
        dimred=input$dimred,
        grp_by=input$grp_by
      )
    })

    marker_plt_selected <- markerPlotServer('mrkrplt_tab',
                     app_object,
                     apply_filters,
                     gene_scratchpad,
                     plot_args,
                     reactive({ all_genes$choices }),
                     reactive({ selected_points$bc }),
                     reactive({ input$show_selection }),
                     reactive({ input$reset_clicks_do }),
                     reload_global,
                     config)

    ################## handle point selection #################

    observeEvent(c(dimred_selected(), marker_plt_selected()), {
      dim_pts <- dimred_selected()
      marker_pts <- marker_plt_selected()
      comb <- c(dim_pts, marker_pts)

      # flatten selections & give unique names
      all_sel <- list()
      for(i in seq_len(length(comb))){
        elem <- comb[[i]]
        names(elem) <- paste0(names(comb)[i], '_', seq_len(length(elem)))
        all_sel <- c(all_sel, elem)
      }

      if(!all(all_sel %in% selected_points$bc)){
        delta <- setdiff(names(all_sel), names(selected_points$bc))

        selected_points$bc <- c(selected_points$bc, all_sel[ delta ])
      }

    })

    # summary table showing current selections
    output$sel_df <- renderDT({
      sel_list <- selected_points$bc

      req(length(sel_list) > 0)

      sel_list_summary <- unlist(lapply(sel_list, length))
      sel_df <- data.frame(
                  selection_id=names(sel_list),
                  num_pts=unname(sel_list_summary)
                )
      datatable(sel_df,
                rownames=FALSE,
                selection='none',
                options=list(dom='tp', pageLength=5))

    })

    # module for downloading selections
    selectionServer('dload_clicks_ui',
                    reactive({ selected_points$bc }),
                    app_object)

    # show modal first when resetting
    observeEvent(input$reset_clicks, {
      np <- length(unique(unlist(selected_points$bc)))

      if(np > 0){
        showModal(
            modalDialog(
                div(tags$b(
                    paste0('Warning: This will remove ', np,
                           ' points from selection & cannot be undone. Are you sure?'),
                    style='color: red;')),
                footer=tagList(
                    modalButton('Cancel'),
                    actionButton('reset_clicks_do', 'Yes')
                )  # tagList
            )  # modalDialog
        )  # showModal
      } else {
        showNotification(
            'No points selected!', type='warning'
        )
      }
    })

    observeEvent(input$reset_clicks_do, {
      np <- length(unique(unlist(selected_points$bc)))
      showNotification(
          paste0('Clearing ', np,
                 ' points from selection')
      )
      selected_points$bc <- list()
      removeModal()
    })

    output$pt_selected <- renderUI({
      validate(
        need(length(selected_points$bc) > 0, 'No current selections')
      )

      np <- length(unique(unlist(selected_points$bc)))

      tagList(
        fluidRow(
          column(12, DTOutput('sel_df')),
          column(12, style='margin-top: 10px;',
            paste(np, 'points selected')
          )
        )
      )

    })

    ########################## Help #############################

    helpButtonServer('global_help', size='l')
    helpButtonServer('gene_scratchpad_help', size='l')
    helpButtonServer('ptselect_help', size='l')

  } # server

  shinyApp(ui=ui, server=server, ...)

}
