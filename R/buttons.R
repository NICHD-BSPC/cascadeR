#' Help button module
#'
#' @description
#' Module UI & server for help buttons.
#'
#' @param id Module id. This also doubles as prefixes for help text files.
#' @param ... other params passed to helpModal()
#'
#' @returns
#' UI returns tagList with help button UI.
#' Server invisibly returns NULL (used for side effects).
#'
#' @examples
#' library(shiny)
#'
#' # app with a single help button to show DE summary table details
#' if(interactive()){
#'   shinyApp(
#'     ui = fluidPage(
#'            helpButtonUI('dimred_help')
#'          ),
#'     server = function(input, output, session){
#'                helpButtonServer('dimred_help')
#'              }
#'   )
#' }
#'
#' @rdname helpmod
#' @name helpmod
NULL

#' @rdname helpmod
#' @export
helpButtonUI <- function(id){
  ns <- NS(id)

  actionButton(ns('help_btn'),
               label=NULL,
               icon=icon('question'),
               class='help-buttons')
}

#' @rdname helpmod
#' @export
helpButtonServer <- function(id, ...){
  moduleServer(
    id,

    function(input, output, session){

      ns <- NS(id)

      observeEvent(input$help_btn, {
        # convert id to full system path
        mdfile <- system.file('extdata', 'help',
                              paste0(sub('_help', '', id), '.md'),
                              package=packageName())

        showModal(
          helpModal(mdfile=mdfile, ...)
        )
      })

    }   # function
  ) # moduleServer
}


#' Help modal
#'
#' This generates a modal dialog that includes text
#' from a markdown file.
#'
#' @param mdfile path to markdown file
#' @param title Title of modal dialog
#' @param ... other params passed to modalDialog()
#'
#' @return Shiny modal dialog
#'
helpModal <- function(mdfile, title=NULL, ...){
  modalDialog(
      title=title,
      includeMarkdown(mdfile),
      footer=tagList(
          modalButton('OK')
      ),
      easyClose=TRUE,
      ...
  )
}

#' Download button module
#'
#' @param id Input id
#' @param outplot reactive plot handle
#' @param plot_type reactive/static value used for output filename
#' @param direction direction of phylogenetic tree
#'
#' @return Shiny UI & server element for the plot download button module
#'
#' @rdname dlmod
#' @name dlmod
NULL

#' @rdname dlmod
#' @export
downloadPlotUI <- function(id){
  ns <- NS(id)

  actionButton(ns('dload_btn'),
               label='Download',
               icon=icon('download'),
               class='dload-buttons')
}

#' @rdname dlmod
#' @export
downloadPlotServer <- function(id, outplot, plot_type, direction=NULL){
  moduleServer(
    id,

    function(input, output, session){

      ns <- session$ns

      observeEvent(input$dload_btn, {
        dims <- list(width=9, height=6)

        showModal(
          modalDialog(
            title='Save plot to PDF?',
            tagList(
              fluidRow(
                column(12,
                  span('Edit plot dimensions below ...',
                    style='font-style: italic; font-size: 15px;')
                ) # column
              ), # fluidRow
              fluidRow(style='margin-top: 15px;',
                column(6, 'height (in inches)'),
                column(6,
                  numericInput(ns('plot_ht'),
                               label=NULL,
                               value=dims$height)
                ) # column
              ), # fluidRow
              fluidRow(
                column(6, 'width (in inches)'),
                column(6,
                  numericInput(ns('plot_wd'),
                               label=NULL,
                               value=dims$width)
                ) # column
              ), # fluidRow

              uiOutput(ns('ppi_input'))
            ), # tagList
            footer=tagList(
                downloadButton(ns('download'), label='OK'),
                modalButton('Cancel')
            ),
            easyClose=TRUE
          )
        ) # showModal
      })

      # reactive to return plot filename & handles
      # both reactive and static values
      plot_filename <- reactive({
          if(is.reactive(plot_type)) plot_type()
          else plot_type
      })

      tree_direction <- reactive({
        if(is.reactive(direction)) direction()
        else direction
      })

      output$ppi_input <- renderUI({
        if(inherits(outplot(), 'plotly')){
          fluidRow(
            column(6, 'resolution (in ppi)'),
            column(6,
              selectInput(ns('plot_ppi'),
                          label=NULL,
                          choices=c('low (96 ppi)'=96,
                                    'high (300 ppi)'=300))
            ) # column
          ) # fluidRow
        }
      })

      output$download <- downloadHandler(
        filename = function(){
          paste0(plot_filename(), '.pdf')
        },
        content = function(file){
          # dendrogram & upset plot use base R graphics
          if(plot_filename() == 'clustree_single'){
            pdf(file, width=input$plot_wd, height=input$plot_ht)

            if(is.null(direction)){
              ape::plot.phylo(outplot(), cex=1.5)
            } else {
              ape::plot.phylo(outplot(), direction=tree_direction(), cex=1.5)
            }

            dev.off()

          } else if(plot_filename() %in% c('qc_filtered_upset')){
            pdf(file, width=input$plot_wd, height=input$plot_ht)
            print(outplot())
            dev.off()
          } else {
            # NOTE: this needs 'kaleido' module in python to be
            #       available for 'reticulate'
            if(inherits(outplot(), 'plotly')){
              ppi <- as.numeric(input$plot_ppi)

              proc <- basilisk::basiliskStart(cascade_env)
              on.exit(basilisk::basiliskStop(proc))

              save_pdf <- basilisk::basiliskRun(proc=proc, fun=function(plot, wd, ht, ppi, file){
                # check for kaleido and show notif if not found
                kaleido_available <- reticulate::py_module_available('kaleido')
                if(!kaleido_available){
                  return(FALSE)
                }
                req(kaleido_available)

                save_image(plot, file=file, width=wd*ppi, height=ht*ppi)
                return(TRUE)
              }, plot = outplot(), wd=input$plot_wd, ht=input$plot_ht, ppi=ppi, file=file)

              if(!save_pdf){
                showNotification(
                  paste('Python module "kaleido" not available!',
                        'This is required for PDF downloads of interactive plots'),
                  type='error'
                )
                req(FALSE)
              }
            } else if(inherits(outplot(), 'ggplot')){
              ggsave(file, plot = outplot(),
                   device='pdf',
                   width=input$plot_wd, height=input$plot_ht)
            } else {
              showNotification(
                'Warning: Download only supported for plotly/ggplot plots',
                type='warning'
              )
            }
          }
          removeModal()
        }
      )

    }   # function
  ) # moduleServer
}

#' Download file module
#'
#' UI & server for download file module
#'
#' @param id Input id
#' @param data reactive w data frame
#' @param file_type reactive/static value used for output filename
#'
#' @return Shiny UI & server for the file download button module
#'
#' @rdname dlfilemod
#' @name dlfilemod
#'
NULL

#' @rdname dlfilemod
#' @export
downloadFileUI <- function(id){
  ns <- NS(id)

  style <- 'padding-top: 2px;
    padding-bottom: 2px;
    padding-left: 5px;
    padding-right: 5px;
    margin-bottom: 10px;
    font-style: bold;'

  actionButton(ns('dload_btn'),
                 label='Download',
                 icon=icon('download'),
                 style=style)
}

#' @rdname dlfilemod
#' @export
downloadFileServer <- function(id, data, file_type){
  moduleServer(
    id,

    function(input, output, session){

      ns <- session$ns

      # reactive to return plot filename & handles
      # both reactive and static values
      filename <- reactive({
          if(is.reactive(file_type)) file_type()
          else file_type
      })

      observeEvent(input$dload_btn, {
        showModal(
          modalDialog(
            title=NULL,
            span('Download table as TSV?'),
            footer=tagList(
              downloadButton(ns('download'), label='OK'),
              modalButton('Cancel')
            ),
            easyClose=TRUE
          ) # modalDialog
        ) # showModal
      }) # observerEvent

      output$download <- downloadHandler(
        filename = function(){
          paste0(filename(), '.tsv')
        },
        content = function(file){
          df <- data()
          readr::write_tsv(as.data.frame(df), file)

          removeModal()
        }
      )

    }   # function
  ) # moduleServer
}
