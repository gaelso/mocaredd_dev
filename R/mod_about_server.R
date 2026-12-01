#' About module server function
#'
#' @noRd
mod_about_server <- function(id, rv) {

  moduleServer(id, function(input, output, session) {

    ns <- session$ns

    ## Demo datasets, also the templates to fill in
    output$dl_example <- downloadHandler(
      filename = function(){"mocaredd-templatev2-simple.xlsx"},
      content  = function(file){file.copy(system.file("extdata/mocaredd-templatev2-simple.xlsx", package = "mocaredd"), file)}
    )

    output$dl_example_inter <- downloadHandler(
      filename = function(){"mocaredd-templatev2-4pools.xlsx"},
      content  = function(file){file.copy(system.file("extdata/mocaredd-templatev2-4pools.xlsx", package = "mocaredd"), file)}
    )

  }) ## END module server function

}
