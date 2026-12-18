#' Link the points of a map to the rows of a table
#'
#' @description Links a leaflet map and a DT table that show the same points,
#' one row per point, in the order of `points()`:
#' * clicking a point on the map selects its row in the table and shows the
#'   page that holds it;
#' * selecting a row in the table circles its point on the map and pans the
#'   map to it when it is out of view.
#'
#' The markers of the map must have `layerId = ~id_point`, and the table must
#' use single row selection. Call it once in the server function of a module.
#'
#' @param input,session The `input` and `session` of the module.
#' @param map_id,table_id Output ids of the map and the table, without
#' namespace.
#' @param points A reactive returning an sf object of points in EPSG:4326,
#' with column `id_point`, in the order of the table rows.
#' @param page_length The number of rows per page of the table.
#' @return Called for its side effects: two observers.
#' @noRd
link_map_table <- function(
  input,
  session,
  map_id,
  table_id,
  points,
  page_length = 10
) {
  table_proxy <- DT::dataTableProxy(table_id, session = session)
  map_proxy <- leaflet::leafletProxy(map_id, session = session)

  # Map to table
  observeEvent(input[[paste0(map_id, "_marker_click")]], {
    id <- input[[paste0(map_id, "_marker_click")]]$id
    row <- match(id, points()$id_point)
    req(!is.na(row))

    DT::selectRows(table_proxy, row)
    # The position of the row among the rows shown, sorted and filtered
    position <- match(row, input[[paste0(table_id, "_rows_all")]])
    if (!is.na(position)) {
      DT::selectPage(table_proxy, (position - 1) %/% page_length + 1)
    }
  })

  # Table to map
  observeEvent(
    input[[paste0(table_id, "_rows_selected")]],
    {
      leaflet::clearGroup(map_proxy, "selected_point")
      row <- input[[paste0(table_id, "_rows_selected")]]
      req(length(row) == 1)

      pt <- points()[row, ]
      xy <- sf::st_coordinates(pt)
      leaflet::addCircleMarkers(
        map_proxy,
        data = pt,
        radius = 10,
        color = "#ff7f00",
        weight = 3,
        fill = FALSE,
        group = "selected_point",
        options = leaflet::pathOptions(interactive = FALSE)
      )

      bounds <- input[[paste0(map_id, "_bounds")]]
      in_view <- !is.null(bounds) &&
        xy[1, "X"] >= bounds$west &&
        xy[1, "X"] <= bounds$east &&
        xy[1, "Y"] >= bounds$south &&
        xy[1, "Y"] <= bounds$north
      if (!in_view) {
        zoom <- input[[paste0(map_id, "_zoom")]]
        leaflet::setView(
          map_proxy,
          lng = xy[1, "X"],
          lat = xy[1, "Y"],
          zoom = if (is.null(zoom)) 12 else zoom
        )
      }
    },
    ignoreNULL = FALSE
  )

  invisible(NULL)
}
