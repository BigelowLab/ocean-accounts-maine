# Bump this whenever fetch_aquaculture() changes what it saves (new layers or
# columns). read_aquaculture() re-downloads any saved copy made with an older
# version, so the app never shows out-of-date categories.
AQUACULTURE_FORMAT_VERSION = 2

#' Query a public ArcGIS REST feature layer as an sf table
#'
#' Pages through the layer's results (ArcGIS returns at most a few thousand
#' features per request) and returns them as one sf table in WGS84.
#'
#' @param layer_url chr, the layer URL, ending in .../FeatureServer/<n> or .../MapServer/<n>
#' @param where chr, an SQL filter, e.g. "STATUS IN ('A','P')"
#' @param out_fields chr, the fields to return
#' @param page_size int, features per request (at most the layer's MaxRecordCount)
#' @return sf table in EPSG:4326
arcgis_query = function(layer_url,
                        where = "1=1",
                        out_fields = "*",
                        page_size = 1000) {
  pages = list()
  offset = 0
  repeat {
    url = paste0(
      layer_url, "/query?",
      "where=", utils::URLencode(where, reserved = TRUE),
      "&outFields=", utils::URLencode(paste(out_fields, collapse = ","), reserved = TRUE),
      "&outSR=4326&f=geojson",
      "&orderByFields=OBJECTID",
      "&resultOffset=", offset,
      "&resultRecordCount=", page_size)
    x = tryCatch(
      sf::read_sf(url, quiet = TRUE),
      error = function(e) stop(
        "Could not read ", layer_url, "\n",
        "Open that address in a browser to check it. If the layer has moved, ",
        "copy its current address from the DMR open data page ",
        "('I want to use this' > 'View API Resources' > GeoService) and pass ",
        "it to fetch_aquaculture() as lease_url or lpa_url.\n",
        "Original error: ", conditionMessage(e), call. = FALSE))
    if (nrow(x) > 0) pages[[length(pages) + 1]] = x
    if (nrow(x) < page_size) break
    offset = offset + page_size
  }
  if (length(pages) == 0) stop("No features returned from ", layer_url)
  do.call(rbind, pages)
}

# Pick the first of several possible column names (any capitalisation);
# returns NA if none is present, so a renamed or missing field doesn't stop the
# download.
pick_col = function(x, candidates, na = NA_character_) {
  hit = match(tolower(candidates), tolower(names(x)))
  hit = hit[!is.na(hit)]
  if (length(hit) == 0) return(rep(na, nrow(x)))
  x[[hit[1]]]
}

# Keep rows whose status matches the codes. Works with codes ("A") or
# words ("Active"), since each word starts with its code.
keep_status = function(status, codes) {
  if (all(is.na(status))) return(rep(TRUE, length(status)))
  toupper(substr(trimws(status), 1, 1)) %in% toupper(codes)
}

# One point per feature, as an attribute table plus long/lat columns.
# Polygons become a point inside their boundary (computed in UTM 19N metres);
# points are used as they are.
site_points = function(x) {
  if (nrow(x) == 0) {
    return(dplyr::mutate(sf::st_drop_geometry(x), long = numeric(0), lat = numeric(0)))
  }
  if (!all(sf::st_geometry_type(x) == "POINT")) {
    sf::st_agr(x) = "constant"   # attributes apply to the whole feature
    x = x |>
      sf::st_make_valid() |>
      sf::st_transform(26919) |>
      sf::st_point_on_surface() |>
      sf::st_transform(4326)
  }
  xy = sf::st_coordinates(sf::st_geometry(x))
  dplyr::mutate(sf::st_drop_geometry(x), long = xy[, 1], lat = xy[, 2])
}

#' Download Maine DMR aquaculture leases, lease applications and LPA sites
#'
#' Fetches Maine DMR aquaculture lease sites, lease applications under review
#' and Limited Purpose Aquaculture (LPA) license sites from DMR's public
#' ArcGIS Online layers (the data behind the DMR open data hub), keeps the
#' fields the app needs, and saves them as one table. No contact details
#' (names, phone numbers, emails) are kept.
#'
#' Leases and applications are polygons; each is reduced to a point inside
#' its boundary so it can be mapped like the other sites.
#'
#' @export
#' @param filename chr, where to save the table (an .rds file)
#' @param lease_status chr, lease status codes to keep: A = active,
#'   P = renewal or standard application pending, E = expired, T = terminated
#' @param lpa_status chr, LPA status codes to keep: A = active, P = pending,
#'   T = terminated
#' @param lease_url chr, the aquaculture leases layer (polygons)
#' @param lpa_url chr, the Limited Purpose Aquaculture sites layer (points)
#' @param app_url chr, the lease applications under review layer (polygons);
#'   set to NULL to skip it
#' @return the table, invisibly (see [read_aquaculture()] for its columns)
fetch_aquaculture = function(filename = oame_path("Aquaculture", "dmr_aquaculture_sites.rds"),
                             lease_status = c("A", "P"),
                             lpa_status = "A",
                             lease_url = "https://services1.arcgis.com/RbMX0mRVOFNTdLzd/arcgis/rest/services/DMR_Maine_Aquaculture_Leases/FeatureServer/116",
                             lpa_url = "https://services1.arcgis.com/RbMX0mRVOFNTdLzd/arcgis/rest/services/Maine_DMR_Limited_Purpose_Aquaculture_(LPA)_Points/FeatureServer/117",
                             app_url = "https://services1.arcgis.com/RbMX0mRVOFNTdLzd/arcgis/rest/services/AQ_Lease_Apps_Under_Review_POLY_3_view/FeatureServer/15") {
  
  # Standard and experimental leases (polygons). All fields are requested and
  # status is filtered here, so small differences in field names don't break
  # the query; contact fields are dropped below and never saved.
  leases = arcgis_query(lease_url)
  leases = leases[keep_status(pick_col(leases, c("STATUS", "Status")), lease_status), ]
  lease_pts = site_points(leases)
  leases = dplyr::tibble(
    category  = "Aquaculture lease",
    site_id   = pick_col(lease_pts, c("SITE_ID", "SiteID", "Site_ID")),
    species   = pick_col(lease_pts, c("PRIMARYSP", "Species", "PRIMARY_SP")),
    type      = pick_col(lease_pts, c("LEASE_TYPE", "LeaseType", "Lease_Type")),
    status    = pick_col(lease_pts, c("STATUS", "Status")),
    waterbody = pick_col(lease_pts, c("WATERBODY", "WaterBody", "Water_Body")),
    town      = pick_col(lease_pts, c("CITY", "Town", "Site_Town")),
    acres     = as.numeric(pick_col(lease_pts, c("Acres", "ACRES"), na = NA_real_)),
    url       = pick_col(lease_pts, c("decision_url", "Decision_URL", "DECISION_URL")),
    long      = lease_pts$long,
    lat       = lease_pts$lat)
  
  # Lease applications under review (polygons). All are kept: every
  # application in this layer is still being reviewed.
  apps = NULL
  if (!is.null(app_url)) {
    app_pts = site_points(arcgis_query(app_url))
    apps = dplyr::tibble(
      category  = "Lease application",
      site_id   = pick_col(app_pts, c("DMR_App_ID", "App_ID", "SITE_ID", "Site_ID")),
      species   = pick_col(app_pts, c("Species", "PRIMARYSP", "Proposed_Species")),
      type      = pick_col(app_pts, c("App_Type", "LEASE_TYPE", "Lease_Type", "Type")),
      status    = "Under review",
      waterbody = pick_col(app_pts, c("WaterBody", "WATERBODY", "Water_Body")),
      town      = pick_col(app_pts, c("Town", "CITY", "Site_Town", "Municipality")),
      acres     = as.numeric(pick_col(app_pts, c("Acres", "ACRES"), na = NA_real_)),
      url       = pick_col(app_pts, c("App_URL", "Application_URL", "URL", "Link")),
      long      = app_pts$long,
      lat       = app_pts$lat)
  }
  
  # Limited Purpose Aquaculture licenses (points)
  lpa = arcgis_query(lpa_url)
  lpa = site_points(lpa[keep_status(pick_col(lpa, c("Status", "STATUS")), lpa_status), ])
  lpa = dplyr::tibble(
    category  = "LPA site",
    site_id   = pick_col(lpa, c("SITE_ID", "SiteID", "Site_ID")),
    species   = pick_col(lpa, c("Species", "SPECIES")),
    type      = pick_col(lpa, c("Purpose", "PURPOSE")),
    status    = pick_col(lpa, c("Status", "STATUS")),
    waterbody = pick_col(lpa, c("WaterBody", "WATERBODY", "Water_Body")),
    town      = pick_col(lpa, c("Site_Town", "Town", "CITY")),
    acres     = NA_real_,
    url       = NA_character_,
    long      = lpa$long,
    lat       = lpa$lat)
  
  x = dplyr::bind_rows(leases, apps, lpa) |>
    dplyr::filter(!is.na(.data$lat), !is.na(.data$long))
  attr(x, "fetched") = Sys.time()
  attr(x, "layers") = c(lease = lease_url, lpa = lpa_url, app = app_url)
  attr(x, "format_version") = AQUACULTURE_FORMAT_VERSION
  
  dir.create(dirname(filename), recursive = TRUE, showWarnings = FALSE)
  saveRDS(x, filename)
  invisible(x)
}
