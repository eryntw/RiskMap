## pixel_functions.R ##
## Which species is behind each pixel? For 060_pixelmap.R.
##
##   build_top_species()    raster of the species that sets each pixel of a vulnerability map,
##                          with a lookup table (species, score, area where it is on top)
##   species_at_point()     every species predicted at a point, at full (30 m) resolution
##   build_web_presence()   coarser presence layers for the clickable map
##   make_pixel_map()       clickable map (leaflet widget) for the HTML report
##
## Input `tbl` is always vuln_sdm_tbl from 030: one row per species x scenario x region x
## variant, with columns group, scenario, region, variant, uCode, score, use, path.
## Uses check_same_grid() from the 030 functions and zone_levels / zone_colours from
## zone_functions.R.

## species_ids ##
# One whole number per species, the same on every map, so rasters of different
# scenarios can be compared. Sorted by name; changes only if the species list changes.
species_ids <- function(tbl) {
  codes <- sort(unique(tbl$uCode))
  tibble::tibble(species_id = seq_along(codes), uCode = codes)
}

## build_top_species ##
# Raster of the species with the highest score in each pixel, for one scenario x group x
# region x variant. Same method and same pixels as build_vuln_map().
#
# Ties: if two species in a pixel have exactly the same score, the raster keeps the first by
# name. The lookup column `same_score_as` names the others, and species_at_point() lists all.
#
# vuln_tif: the matching map from 030. The function stops if the two disagree, which happens
# when 030 has been rerun only in part.
# Returns the paths of the tif and of its lookup csv (use with format = "file").
build_top_species <- function(tbl, scenario, group, region, variant, ids, vuln_tif, out_dir,
                              chunk_size = 100, memfrac = 0.1) {
  
  map_name <- paste(scenario, group, region, variant, sep = "_")
  
  ## step 1: this map's species, highest score first (the sort is essential) ##
  # .env$ = the function argument, .data$ = the column of the same name
  x <- tbl |>
    dplyr::filter(.data$scenario == .env$scenario, .data$group == .env$group,
                  .data$region == .env$region, .data$variant == .env$variant) |>
    dplyr::arrange(dplyr::desc(.data$score), .data$uCode) |>
    dplyr::left_join(ids, by = "uCode", relationship = "many-to-one")
  if (nrow(x) == 0) stop("No mapped species for ", map_name, call. = FALSE)
  stopifnot("a species appears twice on one map" = !anyDuplicated(x$uCode))
  check_same_grid(x$path)
  
  ## step 2: output, scratch folder, terra settings ##
  fs::dir_create(out_dir)
  out_tif <- fs::path(out_dir, paste0("top_species_", map_name, ".tif"))
  out_csv <- fs::path(out_dir, paste0("top_species_", map_name, ".csv"))
  tmp_dir <- fs::dir_create(fs::path(out_dir, paste0(".tmp_", map_name)))
  on.exit(fs::dir_delete(tmp_dir), add = TRUE)
  terra::terraOptions(memfrac = memfrac)
  wopt <- list(datatype = "INT2U", gdal = c("COMPRESS=DEFLATE", "TILED=YES"))
  
  ## step 3: per chunk, the rank of the best species present (1 = highest score) ##
  chunks <- split(seq_len(nrow(x)), ceiling(seq_len(nrow(x)) / chunk_size))
  chunk_files <- purrr::imap_chr(chunks, \(idx, k) {
    f     <- as.character(fs::path(tmp_dir, paste0("chunk_", k, ".tif")))
    stk   <- terra::rast(x$path[idx])
    pres  <- terra::app(stk, "max", na.rm = TRUE)
    first <- terra::app(stk, "which.max", na.rm = TRUE)
    # position within the chunk becomes the rank within the whole map
    terra::ifel(pres > 0, first + (idx[1] - 1), NA, filename = f, overwrite = TRUE, wopt = wopt)
    f
  })
  
  ## step 4: best rank across chunks ##
  rank <- terra::app(terra::rast(chunk_files), "min", na.rm = TRUE,
                     filename = as.character(fs::path(tmp_dir, "rank.tif")), wopt = wopt)
  
  ## step 5: the species' scores must reproduce 030's map ##
  vuln <- terra::rast(vuln_tif)
  terra::compareGeom(rank, vuln)
  gap <- terra::ifel(is.na(rank) & is.na(vuln), 0,
                     abs(terra::subst(rank, seq_len(nrow(x)), x$score) - vuln))
  # a pixel that is NA on one map only stays NA in `gap`
  n_na    <- terra::global(gap, "isNA")[[1]]
  max_gap <- terra::global(gap, "max", na.rm = TRUE)[[1]]
  if (n_na > 0 || max_gap > 1e-3) {
    stop("Species raster and vulnerability map disagree for ", map_name, " (", n_na,
         " pixels mapped on one only, largest score difference ", signif(max_gap, 3),
         "). Rerun 030, then this script.", call. = FALSE)
  }
  
  ## step 6: rank to species id, with the names attached for QGIS ##
  top <- terra::subst(rank, seq_len(nrow(x)), x$species_id)
  levels(top) <- as.data.frame(dplyr::transmute(dplyr::arrange(x, .data$species_id),
                                                .data$species_id, species = .data$uCode))
  names(top) <- "species"
  terra::writeRaster(top, out_tif, overwrite = TRUE, datatype = "INT2U",
                     gdal = c("COMPRESS=DEFLATE", "TILED=YES"))
  
  ## step 7: lookup table, with the area where each species has the highest score ##
  area <- terra::zonal(terra::cellSize(rank, unit = "km", mask = TRUE), rank, "sum", na.rm = TRUE)
  x |>
    dplyr::mutate(rank = dplyr::row_number(),
                  # 0 = on the map, but always under a species with a higher score
                  top_area_km2 = dplyr::coalesce(area[[2]][match(.data$rank, area[[1]])], 0),
                  top_area_pct = 100 * .data$top_area_km2 / sum(.data$top_area_km2)) |>
    dplyr::group_by(.data$score) |>
    dplyr::mutate(same_score_as = purrr::map_chr(.data$uCode, \(s) {
      paste(setdiff(.data$uCode, s), collapse = "; ")
    })) |>
    dplyr::ungroup() |>
    dplyr::select("species_id", "uCode", "scenario", "group", "region", "variant", "rank",
                  "score", "use", "top_area_km2", "top_area_pct", "same_score_as") |>
    readr::write_csv(out_csv, na = "")
  
  as.character(c(out_tif, out_csv))
}

## species_at_point ##
# Every species predicted at one or more points, highest score first.
#
#   species_at_point(137.5, -32.4, tbl)                       all scenarios
#   species_at_point(137.5, -32.4, tbl, scenario = "wind", zones = zones)
#
# lon, lat: longitude and latitude (one or several points), or x and y with another `crs`
# zones:    optional, zone_species from 040 for one reference set; adds the species' zone
# Returns one row per point x scenario x region x group x species. `is_top` marks the species that sets
# the vulnerability map there (all of them if tied).
species_at_point <- function(lon, lat, tbl, scenario = NULL, variant = "impute",
                             zones = NULL, crs = "EPSG:4326") {
  
  stopifnot("lon and lat must have the same length" = length(lon) == length(lat))
  x <- dplyr::filter(tbl, .data$variant == .env$variant)
  if (!is.null(scenario)) x <- dplyr::filter(x, .data$scenario %in% .env$scenario)
  if (nrow(x) == 0) stop("No species for this scenario and variant", call. = FALSE)
  pts <- terra::vect(cbind(lon, lat), type = "points", crs = crs)
  
  ## read each SDM once per region, at every point; > 0 means the species is predicted there ##
  hits <- x |>
    dplyr::distinct(.data$region, .data$path) |>
    dplyr::group_split(.data$region) |>
    purrr::map(\(d) {
      r <- terra::rast(d$path)
      v <- as.matrix(terra::extract(r, terra::project(pts, terra::crs(r)), ID = FALSE))
      at <- which(!is.na(v) & v > 0, arr.ind = TRUE)
      tibble::tibble(point = unname(at[, 1]), region = d$region[1], path = d$path[at[, 2]])
    }) |>
    purrr::list_rbind()
  
  if (nrow(hits) == 0) {
    message("No assessed species is predicted here, or the point is outside the pilot areas.")
  }
  
  out <- hits |>
    dplyr::mutate(lon = .env$lon[.data$point], lat = .env$lat[.data$point]) |>
    dplyr::inner_join(x, by = c("region", "path"), relationship = "many-to-many") |>
    dplyr::group_by(.data$point, .data$region, .data$scenario, .data$group) |>
    dplyr::mutate(is_top = .data$score == max(.data$score, -Inf)) |>
    dplyr::ungroup() |>
    dplyr::arrange(.data$point, .data$region, .data$scenario, .data$group,
                   dplyr::desc(.data$score), .data$uCode) |>
    dplyr::select("point", "lon", "lat", "region", "scenario", "group", "uCode", "score",
                  "is_top", "use")
  
  if (!is.null(zones)) out <- add_species_zone(out, zones, variant)
  out
}

## add_species_zone ##
# Joins each species' final zone (risk matrix) from 040. `zones` must hold one reference set.
add_species_zone <- function(x, zones, variant) {
  z <- zones |>
    dplyr::filter(.data$variant == .env$variant) |>
    dplyr::transmute(.data$group, .data$scenario, .data$uCode, zone = as.character(.data$zone))
  stopifnot("zones must hold one reference set: filter zone_species by ref_set first" =
              !anyDuplicated(z))
  dplyr::left_join(x, z, by = c("group", "scenario", "uCode"), relationship = "many-to-one")
}

## build_web_presence ##
# Presence of every species in one region on a coarser grid, for the clickable map. A cell
# counts as present if the species is predicted anywhere inside it, so no species is lost and
# each cell shows the highest score within it (small patches look bigger than they are).
#
# fact: how many 30 m pixels per side go into one cell. 10 = 300 m.
# Returns the paths of a tif (one 0/1 layer per SDM file) and of a csv naming the layers.
build_web_presence <- function(tbl, region, variant, out_dir, fact = 10, memfrac = 0.1) {
  
  ## one layer per SDM file: species that share a file (e.g. a subspecies on its parent's SDM)
  ## and the scenarios all use the same layer ##
  files <- tbl |>
    dplyr::filter(.data$region == .env$region, .data$variant == .env$variant) |>
    dplyr::distinct(.data$path) |>
    dplyr::arrange(.data$path) |>
    dplyr::mutate(layer = dplyr::row_number())
  if (nrow(files) == 0) stop("No mapped species for ", region, " / ", variant, call. = FALSE)
  check_same_grid(files$path)
  
  fs::dir_create(out_dir)
  out <- fs::path(out_dir, paste0("web_presence_", region, "_", variant, c(".tif", ".csv")))
  terra::terraOptions(memfrac = memfrac)
  
  ## one file at a time keeps memory low ##
  coarse <- purrr::map(files$path, \(p) {
    terra::aggregate(terra::rast(p), fact, "max", na.rm = TRUE)
  }) |>
    terra::rast()
  coarse <- terra::ifel(is.na(coarse), 0, coarse > 0)
  
  ## web maps use EPSG:3857. Its units are stretched by 1 / cos(latitude), so the cell size is
  ## stretched too and stays about the same on the ground ##
  centre <- terra::vect(cbind(mean(terra::ext(coarse)[1:2]), mean(terra::ext(coarse)[3:4])),
                        type = "points", crs = terra::crs(coarse))
  lat <- terra::crds(terra::project(centre, "EPSG:4326"))[, 2]
  web <- terra::project(coarse, "EPSG:3857", method = "near",
                        res = terra::res(coarse)[1] / cos(lat * pi / 180))
  names(web) <- paste0("layer_", files$layer)
  terra::writeRaster(terra::ifel(is.na(web), 0, web), out[1], overwrite = TRUE,
                     datatype = "INT1U", gdal = "COMPRESS=DEFLATE")
  readr::write_csv(files, out[2])
  as.character(out)
}

## make_pixel_map ##
# Clickable map of one region. Pick a scenario and a layer (vulnerability or zones), click, and
# a pop-up lists the species predicted in that cell. Everything is inside the widget, so it
# works in an HTML report without a server; only the background map needs the internet.
#
# web_files: build_web_presence() output
# zones:     zone_species from 040, one reference set
# scenario_labels: named vector, e.g. c(wind = "Wind farm")
make_pixel_map <- function(web_files, tbl, zones, region, variant,
                           scenario_labels = NULL, height = 560) {
  
  web   <- terra::rast(web_files[1])
  files <- readr::read_csv(web_files[2], show_col_types = FALSE)
  stopifnot("web presence tif and csv do not match" = terra::nlyr(web) == nrow(files))
  
  ## step 1: one row per species x scenario, with its layer, score and zone ##
  x <- tbl |>
    dplyr::filter(.data$region == .env$region, .data$variant == .env$variant) |>
    add_species_zone(zones, variant) |>
    dplyr::mutate(layer = match(.data$path, files$path),
                  zone_code = match(.data$zone, zone_levels))
  stopifnot("a species has no presence layer: rebuild build_web_presence()" = !anyNA(x$layer),
            "a mapped species has no zone: rerun 040" = !anyNA(x$zone_code))
  
  scn <- unique(x$scenario)
  labels <- stats::setNames(stringr::str_to_sentence(scn), scn)
  known <- intersect(scn, names(scenario_labels))
  labels[known] <- unlist(scenario_labels[known])
  
  ## step 2: presence as 1 bit per cell and layer, compressed ##
  # terra's cell order (row by row from the top left) is also the order used in the JavaScript
  n_cell <- terra::ncell(web)
  bits <- purrr::map(seq_len(terra::nlyr(web)), \(i) {
    v <- as.integer(terra::values(web[[i]], mat = FALSE) > 0)
    packBits(c(v, integer(-n_cell %% 8)), type = "raw") # pad to whole bytes
  })
  blob <- jsonlite::base64_enc(memCompress(do.call(c, bits), type = "gzip")) # zlib format
  
  ## step 3: data for the JavaScript ##
  e <- as.vector(terra::ext(web))
  data <- list(
    nrow = terra::nrow(web), ncol = terra::ncol(web),
    xmin = e[["xmin"]], ymax = e[["ymax"]], res = terra::res(web),
    bits = gsub("\n", "", blob, fixed = TRUE),
    scenarios = purrr::map(scn, \(s) list(id = s, label = labels[[s]])),
    groups = I(sort(unique(x$group))),
    # zero-based layer index for JavaScript
    species = dplyr::transmute(x, name = gsub("_", " ", .data$uCode), .data$group,
                               .data$scenario, score = round(.data$score, 2),
                               zone = .data$zone_code, .data$use, layer = .data$layer - 1L),
    zone_names = c("Go", "Application", "No-go"),
    zone_colours = unname(zone_colours[zone_levels]),
    # same colours as plot_vuln(): inferno reversed, fixed at 1 to 100
    ramp = substr(viridisLite::inferno(100, direction = -1), 1, 7)
  )
  
  ## step 4: map ##
  box <- as.vector(terra::ext(terra::project(terra::as.polygons(terra::ext(web),
                                                                crs = terra::crs(web)),
                                             "EPSG:4326")))
  leaflet::leaflet(height = height, width = "100%") |>
    leaflet::addProviderTiles("CartoDB.Positron", group = "Plain") |>
    leaflet::addProviderTiles("Esri.WorldImagery", group = "Satellite") |>
    leaflet::addLayersControl(baseGroups = c("Plain", "Satellite"), position = "bottomleft") |>
    leaflet::addScaleBar(position = "bottomright") |>
    leaflet::fitBounds(box[["xmin"]], box[["ymin"]], box[["xmax"]], box[["ymax"]]) |>
    htmlwidgets::onRender(pixel_map_js, data = data)
}

## save_pixel_map ##
# The same map as a single html file, to open or send on its own (e.g. beside the Word report)
save_pixel_map <- function(widget, path, title) {
  fs::dir_create(fs::path_dir(path))
  htmlwidgets::saveWidget(widget, fs::path_abs(path), selfcontained = TRUE, title = title)
  # saveWidget() can leave its helper folder behind; everything is already inside the html
  unlink(paste0(fs::path_ext_remove(path), "_files"), recursive = TRUE)
  as.character(path)
}

## JavaScript of the clickable map (runs in the reader's browser) ##
pixel_map_js <- r"---(
async function(el, x, d) {
  const map = this, nCell = d.nrow * d.ncol, bytes = Math.ceil(nCell / 8);

  // rows of the species table (htmlwidgets sends a data frame as columns)
  const S = d.species.name.map((_, i) => {
    const o = {};
    for (const k in d.species) o[k] = d.species[k][i];
    return o;
  });

  // unpack the presence bits
  const zipped = Uint8Array.from(atob(d.bits), c => c.charCodeAt(0));
  const bits = new Uint8Array(await new Response(
    new Blob([zipped]).stream().pipeThrough(new DecompressionStream('deflate'))).arrayBuffer());
  const present = (layer, cell) => (bits[layer * bytes + (cell >> 3)] >> (cell & 7)) & 1;

  // choices
  const plural = g => g === 'animal' ? 'animals' : g === 'plant' ? 'plants' : g;
  const layers = [];
  d.groups.forEach(g => layers.push({view: 'score', groups: [g], label: 'Vulnerability: ' + plural(g)}));
  if (d.groups.length > 1)
    layers.push({view: 'zone', groups: d.groups, label: 'Zones: ' + d.groups.map(plural).join(' and ')});
  d.groups.forEach(g => layers.push({view: 'zone', groups: [g], label: 'Zones: ' + plural(g)}));

  const esc = s => String(s).replace(/[&<>"]/g, c => ({'&': '&amp;', '<': '&lt;', '>': '&gt;', '"': '&quot;'}[c]));
  const options = a => a.map((o, i) => '<option value="' + i + '">' + esc(o.label) + '</option>').join('');
  const box = L.control({position: 'topright'});
  box.onAdd = () => {
    const div = L.DomUtil.create('div', 'info legend');
    div.style.cssText = 'background:#fff;color:#222;padding:8px 10px;border-radius:4px;' +
      'box-shadow:0 1px 4px rgba(0,0,0,.3);font:13px/1.5 sans-serif';
    div.innerHTML = '<label>Development<br><select class="px-scn">' + options(d.scenarios) +
      '</select></label><br><label>Map<br><select class="px-lyr">' + options(layers) +
      '</select></label><div class="px-key" style="margin-top:6px"></div>' +
      '<div style="margin-top:4px;color:#555">Click the map to list species</div>';
    L.DomEvent.disableClickPropagation(div);
    L.DomEvent.disableScrollPropagation(div);
    return div;
  };
  box.addTo(map);
  const pick = c => el.querySelector(c);

  // species on the current map, the one that decides a pixel first
  let cur, layer, overlay, mark;
  const swatch = (col, txt) => '<span style="display:inline-block;width:12px;height:12px;' +
    'margin-right:5px;vertical-align:-1px;background:' + col + '"></span>' + txt + '<br>';

  function draw() {
    const scn = d.scenarios[pick('.px-scn').value].id;
    layer = layers[pick('.px-lyr').value];
    cur = S.filter(s => s.scenario === scn && layer.groups.includes(s.group));
    cur.sort((a, b) => layer.view === 'zone' && b.zone !== a.zone ? b.zone - a.zone
                                                                  : b.score - a.score);
    const cv = document.createElement('canvas');
    cv.width = d.ncol; cv.height = d.nrow;
    const ctx = cv.getContext('2d'), img = ctx.createImageData(d.ncol, d.nrow);
    const done = new Uint8Array(nCell);
    for (const s of cur) {
      const hex = layer.view === 'zone' ? d.zone_colours[s.zone - 1]
        : d.ramp[Math.min(99, Math.max(0, Math.round(s.score) - 1))];
      const rgb = [1, 3, 5].map(k => parseInt(hex.substr(k, 2), 16));
      const off = s.layer * bytes;
      for (let b = 0; b < bytes; b++) {
        const v = bits[off + b];
        if (!v) continue;
        for (let k = 0; k < 8; k++) {
          const c = b * 8 + k;
          if (!((v >> k) & 1) || done[c]) continue;
          done[c] = 1;
          img.data.set([rgb[0], rgb[1], rgb[2], 255], c * 4);
        }
      }
    }
    ctx.putImageData(img, 0, 0);
    const at = (c, r) => L.CRS.EPSG3857.unproject(L.point(d.xmin + c * d.res[0], d.ymax - r * d.res[1]));
    if (overlay) map.removeLayer(overlay);
    overlay = L.imageOverlay(cv.toDataURL(), L.latLngBounds(at(0, d.nrow), at(d.ncol, 0)),
                             {opacity: 0.75}).addTo(map);
    overlay.getElement().style.imageRendering = 'pixelated';
    if (mark) map.removeLayer(mark);
    map.closePopup();
    pick('.px-key').innerHTML = layer.view === 'zone'
      ? [2, 1, 0].map(i => swatch(d.zone_colours[i], d.zone_names[i])).join('')
      : '<div style="height:10px;background:linear-gradient(to right,' + d.ramp.join(',') + ')"></div>' +
        '<div style="display:flex;justify-content:space-between"><span>1</span><span>100</span></div>';
  }

  function list(e) {
    const p = L.CRS.EPSG3857.project(e.latlng);
    const c = Math.floor((p.x - d.xmin) / d.res[0]), r = Math.floor((d.ymax - p.y) / d.res[1]);
    if (c < 0 || r < 0 || c >= d.ncol || r >= d.nrow) return;
    const here = cur.filter(s => present(s.layer, r * d.ncol + c));
    if (mark) map.removeLayer(mark);
    const at = (i, j) => L.CRS.EPSG3857.unproject(L.point(d.xmin + i * d.res[0], d.ymax - j * d.res[1]));
    mark = L.rectangle([at(c, r + 1), at(c + 1, r)], {color: '#0050ff', weight: 2, fill: false}).addTo(map);
    const where = '<div style="color:#555">' + e.latlng.lat.toFixed(4) + ', ' + e.latlng.lng.toFixed(4) + '</div>';
    let html;
    if (!here.length) {
      html = 'No assessed species is predicted here.' + where;
    } else {
      const zone = layer.view === 'zone';
      const sets = s => zone ? s.zone === here[0].zone : s.score === here[0].score;
      const n = here.filter(sets).length;
      const head = zone
        ? '<b>' + d.zone_names[here[0].zone - 1] + '</b>, set by ' + n + ' of ' + here.length + ' species'
        : '<b>Score ' + here[0].score.toFixed(1) + '</b>, set by ' +
          here.filter(sets).map(s => '<i>' + esc(s.name) + '</i>').join(', ') +
          '<br>' + here.length + ' species predicted here';
      const td = t => '<td style="padding:2px 8px 2px 0;border:0">' + t + '</td>';
      html = head + where + '<div style="max-height:220px;overflow-y:auto;margin-top:6px">' +
        '<table style="border-collapse:collapse;font-size:12px;margin:0"><tr style="color:#555">' +
        td('Species') + td('Score') + td('Zone') + td('Range from') + '</tr>' +
        here.map(s => '<tr style="background:none;' + (sets(s) ? 'font-weight:bold' : '') + '">' +
          td('<i>' + esc(s.name) + '</i>') + td(s.score.toFixed(1)) +
          td(swatch(d.zone_colours[s.zone - 1], d.zone_names[s.zone - 1]).replace('<br>', '')) +
          td(esc(s.use || '')) + '</tr>').join('') + '</table></div>';
    }
    L.popup({maxWidth: 420, minWidth: 260}).setLatLng(e.latlng).setContent(html).openOn(map);
  }

  pick('.px-scn').onchange = draw;
  pick('.px-lyr').onchange = draw;
  map.on('click', list);
  draw();
}
)---"
