test_rects <- c("31F2", "32F2", "33F2", "34F2", "35F2",
                "31F3", "32F3", "33F3", "34F3", "35F3",
                "31F4", "32F4", "33F4", "34F4", "35F4")

test_that(
  "Calculated ICES rects are identical to specs",
  {
    expect_true({
      skip_on_cran()
      skip_on_ci()
      skip_if_offline()
      skip_if(!interactive(),
              "This test can only be performed in interactive R sessions")
      skip_if(
        utils::winDialog("yesno", "Skip ices testing (slow)?") == "YES",
        "Skipping at user's request"
      )
      fl <- tempfile(fileext = ".zip")
      td <- tempdir()
      utils::download.file(
        "https://gis.ices.dk/shapefiles/ICES_rectangles.zip", fl,
        mode = "wb", quiet = TRUE)
      utils::unzip(fl, exdir = td)
      fs <- list.files(td, "\\.shp$", full.names = TRUE)
      ices <- sf::st_read(fs, quiet = TRUE)
      unlink(fl)
      fs <- list.files(td, gsub("\\.shp$", "*.?", basename(fs)),
                       full.names = TRUE)
      unlink(fs)
      ices_test  <- ices |> dplyr::filter(ICESNAME %in% test_rects)
      ices_calc  <- ices_rectangles(test_rects)
      ices_calc2 <- ices_to_csquares(test_rects) |> sf::st_as_sf()
      ices_join <-
        ices_test |>
        dplyr::select("ICESNAME", test_geom = "geometry") |>
        dplyr::left_join(
          as.data.frame(
            dplyr::select(ices_calc, ICESNAME = "ICES",
                          calc1_geom = "geometry")
          ),
          by = "ICESNAME"
        ) |>
        dplyr::left_join(
          as.data.frame(
            dplyr::select(drop_csquares(ices_calc2),
                          ICESNAME = "ICES", calc2_geom = "geom")
          ),
          by = "ICESNAME"
        ) |>
        dplyr::mutate(
          check = .data$test_geom == .data$calc1_geom
        )
      
      check <-
        lapply(seq_len(nrow(ices_join)), \(i) {
          sf::st_difference(ices_join$test_geom[[i]],
                            ices_join$calc1_geom[[i]]) |> sf::st_area() <
            testthat_tolerance() &
            sf::st_difference(ices_join$test_geom[[i]],
                              ices_join$calc2_geom[[i]]) |> sf::st_area() <
            testthat_tolerance()
        }) |> unlist() |> all()
      check
    })
  }
)

test_that(
  paste("Translating ICES rectangles to csquares and back",
        "to ICES rects result in the original set"),
  {
    expect_true({
      csq <- ices_to_csquares(test_rects)
      ices <- ices_from_csquares(csq)
      all(ices == test_rects)
    })
  })

test_that(
  paste("`ices_rectangles` produces a simple features object with same",
        "number of rows as input length"),
  {
    expect_true({
      rct <- ices_rectangles(test_rects)
      inherits(rct, "sf") && nrow(rct) == length(test_rects)
    })
  })

test_that(
  "Error for invalid ICES code",
  {
    expect_error({
      ices_centroids("31I1")
    })
  })

test_that(
  "Warning for ICES subrectangles to csquares",
  {
    expect_warning({ices_to_csquares("31F21")})
  })

test_that(
  paste("Character is also accepted as csquares (when valid csquares)",
        "and produces correct ICES rect"),
  {
    expect_identical(ices_from_csquares("1500:122:1"), "33F2")
  })

