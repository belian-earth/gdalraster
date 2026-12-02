# Tests for src/gdal_vsi.cpp - VSI wrapper functions for virtual file systems

test_that("vsi_stat works", {
    data_dir <- system.file("extdata", package="gdalraster")
    expect_true(vsi_stat(data_dir))
    expect_equal(vsi_stat(data_dir, "type"), "dir")
    elev_file <- file.path(data_dir, "storml_elev_orig.tif")
    expect_true(vsi_stat(elev_file))
    expect_equal(vsi_stat(elev_file, "type"), "file")
    expect_equal(vsi_stat(elev_file, "size"), bit64::as.integer64(31152))
    nonexistent <- file.path(data_dir, "wrong_filename.tif")
    expect_false(vsi_stat(nonexistent))
    expect_equal(vsi_stat(nonexistent, "type"), "unknown")
    expect_equal(vsi_stat(nonexistent, "size"), bit64::as.integer64(-1))
    expect_true(is.null(vsi_stat(elev_file, "invalid")))

    fs_objects <- c(data_dir, elev_file, nonexistent)
    expect_equal(vsi_stat_exists(fs_objects), c(TRUE, TRUE, FALSE))
    expect_equal(vsi_stat_type(fs_objects), c("dir", "file", "unknown"))
    expect_vector(vsi_stat_size(fs_objects), ptype = bit64::integer64(),
                  size = 3)
})

test_that("vsi_read_dir works", {
    data_dir <- system.file("extdata", package="gdalraster")
    dir_list <- vsi_read_dir(data_dir)
    expect_type(dir_list, "character")
    expect_true(length(dir_list) > 5)

    skip_if(gdal_version_num() < gdal_compute_version(3, 6, 0))

    mem_dir <- "/vsimem/_000testtemp"
    expect_true(vsi_mkdir(mem_dir) == 0)
    on.exit(vsi_rmdir(mem_dir, recursive = TRUE), add = TRUE)
    expect_vector(vsi_read_dir(mem_dir), ptype = character(), size = 0)

    expect_true(copyDatasetFiles(file.path(mem_dir, "byte.tif"),
                                 file.path(data_dir, "byte.tif")))
    expect_true(copyDatasetFiles(file.path(mem_dir, ".byte.tif"),
                                 file.path(data_dir, "byte.tif")))

    expect_vector(vsi_read_dir(mem_dir), ptype = character(), size = 1)
    expect_vector(vsi_read_dir(mem_dir, all_files = TRUE), ptype = character(),
                  size = 2)

    mem_sub_dir <- file.path(mem_dir, "_000testsubdir")
    expect_true(vsi_mkdir(mem_sub_dir) == 0)
    expect_vector(vsi_read_dir(mem_sub_dir), ptype = character(), size = 0)
    expect_true(copyDatasetFiles(file.path(mem_sub_dir, "int64.tif"),
                                 file.path(data_dir, "int64.tif")))

    expect_vector(vsi_read_dir(mem_dir), ptype = character(), size = 2)
    expect_vector(vsi_read_dir(mem_dir, recursive = TRUE),
                  ptype = character(), size = 3)
    expect_vector(vsi_read_dir(mem_dir, recursive = TRUE, all_files = TRUE),
                  ptype = character(), size = 4)
})

test_that("vsi_glob works", {
    skip_if(gdal_version_num() < gdal_compute_version(3, 11, 0))

    data_dir <- system.file("extdata", package="gdalraster")
    ynp_files <- vsi_glob(file.path(data_dir, "ynp*"))
    expect_true(length(ynp_files) >= 2)
})

test_that("vsi_copy_file works", {
    skip_if(gdal_version_num() < gdal_compute_version(3, 7, 0))

    elev_file <- system.file("extdata/storml_elev_orig.tif", package="gdalraster")
    tmp_file <- tempfile(fileext = ".tif")
    expect_equal(vsi_copy_file(elev_file, tmp_file), 0)
    expect_equal(vsi_unlink(tmp_file), 0)
})

test_that("vsi_unlink works", {
    elev_file <- system.file("extdata/storml_elev_orig.tif", package="gdalraster")
    tmp_file <- paste0(tempdir(), "/", "tmp.tif")
    file.copy(elev_file, tmp_file)
    expect_equal(vsi_unlink(tmp_file), 0)
})

test_that("vsi_unlink_batch works", {
    skip_if(as.integer(gdal_version()[2]) < 3010000)

    elev_file <- system.file("extdata/storml_elev_orig.tif", package="gdalraster")
    tcc_file <- system.file("extdata/storml_tcc.tif", package="gdalraster")
    tmp_elev <- paste0(tempdir(), "/", "tmp_elev.tif")
    file.copy(elev_file,  tmp_elev)
    tmp_tcc <- paste0(tempdir(), "/", "tmp_tcc.tif")
    file.copy(tcc_file,  tmp_tcc)
    expect_true(all(vsi_unlink_batch(c(tmp_elev, tmp_tcc))))
    expect_false(all(vsi_unlink_batch(c(tmp_elev, tmp_tcc))))
    expect_vector(vsi_unlink_batch(c(tmp_elev, tmp_tcc)), logical(), 2)
})

test_that("vsi_read_ranges works", {
    lcp_file <- system.file("extdata/storm_lake.lcp", package="gdalraster")
    elev_file <- system.file("extdata/storml_elev.tif", package="gdalraster")
    mem_file <- "/vsimem/vsi_read_ranges_test.bin"
    bytes <- as.raw(0:255)
    vf <- new(VSIFile, mem_file, "w+")
    vf$write(bytes)
    vf$close()
    on.exit(vsi_unlink(mem_file), add = TRUE)

    read_at <- function(f, offsets, sizes) {
        vf <- new(VSIFile, f)
        on.exit(vf$close())
        Map(function(o, s) {
            vf$seek(o, SEEK_SET)
            vf$read(s)
        }, offsets, sizes)
    }
    lcp_size <- as.numeric(vsi_stat(lcp_file, "size"))
    files <- c(lcp_file, elev_file, mem_file)
    # out of order, adjacent, at the end of the file
    offsets <- list(c(4172, 0, 6804, lcp_size - 8), c(4, 0), c(200, 10, 15))
    sizes <- list(c(32, 12, 25, 8), c(4, 4), c(56, 5, 1))
    expected <- Map(read_at, files, offsets, sizes)
    names(expected) <- NULL
    for (n in c(1, 2, 10)) {
        expect_identical(vsi_read_ranges(files, offsets, sizes, n), expected)
    }
    expect_equal(rawToChar(vsi_read_ranges(lcp_file, list(6804),
                                           list(25))[[1]][[1]]),
                 "LCP file created by GDAL.")
    # integer64 offsets and sizes
    expect_identical(
        vsi_read_ranges(files, lapply(offsets, bit64::as.integer64),
                        lapply(sizes, bit64::as.integer64)),
        expected)
    # many files on many threads
    many <- rep(files, 10)
    expect_identical(
        vsi_read_ranges(many, rep(offsets, 10), rep(sizes, 10), 8),
        rep(expected, 10))

    # empty ranges anywhere, and a file with none is not opened
    nonexistent <- file.path(tempdir(), "nonexistent.bin")
    expect_identical(
        vsi_read_ranges(c(mem_file, nonexistent), list(c(4, 0, 6), 1),
                        list(c(0, 12, 0), 0)),
        list(list(raw(0), bytes[1:12], raw(0)), list(raw(0))))
    expect_identical(vsi_read_ranges(character(0), list(), list()), list())

    # a file that fails is NULL, the others are read
    push_error_handler("quiet")
    x <- vsi_read_ranges(c(mem_file, nonexistent, mem_file, lcp_file),
                         list(0, 0, 250, 0), list(4, 4, 16, 4), 4)
    pop_error_handler()
    expect_identical(x[[1]], list(bytes[1:4]))
    expect_null(x[[2]])
    expect_null(x[[3]])
    expect_identical(x[[4]], read_at(lcp_file, 0, 4))
    expect_condition(vsi_read_ranges(nonexistent, list(0), list(4)),
                     "failed to open")

    # invalid input
    expect_error(vsi_read_ranges(files, offsets[1:2], sizes),
                 "same length as 'filenames'")
    expect_error(vsi_read_ranges(mem_file, list(c(0, 4)), list(4)),
                 "must have the same length")
    expect_error(vsi_read_ranges(mem_file, list(c(0, 8)), list(c(12, 4))),
                 "must not overlap")
    expect_error(vsi_read_ranges(mem_file, list(-1), list(4)), "negative")
    expect_error(vsi_read_ranges(mem_file, list(bit64::as.integer64(-1)),
                                 list(4)),
                 "negative")
    expect_error(vsi_read_ranges(mem_file, list(NA_real_), list(4)),
                 "missing")
    expect_error(vsi_read_ranges(mem_file, list(2^60), list(4)),
                 "out of range")
    expect_error(vsi_read_ranges(NA_character_, list(0), list(4)),
                 "missing")
    expect_error(vsi_read_ranges(mem_file, list(0), list(4), 0),
                 "positive integer")
})

test_that("vsi_read_ranges works on /vsicurl/", {
    skip_on_cran()

    base_url <- "/vsicurl/https://raw.githubusercontent.com/firelab/gdalraster/main/sample-data/"
    files <- paste0(base_url, c("lf_fbfm40_220_mt_hood_utm.tif",
                                "landsat_c2ard_sr_mt_hood_jul2022_utm.tif"))
    size <- as.numeric(vsi_stat_size(files))
    offsets <- lapply(size, function(s) c(s - 4096, 0, 65536))
    sizes <- rep(list(c(4096, 16, 1000)), 2)
    x <- vsi_read_ranges(files, offsets, sizes)
    expect_length(x, 2)
    for (i in 1:2) {
        expect_identical(lengths(x[[i]]), as.integer(sizes[[i]]))
        # TIFF magic number, either byte order
        expect_true(rawToChar(x[[i]][[2]][1:2]) %in% c("II", "MM"))
        vf <- new(VSIFile, files[i])
        for (k in 1:3) {
            vf$seek(offsets[[i]][k], SEEK_SET)
            expect_identical(x[[i]][[k]], vf$read(sizes[[i]][k]))
        }
        vf$close()
    }
})

test_that("vsi_mkdir and vsi_rmdir work", {
    new_dir <- file.path(tempdir(), "newdir")
    expect_equal(vsi_mkdir(new_dir), 0)
    expect_equal(vsi_rmdir(new_dir), 0)

    # recursive
    top_dir <- file.path(tempdir(), "topdir")
    sub_dir <- file.path(top_dir, "subdir")
    expect_equal(vsi_mkdir(sub_dir), -1)
    expect_equal(vsi_mkdir(sub_dir, recursive = TRUE), 0)
    expect_equal(vsi_rmdir(top_dir, recursive = TRUE), 0)
})

test_that("vsi_sync works", {
    src_dir <- file.path(system.file("extdata", package="gdalraster"), "/")
    target_dir <- file.path(tempdir(), "syncdir")
    if (as.integer(gdal_version()[2]) < 3010000) {
        expect_true(vsi_sync(src_dir, target_dir))
    }
    else {
        opt <- "NUM_THREADS=1"
        expect_true(vsi_sync(src_dir, target_dir, options=opt))
    }
    expect_true(length(vsi_read_dir(target_dir)) > 1)
    lapply(vsi_read_dir(target_dir),
           function(f) {f <- file.path(target_dir, f); vsi_unlink(f)})
    expect_equal(vsi_rmdir(target_dir, recursive = TRUE), 0)
})

test_that("vsi_curl_clear_cache runs without error", {
    expect_no_error(vsi_curl_clear_cache())
    expect_no_error(vsi_curl_clear_cache(partial=TRUE, file_prefix="test"))
})

test_that("vsi_rename works", {
    elev_file <- system.file("extdata/storml_elev_orig.tif", package="gdalraster")
    tmp_file <- tempfile(fileext = ".tif")
    file.copy(elev_file, tmp_file)
    new_file <- file.path(dirname(tmp_file), "storml_elev_copy.tif")
    expect_equal(vsi_rename(tmp_file, new_file), 0)
})

test_that("vsi_get_fs_prefixes works", {
    x <- vsi_get_fs_prefixes()
    expect_vector(x, ptype = character())
    expect_true(length(x) > 1)
})

test_that("vsi_get_fs_options works", {
    x <- vsi_get_fs_options("/vsizip/", as_list = FALSE)
    expect_vector(x, ptype = character(), size = 1)

    x <- vsi_get_fs_options("/vsizip/")
    expect_type(x, "list")
})

test_that("vsi_supports_seq_write and vsi_supports_rnd_write work", {
    skip_if(as.integer(gdal_version()[2]) < 3060000)

    expect_true(vsi_supports_seq_write("/vsimem/test-mem-file.gpkg", TRUE))
    expect_true(vsi_supports_rnd_write("/vsimem/test-mem-file.gpkg", TRUE))
})

test_that("vsi_get_disk_free_space returns length-1 numeric vector", {
    tmp_dir <- file.path(tempdir(), "tmpdir")
    vsi_mkdir(tmp_dir)
    x <- vsi_get_disk_free_space(tmp_dir)
    expect_vector(x, ptype = bit64::integer64(), 1)
    vsi_rmdir(tmp_dir)
})

test_that("vsi path specific options can be set/unset", {
    skip_if(as.integer(gdal_version()[2]) < 3060000)

    prefix <- "/vsiaz/sampledata"
    expect_no_error(vsi_set_path_option(prefix,
                                        "AZURE_STORAGE_CONNECTION_STRING",
                                        "connection_string_for_gdalraster"))
    expect_no_error(vsi_clear_path_options(prefix))
})

test_that("vsi_get_file_metadata works", {
    f <- system.file("extdata/ynp_fires_1984_2022.gpkg", package="gdalraster")
    expect_no_error(vsi_get_file_metadata(f, domain=""))

    skip_if(as.integer(gdal_version()[2]) < 3070000)

    zip_file <- tempfile(fileext=".zip")
    addFilesInZip(zip_file, f, full_paths=FALSE, sozip_enabled="YES")
    zip_vsi <- file.path("/vsizip", zip_file)
    expect_no_error(md <- vsi_get_file_metadata(zip_vsi, domain="ZIP"))
    expect_type(md, "list")
    expect_equal(md$SOZIP_VALID, "YES")
})

test_that("get URL functions work", {
    # currently not tested using network access
    # only checking the null return value for now
    expect_null(vsi_get_actual_url("/vsimem/test.tif"))
    opt <- "EXPIRATION_DELAY=604800"
    expect_null(vsi_get_signed_url("/vsimem/test.tif", opt))
})

test_that("vsi_is_local works", {
    skip_if(as.integer(gdal_version()[2]) < 3060000)

    expect_true(vsi_is_local("/vsimem/test-mem-file.tif"))
})

test_that("vsi_uri_to_vsi_path works", {
    skip_if(gdal_version_num() < gdal_compute_version(3, 12, 0))

    expect_true(startsWith(vsi_uri_to_vsi_path("gs://cmip6/"), "/vsigs"))
})