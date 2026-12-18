tinytest::report_side_effects()

#### Tests ####
##### Preparations #####
# Create temporary directory and temporary file to use in tests.
my_tempdir <- create_tempdir(prefix = "testcreatepath")
basename_my_tempdir <- basename(my_tempdir)

pattern_temp <- paste0(basename_my_tempdir, ".+$")
current_date_Ymd <- format(Sys.time(), format = "%Y_%m_%d")
current_date_dmY <- format(Sys.time(), format = "%d_%m_%Y")

# Test that temporary subdirectory is writeable by writing a csv-file, modified
# from an example in help(write.table)
my_tempfile <- fs::path_abs(path = fs::path(my_tempdir, "test_df.csv"))
expect_false(fs::is_file(my_tempfile))
write.table(x = data.frame(a = "a", b = pi), file = my_tempfile)
expect_true(fs::is_file(my_tempfile))

##### Warnings #####
# A warning is issued if the file indicated by the returned path already exists.
expect_warning(
  expect_true(endsWith(
    create_file_path(filename = basename(my_tempfile), format_stamp = "",
                     dir = my_tempdir, add_date = FALSE),
    suffix = fs::path(basename_my_tempdir, basename(my_tempfile)))),
  pattern = "File already exists:", strict = TRUE, fixed = TRUE)


##### Correct combinations #####
# Test combinations of stamp formats (absent, default or alternative format)
# with presence or absence of a date directory and a subdirectory in 'dir'.
expect_true(endsWith(
  create_file_path(filename = "abc.txt", format_stamp = "",
                   dir = my_tempdir, add_date = TRUE),
  suffix = fs::path(basename_my_tempdir, current_date_Ymd, "abc.txt")
))

expect_true(endsWith(
  create_file_path(filename = "abc.txt", format_stamp = "%d_%m_%Y",
                   dir = my_tempdir, add_date = TRUE),
  suffix = fs::path(basename_my_tempdir, current_date_Ymd,
                    paste0(current_date_dmY, "_abc.txt"))
))

expect_true(endsWith(
  create_file_path(filename = "def.html", format_stamp = "",
                   dir = my_tempdir, add_date = FALSE),
  suffix = fs::path(basename_my_tempdir, "def.html")
))

expect_true(endsWith(
  create_file_path(filename = "def.html", format_stamp = "%d_%m_%Y",
                   dir = my_tempdir, add_date = FALSE),
  suffix = fs::path(basename_my_tempdir, paste0(current_date_dmY, "_def.html"))
))

expect_true(endsWith(
  create_file_path(filename = "abc.txt", format_stamp = "",
                   dir = fs::path(my_tempdir, "subdir"), add_date = TRUE),
  suffix = fs::path(basename_my_tempdir, "subdir", current_date_Ymd, "abc.txt")
))

expect_true(endsWith(
  create_file_path(filename = "abc.txt", format_stamp = "%d_%m_%Y",
                   dir = fs::path(my_tempdir, "subdir"), add_date = TRUE),
  suffix = fs::path(basename_my_tempdir, "subdir",
                    current_date_Ymd, paste0(current_date_dmY, "_abc.txt"))
))

expect_true(endsWith(
  create_file_path(filename = "def.html", format_stamp = "",
                   dir = fs::path(my_tempdir, "subdir"), add_date = FALSE),
  suffix = fs::path(basename_my_tempdir, "subdir", "def.html")
))

expect_true(endsWith(
  create_file_path(filename = "def.html", format_stamp = "%d_%m_%Y",
                   dir = fs::path(my_tempdir, "subdir"), add_date = FALSE),
  suffix = fs::path(basename_my_tempdir, "subdir",
                    paste0(current_date_dmY, "_def.html"))
))

##### filename #####
for(filenm in c("a.txt", "c#c.txt", "d d.txt", "e3f.txt", "g_g.g.txt", "ab.c#")) {
  expect_true(endsWith(
    create_file_path(filename = filenm, format_stamp = "",
                     dir = my_tempdir, add_date = FALSE),
    suffix = fs::path(basename_my_tempdir, filenm)
  ))
}

for(filenm_in in c("abcd", ".", ".txt", ".html")) {
  expect_error(create_file_path(filename = filenm_in, dir = my_tempdir,
                                format_stamp = ""),
               pattern = "Empty filename or missing extension",
               fixed = TRUE)
}

expect_warning(
  expect_error(
    create_file_path(filename = "abc.", dir = my_tempdir, format_stamp = ""),
    pattern = "is_path(filename, require_sep = FALSE) is not TRUE", fixed = TRUE),
  pattern = "Path components in 'filename' should not end with ' ' or '.'",
  strict = TRUE, fixed = TRUE)

filenm_in <- c("a/a.txt", "b\\b.txt")
for(ind_filenm in seq_along(filenm_in)) {
  expect_error(
    create_file_path(filename = filenm_in[ind_filenm], format_stamp = "",
                     dir = my_tempdir, add_date = FALSE),
    pattern = paste0("should not contain '/' or '\\'"),
    fixed = TRUE)
}

expect_warning(
  expect_error(
    create_file_path(filename = "ff .txt", format_stamp = "",
                     dir = my_tempdir, add_date = FALSE),
    pattern = "is_path(filename, require_sep = FALSE) is not TRUE", fixed = TRUE),
  pattern = "'filename' should not end with ' ' or '.'", strict = TRUE, fixed = TRUE)

# No warning message specified: on Windows with R 4.6.0 the warning message is
# '"'filename' should not end with ' ' or '.'"', but on Windows with R 4.1.0 the
# error message is "Empty filename or missing extension"
expect_warning(
  expect_error(
    create_file_path(filename = "ff..txt", format_stamp = "", dir = my_tempdir,
                     add_date = FALSE))
)

##### format_stamp #####
# Characters in 'format_stamp' not part of a conversion specification in
# strptime are interpreted literally.
expect_true(endsWith(
  create_file_path(filename = "abc.txt", format_stamp = "%d_%m_%Ydef",
                   dir = my_tempdir, add_date = TRUE),
  suffix = fs::path(basename_my_tempdir, current_date_Ymd,
                    paste0(current_date_dmY, "def_abc.txt"))
))

# Non-alphanumeric characters are *not* replaced (they used to be replaced in
# earlier versions.
expect_true(endsWith(
  create_file_path(filename = "abc.txt", format_stamp = "%d#.%m_%Ydef",
                   dir = my_tempdir, add_date = TRUE),
  suffix = fs::path(basename_my_tempdir, current_date_Ymd,
                    paste0(format(Sys.time(), format = "%d#.%m_%Y"), "def_abc.txt"))
))

expect_true(
  grepl(pattern = paste0(basename_my_tempdir,
                         ".[[:digit:]]{2}_[[:digit:]]{2}",
                         "_[[:digit:]]{2}\\.[[:digit:]]{3}_test1c.txt$"),
        x = create_file_path(filename = "test1c.txt", format_stamp = "%H_%M_%OS3",
                             dir = my_tempdir, add_date = FALSE))
)

expect_true(
  grepl(pattern = paste0(basename_my_tempdir, ".[[:digit:]]{2}_[[:digit:]]{2}",
                         "_[[:digit:]]{2}\\.[[:digit:]]{5}_test1c.txt$"),
        x = create_file_path(filename = "test1c.txt", format_stamp = "%H_%M_%OS5",
                             dir = my_tempdir, add_date = FALSE))
)

expect_error(
  create_file_path(filename = "abc.txt", format_stamp = character(0),
                   dir = my_tempdir, add_date = TRUE),
  pattern = paste0("checkinput::is_character(format_stamp, allow_empty = TRUE)",
                   " is not TRUE"), fixed = TRUE)

expect_error(
  create_file_path(filename = "abc.txt", format_stamp = NA_character_,
                   dir = my_tempdir, add_date = TRUE),
  pattern = paste0("checkinput::is_character(format_stamp, allow_empty = TRUE)",
                   " is not TRUE"), fixed = TRUE)

expect_error(
  create_file_path(filename = "abc.txt", format_stamp = c("", "%d_%m_%Y"),
                   dir = my_tempdir, add_date = TRUE),
  pattern = paste0("checkinput::is_character(format_stamp, allow_empty = TRUE)",
                   " is not TRUE"), fixed = TRUE)

##### dir #####
# 'directories' might contain a file extension
expect_true(endsWith(
  create_file_path(filename = "abc.txt", format_stamp = "",
                   dir = fs::path(my_tempdir, ".txt"), add_date = FALSE),
  fs::path(basename_my_tempdir, ".txt", "abc.txt")
))

expect_error(
  create_file_path(filename = "testfile123.csv", format_stamp = "",
                   dir = my_tempfile, add_date = FALSE),
  pattern = "Failed to make directory", fixed = TRUE
)

for(dir in list(3, "", character(0), NULL, c("temp_p1", "temp_p2"))) {
  expect_warning(
    expect_error(
      create_file_path(filename = "abc.txt", dir = dir),
      pattern = "checkinput::is_path(dir) is not TRUE", fixed = TRUE),
    pattern = "'dir' should be a non-empty, non-NA_character_ character string"
  )
}

for(dir in list(paste0(my_tempdir, "//"),
                paste0(my_tempdir, "//temp_p1"))) {
  expect_silent(create_file_path(filename = "abc.txt", dir = dir))
}

for(dir in list(paste0(my_tempdir, ".."),
                paste0(my_tempdir, "temp_p1."),
                paste0(my_tempdir, "."),
                fs::path(my_tempdir, "."),
                paste0(my_tempdir, ". "),
                paste0(my_tempdir, "temp_p1 "))) {
  expect_warning(
    expect_error(
      create_file_path(filename = "abc.txt", dir = dir),
      pattern = "is_path(dir) is not TRUE", fixed = TRUE),
    pattern = "should not end with ' ' or '.'", strict = TRUE, fixed = TRUE)
}


#### Invalid input ####

##### filename #####
expect_error(create_file_path(dir = my_tempdir),
             pattern = "argument \"filename\" is missing, with no default",
             fixed = TRUE)
expect_warning(
  expect_error(create_file_path(filename = 123, dir = my_tempdir),
               pattern = "checkinput::is_path(filename, require_sep = FALSE) is not TRUE",
               fixed = TRUE),
  pattern = "'filename' should be a non-empty, non-NA_character_ character string")
expect_warning(
  expect_error(create_file_path(filename = c("abc.txt", "def.txt"), dir = my_tempdir),
               pattern = "checkinput::is_path(filename, require_sep = FALSE) is not TRUE",
               fixed = TRUE),
  pattern = "'filename' should be a non-empty, non-NA_character_ character string")
expect_warning(
  expect_error(create_file_path(filename = "", dir = my_tempdir),
               pattern = "checkinput::is_path(filename, require_sep = FALSE) is not TRUE",
               fixed = TRUE),
  pattern = "'filename' should be a non-empty, non-NA_character_ character string")

##### add_date #####
for(add_date in list(1, NA)) {
  expect_error(
    create_file_path(filename = "abc.txt", dir = my_tempdir, add_date = add_date),
    pattern = "checkinput::is_logical(add_date) is not TRUE", fixed = TRUE)
}


#### Cleaning up ####
##### Delete the created temporary files #####
unlink(x = my_tempdir, recursive = TRUE)


##### Remove objects used in tests #####
rm(add_date, current_date_dmY, current_date_Ymd, dir, filenm, filenm_in,
   ind_filenm, my_tempdir, my_tempfile, basename_my_tempdir, pattern_temp)
