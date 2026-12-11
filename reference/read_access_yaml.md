# Read access yaml with user groups and data areas

This function reads the access yaml file and returns user groups and
data areas as a list of data frames.

## Usage

``` r
read_access_yaml()
```

## Value

list with user group and data area settings

## Examples

``` r
access_dir <- tempfile("cascade-access-")
dir.create(access_dir)

old <- Sys.getenv("CASCADE_ACCESS_YAML", unset = NA_character_)
Sys.setenv(CASCADE_ACCESS_YAML = access_dir)
on.exit({
  if (is.na(old)) {
    Sys.unsetenv("CASCADE_ACCESS_YAML")
  } else {
    Sys.setenv(CASCADE_ACCESS_YAML = old)
  }
  unlink(access_dir, recursive = TRUE)
})

create_access_yaml("user1", "lab1", "/data/lab1")
#> Environment variable "CASCADE_ACCESS_YAML" not found.Using default location for access yaml:/home/runner
read_access_yaml()
#> Environment variable "CASCADE_ACCESS_YAML" not found.Using default location for access yaml:/home/runner
#> $user_group
#> $user_group$user1
#> [1] "lab1"
#> 
#> 
#> $data_area
#> $data_area$lab1
#> [1] "/data/lab1"
#> 
#> 
```
