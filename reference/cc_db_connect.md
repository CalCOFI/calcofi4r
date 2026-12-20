# Connect to the CalCOFI PostgreSQL database (Admin only) - DEPRECATED

deprecated

This function is deprecated. For the public releases use
[`cc_get_db`](https://calcofi.io/calcofi4r/reference/cc_get_db.md)
(DuckDB over Parquet, no account needed).

It opens the legacy administrator connection to the `gis` database on
the CalCOFI server, so you must either be running it from the CalCOFI
server or have a [tunnelled SSH
connection](https://github.com/calcofi/server#ssh-tunnel-connection-to-postgis-db)
with a user account on the server and the password in a file located at
`"~/.calcofi_db_pass.txt"`.

## Usage

``` r
cc_db_connect(path_pw = "~/.calcofi_db_pass.txt")
```

## Arguments

- path_pw:

  path to password file with one line containing the database password;
  default: `"~/.calcofi_db_pass.txt"`

## Value

a [`DBI::dbConnect()`](https://dbi.r-dbi.org/reference/dbConnect.html)
object

## Examples

``` r
if (FALSE) { # \dontrun{
con <- cc_db_connect()
DBI::dbListTables(con)
} # }
```
