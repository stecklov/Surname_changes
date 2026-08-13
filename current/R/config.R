## config.R
##
## Resolves the location of the two large external inputs so that one set of
## scripts serves both the working tree and the replication package.
##
## Historically these paths were the ONLY principled difference between
## current/R and replication/R: the working copies read from ~/Data, the
## packaged copies from data/. Keeping two forks of every script to express
## that difference is what allowed 16 of 19 scripts to drift apart. Resolving
## it here instead means there is one canonical script.
##
## Resolution order, first hit wins:
##   1. an explicit environment variable (BUNMD_PATH / OASDI_PATH)
##   2. data/<file> relative to the working directory  -- replication layout
##   3. the developer location under ~/Data            -- working-tree layout
##
## Both layouts therefore work with no configuration. Set the environment
## variable only to point somewhere else entirely.

resolve_input <- function(env_var, local_path, dev_path) {
    from_env <- Sys.getenv(env_var, "")
    if (nzchar(from_env)) return(path.expand(from_env))
    if (file.exists(local_path)) return(local_path)
    path.expand(dev_path)
}

BUNMD_CSV <- resolve_input("BUNMD_PATH",
                           "data/bunmd_v2.csv",
                           "~/Data/bunmd/bunmd_v2/bunmd_v2.csv")

OASDI_CSV <- resolve_input("OASDI_PATH",
                           "data/oasdi_zip05_combined_new.csv",
                           "~/Data/oasdi_by_zip/oasdi_zip05_combined_new.csv")
