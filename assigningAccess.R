
library(httr)
library(jsonlite)
library(dplyr)

owner <- "bioconductor-source"
permission <- "push"              ## "pull", "push", "admin", "maintain", "triage"
github_token <- Sys.getenv("GITHUB_PAT_COLLAB")


##
## Create mock tibble similar to that generated mapping packages and github_id(s)
##

pkg = c("BiocTestPackage1", "BiocTestPackage2", "BiocTestPackage3")
github_usernames = c("jwokaty", NA_character_,"jwokaty, vjcitn")
mock_df = tibble(pkg, github_usernames)
test_df = as.data.frame(mock_df)
none_assigned = c()
pkg_repo = c()
api_status = c()
github_id = c()
constructed_url = c()

for (i in seq_len(nrow(test_df))) {
    repo <- test_df$pkg[i]
    usernames <- test_df$github_usernames[i]
    if (!is.na(usernames)) {
        split_usernames <- trimws(strsplit(usernames, ",")[[1]])
        for (username in split_usernames) {
            ## === Construct URL ===
            url <- paste0("https://api.github.com/repos/", owner, "/", repo, "/collaborators/", username)
            ## === Set headers and body ===
            headers <- add_headers(
                Authorization = paste("token", github_token),
                Accept = "application/vnd.github+json"
            )
            body <- toJSON(list(permission = permission), auto_unbox = TRUE)

            ## === Make PUT request ===
            response <- PUT(url, headers, body = body)
            ## === Handle response ===
            status <- status_code(response)
            pkg_repo = c(pkg_repo, repo)
            github_id = c(github_id, username)
            api_status = c(api_status, status)
            constructed_url = c(constructed_url, url)
        }
    }else{
        message(repo, " does not have a valid github_id")
        none_assigned = c(none_assigned, repo)
        pkg_repo = c(pkg_repo, repo)
        github_id = c(github_id, NA_character_)
        api_status = c(api_status, 404)
        constructed_url = c(constructed_url, NA_character_)
    } 
}




# none_assigned
# assigned_status <- cbind(pkg_repo, github_id, api_status, constructed_url)
# save(none_assigned, assigned_status, file="assigned_status_res.Rdata")
