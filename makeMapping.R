## ## Command Line Bash

## ## Get BiocCredentials user list
## curl -u <admin email>:<admin password> https://git.bioconductor.org/BiocCredentials/api/biocusers/ > biocusers.json

## ## Copy gitolite config file of currently active packages
## cp ~/BioconductorPackages/PkgManagement/gitolite-admin/conf/packages.conf .


## In R

library(jsonlite)
library(stringr)
library(dplyr)

## Load json file of BiocCredentials
json_file = "biocusers.json"
json_data = fromJSON(json_file,flatten=TRUE)

## Load and configure packages.conf file to map currently active package maintainers
pkgs_conf = "packages.conf"
conn = file(pkgs_conf, open="r")
lines = str_trim(readLines(conn))
close(conn)
df = data.frame(pkg="", usernames="")
pkg = ""
for(l in lines){
    if(startsWith(l, "repo")){
        pkg = tail(strsplit(l, "/")[[1]],1)
    }
    if (startsWith(l, "RW devel")) {
        user_string <- sub("RW devel =\\s*", "", l)
        usernames <- strsplit(user_string, "\\s+")[[1]]
        df = rbind(df,data.frame(pkg, usernames))
    }
}
df = df[-c(1:2),]

df$usernames <- as.character(df$usernames)
json_data$username <- as.character(json_data$username)


## Merge on usernames and username to get github_username
df_merged_username <- merge(df, json_data,
                   by.x = "usernames", by.y = "username", all.x = TRUE)

df_merged_pkg <- df_merged_username %>% arrange(pkg)%>% select(pkg, everything())

## originally replaced bioconductor_writers with designated set
## but we prefer to lock down and grant more selectively
df_unique_pkg <- df_merged_pkg %>%
  group_by(pkg) %>%
  summarise(
    github_usernames = {
      g_users <- unique(github_username)
      g_users <- g_users[!is.na(g_users)]

      if (length(g_users) > 0) {
        paste(g_users, collapse = ", ")
      } else {
        user_names <- unique(usernames)
        if (length(user_names) == 1 && user_names == "@bioconductor_writers") {
          NA_character_
        } else {
          NA_character_
        }
      }
    },
    .groups = "drop"
  )


## The table to map removing packages with no valid github username
## Multiple github usernames separated with comma
mapping_table_all <- df_unique_pkg
mapping_table_noNA <- df_unique_pkg[!is.na(df_unique_pkg$github_usernames),]


## # A tibble: 2,861 × 2
##     pkg                      github_usernames            
##     <chr>                    <chr>                       
##   1 ABSSeq                   wtaoyang                    
##   2 ACE                      jpoell                      
##   3 ACME                     seandavi                    
##   4 ADAM                     jrybarczyk                  
##   5 ADAMgui                  jrybarczyk
## ...
##  32 ASSET                    sbstatgen, wheelerb         
## ... 


save(mapping_table_all, mapping_table_noNA, file="MappingTables.Rdata")

