## Command Line Bash

## Get BiocCredentials user list
curl -u <admin email>:<admin password> https://git.bioconductor.org/BiocCredentials/api/biocusers/ > biocusers.json

## Copy gitolite config file of currently active packages
cp ~/BioconductorPackages/PkgManagement/gitolite-admin/conf/packages.conf .


## In R

library(jsonlite)
library(stringr)
library(dplyr)

## Load json file of BiocCredentials
json_file = "biocusers.json"
json_data = fromJSON(json_file,flatten=TRUE)

## unknown github ids
length(which(is.na(json_data$github_username)))
## [1] 620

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

## substitute @bioconductor_writers
writers <- c(
    "jmacdon",
    "khansen",
    "whuber",
    "m.lawrence",
    "hpages@fhcrc.org",
    "l.shepherd",
    "LiNk-NY",
    "stvjc"
)
idx <- df$usernames == "@bioconductor_writers"
expanded <- do.call(
    rbind,
    lapply(df$pkg[idx], function(pkg) {
        data.frame(
            pkg = pkg,
            usernames = writers,
            stringsAsFactors = FALSE
        )
    })
)
df <- rbind(
    df[!idx, ],
    expanded
)
df <- df[order(df$pkg), ]
rownames(df) <- NULL

## Merge on usernames and username to get github_username
df_merged_username <- merge(df, json_data,
                   by.x = "usernames", by.y = "username", all.x = TRUE)

df_merged_pkg <- df_merged_username %>% arrange(pkg)%>% select(pkg, everything())

## how many packages don't have a github id
length(which(is.na(df_merged_pkg$github_username)))
##[1] 527
length(which(is.na(df_merged_username$github_username)))
##[1] 527


## but this could include potentially a package that has a maintainer with a
## valid maintainer with github_id and maintainer without a valid github_id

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
          "@bioconductor_writers"
        } else {
          NA_character_
        }
      }
    },
    .groups = "drop"
  )


##> dim(df_unique_pkg)
##[1] 3165    2

## Which packages have no github username 
length(which(is.na(df_unique_pkg$github_usernames)))
##[1] 258

no_githubid_pkg =
    as.list(df_unique_pkg[which(is.na(df_unique_pkg$github_usernames)),"pkg"])


save.image("Results.Rdata")


> print(df_unique_pkg[which(is.na(df_unique_pkg$github_usernames)), "pkg"], n = Inf)
##   # A tibble: 258 × 1
##     pkg                         
##     <chr>                       
##   1 ABarray                     
##   2 AGDEX                       
##   3 ASAFE                       
##   4 ASGSCA                      
##   5 AgiMicroRna                 
##   6 Anaquin                     
##   7 BADER                       
##   8 BAGS                        
##   9 BCRANK                      
##  10 BEAT                        
##  11 BUMHMM                      
##  12 BUS                         
##  13 BayesKnockdown              
##  14 BiRewire                    
##  15 BicARE                      
##  16 BioNet                      
##  17 CAFE                        
##  18 CCPROMISE                   
##  19 CCl4                        
##  20 CFAssay                     
##  21 CGHcall                     
##  22 CGHnormaliter               
##  23 CNAnorm                     
##  24 CNORdt                      
##  25 CNVPanelizer                
##  26 CNVrd2                      
##  27 CODEX                       
##  28 COHCAPanno                  
##  29 COSNet                      
##  30 CRCL18                      
##  31 CRImage                     
##  32 CSAR                        
##  33 CausalR                     
##  34 ChIPComp                    
##  35 ChromHeatMap                
##  36 ClusterJudge                
##  37 ConsensusClusterPlus        
##  38 Cormotif                    
##  39 CoverageView                
##  40 DART                        
##  41 DFP                         
##  42 DLBCL                       
##  43 DTA                         
##  44 DeconRNASeq                 
##  45 DriverNet                   
##  46 EBarrays                    
##  47 EBcoexpress                 
##  48 EMDomics                    
##  49 EmpiricalBrownsMethod       
##  50 FANTOM3and4CAGE             
##  51 FISHalyseR                  
##  52 FRGEpistasis                
##  53 FitHiC                      
##  54 FlowSOM                     
##  55 FlowSorted.CordBlood.450k   
##  56 GAprediction                
##  57 GEWIST                      
##  58 GMRP                        
##  59 GRENITS                     
##  60 GSALightning                
##  61 GSBenchMark                 
##  62 GSEAlm                      
##  63 GSReg                       
##  64 GenVisR                     
##  65 GeneBreak                   
##  66 GeneGA                      
##  67 GeneMeta                    
##  68 GeneRegionScan              
##  69 GeneSelectMMD               
##  70 GlobalAncova                
##  71 GraphAlignment              
##  72 HEM                         
##  73 HIVcDNAvantWout03           
##  74 HybridMTest                 
##  75 IWTomics                    
##  76 IdeoViz                     
##  77 Illumina450ProbeVariants.db 
##  78 KCsmart                     
##  79 KEGGandMetacoreDzPathwaysGEO
##  80 KEGGdzPathwaysGEO           
##  81 LPE                         
##  82 LedPred                     
##  83 LiebermanAidenHiC2009       
##  84 Linnorm                     
##  85 LiquidAssociation           
##  86 LungCancerLines             
##  87 LymphoSeq                   
##  88 MBASED                      
##  89 MBAmethyl                   
##  90 MBCB                        
##  91 MBttest                     
##  92 MCbiclust                   
##  93 MEDME                       
##  94 MMDiff2                     
##  95 MMDiffBamSubset             
##  96 MantelCorr                  
##  97 MethPed                     
##  98 MethTargetedNGS             
##  99 MiChip                      
## 100 MiPP                        
## 101 MineICA                     
## 102 Mulcom                      
## 103 NCIgraph                    
## 104 NCIgraphData                
## 105 NGScopyData                 
## 106 NTW                         
## 107 NanoStringDiff              
## 108 OPWeight                    
## 109 OSAT                        
## 110 OTUbase                     
## 111 OmicCircos                  
## 112 Oscope                      
## 113 PAA                         
## 114 PLPE                        
## 115 PREDA                       
## 116 PREDAsampledata             
## 117 PROMISE                     
## 118 Path2PPI                    
## 119 RCASPAR                     
## 120 REMP                        
## 121 RGSEA                       
## 122 RIVER                       
## 123 RLMM                        
## 124 RNASeqPower                 
## 125 RRHO                        
## 126 RTCGAToolbox                
## 127 RUVnormalize                
## 128 RUVnormalizeData            
## 129 RiboProfiling               
## 130 Rmagpie                     
## 131 SICtools                    
## 132 SLqPCR                      
## 133 SNAGEE                      
## 134 SNAGEEdata                  
## 135 SPEM                        
## 136 SVM2CRMdata                 
## 137 SemDist                     
## 138 SomatiCAData                
## 139 SpeCond                     
## 140 SwathXtend                  
## 141 TCGAcrcmRNA                 
## 142 TCGAcrcmiRNA                
## 143 TCseq                       
## 144 TIN                         
## 145 TPP                         
## 146 TargetScore                 
## 147 TargetScoreData             
## 148 UNDO                        
## 149 VegaMC                      
## 150 WES.1KG.WUGSC               
## 151 aCGH                        
## 152 acde                        
## 153 agilp                       
## 154 biovizBase                  
## 155 cancerclass                 
## 156 cancerdata                  
## 157 cellity                     
## 158 chipseq                     
## 159 chopsticks                  
## 160 chromDraw                   
## 161 chromPlot                   
## 162 clippda                     
## 163 clst                        
## 164 clstutils                   
## 165 clustComp                   
## 166 coGPS                       
## 167 conumee                     
## 168 covRNA                      
## 169 cpvSNP                      
## 170 ctc                         
## 171 ctsGE                       
## 172 cummeRbund                  
## 173 dcGSA                       
## 174 diffGeneAnalysis            
## 175 diffloopdata                
## 176 dks                         
## 177 dyebias                     
## 178 dyebiasexamples             
## 179 eudysbiome                  
## 180 fCI                         
## 181 fdrame                      
## 182 flowBeads                   
## 183 flowCHIC                    
## 184 flowCyBar                   
## 185 flowMeans                   
## 186 flowPlots                   
## 187 garfield                    
## 188 gcapc                       
## 189 gcrma                       
## 190 genArise                    
## 191 geneAttribution             
## 192 geneRxCluster               
## 193 heatmaps                    
## 194 hierGWAS                    
## 195 hyperdraw                   
## 196 iASeq                       
## 197 iGC                         
## 198 ibh                         
## 199 idiogram                    
## 200 immunoClust                 
## 201 impute                      
## 202 isobar                      
## 203 keggorthology               
## 204 lmdme                       
## 205 lpNet                       
## 206 lumiBarnes                  
## 207 mapscape                    
## 208 massiR                      
## 209 metahdep                    
## 210 methylMnM                   
## 211 miRNApath                   
## 212 mirIntegrator               
## 213 motifbreakR                 
## 214 msgbsR                      
## 215 multiscan                   
## 216 muscle                      
## 217 netprioR                    
## 218 normalize450K               
## 219 npGSEA                      
## 220 occugene                    
## 221 odseq                       
## 222 paircompviz                 
## 223 panp                        
## 224 pathifier                   
## 225 phenoTest                   
## 226 pmm                         
## 227 pvac                        
## 228 pvca                        
## 229 qusage                      
## 230 rCGH                        
## 231 rain                        
## 232 rbsurv                      
## 233 rfPred                      
## 234 rheumaticConditionWOLLBOLD  
## 235 rnaseqcomp                  
## 236 rqt                         
## 237 sagenhaft                   
## 238 seqPattern                  
## 239 serumStimulation            
## 240 sigsquared                  
## 241 simpIntLists                
## 242 sizepower                   
## 243 skewr                       
## 244 spikeLI                     
## 245 sscu                        
## 246 ssize                       
## 247 stemHypoxia                 
## 248 stepNorm                    
## 249 timecourse                  
## 250 timescape                   
## 251 transcriptR                 
## 252 traseR                      
## 253 uSORT                       
## 254 vbmp                        
## 255 wavClusteR                  
## 256 xmapbridge                  
## 257 yeastRNASeq                 
## 258 zFPKM                       
                  


## Investigate a package
##
df_merged_pkg[which(df_merged_pkg$pkg=="yeastRNASeq"),]
## > df_merged_pkg[which(df_merged_pkg$pkg=="yeastRNASeq"),]
##              pkg            usernames                email github_username
## 4626 yeastRNASeq bullard@berkeley.edu bullard@berkeley.edu            <NA>
## > df_merged_pkg[which(df_merged_pkg$pkg=="tissueTreg"),]
##             pkg usernames               email github_username
## 4499 tissueTreg  cimbusch charles@imbusch.net            <NA>




df_merged_pkg[which(df_merged_pkg$pkg %in% unname(unlist(no_githubid_pkg))),]


##
## What do we do with these?
## Email explaining now all maintainers will need a github id
## Do we deprecate missing?
## Post on help page to try and track down or get new maintainers?
##


## group by usernames
library(dplyr)
df_merged_pkg %>%
  filter(pkg %in% unname(unlist(no_githubid_pkg))) %>%
  arrange(usernames)
