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
## [1] 643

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
##[1] 583
length(which(is.na(df_merged_username$github_username)))
##[1] 583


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
##[1] 309

no_githubid_pkg =
    as.list(df_unique_pkg[which(is.na(df_unique_pkg$github_usernames)),"pkg"])


save.image("Results.Rdata")


> print(df_unique_pkg[which(is.na(df_unique_pkg$github_usernames)), "pkg"], n = Inf)
# A tibble: 309 × 1
##     pkg                         
##     <chr>                       
##   1 ABarray                     
##   2 AGDEX                       
##   3 AIMS                        
##   4 AMOUNTAIN                   
##   5 ASAFE                       
##   6 ASGSCA                      
##   7 AgiMicroRna                 
##   8 Anaquin                     
##   9 BADER                       
##  10 BAGS                        
##  11 BCRANK                      
##  12 BEAT                        
##  13 BUMHMM                      
##  14 BUS                         
##  15 BayesKnockdown              
##  16 BiRewire                    
##  17 BiSeq                       
##  18 BicARE                      
##  19 BioNet                      
##  20 CAFE                        
##  21 CCPROMISE                   
##  22 CCl4                        
##  23 CFAssay                     
##  24 CGHcall                     
##  25 CGHnormaliter               
##  26 CNAnorm                     
##  27 CNORdt                      
##  28 CNVPanelizer                
##  29 CNVrd2                      
##  30 CODEX                       
##  31 COHCAPanno                  
##  32 COSNet                      
##  33 CRCL18                      
##  34 CRImage                     
##  35 CSAR                        
##  36 CausalR                     
##  37 ChIPComp                    
##  38 ChromHeatMap                
##  39 ClusterJudge                
##  40 ConsensusClusterPlus        
##  41 Cormotif                    
##  42 CoverageView                
##  43 DART                        
##  44 DFP                         
##  45 DLBCL                       
##  46 DSS                         
##  47 DTA                         
##  48 DeconRNASeq                 
##  49 DriverNet                   
##  50 DrugVsDiseasedata           
##  51 DvDdata                     
##  52 EBarrays                    
##  53 EBcoexpress                 
##  54 EMDomics                    
##  55 EmpiricalBrownsMethod       
##  56 FANTOM3and4CAGE             
##  57 FISHalyseR                  
##  58 FRGEpistasis                
##  59 FitHiC                      
##  60 FlowSOM                     
##  61 FlowSorted.CordBlood.450k   
##  62 GAprediction                
##  63 GEWIST                      
##  64 GMRP                        
##  65 GRENITS                     
##  66 GSALightning                
##  67 GSBenchMark                 
##  68 GSEAlm                      
##  69 GSReg                       
##  70 GenVisR                     
##  71 GeneBreak                   
##  72 GeneGA                      
##  73 GeneMeta                    
##  74 GeneRegionScan              
##  75 GeneSelectMMD               
##  76 GlobalAncova                
##  77 GraphAlignment              
##  78 HEM                         
##  79 HIVcDNAvantWout03           
##  80 HybridMTest                 
##  81 IMAS                        
##  82 ITALICS                     
##  83 ITALICSData                 
##  84 IVAS                        
##  85 IWTomics                    
##  86 IdeoViz                     
##  87 Illumina450ProbeVariants.db 
##  88 KCsmart                     
##  89 KEGGandMetacoreDzPathwaysGEO
##  90 KEGGdzPathwaysGEO           
##  91 LPE                         
##  92 LedPred                     
##  93 LiebermanAidenHiC2009       
##  94 Linnorm                     
##  95 LiquidAssociation           
##  96 LungCancerLines             
##  97 LymphoSeq                   
##  98 MAIT                        
##  99 MBASED                      
## 100 MBAmethyl                   
## 101 MBCB                        
## 102 MBttest                     
## 103 MCbiclust                   
## 104 MEDIPS                      
## 105 MEDIPSData                  
## 106 MEDME                       
## 107 MMDiff2                     
## 108 MMDiffBamSubset             
## 109 MODA                        
## 110 MWASTools                   
## 111 MantelCorr                  
## 112 MetaboSignal                
## 113 MethPed                     
## 114 MethTargetedNGS             
## 115 MiChip                      
## 116 MiPP                        
## 117 MineICA                     
## 118 MinimumDistance             
## 119 Mulcom                      
## 120 NCIgraph                    
## 121 NCIgraphData                
## 122 NGScopyData                 
## 123 NTW                         
## 124 NanoStringDiff              
## 125 OPWeight                    
## 126 OSAT                        
## 127 OTUbase                     
## 128 OmicCircos                  
## 129 Oscope                      
## 130 PAA                         
## 131 PLPE                        
## 132 PREDA                       
## 133 PREDAsampledata             
## 134 PROMISE                     
## 135 PROPER                      
## 136 Path2PPI                    
## 137 Pviz                        
## 138 QDNAseq.hg19                
## 139 QDNAseq.mm10                
## 140 RBM                         
## 141 RCASPAR                     
## 142 REMP                        
## 143 RGSEA                       
## 144 RIVER                       
## 145 RLMM                        
## 146 RNASeqPower                 
## 147 RRBSdata                    
## 148 RRHO                        
## 149 RTCGAToolbox                
## 150 RUVnormalize                
## 151 RUVnormalizeData            
## 152 RiboProfiling               
## 153 Rmagpie                     
## 154 SICtools                    
## 155 SLqPCR                      
## 156 SNAGEE                      
## 157 SNAGEEdata                  
## 158 SPEM                        
## 159 SVM2CRMdata                 
## 160 SemDist                     
## 161 SomatiCAData                
## 162 SpeCond                     
## 163 SwathXtend                  
## 164 TCGAcrcmRNA                 
## 165 TCGAcrcmiRNA                
## 166 TCseq                       
## 167 TIN                         
## 168 TPP                         
## 169 TargetScore                 
## 170 TargetScoreData             
## 171 UNDO                        
## 172 VanillaICE                  
## 173 VegaMC                      
## 174 WES.1KG.WUGSC               
## 175 XDE                         
## 176 aCGH                        
## 177 acde                        
## 178 agilp                       
## 179 banocc                      
## 180 biovizBase                  
## 181 blima                       
## 182 blimaTestingData            
## 183 cMap2data                   
## 184 cancerclass                 
## 185 cancerdata                  
## 186 ccrepe                      
## 187 cellity                     
## 188 chipseq                     
## 189 chopsticks                  
## 190 chromDraw                   
## 191 chromPlot                   
## 192 clippda                     
## 193 clst                        
## 194 clstutils                   
## 195 clustComp                   
## 196 cnvGSA                      
## 197 cnvGSAdata                  
## 198 coGPS                       
## 199 conumee                     
## 200 covRNA                      
## 201 cpvSNP                      
## 202 ctc                         
## 203 ctsGE                       
## 204 cummeRbund                  
## 205 dcGSA                       
## 206 diffGeneAnalysis            
## 207 diffloopdata                
## 208 dks                         
## 209 dyebias                     
## 210 dyebiasexamples             
## 211 eudysbiome                  
## 212 exploreSE                   
## 213 fCI                         
## 214 fdrame                      
## 215 flowBeads                   
## 216 flowCHIC                    
## 217 flowCyBar                   
## 218 flowMeans                   
## 219 flowPloidy                  
## 220 flowPloidyData              
## 221 flowPlots                   
## 222 garfield                    
## 223 gcapc                       
## 224 gcrma                       
## 225 genArise                    
## 226 geneAttribution             
## 227 geneRxCluster               
## 228 heatmaps                    
## 229 hierGWAS                    
## 230 hyperdraw                   
## 231 iASeq                       
## 232 iGC                         
## 233 ibh                         
## 234 idiogram                    
## 235 immunoClust                 
## 236 impute                      
## 237 isobar                      
## 238 keggorthology               
## 239 lmdme                       
## 240 lpNet                       
## 241 lumiBarnes                  
## 242 lungExpression              
## 243 mapscape                    
## 244 massiR                      
## 245 mdqc                        
## 246 metahdep                    
## 247 methylMnM                   
## 248 mfa                         
## 249 miRNApath                   
## 250 mirIntegrator               
## 251 mosaics                     
## 252 mosaicsExample              
## 253 motifbreakR                 
## 254 msgbsR                      
## 255 msmsEDA                     
## 256 msmsTests                   
## 257 multiscan                   
## 258 muscle                      
## 259 netprioR                    
## 260 normalize450K               
## 261 npGSEA                      
## 262 occugene                    
## 263 odseq                       
## 264 oligoClasses                
## 265 paircompviz                 
## 266 panp                        
## 267 pathifier                   
## 268 pepDat                      
## 269 pepStat                     
## 270 pgca                        
## 271 phenoTest                   
## 272 phenopath                   
## 273 pmm                         
## 274 prebs                       
## 275 prebsdata                   
## 276 pvac                        
## 277 pvca                        
## 278 qusage                      
## 279 rCGH                        
## 280 rain                        
## 281 rbsurv                      
## 282 rfPred                      
## 283 rheumaticConditionWOLLBOLD  
## 284 rnaseqcomp                  
## 285 rqt                         
## 286 sagenhaft                   
## 287 seqPattern                  
## 288 serumStimulation            
## 289 sigsquared                  
## 290 simpIntLists                
## 291 sizepower                   
## 292 skewr                       
## 293 spikeLI                     
## 294 sscu                        
## 295 ssize                       
## 296 stemHypoxia                 
## 297 stepNorm                    
## 298 switchde                    
## 299 tigre                       
## 300 timecourse                  
## 301 timescape                   
## 302 transcriptR                 
## 303 traseR                      
## 304 uSORT                       
## 305 vbmp                        
## 306 wavClusteR                  
## 307 xmapbridge                  
## 308 yeastRNASeq                 
## 309 zFPKM              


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
