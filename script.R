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
## [1] 667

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
##[1] 637
length(which(is.na(df_merged_username$github_username)))
##[1] 637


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
##[1] 3143    2

## Which packages have no github username 
length(which(is.na(df_unique_pkg$github_usernames)))
##[1] 355

no_githubid_pkg =
    as.list(df_unique_pkg[which(is.na(df_unique_pkg$github_usernames)),"pkg"])


save.image("Results.Rdata")


> print(df_unique_pkg[which(is.na(df_unique_pkg$github_usernames)), "pkg"], n = Inf)
## A tibble: 355 × 1
##     pkg                         
##     <chr>                       
##      1 ABarray                     
##   2 AGDEX                       
##   3 AIMS                        
##   4 AMOUNTAIN                   
##   5 ASAFE                       
##   6 ASGSCA                      
##   7 AgiMicroRna                 
##   8 Anaquin                     
##   9 AshkenazimSonChr21          
##  10 BADER                       
##  11 BAGS                        
##  12 BCRANK                      
##  13 BEAT                        
##  14 BSgenomeForge               
##  15 BUMHMM                      
##  16 BUS                         
##  17 BayesKnockdown              
##  18 BiRewire                    
##  19 BiSeq                       
##  20 BicARE                      
##  21 BioNet                      
##  22 BiocParallel                
##  23 CAFE                        
##  24 CAM3                        
##  25 CCPROMISE                   
##  26 CCl4                        
##  27 CFAssay                     
##  28 CGHcall                     
##  29 CGHnormaliter               
##  30 CLL                         
##  31 CNAnorm                     
##  32 CNORdt                      
##  33 CNTools                     
##  34 CNVPanelizer                
##  35 CNVrd2                      
##  36 CODEX                       
##  37 COHCAPanno                  
##  38 COSNet                      
##  39 CRCL18                      
##  40 CRImage                     
##  41 CSAR                        
##  42 CausalR                     
##  43 CellMapper                  
##  44 CellMapperData              
##  45 ChIPComp                    
##  46 ChromHeatMap                
##  47 ClusterJudge                
##  48 ConsensusClusterPlus        
##  49 Cormotif                    
##  50 CoverageView                
##  51 DART                        
##  52 DFP                         
##  53 DLBCL                       
##  54 DSS                         
##  55 DTA                         
##  56 DeconRNASeq                 
##  57 DriverNet                   
##  58 DrugVsDiseasedata           
##  59 DvDdata                     
##  60 EBarrays                    
##  61 EBcoexpress                 
##  62 EMDomics                    
##  63 EmpiricalBrownsMethod       
##  64 FANTOM3and4CAGE             
##  65 FISHalyseR                  
##  66 FRGEpistasis                
##  67 FitHiC                      
##  68 FlowSOM                     
##  69 FlowSorted.CordBlood.450k   
##  70 GAprediction                
##  71 GEWIST                      
##  72 GMRP                        
##  73 GRENITS                     
##  74 GSALightning                
##  75 GSBenchMark                 
##  76 GSEAlm                      
##  77 GSReg                       
##  78 GenVisR                     
##  79 GeneBreak                   
##  80 GeneGA                      
##  81 GeneMeta                    
##  82 GeneRegionScan              
##  83 GeneSelectMMD               
##  84 GlobalAncova                
##  85 GraphAlignment              
##  86 HEM                         
##  87 HIVcDNAvantWout03           
##  88 HumanAffyData               
##  89 HybridMTest                 
##  90 IMAS                        
##  91 ITALICS                     
##  92 ITALICSData                 
##  93 IVAS                        
##  94 IWTomics                    
##  95 IdeoViz                     
##  96 Illumina450ProbeVariants.db 
##  97 KCsmart                     
##  98 KEGGandMetacoreDzPathwaysGEO
##  99 KEGGdzPathwaysGEO           
## 100 LPE                         
## 101 LedPred                     
## 102 LiebermanAidenHiC2009       
## 103 LinkHD                      
## 104 Linnorm                     
## 105 LiquidAssociation           
## 106 LungCancerLines             
## 107 LymphoSeq                   
## 108 MAIT                        
## 109 MBASED                      
## 110 MBAmethyl                   
## 111 MBCB                        
## 112 MBttest                     
## 113 MCbiclust                   
## 114 MEDIPS                      
## 115 MEDIPSData                  
## 116 MEDME                       
## 117 MMDiff2                     
## 118 MMDiffBamSubset             
## 119 MMUPHin                     
## 120 MODA                        
## 121 MWASTools                   
## 122 MantelCorr                  
## 123 MetaboSignal                
## 124 MethPed                     
## 125 MethTargetedNGS             
## 126 MiChip                      
## 127 MiPP                        
## 128 MineICA                     
## 129 MinimumDistance             
## 130 Mulcom                      
## 131 NCIgraph                    
## 132 NCIgraphData                
## 133 NGScopyData                 
## 134 NTW                         
## 135 NanoStringDiff              
## 136 OPWeight                    
## 137 OSAT                        
## 138 OTUbase                     
## 139 OmaDB                       
## 140 OmicCircos                  
## 141 Oscope                      
## 142 PAA                         
## 143 PLPE                        
## 144 PREDA                       
## 145 PREDAsampledata             
## 146 PROMISE                     
## 147 PROPER                      
## 148 PROPS                       
## 149 PROcess                     
## 150 Path2PPI                    
## 151 PlinkMatrix                 
## 152 ProData                     
## 153 Pviz                        
## 154 QDNAseq.hg19                
## 155 QDNAseq.mm10                
## 156 RBM                         
## 157 RCASPAR                     
## 158 REMP                        
## 159 RGSEA                       
## 160 RIVER                       
## 161 RLMM                        
## 162 RNASeqPower                 
## 163 RNAseq123                   
## 164 RRBSdata                    
## 165 RRHO                        
## 166 RTCGAToolbox                
## 167 RUVnormalize                
## 168 RUVnormalizeData            
## 169 RareVariantVis              
## 170 RiboProfiling               
## 171 Rmagpie                     
## 172 SBMLR                       
## 173 SICtools                    
## 174 SLqPCR                      
## 175 SNAGEE                      
## 176 SNAGEEdata                  
## 177 SNPediaR                    
## 178 SPEM                        
## 179 SVM2CRMdata                 
## 180 SemDist                     
## 181 SomatiCAData                
## 182 SpeCond                     
## 183 SwathXtend                  
## 184 TCGAcrcmRNA                 
## 185 TCGAcrcmiRNA                
## 186 TCseq                       
## 187 TIN                         
## 188 TMixClust                   
## 189 TPP                         
## 190 TTMap                       
## 191 TargetScore                 
## 192 TargetScoreData             
## 193 UNDO                        
## 194 VanillaICE                  
## 195 VegaMC                      
## 196 WES.1KG.WUGSC               
## 197 XDE                         
## 198 aCGH                        
## 199 acde                        
## 200 affyILM                     
## 201 agilp                       
## 202 banocc                      
## 203 biovizBase                  
## 204 blima                       
## 205 blimaTestingData            
## 206 cMap2data                   
## 207 cancerclass                 
## 208 cancerdata                  
## 209 cbaf                        
## 210 ccrepe                      
## 211 cellity                     
## 212 cghMCR                      
## 213 chipseq                     
## 214 chopsticks                  
## 215 chromDraw                   
## 216 chromPlot                   
## 217 clippda                     
## 218 clst                        
## 219 clstutils                   
## 220 clustComp                   
## 221 cnvGSA                      
## 222 cnvGSAdata                  
## 223 coGPS                       
## 224 conumee                     
## 225 covRNA                      
## 226 cpvSNP                      
## 227 ctc                         
## 228 ctsGE                       
## 229 cummeRbund                  
## 230 curatedBreastData           
## 231 dcGSA                       
## 232 denyranges                  
## 233 diffGeneAnalysis            
## 234 diffloopdata                
## 235 dks                         
## 236 drawCell                    
## 237 dyebias                     
## 238 dyebiasexamples             
## 239 eudysbiome                  
## 240 fCI                         
## 241 fdrame                      
## 242 flowBeads                   
## 243 flowCHIC                    
## 244 flowCyBar                   
## 245 flowMeans                   
## 246 flowPloidy                  
## 247 flowPloidyData              
## 248 flowPlots                   
## 249 garfield                    
## 250 gcapc                       
## 251 gcrma                       
## 252 genArise                    
## 253 geneAttribution             
## 254 geneRxCluster               
## 255 gep2pep                     
## 256 heatmaps                    
## 257 hgu133plus2CellScore        
## 258 hierGWAS                    
## 259 hopach                      
## 260 humanStemCell               
## 261 hyperdraw                   
## 262 iASeq                       
## 263 iGC                         
## 264 ibh                         
## 265 idiogram                    
## 266 immunoClust                 
## 267 impute                      
## 268 isobar                      
## 269 keggorthology               
## 270 lmdme                       
## 271 lpNet                       
## 272 lumi                        
## 273 lumiBarnes                  
## 274 lungExpression              
## 275 mapscape                    
## 276 massiR                      
## 277 mdqc                        
## 278 metahdep                    
## 279 methylMnM                   
## 280 mfa                         
## 281 miRNApath                   
## 282 mirIntegrator               
## 283 mosaics                     
## 284 mosaicsExample              
## 285 motifbreakR                 
## 286 msgbsR                      
## 287 msmsEDA                     
## 288 msmsTests                   
## 289 multiscan                   
## 290 muscle                      
## 291 netprioR                    
## 292 normalize450K               
## 293 npGSEA                      
## 294 occugene                    
## 295 odseq                       
## 296 oligoClasses                
## 297 omicplotR                   
## 298 paircompviz                 
## 299 panp                        
## 300 pathifier                   
## 301 peco                        
## 302 pepDat                      
## 303 pepStat                     
## 304 pgca                        
## 305 phenoTest                   
## 306 phenopath                   
## 307 plier                       
## 308 pmm                         
## 309 powerTCR                    
## 310 prebs                       
## 311 prebsdata                   
## 312 pvac                        
## 313 pvca                        
## 314 qusage                      
## 315 rCGH                        
## 316 rain                        
## 317 rbsurv                      
## 318 rfPred                      
## 319 rheumaticConditionWOLLBOLD  
## 320 rnaseqcomp                  
## 321 rqt                         
## 322 runibic                     
## 323 sagenhaft                   
## 324 seqPattern                  
## 325 seqsetvis                   
## 326 serumStimulation            
## 327 sigsquared                  
## 328 simpIntLists                
## 329 sizepower                   
## 330 skewr                       
## 331 spikeLI                     
## 332 sscu                        
## 333 ssize                       
## 334 stemHypoxia                 
## 335 stepNorm                    
## 336 switchde                    
## 337 test-package                
## 338 testbiocpackage1234         
## 339 tigre                       
## 340 timecourse                  
## 341 timescape                   
## 342 tissueTreg                  
## 343 tkWidgets                   
## 344 transcriptR                 
## 345 traseR                      
## 346 uSORT                       
## 347 updateObject                
## 348 vbmp                        
## 349 wavClusteR                  
## 350 widgetTools                 
## 351 xmapbridge                  
## 352 yeastExpData                
## 353 yeastGSData                 
## 354 yeastRNASeq                 
## 355 zFPKM                             



## investigate a package
## example of a false positive that can be resolved
## uses hpages instead of hpages@fhcrc.org in conf
df_merged_pkg[which(df_merged_pkg$pkg=="updateObject"),]

##              pkg usernames email github_username
##4526 updateObject    hpages  <NA>            <NA>


##
## BiocParallel and BSgenomeForge can also be resolved
##


##
## rgentlem has a few in conf
## do we switch Roberts to team
## or
## add rgentlem as github id in app

df_merged_pkg[which(df_merged_pkg$pkg=="yeastExpData"),]

##              pkg usernames              email github_username
##4593 yeastExpData  rgentlem rgentlem@fhcrc.org            <NA>


## (I already added Michael Lawrence's github id that was missing)
##
## There may be more like this where the username is actually the github id but
## simply not added as such in the app....
## should we try the username if the github id is not available
##       will need to catch errors then if github id not found... 
##    on quick glance probably only a handful would be fixed with this
##    might not be worth the complexity to try and implement (see below full table


df_merged_pkg[which(df_merged_pkg$pkg %in% unname(unlist(no_githubid_pkg))),]


##
## What do we do with these?
## Email explaining now all maintainers will need a github id
## Do we deprecate missing?
## Post on help page to try and track down or get new maintainers?
##
