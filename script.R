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
## [1] 666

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
##[1] 625
length(which(is.na(df_merged_username$github_username)))
##[1] 625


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
##[1] 3163    2

## Which packages have no github username 
length(which(is.na(df_unique_pkg$github_usernames)))
##[1] 347

no_githubid_pkg =
    as.list(df_unique_pkg[which(is.na(df_unique_pkg$github_usernames)),"pkg"])


save.image("Results.Rdata")


> print(df_unique_pkg[which(is.na(df_unique_pkg$github_usernames)), "pkg"], n = Inf)
# A tibble: 347 × 1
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
##   9 AshkenazimSonChr21          
##  10 BADER                       
##  11 BAGS                        
##  12 BCRANK                      
##  13 BEAT                        
##  14 BUMHMM                      
##  15 BUS                         
##  16 BayesKnockdown              
##  17 BiRewire                    
##  18 BiSeq                       
##  19 BicARE                      
##  20 BioNet                      
##  21 CAFE                        
##  22 CAM3                        
##  23 CCPROMISE                   
##  24 CCl4                        
##  25 CFAssay                     
##  26 CGHcall                     
##  27 CGHnormaliter               
##  28 CNAnorm                     
##  29 CNORdt                      
##  30 CNTools                     
##  31 CNVPanelizer                
##  32 CNVrd2                      
##  33 CODEX                       
##  34 COHCAPanno                  
##  35 COSNet                      
##  36 CRCL18                      
##  37 CRImage                     
##  38 CSAR                        
##  39 CausalR                     
##  40 CellMapper                  
##  41 CellMapperData              
##  42 ChIPComp                    
##  43 ChromHeatMap                
##  44 ClusterJudge                
##  45 ConsensusClusterPlus        
##  46 Cormotif                    
##  47 CoverageView                
##  48 DART                        
##  49 DFP                         
##  50 DLBCL                       
##  51 DSS                         
##  52 DTA                         
##  53 DeconRNASeq                 
##  54 DriverNet                   
##  55 DrugVsDiseasedata           
##  56 DvDdata                     
##  57 EBarrays                    
##  58 EBcoexpress                 
##  59 EMDomics                    
##  60 EmpiricalBrownsMethod       
##  61 FANTOM3and4CAGE             
##  62 FISHalyseR                  
##  63 FRGEpistasis                
##  64 FitHiC                      
##  65 FlowSOM                     
##  66 FlowSorted.CordBlood.450k   
##  67 GAprediction                
##  68 GEWIST                      
##  69 GMRP                        
##  70 GRENITS                     
##  71 GSALightning                
##  72 GSBenchMark                 
##  73 GSEAlm                      
##  74 GSReg                       
##  75 GenVisR                     
##  76 GeneBreak                   
##  77 GeneGA                      
##  78 GeneMeta                    
##  79 GeneRegionScan              
##  80 GeneSelectMMD               
##  81 GlobalAncova                
##  82 GraphAlignment              
##  83 HEM                         
##  84 HIVcDNAvantWout03           
##  85 HumanAffyData               
##  86 HybridMTest                 
##  87 IMAS                        
##  88 ITALICS                     
##  89 ITALICSData                 
##  90 IVAS                        
##  91 IWTomics                    
##  92 IdeoViz                     
##  93 Illumina450ProbeVariants.db 
##  94 KCsmart                     
##  95 KEGGandMetacoreDzPathwaysGEO
##  96 KEGGdzPathwaysGEO           
##  97 LPE                         
##  98 LedPred                     
##  99 LiebermanAidenHiC2009       
## 100 LinkHD                      
## 101 Linnorm                     
## 102 LiquidAssociation           
## 103 LungCancerLines             
## 104 LymphoSeq                   
## 105 MAIT                        
## 106 MBASED                      
## 107 MBAmethyl                   
## 108 MBCB                        
## 109 MBttest                     
## 110 MCbiclust                   
## 111 MEDIPS                      
## 112 MEDIPSData                  
## 113 MEDME                       
## 114 MMDiff2                     
## 115 MMDiffBamSubset             
## 116 MMUPHin                     
## 117 MODA                        
## 118 MWASTools                   
## 119 MantelCorr                  
## 120 MetaboSignal                
## 121 MethPed                     
## 122 MethTargetedNGS             
## 123 MiChip                      
## 124 MiPP                        
## 125 MineICA                     
## 126 MinimumDistance             
## 127 Mulcom                      
## 128 NCIgraph                    
## 129 NCIgraphData                
## 130 NGScopyData                 
## 131 NTW                         
## 132 NanoStringDiff              
## 133 OPWeight                    
## 134 OSAT                        
## 135 OTUbase                     
## 136 OmaDB                       
## 137 OmicCircos                  
## 138 Oscope                      
## 139 PAA                         
## 140 PLPE                        
## 141 PREDA                       
## 142 PREDAsampledata             
## 143 PROMISE                     
## 144 PROPER                      
## 145 PROPS                       
## 146 PROcess                     
## 147 Path2PPI                    
## 148 PlinkMatrix                 
## 149 ProData                     
## 150 Pviz                        
## 151 QDNAseq.hg19                
## 152 QDNAseq.mm10                
## 153 RBM                         
## 154 RCASPAR                     
## 155 REMP                        
## 156 RGSEA                       
## 157 RIVER                       
## 158 RLMM                        
## 159 RNASeqPower                 
## 160 RNAseq123                   
## 161 RRBSdata                    
## 162 RRHO                        
## 163 RTCGAToolbox                
## 164 RUVnormalize                
## 165 RUVnormalizeData            
## 166 RareVariantVis              
## 167 RiboProfiling               
## 168 Rmagpie                     
## 169 SBMLR                       
## 170 SICtools                    
## 171 SLqPCR                      
## 172 SNAGEE                      
## 173 SNAGEEdata                  
## 174 SNPediaR                    
## 175 SPEM                        
## 176 SVM2CRMdata                 
## 177 SemDist                     
## 178 SomatiCAData                
## 179 SpeCond                     
## 180 SwathXtend                  
## 181 TCGAcrcmRNA                 
## 182 TCGAcrcmiRNA                
## 183 TCseq                       
## 184 TIN                         
## 185 TMixClust                   
## 186 TPP                         
## 187 TTMap                       
## 188 TargetScore                 
## 189 TargetScoreData             
## 190 UNDO                        
## 191 VanillaICE                  
## 192 VegaMC                      
## 193 WES.1KG.WUGSC               
## 194 XDE                         
## 195 aCGH                        
## 196 acde                        
## 197 agilp                       
## 198 banocc                      
## 199 biovizBase                  
## 200 blima                       
## 201 blimaTestingData            
## 202 cMap2data                   
## 203 cancerclass                 
## 204 cancerdata                  
## 205 cbaf                        
## 206 ccrepe                      
## 207 cellity                     
## 208 cghMCR                      
## 209 chipseq                     
## 210 chopsticks                  
## 211 chromDraw                   
## 212 chromPlot                   
## 213 clippda                     
## 214 clst                        
## 215 clstutils                   
## 216 clustComp                   
## 217 cnvGSA                      
## 218 cnvGSAdata                  
## 219 coGPS                       
## 220 conumee                     
## 221 covRNA                      
## 222 cpvSNP                      
## 223 ctc                         
## 224 ctsGE                       
## 225 cummeRbund                  
## 226 dbSequence                  
## 227 dcGSA                       
## 228 denyranges                  
## 229 diffGeneAnalysis            
## 230 diffloopdata                
## 231 dks                         
## 232 drawCell                    
## 233 dyebias                     
## 234 dyebiasexamples             
## 235 eudysbiome                  
## 236 fCI                         
## 237 fdrame                      
## 238 flowBeads                   
## 239 flowCHIC                    
## 240 flowCyBar                   
## 241 flowMeans                   
## 242 flowPloidy                  
## 243 flowPloidyData              
## 244 flowPlots                   
## 245 garfield                    
## 246 gcapc                       
## 247 gcrma                       
## 248 genArise                    
## 249 geneAttribution             
## 250 geneRxCluster               
## 251 gep2pep                     
## 252 heatmaps                    
## 253 hgu133plus2CellScore        
## 254 hierGWAS                    
## 255 hopach                      
## 256 hyperdraw                   
## 257 iASeq                       
## 258 iGC                         
## 259 ibh                         
## 260 idiogram                    
## 261 immunoClust                 
## 262 impute                      
## 263 isobar                      
## 264 keggorthology               
## 265 lmdme                       
## 266 lpNet                       
## 267 lumi                        
## 268 lumiBarnes                  
## 269 lungExpression              
## 270 mapscape                    
## 271 massiR                      
## 272 mdqc                        
## 273 metahdep                    
## 274 methylMnM                   
## 275 mfa                         
## 276 miRNApath                   
## 277 mirIntegrator               
## 278 mosaics                     
## 279 mosaicsExample              
## 280 motifbreakR                 
## 281 msgbsR                      
## 282 msmsEDA                     
## 283 msmsTests                   
## 284 multiscan                   
## 285 muscle                      
## 286 netprioR                    
## 287 normalize450K               
## 288 npGSEA                      
## 289 occugene                    
## 290 odseq                       
## 291 oligoClasses                
## 292 omicplotR                   
## 293 paircompviz                 
## 294 panp                        
## 295 pathifier                   
## 296 peco                        
## 297 pepDat                      
## 298 pepStat                     
## 299 pgca                        
## 300 phenoTest                   
## 301 phenopath                   
## 302 plier                       
## 303 pmm                         
## 304 powerTCR                    
## 305 prebs                       
## 306 prebsdata                   
## 307 pvac                        
## 308 pvca                        
## 309 qusage                      
## 310 rCGH                        
## 311 rain                        
## 312 rbsurv                      
## 313 rfPred                      
## 314 rheumaticConditionWOLLBOLD  
## 315 rnaseqcomp                  
## 316 rqt                         
## 317 runibic                     
## 318 sagenhaft                   
## 319 seqPattern                  
## 320 seqsetvis                   
## 321 serumStimulation            
## 322 sigsquared                  
## 323 simpIntLists                
## 324 sizepower                   
## 325 skewr                       
## 326 spikeLI                     
## 327 sscu                        
## 328 ssize                       
## 329 stemHypoxia                 
## 330 stepNorm                    
## 331 switchde                    
## 332 test-package                
## 333 testbiocpackage1234         
## 334 tigre                       
## 335 timecourse                  
## 336 timescape                   
## 337 tissueTreg                  
## 338 tkWidgets                   
## 339 transcriptR                 
## 340 traseR                      
## 341 uSORT                       
## 342 vbmp                        
## 343 wavClusteR                  
## 344 widgetTools                 
## 345 xmapbridge                  
## 346 yeastRNASeq                 
## 347 zFPKM                       
                         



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
