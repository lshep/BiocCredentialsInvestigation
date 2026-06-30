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
## [1] 669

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
##[1] 759
length(which(is.na(df_merged_username$github_username)))
##[1] 759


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
##[1] 3144    2

## Which packages have no github username 
length(which(is.na(df_unique_pkg$github_usernames)))
##[1] 363

no_githubid_pkg =
    as.list(df_unique_pkg[which(is.na(df_unique_pkg$github_usernames)),"pkg"])


save.image("Results.Rdata")


> print(df_unique_pkg[which(is.na(df_unique_pkg$github_usernames)), "pkg"], n = Inf)
## A tibble: 363 × 1
    pkg                         
    <chr>                       
  1 ABarray                     
  2 AGDEX                       
  3 AHCytoBands                 
  4 AIMS                        
  5 AMOUNTAIN                   
  6 ASAFE                       
  7 ASGSCA                      
  8 AgiMicroRna                 
  9 Anaquin                     
 10 AshkenazimSonChr21          
 11 BADER                       
 12 BAGS                        
 13 BCRANK                      
 14 BEAT                        
 15 BSgenomeForge               
 16 BUMHMM                      
 17 BUS                         
 18 BayesKnockdown              
 19 BiRewire                    
 20 BiSeq                       
 21 BicARE                      
 22 BioNet                      
 23 BiocParallel                
 24 CAFE                        
 25 CAM3                        
 26 CCPROMISE                   
 27 CCl4                        
 28 CFAssay                     
 29 CGHcall                     
 30 CGHnormaliter               
 31 CLL                         
 32 CNAnorm                     
 33 CNORdt                      
 34 CNTools                     
 35 CNVPanelizer                
 36 CNVrd2                      
 37 CODEX                       
 38 COHCAPanno                  
 39 COSNet                      
 40 CRCL18                      
 41 CRImage                     
 42 CSAR                        
 43 CausalR                     
 44 CellMapper                  
 45 CellMapperData              
 46 ChIPComp                    
 47 ChromHeatMap                
 48 ClusterJudge                
 49 ConsensusClusterPlus        
 50 Cormotif                    
 51 CoverageView                
 52 DART                        
 53 DFP                         
 54 DLBCL                       
 55 DSS                         
 56 DTA                         
 57 DeconRNASeq                 
 58 DriverNet                   
 59 DrugVsDiseasedata           
 60 DvDdata                     
 61 EBarrays                    
 62 EBcoexpress                 
 63 EMDomics                    
 64 EmpiricalBrownsMethod       
 65 FANTOM3and4CAGE             
 66 FISHalyseR                  
 67 FRGEpistasis                
 68 FitHiC                      
 69 FlowSOM                     
 70 FlowSorted.CordBlood.450k   
 71 GAprediction                
 72 GEWIST                      
 73 GMRP                        
 74 GRENITS                     
 75 GSALightning                
 76 GSBenchMark                 
 77 GSEAlm                      
 78 GSReg                       
 79 GenVisR                     
 80 GeneBreak                   
 81 GeneGA                      
 82 GeneMeta                    
 83 GeneRegionScan              
 84 GeneSelectMMD               
 85 GlobalAncova                
 86 GraphAlignment              
 87 HEM                         
 88 HIVcDNAvantWout03           
 89 HelloRanges                 
 90 HelloRangesData             
 91 HumanAffyData               
 92 HybridMTest                 
 93 IMAS                        
 94 ITALICS                     
 95 ITALICSData                 
 96 IVAS                        
 97 IWTomics                    
 98 IdeoViz                     
 99 Illumina450ProbeVariants.db 
100 KCsmart                     
101 KEGGandMetacoreDzPathwaysGEO
102 KEGGdzPathwaysGEO           
103 LPE                         
104 LedPred                     
105 LiebermanAidenHiC2009       
106 LinkHD                      
107 Linnorm                     
108 LiquidAssociation           
109 LungCancerLines             
110 LymphoSeq                   
111 MAIT                        
112 MBASED                      
113 MBAmethyl                   
114 MBCB                        
115 MBttest                     
116 MCbiclust                   
117 MEDIPS                      
118 MEDIPSData                  
119 MEDME                       
120 MMDiff2                     
121 MMDiffBamSubset             
122 MMUPHin                     
123 MODA                        
124 MWASTools                   
125 MantelCorr                  
126 MetaboSignal                
127 MethPed                     
128 MethTargetedNGS             
129 MiChip                      
130 MiPP                        
131 MineICA                     
132 MinimumDistance             
133 Mulcom                      
134 NCIgraph                    
135 NCIgraphData                
136 NGScopyData                 
137 NTW                         
138 NanoStringDiff              
139 OPWeight                    
140 OSAT                        
141 OTUbase                     
142 OmaDB                       
143 OmicCircos                  
144 Oscope                      
145 PAA                         
146 PLPE                        
147 PREDA                       
148 PREDAsampledata             
149 PROMISE                     
150 PROPER                      
151 PROPS                       
152 PROcess                     
153 Path2PPI                    
154 PlinkMatrix                 
155 ProData                     
156 Pviz                        
157 QDNAseq.hg19                
158 QDNAseq.mm10                
159 RBM                         
160 RCASPAR                     
161 REMP                        
162 RGSEA                       
163 RIVER                       
164 RLMM                        
165 RNASeqPower                 
166 RNAseq123                   
167 RRBSdata                    
168 RRHO                        
169 RTCGAToolbox                
170 RUVnormalize                
171 RUVnormalizeData            
172 RareVariantVis              
173 RiboProfiling               
174 Rmagpie                     
175 SBMLR                       
176 SICtools                    
177 SLqPCR                      
178 SNAGEE                      
179 SNAGEEdata                  
180 SNPediaR                    
181 SPEM                        
182 SVM2CRMdata                 
183 SemDist                     
184 SomatiCAData                
185 SpeCond                     
186 SwathXtend                  
187 TCGAcrcmRNA                 
188 TCGAcrcmiRNA                
189 TCseq                       
190 TIN                         
191 TMixClust                   
192 TPP                         
193 TTMap                       
194 TargetScore                 
195 TargetScoreData             
196 UNDO                        
197 VanillaICE                  
198 VariantTools                
199 VariantToolsData            
200 VegaMC                      
201 WES.1KG.WUGSC               
202 XDE                         
203 aCGH                        
204 acde                        
205 affyILM                     
206 agilp                       
207 banocc                      
208 biovizBase                  
209 blima                       
210 blimaTestingData            
211 cMap2data                   
212 cancerclass                 
213 cancerdata                  
214 cbaf                        
215 ccrepe                      
216 cellity                     
217 cghMCR                      
218 chipseq                     
219 chopsticks                  
220 chromDraw                   
221 chromPlot                   
222 clippda                     
223 clst                        
224 clstutils                   
225 clustComp                   
226 cnvGSA                      
227 cnvGSAdata                  
228 coGPS                       
229 conumee                     
230 covRNA                      
231 cpvSNP                      
232 ctc                         
233 ctsGE                       
234 cummeRbund                  
235 curatedBreastData           
236 dcGSA                       
237 denyranges                  
238 diffGeneAnalysis            
239 diffloopdata                
240 dks                         
241 drawCell                    
242 dyebias                     
243 dyebiasexamples             
244 eudysbiome                  
245 fCI                         
246 fdrame                      
247 flowBeads                   
248 flowCHIC                    
249 flowCyBar                   
250 flowMeans                   
251 flowPloidy                  
252 flowPloidyData              
253 flowPlots                   
254 garfield                    
255 gcapc                       
256 gcrma                       
257 genArise                    
258 geneAttribution             
259 geneRxCluster               
260 gep2pep                     
261 ggbio                       
262 heatmaps                    
263 hgu133plus2CellScore        
264 hierGWAS                    
265 hopach                      
266 humanStemCell               
267 hyperdraw                   
268 iASeq                       
269 iGC                         
270 ibh                         
271 idiogram                    
272 immunoClust                 
273 impute                      
274 isobar                      
275 keggorthology               
276 lmdme                       
277 lpNet                       
278 lumi                        
279 lumiBarnes                  
280 lungExpression              
281 mapscape                    
282 massiR                      
283 mdqc                        
284 metahdep                    
285 methylMnM                   
286 mfa                         
287 miRNApath                   
288 microRNA                    
289 mirIntegrator               
290 mosaics                     
291 mosaicsExample              
292 motifbreakR                 
293 msgbsR                      
294 msmsEDA                     
295 msmsTests                   
296 multiscan                   
297 muscle                      
298 netprioR                    
299 normalize450K               
300 npGSEA                      
301 occugene                    
302 odseq                       
303 oligoClasses                
304 omicplotR                   
305 paircompviz                 
306 panp                        
307 pathifier                   
308 peco                        
309 pepDat                      
310 pepStat                     
311 pgca                        
312 phenoTest                   
313 phenopath                   
314 plier                       
315 pmm                         
316 powerTCR                    
317 prebs                       
318 prebsdata                   
319 pvac                        
320 pvca                        
321 qusage                      
322 rCGH                        
323 rain                        
324 rbsurv                      
325 rfPred                      
326 rheumaticConditionWOLLBOLD  
327 rnaseqcomp                  
328 rqt                         
329 rsbml                       
330 runibic                     
331 sagenhaft                   
332 seqPattern                  
333 seqsetvis                   
334 serumStimulation            
335 sigsquared                  
336 simpIntLists                
337 sizepower                   
338 skewr                       
339 spikeLI                     
340 sscu                        
341 ssize                       
342 stemHypoxia                 
343 stepNorm                    
344 switchde                    
345 test-package                
346 testbiocpackage1234         
347 tigre                       
348 timecourse                  
349 timescape                   
350 tissueTreg                  
351 tkWidgets                   
352 transcriptR                 
353 traseR                      
354 uSORT                       
355 updateObject                
356 vbmp                        
357 wavClusteR                  
358 widgetTools                 
359 xmapbridge                  
360 yeastExpData                
361 yeastGSData                 
362 yeastRNASeq                 
363 zFPKM                       



## investigate a package
## example of a false positive that can be resolved
## uses hpages instead of hpages@fhcrc.org in conf
df_merged_pkg[which(df_merged_pkg$pkg=="UpdateObject"),]

##
## rgentlem has a few in conf
## do we switch Roberts to team
## or
## add rgentlem as github id in app
##
## (I already added Michael Lawrence's github id that was missing)
##
## There may be more like this where the username is actually the github id but
## simply not added as such in the app....
## should we try the username if the github id is not available
##       will need to catch errors then if github id not found... 
