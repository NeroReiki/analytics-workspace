# Usage: Rscript backend/generate_large_test.R 1.0
# Generates a synthetic CSV of approximately the requested GiB without holding it all in memory.
a <- commandArgs(trailingOnly=TRUE); gib <- if(length(a)) as.numeric(a[1]) else 0.1
if(!is.finite(gib)||gib<=0||gib>50) stop('Choose a positive size up to 50 GiB.')
path <- paste0('statstudio_synthetic_',gib,'GiB.csv'); if(file.exists(path)) stop('Test file already exists: ',path)
f <- file(path,'wt'); target <- gib*1024^3; n <- 0; bytes <- 0
tryCatch({writeLines('id,group,income,expenditure,year',f); repeat {
  ids <- n+seq_len(50000); text <- sprintf('%d,Group_%02d,%.2f,%.2f,%d',ids,ids%%12,2000+ids%%50000/10,500+ids%%20000/10,2022+ids%%5)
  writeLines(text,f); n<-n+length(ids); bytes<-bytes+sum(nchar(text,type='bytes')+2); if(bytes>=target)break
}},finally=close(f))
cat('Created ',normalizePath(path),' | ',format(n,big.mark=','),' rows | ',round(file.info(path)$size/1024^3,3),' GiB\n',sep='')
