
# -------------------------------------------------------------------------
# 0 - BASICS --------------------------------------------------------------
# -------------------------------------------------------------------------


# "#" indicates a comment line - will not be evaluated as code.
# execute lines, blocks or selected parts of code by pressing strg+enter

# Written code defines a reproducible process
1 + 2

# assign something to an "object" using <-
a <- 1+2

# print an object in the console by "calling" it
a

# use an object downstream
b <- a + 2








# objects can be values, vectors, arrays, or other complex data types

# vectors ("one-dimensional" data)
measurements <- c(8.7, 7.6, 7.2, 4.2, 4.5, 3.4)
size <- c("big", "big", "big", "small", "small", "small")

# data.frame (a type of array i.e. "two-dimensional" data)
d <- data.frame(size, measurements)









# base R contains many arithmentic and  statistical functions
sum(d$measurements)

mean(d$measurements)

t.test(d$measurements~size)





# -------------------------------------------------------------------------
# 1 - INSTALLING AND LOADING PACKAGES ---------------------------------------------
# -------------------------------------------------------------------------



# install a package from CRAN
install.packages("randomcoloR")

# load an installed package
library(randomcoloR)



library(dplyr)
library(data.table)





# pass objects to a function using the "pipe" symbol %>%
d$measurements %>% sum() %>% sqrt() %>% log()

# using pipes improves readability and maintainability of code:
log(sqrt(sum(d$measurements)))











# -------------------------------------------------------------------------
# 2 - LOAD AND INSPECT DATA ---------------------------------------------------
# -------------------------------------------------------------------------



# read a tab-delimited file 

# "\t" - tab symbol
# skip = ignore file contents until this line (file contains headers)

variants <- fread("input/LS411N.mutect2.vcf.gz.variant.tsv", sep = "\t", skip = "uid\tchrom")

# view data by ctrl+clicking on object
# or use View()
View(variants)








# inspect data
head(variants)

str(variants)

colnames(variants)

nrow(variants)

ncol(variants)










# access values of a specific column

# as a vector
variants$hugo

# as a data.frame
variants[,"hugo"]






# select columns
variants %>% select(hugo, cchange, achange, vcfinfo.af)






# filter rows
variants_filtered <- variants %>% filter(hugo %in% c("PTEN", "TP53","RB1"))
nrow(variants_filtered)




# combine filters, selection and data manipulation ------------------------

# let us pretend that we only care about clinvar labels "Pathogenic" and "Likely pathogenic"
# this is not a representative example of a diagnostic process!





variants_filtered <- variants %>%

  # 1st filter step  
  filter(clinvar.sig %in% c("Pathogenic","Likely pathogenic")) %>%

  # 2nd filter step
  filter(vcfinfo.af > 0.05 & vcfinfo.tot_reads > 100) %>%

  # select columns
  select(hugo, cchange, achange, vcfinfo.af) %>% 

  # multiply and round VAF to 2 digits
  mutate(vcfinfo.af = round(vcfinfo.af * 100, 2))






nrow(variants_filtered)
head(variants_filtered)





# write a a dataframe to a text file
write.table(variants_filtered, "output/filtered_variants.txt", sep = "\t", row.names = F, quote = F)






# -------------------------------------------------------------------------
# 3 - FUNCTIONS - reuseable building blocks of your script
# -------------------------------------------------------------------------


# define a function and its "signature" (what inputs does the function expect?)
filter_variants <- function(df) {
  
  # function body
  df %>% 
    
    filter(hugo %in% c("PTEN", "TP53","RB1")) %>%
    
    select(hugo, cchange, achange, vcfinfo.af)
}



# call the function using an appropriate input
filter_variants(variants)





# This is NOT representative of a diagnostic process!

load_filter_select_save <- function(vcf_path, out_path) {

  # function body
  
  # read the input file within the function
  df <- fread(vcf_path, sep = "\t", skip = "uid\tchrom")

  # perform filtering etc. within the function
  df %>% 
    
    # 1st filter
    filter(clinvar.sig %in% c("Pathogenic","Likely pathogenic")) %>%
    
    # 2nd filter
    filter(vcfinfo.af > 0.05 & vcfinfo.tot_reads > 100) %>%
    
    # select columns
    select(hugo, cchange, achange, vcfinfo.af) %>%
    
    # multiply / round VAF
    mutate(vcfinfo.af = round(vcfinfo.af * 100, 2)) %>%
    
    # write restult to table
    write.table(out_path, sep = "\t", row.names = F)
  
}



# use functions to "recycle" code and Don't Repeat Yourself ("DRY" code)

load_filter_select_save("input/LS411N.mutect2.vcf.gz.variant.tsv",
                        "output/LS411N.filtered_by_function.txt")




# joins will make your life easier

variants2 <- 




# -------------------------------------------------------------------------
# 4 - PLOTS ---------------------------------------
# -------------------------------------------------------------------------

library(ggplot2)
library(tidyr)



# "wide" format - every "observation" has its own row
df <- data.frame(time = seq(1,10),
                 var1 = seq(1,10),
                 var2 = seq(2,11),
                 var3 = seq(10,1))
head(df)

ggplot(df, aes(x = time, y = var1)) +
  geom_line()

ggplot(df, aes(x = time, y = var1)) +
  geom_point()

ggplot(df, aes(x = time, y = var1)) +
  geom_col()

ggplot(df, aes(x = time, y = var3)) +
  geom_col()




 
# plotting functions typically use "long" table format - every value has its own row
df_long <- df %>% tidyr::pivot_longer(c("var1", "var2", "var3"))

View(df)
View(df_long)

ggplot(df_long, aes(x = time, y = value, color = name)) +
  geom_line()

ggplot(df_long, aes(x = time, y = value, color = name)) +
  geom_point()

ggplot(df_long, aes(x = as.factor(time), y = value)) +
  geom_boxplot()





# plots can be "data objects"
plot <- ggplot(df_long, aes(x = as.factor(time), y = value)) +
  geom_boxplot()



# plots can be saved as files using the R graphics device

# pdfs are vector graphics
pdf("output/test_plot.pdf", width = 5, height = 3)
plot
dev.off()


# bitmaps are pixel graphics
bmp("output/test_plot.bmp", width = 500, height = 300)
plot
dev.off()







variants <- fread("input/LS411N.mutect2.vcf.gz.variant.tsv", sep = "\t", skip = "uid\tchrom")

# plot filtered variants - Gene vs. Sequence Ontology
variants %>% filter(hugo %in% c("PTEN", "TP53","RB1", "BRCA1", "BRCA2", "ATM")) %>%
  ggplot(aes(x = hugo, fill = so)) +
  geom_bar(color = "black") +
  theme_bw() +
  labs(
    x = "Gene",
    y = "Number of Variants"
  ) +
  scale_fill_discrete(name = "Consequence")


# plot histogram of variant allele frequency
ggplot(variants, aes(x = vcfinfo.af)) +
  geom_histogram(binwidth = 0.02, alpha = 0.8) +
  theme_bw() +
  labs(
    x = "Variant Allele Frequency"
  )

# plot all variants - Chromosome vs. VAF
variants %>%
  ggplot(aes(x = chrom, y = vcfinfo.af)) +
  geom_jitter(alpha = 0.33) +
  scale_y_continuous(breaks = c(0,0.25,0.33,0.5,0.66,0.75,1)) +
  theme_bw() +
  labs(
    x = "Chromosome",
    y = "Variant Allele Frequency"
  )






# -------------------------------------------------------------------------
# Work with Genomic Ranges ------------------------------------------------
# -------------------------------------------------------------------------

library(GenomicRanges)

variants_coords <- variants %>% 
  mutate(start = pos, end = pos + nchar(ref_base)-1) %>%
  select(chrom, start, end)

gr_variants <- makeGRangesFromDataFrame(variants_coords)

tso500_bed <- fread("input/TSO500_DNA.target_bed_somatic_callable_regions_hg38.bed") %>% select(1:3)
colnames(tso500_bed) <- c("chrom","start","end")

gr_tso500 <- makeGRangesFromDataFrame(tso500_bed)

fo <- findOverlaps(gr_variants, gr_tso500)

variants_tso <- variants[fo@from,]
variants_tso %>% select(hugo, cchange, achange)







# -------------------------------------------------------------------------
# 5 - USE R TO MOVE BEYOND R ----------------------------------------------
# -------------------------------------------------------------------------

# 5.1 - execute shell commands via system() -------------------------------

# Call opencravat annotation
# this will require that you have opencravat installed (on a linux machine)

annotate_variants <- function(gz_path) {
  
  # path to opencravat binary
  oc <- "/home/andre/miniconda3/envs/opencravat/bin/oc"
  
  # build a command via (paste())
  cmd <- paste(
    shQuote(oc), "run", gz_path,
    "-l hg38",
    "-a civic_gene clinvar clinvar_acmg cosmic cosmic_gene gnomad3 ucscgenomebrowser",
    "-t tsv"
  )
  
  # execute command on system shell
  system(cmd)
}



annotate_variants("input/LS411N.mutect2.vcf.gz")




# this yields the annotated data we are using in this example
View(variants)

