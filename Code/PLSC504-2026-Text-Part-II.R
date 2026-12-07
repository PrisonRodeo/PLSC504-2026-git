#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Preliminaries...                                   ####
#
# PLSC 504 -- Fall 2026
#
# December 7, 2026
#
# Text Analysis: Beyond Bags of Words (LLMs, etc.)
#
# The following bit of code takes a list of packages
# ("P") and (a) checks  for whether the package is 
# installed or not, (b) installs it if it is not, 
# and then (c) loads each of them.

P<-c("devtools","readr","statmod","lubridate","stringr",
     "reticulate","here","progress","psych","car")

for (i in 1:length(P)) {
  ifelse(!require(P[i],character.only=TRUE),install.packages(P[i]),
         print(":)"))
  library(P[i],character.only=TRUE)
}
rm(P,i)

# ^^ Run that code 5-10 times, until you get 
# all smiley faces...
#
#~~~~~~~~~~~~~~~~~~~~~~~~
# Setting more options:

options(scipen = 6) # bias against scientific notation
options(digits = 4) # show fewer decimal places

# Finally be sure to create a project or -setwd- or
# whatever somewhere in here...
#
# setwd("/Users/cuz10/Dropbox (Personal)/PLSC 504/Notes") #<-- e.g.

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Going Bagless, Example One: Sentiment              ####
#
# We'll be using the -reticulate- package to call
# python from R. First, we have to get a clean conda 
# environment set up. The following code takes a while
# to run, and YMMV depending on your operating system,
# etc.:

conda_create("hf", python_version = "3.11")
conda_install("hf", c("torch", "transformers", "sentencepiece",
                      "protobuf"), pip = TRUE)

# Next, we'll start Python, and make sure we have the
# libraries we need for this bit:

Sys.unsetenv("RETICULATE_PYTHON")
use_condaenv("hf", required = TRUE)

tr<-import("transformers")
th<-import("torch")

# This is a Mac thing, to use the GPU if you're running a
# silicon Mac:

dev<-if (th$backends$mps$is_available()) "mps" else -1L

# And this is a little helper, to pull a sentiment label
# and score out of a pipeline result:

getLS <- function(r) {
  list(lab = vapply(r, `[[`, "", "label"),
       sc  = vapply(r, `[[`, 0,  "score"))
}

# Now, we can set up the sentiment pipeline. We'll use an
# off-the-shelf english language sentiment library called
# "distilbert;" its Hugging Face page is here:
#
# https://huggingface.co/distilbert/distilbert-base-uncased-finetuned-sst-2-english

sp <- tr$pipeline("text-classification",
                  model = "distilbert/distilbert-base-uncased-finetuned-sst-2-english",
                  device = dev)

# DistilBERT sees at most 512 tokens, so longer documents 
# (like the UNHCR speeches) are split into sentences, each 
# sentence is scored, and the scores are averaged within document.
# 
# In the output:
#
#   p_pos = mean Pr(positive) across sentences (range: 0 to 1)
#   net   = mean of (2 * Pr(positive) - 1)   (range: -1 to +1)

sentScore <- function(x, pipe = sp) {
  out <- lapply(x, function(d) {
    s <- unlist(strsplit(d, "(?<=[.!?])\\s+", perl = TRUE))
    s <- trimws(s[nchar(trimws(s)) > 0])
    r <- getLS(pipe(as.list(s), truncation = TRUE, batch_size = 16L))
    pp <- ifelse(r$lab == "POSITIVE", r$sc, 1 - r$sc)
    c(n_sent = length(s), p_pos = mean(pp), net = mean(2 * pp - 1))
  })
  data.frame(doc = if (is.null(names(x))) seq_along(x) else names(x),
             do.call(rbind, out), row.names = NULL)
}

# Now we'll measure some sentiment. First, the Gettysburg 
# Address, treated as a single (multi-sentence) document...
#
# Read the data:

GBA<-read_file("https://raw.githubusercontent.com/PrisonRodeo/PLSC504-2026-git/refs/heads/main/Data/GBA.txt")

# Code sentiment, via distilbert:

GBAs <- sentScore(GBA)
GBAs

# OK, fine. Now the UNHCR speeches...
#
# Read the data:

UN<-read.csv("https://github.com/PrisonRodeo/PLSC504-2026-git/raw/main/Data/UNHCRSpeeches.csv")

# Same sentiment model (this takes a minute):

UNs<-sentScore(UN$content)
UNs<-cbind(UN, UNs) # combine the data frames
head(UNs)

#... e.g., to make a plot (in this case, of 
# sentiment over time):

UNs$FormattedDate<-as.Date(as.POSIXct(UNs$date/1000,origin="1970-01-01"))
UNs<-UNs[order(UNs$FormattedDate), ]

lowess_fit<-lowess(as.numeric(UNs$FormattedDate),UNs$net,f=0.5) # lowess

# Plot:

pdf("BERT-UN-Sentiment-26.pdf",7,5)
par(mar=c(4,4,2,2))
with(UNs, plot(FormattedDate,net,pch=16,xlab="Date",ylab="Sentiment", 
  main=""))
lines(UNs$FormattedDate,lowess_fit$y,col="orange",lwd=2.5)
dev.off()

# Now watch what happens when we do it again, but with a 
# different random number seed:

set.seed(68801)
UNs2<-sentScore(UN$content)
UNs<-UNs[order(UNs$doc),]
UNs2<-UNs2[order(UNs2$doc),]

pdf("UN-Sentiment-Compare-26.pdf",6,5)
plot(UNs$net,UNs2$net,pch=20,xlab="First Run",ylab="Second Run")
dev.off()

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Example Two: Topic Models (encoders first...)      ####
#
# We'll start with something similar to what we did
# above: A BERT-style (RoBERTa) encoder model for classifying
# political text into topics, according to the Comparative
# Policy Agendas (CAP) major-topic codes. To do that we'll
# use the CAP encoder created by the good people at the
# PolTextLab:
#
# https://huggingface.co/poltextlab/xlm-roberta-large-english-cap-v5
#
# Note that the CAP model is gated on Hugging Face: you 
# need (a) approved access on the model page (which you can request, 
# and which Miklos will give routinely) and (b) a read token from
# https://huggingface.co/settings/tokens. Put the token in ~/.Renviron
# as a line like
#
#    HF_TOKEN=hf_xxxxxxxxxxxxxxxx
#
# and restart R. (transformers reads HF_TOKEN automatically.)
#
# Per the model card: the tokenizer is from the base xlm-roberta-large 
# model, slow (sentencepiece) version. Model download is ~2 GB, so
# watch that.

tok <- tr$AutoTokenizer$from_pretrained("xlm-roberta-large",
                                        use_fast = FALSE)

cp  <- tr$pipeline("text-classification",
                   model = "poltextlab/xlm-roberta-large-english-cap-v5",
                   tokenizer = tok, device = dev,
                   token = Sys.getenv("HF_TOKEN"))

# LABELS...
#
# Topic names straight from the model, in index order 
# (0, 1, ..., 21):

capc <- c(1:10, 12:21, 23, 999)
capn <- unlist(cp$model$config$id2label)
capn <- capn[order(as.integer(names(capn)))]
stopifnot(length(capn) == length(capc))

# Model function call:

capCode <- function(x, pipe = cp) {
  r <- getLS(pipe(as.list(x), truncation = TRUE, batch_size = 8L))
  k <- match(r$lab, capn)
  stopifnot(!anyNA(k))
  data.frame(cap_code = capc[k], cap_topic = unname(capn[k]),
             prob = r$sc)
}

# Now load up the data, which (for this example) is every one 
# of the 4787 bills introduced in the PA State Legislature 
# during the 2023-2024 regular session. This was created from 
# data available on LegiScan (https://legiscan.com/):

PALeg<-read.csv("https://raw.githubusercontent.com/PrisonRodeo/PLSC504-2026-git/refs/heads/main/Data/PA-Bills-2023-24.csv")

# Run the model:

pa<-if (is.data.frame(PALeg)) PALeg$Description else PALeg
PAc <- data.frame(Description=pa,capCode(pa)) # fit
PA<-cbind(PALeg,PAc)

# Nice. Now, show a few things... How many bills per
# topic?

pdf("PA-CAP-Code-Barchart-26.pdf",7,5)
tb <- sort(table(factor(PAc$cap_topic, levels = capn)))
op <- par(mar = c(4, 12, 2, 1), las = 1)
bp <- barplot(tb, horiz = TRUE, col = "grey35", border = NA,
              xlim = c(0, max(tb) * 1.1), cex.names = 0.8,
              xlab = "Number of Bills",
              main = "PA Bills by CAP Major Topic, 2023-24")
text(tb, bp, labels = tb, pos = 4, cex = 0.7)   # counts at bar ends
par(op)
dev.off()

# How far did bills of different topics tend to get?

pdf("Bill-Status-By-Topic-26.pdf",7,5)
st <- factor(PA$StatusDescription,
             levels = c("Introduced", "Engrossed", "Passed"))
tb <- prop.table(table(PA$cap_topic, st), 1)       # row shares
tb <- tb[order(1 - tb[, "Introduced"]), ]           # most advanced on top
n <- table(PA$cap_topic)[rownames(tb)] # add N of bills
rownames(tb) <- paste0(rownames(tb), " (N=", n, ")")
cl <- c("grey80", "darkorange", "navy")  # be colorblind-friendly
op <- par(mar = c(7, 12, 2, 1), las = 1)
barplot(t(tb), horiz = TRUE, col = cl, border = NA,
        cex.names = 0.75, xlab = "Share of Bills",
        main = "PA Bill Status by CAP Major Topic, 2023-24")
legend("bottom", legend = levels(st), fill = cl, border = NA,
       horiz = TRUE, bty = "n", cex = 0.8,
       inset = c(0, -0.2), xpd = TRUE)              # below the x-axis
par(op)
dev.off()

# The probabilities are interesting too; they reflect the
# model's confidence, not its accuracy...

pdf("Topic-Prob-Densities-26.pdf",7,5)
tp <- sort(unique(PAc$cap_topic))
op <- par(mfrow = c(6, 4), mar = c(2, 2, 2, 0.5), mgp = c(1.2, 0.3, 0),
          tcl = -0.2, cex.axis = 0.7, cex.main = 0.75)
for (t in tp) {
  p <- PAc$prob[PAc$cap_topic == t]
  if (length(p) < 2) {                     # too few bills for a density
    plot.new(); title(paste0(t, " (n=", length(p), ")")); next
  }
  d <- density(p, from = 0, to = 1)
  plot(d, xlim = c(0, 1), main = paste0(t, " (n=", length(p), ")"),
       xlab = "", ylab = "", lwd = 1.5)
#  polygon(d, col = "grey85", border = NA); lines(d, lwd = 1.5)
  abline(v = median(p), lty = 2, col = "grey40")
}
par(op)
dev.off()

# Next, we'll fit the model again, and see what happens...
# (hint: nothing...)

set.seed(43210)
PAc2<-data.frame(Description=pa,capCode(pa)) # fit again

pdf("PA-Topics-Compare-26.pdf",7,5)
par(mfrow=c(1,2))
plot(PAc$cap_code,PAc2$cap_code,pch=20,xlab="First Run",ylab="Second Run",
     main="CAP Topic Codes",xlim=c(0,22))
plot(PAc$prob,PAc2$prob,pch=20,xlab="First Run",ylab="Second Run",
     main="Topic Probabilities")
dev.off()

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Decoder models (Claude, Gemini, ChatGPT, etc.)     ####
#
# OK, now we'll move to decoders; the familiar
# generative models that we use for making grocery
# lists and things.
#
# We're just going to let each of three different 
# standard-issue GPT-type models topic code the data
# for us. This is, generally, a bad idea, as we'll
# likely see. But it's worth doing, if only for
# pedagogical purposes.
#
# To do this, we'll use Penn State's AI Studio
# (https://aistudio.psu.edu/) to prompt three LLMs
# (Gemini, Claude, and ChatGPT). We'll create the small 
# data frame for the models here:

PALLM<-data.frame(ID=PALeg$BillID,
                  Description=PALeg$Description)

write.csv(PALLM,"PA-Data-For-LLM.csv",row.names=FALSE)

# Here's the prompt we'll use:

# I have attached a .CSV file containing short bill descriptions
# of 4787 bills introduced into the Pennsylvania legislature during
# 2023-2024. The .CSV has two columns. The first column,
# "ID," is a bill identifier. The second column, "Description,"
# is the description of the bill’s content. Without examining
# any other characteristics of the bill, place each bill in one of
# the following topical categories: "Law and Crime," "Health,"
# "Environment," "Domestic Commerce," "Government Operations," 
# "Education," "Public Lands," "Housing," "Transportation," 
# "Agriculture," "Technology," "Social Welfare," "Energy,"
# "Macroeconomics," "Defense," "Civil Rights," "Labor," "Immigration,"
# "Foreign Trade," or "International Affairs." For each
# bill/row, create two additional variables: "cap_topic," which is
# the topical category into which you placed the bill based on its
# description, and "prob," the probability that you assign to that
# bill being in that category (i.e., your confidence in your 
# classification of that bill). Return the data with 4787 rows 
# and four columns as a .CSV file.
#
# For this class (12/7/2026), we'll use GPT-6 Sol, Claude Sonnet 5,
# and Google Gemini 3.6 Pro.
#
# [[At this point, I went and did what I just described, and 
# came back with three data frames, named "ChatGPT.csv," "Claude.csv,"
# and "Gemini.csv" respectively.]]
#
# Approximate task times:
#
# ChatGPT Sol-6:   2:30
# Claude Sonnet 5: 3:45
# Gemini 3.6 Pro:  1:00 (!)
#
# Now, comparisons! Read the data in:

GPT<-read.csv("https://raw.githubusercontent.com/PrisonRodeo/PLSC504-2026-git/refs/heads/main/Data/ChatGPT.csv")
Clod<-read.csv("https://raw.githubusercontent.com/PrisonRodeo/PLSC504-2026-git/refs/heads/main/Data/Claude.csv")
Gem<-read.csv("https://raw.githubusercontent.com/PrisonRodeo/PLSC504-2026-git/refs/heads/main/Data/Gemini.csv")

# Fix the variable names because I messed that up
# in the prompt, and put it all together:

LLMData<-data.frame(ID=GPT$ID,
                    Description=GPT$Description,
                    GPTTopic=GPT$cap_topic,
                    GPTProb=GPT$prob,
                    ClodTopic=Clod$cap_topic,
                    ClodProb=Clod$prob,
                    GemTopic=Gem$cap_topic,
                    GemProb=Gem$prob)

# So...How do they compare?
#
# Preliminaries:

lv <- c("GPTTopic", "ClodTopic", "GemTopic")   # columns in LLMData
ln <- c("ChatGPT", "Claude", "Gemini")         # names on the plots

tl <- c("Macroeconomics", "Civil Rights", "Health", "Agriculture",
        "Labor", "Education", "Environment", "Energy", "Immigration",
        "Transportation", "Law and Crime", "Social Welfare", "Housing",
        "Domestic Commerce", "Defense", "Technology", "Foreign Trade",
        "International Affairs", "Government Operations", "Public Lands")

X <- as.matrix(LLMData[, lv])
stopifnot(all(X %in% tl))   # every label must be one of the 20 topics

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# 1. Summary numbers: pairwise agreement & Cohen's kappa,
#    plus Fleiss' kappa across all three

ck <- function(a, b) {
  tb <- table(factor(a, tl), factor(b, tl))
  n  <- sum(tb)
  po <- sum(diag(tb)) / n
  pe <- sum(rowSums(tb) * colSums(tb)) / n^2
  c(agree = po, kappa = (po - pe) / (1 - pe))
}
pr <- combn(3, 2)
AG <- t(apply(pr, 2, function(p) ck(X[, p[1]], X[, p[2]])))
rownames(AG) <- apply(pr, 2, function(p) paste(ln[p], collapse = " vs. "))

M  <- sapply(tl, function(k) rowSums(X == k))   # bills x topics counts
Pi <- (rowSums(M^2) - 3) / 6                    # per-bill agreement
pj <- colSums(M) / (3 * nrow(X))
fk <- (mean(Pi) - sum(pj^2)) / (1 - sum(pj^2))

round(AG, 3)
round(fk, 3)    # Fleiss' kappa, all three LLMs

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# 2. Pairwise "confusion" heatmaps: for the bills LLM A put in topic
#    (row), the share LLM B put in each topic (column). A solid
#    diagonal = agreement; off-diagonal cells show where they differ.

cl <- hcl.colors(9, "Blues 3", rev = TRUE)

pdf("LLM-Heatmaps-26.pdf",14,5)
op <- par(mfrow = c(1, 3), mar = c(9, 9, 3, 1), las = 2,
          cex.axis = 0.6, mgp = c(7.5, 0.4, 0), tcl = -0.2)
for (j in seq_len(ncol(pr))) {
  a  <- pr[1, j]; b <- pr[2, j]
  tb <- prop.table(table(factor(X[, a], tl), factor(X[, b], tl)), 1)
  tb[is.nan(tb)] <- 0
  image(1:20, 1:20, t(tb)[, 20:1], col = cl, zlim = c(0, 1),
        axes = FALSE, xlab = ln[b], ylab = ln[a],
        main = paste(ln[a], "vs.", ln[b]))
  axis(1, 1:20, tl); axis(2, 1:20, rev(tl)); box()
  abline(a = 21, b = -1, col = "grey60", lty = 3)   # the diagonal
}
par(op)
dev.off()

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# 3. Agreement by topic: among bills where at least two LLMs agree
#    (grouped by that majority topic), the share where all three agree
#    vs. only two of three. Bills where all three differ have no
#    majority topic; their share is reported in the title.

pdf("LLM-Agreement-Plot-26.pdf",8,5)
nu <- apply(X, 1, function(r) length(unique(r)))   # 1, 2, or 3 labels
mj <- apply(X, 1, function(r) {
  t <- table(r); if (max(t) >= 2) names(t)[which.max(t)] else NA })
lvl <- c("All 3 agree", "2 of 3 agree")
ag  <- factor(lvl[nu], levels = lvl)               # NA if all differ
tb <- prop.table(table(mj, ag), 1)
tb <- tb[order(tb[, "All 3 agree"]), ]
n  <- table(mj)[rownames(tb)]
rownames(tb) <- paste0(rownames(tb), " (", n, ")")
cl2 <- c("#08519C", "#9ECAE1")
op <- par(mar = c(7, 13, 4, 1), las = 1)
barplot(t(tb), horiz = TRUE, col = cl2, border = NA, cex.names = 0.75,
        main = paste0("Agreement Among Three LLMs, by Majority Topic\n",
                      "All 3 agree: ", round(100 * mean(nu == 1)),
                      "%;  2 of 3: ", round(100 * mean(nu == 2)),
                      "%;  All differ: ", round(100 * mean(nu == 3)),
                      "%;  Fleiss' kappa = ", round(fk, 2)),
        cex.main = 0.9)
title(xlab = "Share of bills", line = 2.2)
legend("bottom", legend = lvl, fill = cl2, border = NA, horiz = TRUE,
       bty = "n", cex = 0.8, inset = c(0, -0.33), xpd = TRUE)
par(op)
dev.off()


#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# 4. Compare probabilities via scatterplot matrix:

pdf("LLM-Scatterplot-Matrix-26.pdf",7,5)
scatterplotMatrix(~GPTProb+ClodProb+GemProb,data=LLMData,
                  var.labels=ln,pch=20,col="black",
                  cex.labels=1.5)
dev.off()

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Now let's see how each one compares to the BERT model...

PA$ID<-PA$BillID
All<-merge(PA,LLMData,by=c("ID"))
All$BERTTopic<-All$cap_topic

# Harmonize topic labels....
#
# The CAP model's label for code 15 is "Banking, Finance, and Domestic
## Commerce"; the LLMs used "Domestic Commerce". The CAP model also has
## two categories the LLMs didn't have ("Culture", "No Policy Content").
## Those are kept, so any bill BERT put there counts as a disagreement
## with every LLM.

bv<-"BERTTopic"                              # comparison column

bt<-All[[bv]]
bt[grepl("Domestic Commerce", bt)]<-"Domestic Commerce"
ex<-setdiff(sort(unique(bt)), tl)       # BERT-only categories
bl<-c(tl, ex)                           # all levels, LLM topics first
table(bt[bt %in% ex])                     # how many bills in each

X <- as.matrix(All[, lv])
stopifnot(all(X %in% tl))

# LLM agreement with BERT: percent agreement & Cohen's kappa...

ck <- function(a, b) {
  ok <- !is.na(a) & !is.na(b)
  tb <- table(factor(a[ok], bl), factor(b[ok], bl))
  n  <- sum(tb)
  po <- sum(diag(tb)) / n
  pe <- sum(rowSums(tb) * colSums(tb)) / n^2
  c(n = n, agree = po, kappa = (po - pe) / (1 - pe))
}
mj <- apply(X, 1, function(r) {
  t <- table(r); if (max(t) >= 2) names(t)[which.max(t)] else NA })

BA <- rbind(t(sapply(lv, function(v) ck(All[[v]], bt))),
            ck(mj, bt))
rownames(BA) <- c(ln, "LLM majority")
round(BA, 3)


# Heatmap:

pdf("LLM-BERT-Heatmaps-26.pdf",14,5)
cl <- hcl.colors(9, "Blues 3", rev = TRUE)
nr <- length(bl)

op <- par(mfrow = c(1, 3), mar = c(9, 9, 3, 1), las = 2,
          cex.axis = 0.6, mgp = c(7.5, 0.4, 0), tcl = -0.2)
for (j in seq_along(lv)) {
  tb <- prop.table(table(factor(bt, bl), factor(X[, j], tl)), 1)
  tb[is.nan(tb)] <- 0
  image(1:20, 1:nr, t(tb)[, nr:1], col = cl, zlim = c(0, 1),
        axes = FALSE, xlab = ln[j], ylab = "BERT",
        main = paste("BERT vs.", ln[j]))
  axis(1, 1:20, tl); axis(2, 1:nr, rev(bl)); box()
  abline(a = nr + 1, b = -1, col = "grey60", lty = 3)   # the diagonal
}
par(op)
dev.off()

# Agreement with BERT by topic: for the bills BERT put in each
#    topic, the share each LLM also put there. 


pdf("LLM-BERT-Agreement-Plot-26.pdf",8,5)
TA <- sapply(lv, function(v) tapply(All[[v]] == bt, factor(bt, bl), mean))
colnames(TA) <- ln
## Drop empty topics, and BERT-only ones (the LLMs could never match):
TA <- TA[!is.na(TA[, 1]) & rownames(TA) %in% tl, , drop = FALSE]
TA <- TA[order(rowMeans(TA)), , drop = FALSE]
n  <- table(factor(bt, bl))[rownames(TA)]
pc <- c("#1B9E77", "#D95F02", "#7570B3")
ps <- c(16, 17, 15)
ny <- nrow(TA)
op <- par(mar = c(7, 13, 4, 1), las = 1)
plot(NA, xlim = c(0, 1), ylim = c(0.5, ny + 0.5), yaxt = "n",
     xlab = "", ylab = "", main = paste0(
       "Share of Bills Where Each LLM Matches RoBERTA, by RoBERTa topic\n",
       paste0(ln, ": ", round(100 * BA[ln, "agree"]), "%",
              collapse = ";  ")),
     cex.main = 0.9)
abline(h = 1:ny, col = "grey90")
axis(2, 1:ny, paste0(rownames(TA), " (", n, ")"), cex.axis = 0.75,
     tick = FALSE)
for (j in seq_along(ln)) points(TA[, j], 1:ny, pch = ps[j], col = pc[j])
title(xlab = "Share matching RoBERTa", line = 2.2)
legend("bottom", legend = ln, pch = ps, col = pc, horiz = TRUE,
       bty = "n", cex = 0.8, inset = c(0, -0.32), xpd = TRUE)
par(op)
dev.off()

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Last thing: How LLMs vary across runs / classifications...
#
# Based on what we just did, I went back to ChatGPT in
# AIStudio and had it repeat the same classification again
# in a new chat session. (I only did ChatGPT in the interest
# of time.) We can compare the second time through to the
# first...

GPT2<-read.csv("https://raw.githubusercontent.com/PrisonRodeo/PLSC504-2026-git/refs/heads/main/Data/ChatGPT2.csv")

# Fix variable names, etc.

GPT2$GPT2Topic<-GPT2$cap_topic
GPT2$GPT2Prob<-GPT2$prob
GPT2$cap_topic<-NULL
GPT2$prob<-NULL
GPT2$Description<-NULL

# Merge:

All<-merge(All,GPT2,by=c("ID"))

# Now compare...
#
# Cohen's kappa:

ck(All$GPTTopic,All$GPT2Topic)

# Plots:

pdf("ChatGPT-Topics-Compare-26.pdf",10,5)
par(mfrow=c(1,2))
# Left plot:
a  <- All$GPTTopic
b  <- All$GPT2Topic
lv <- if (all(c(a, b) %in% tl)) tl else sort(union(a, b))
k  <- length(lv)
tb <- table(factor(a, lv), factor(b, lv))
po <- sum(diag(tb)) / sum(tb)                                 # agreement
pe <- sum(rowSums(tb) * colSums(tb)) / sum(tb)^2
kp <- (po - pe) / (1 - pe)                                    # Cohen's kappa
sh <- prop.table(tb, 1)          # row shares: of GPT's topic-X bills,
sh[is.nan(sh)] <- 0              # share GPT2 put in each topic
op <- par(mar = c(10, 10, 4, 1), las = 2, cex.axis = 0.7,
          mgp = c(8.5, 0.4, 0), tcl = -0.2)
image(1:k, 1:k, t(sh)[, k:1], col = hcl.colors(9, "Blues 3", rev = TRUE),
      zlim = c(0, 1), axes = FALSE, xlab = "Second Run", ylab = "First Run",
      main = sprintf("ChatGPT: Two Classifications\nAgreement = %.1f%%;  Cohen's kappa = %.2f",
                     100 * po, kp), cex.main = 0.9)
axis(1, 1:k, lv); axis(2, 1:k, rev(lv)); box()
abline(a = k + 1, b = -1, col = "grey60", lty = 3)            # diagonal
par(op)
# Right plot:
plot(All$GPT2Prob,All$GPTProb,pch=20,xlab="Second Run",ylab="First Run",
     main="ChatGPT: Topic Probabilities",xlim=c(0,1),ylim=c(0,1))
r<-cor(All$GPT2Prob,All$GPTProb)
text(0.8,0.2,labels=paste("r = ",round(r,2)))
dev.off()


# final /fin