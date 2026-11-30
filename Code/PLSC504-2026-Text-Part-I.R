#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Preliminaries...                                   ####
#
# PLSC 504 -- Fall 2026
#
# November 30, 2026
#
# Text / Unstructured Data, Part I
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Preliminaries                                     ####
#
# The following bit of code takes a list of packages
# ("P") and (a) checks  for whether the package is 
# installed or not, (b) installs it if it is not, 
# and then (c) loads each of them.

P<-c("devtools","readr","haven","plyr","dplyr",
     "statmod","lubridate","stringr","MASS","httr",
     "pdftools","RSelenium","rvest","tesseract",
     "readtext","wordcloud","NLP","tm",
     "wordcloud2","stopwords","SnowballC","car",
     "tokenizers","lsa","arm","stm","SentimentAnalysis",
     "quanteda","topicmodels","quanteda.textmodels",
     "quanteda.textplots","reticulate","here")

for (i in 1:length(P)) {
  ifelse(!require(P[i],character.only=TRUE),install.packages(P[i]),
         print(":)"))
  library(P[i],character.only=TRUE)
}
rm(P,i)

# ^^ Run that code 15-20 times, until you get 
# all smiley faces...
#
#~~~~~~~~~~~~~~~~~~~~~~~
# Setting more options:

options(scipen = 9) # bias against scientific notation
options(digits = 4) # show fewer decimal places

# Finally be sure to create a project or -setwd- or
# whatever somewhere in here.
#
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Text Data                                          ####
# 
# Reading plain-text from a local file:

GBA<-read_file("~/Dropbox/PLSC 504/Data/GBA.txt") # <- change as
GBA<-stripWhitespace(GBA)                         #    necessary
GBA

# Same thing, but a PDF:

GBA.2<-pdf_text("~/Dropbox/PLSC 504/Data/GBA.pdf")
GBA.2

# Note to scolds: This code *will not* work without 
# changing the filepath. That's the point.
#
# Plain-text Gettysburg Address from the Github repo:

GBA.3<-read_file("https://raw.githubusercontent.com/PrisonRodeo/PLSC504-2026-git/main/Data/GBA.txt")
GBA.3

# And the same from the web-version of the PDF:

GBA.4<-pdf_text("https://github.com/PrisonRodeo/PLSC504-2026-git/raw/main/Data/GBA.pdf")
GBA.4

# Getting data from a standard / HTML webpage is
# often a bit more complex; see (e.g.) the reference
# pages for the -xml2- package, at 
# https://xml2.r-lib.org/reference/read_xml.html.
#
# Next: getting text from an image file... printed text:

eng<-tesseract("eng")
GBA.5<-tesseract::ocr("https://github.com/PrisonRodeo/PLSC504-2026-git/raw/main/Data/GBA.png",
                      engine = eng)
cat(GBA.5)

# Now reading from a hand-written image file:

GBA.6<-tesseract::ocr("https://github.com/PrisonRodeo/PLSC504-2026-git/raw/main/Data/GBA-CZ.png",
                       engine = eng)
cat(GBA.6)

# That is hilariously wrong.
#
# Next: Doing more than one document at a time. We'll 
# illustrate this with the text of the speeches from
# the famous Lincoln-Douglas debates, which appear in
# PDF form on the workshop Github repository.
#
# Get filenames:

req<-GET("https://api.github.com/repos/PrisonRodeo/PLSC504-2026-git/contents/Data/LD-Debates")
files<-httr::content(req)
fnames<-sapply(files,function(x) x$name)
fnames

# Loop over file name list to get files; name each file
# "LD#" where "#" is the number of the file (so they'll 
# end up read in alphabetically):

for(i in 1:length(fnames)){
  fn<-paste0("https://github.com/PrisonRodeo/PLSC504-2026-git/raw/main/Data/LD-Debates/",
             fnames[i])
  f<-pdf_text(fn)
  out<-paste0("LD",i)
  assign(out,f)
  rm(f)
}

# We now have seven text objects, labeled "LD1" to "LD7," 
# each with the text of one of the Lincoln-Douglas 
# debates.

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Working With Text                                  ####
#
# Various tools for processing text.... this illustrates
# how we can work with and manage text using basic 
# commands in R.
#
# Make a character object:

GBAC<-"It is rather for us to be here dedicated to the 
       great task remaining before us -- that from these 
       honored dead we take increased devotion to that 
       cause for which they gave the last full measure of 
       devotion -- that we here highly resolve that these 
       dead shall not have died in vain -- that this nation, 
       under God, shall have a new birth of freedom -- 
       and that government of the people, by the people, 
       for the people, shall not perish from the earth."

GBAC

# Some basic operations... Make everything lower-case:

tolower(GBAC)

#... and upper-case:

toupper(GBAC)

# and "title case":

str_to_title(GBAC)

# Replace characters (ex: "a" with "A"):

chartr("a","A",GBAC)

# Punctuation removal:

removePunctuation(GBAC)

# Remove the words "us" and "that":

removeWords(GBAC, c("us","that"))

# Strip whitespace:

stripWhitespace(GBAC)

# Next, we'll take the entire Gettysburg address
# and "tokenize" it, breaking it into sentences:

GBA<-stripWhitespace(GBA)

GBA.sent<-tokenize_sentences(GBA)
GBA.sent

# How many sentences?

length(GBA.sent[[1]])

# Tokenize words:

GBA.words <- tokenize_words(GBA)
GBA.words
length(GBA.words[[1]]) # total word count

# Turn sentences into a nested list of words:

GBA.sw <- tokenize_words(GBA.sent[[1]])
GBA.sw

# Count words per sentence:

sapply(GBA.sw, length)

# Stop-word removal:

removeWords(GBA,stopwords("en"))

# Stemming:

stemDocument(GBA)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# TF-IDF things...                                   ####
#
# OK, cool. Now we talk about TF-IDF in the slides. Here
# are the toy example documents:

A<-"red blue red"
B<-"green blue orange"
C<-"yellow blue yellow"

# Term-Document matrix:

TDM<-TermDocumentMatrix(c(A,B,C))
TDM2<-as.matrix(TDM)
TDM2

# TF-IDF

TFIDF<-as.matrix(weightTfIdf(TDM))
TFIDF

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Now, let's work with something bigger, albeit
# from a similar era: "The Adventures of Huckleberry 
# Finn":

AHF<-pdf_text("https://contentserver.adobe.com/store/books/HuckFinn.pdf")

# Clean up that document...
#
# First: remove everything that isn't an
# alphanumeric symbol:

removeSpecialChars <- function(x) gsub("[^a-zA-Z0-9 ]","",x)
AHF<-removeSpecialChars(AHF)

# Now text processing:

AHF.C<-VCorpus(VectorSource(AHF)) # create a "corpus"
AHF.C<-tm_map(AHF.C,content_transformer(tolower))
AHF.C<-tm_map(AHF.C,content_transformer(removeNumbers))
AHF.C<-tm_map(AHF.C,content_transformer(removePunctuation))
AHF.C<-tm_map(AHF.C,removeWords,stopwords('en'))
AHF.C<-tm_map(AHF.C,stripWhitespace)
AHF.C<-tm_map(AHF.C,removeWords,"H U C K L E B E R R Y F I N N") # strip page headings

# TDM --> 100 most common words:

AHF.TDM<-TermDocumentMatrix(AHF.C)
findFreqTerms(AHF.TDM,100,Inf)

# Barplot of the most frequently-used 50 words:

AHF.freqs<-rowSums(as.matrix(AHF.TDM))
HiFreq<-sort(tail(sort(AHF.freqs),40))

pdf("WordFreqs-26.pdf",7,6)
par(mar=c(4,4,2,2))
barplot(HiFreq,las=2,cex.names=0.6,
        xlab="Words",ylab="Frequency")
abline(h=c(100,200,300,400,500),lty=2)
dev.off()

# So now... Let's make a word cloud! That's always kinda 
# fun (in a completely nerdy way)...

pdf("AHF-Wordcloud-26.pdf",7,6) 
set.seed(7222009) 
wordcloud(AHF,min.freq=40,random.order=FALSE,
          colors=brewer.pal(8, "Dark2"))
dev.off() 

# TF-IDF (for word importance...)

AHF.TFIDF<-weightTfIdf(AHF.TDM)
str(AHF.TFIDF)
M<-as.matrix(AHF.TFIDF)
M2<-data.frame(M)

# Now we can make a simple line plot of the importance
# of different words over each page of the book:

pdf("AHF-TFIDF-Plot-26.pdf",8,6)
par(mar=c(4,4,2,2))
plot(M[rownames(M)=="river"],t="l",lwd=2,
     ylim=c(0,0.12),xlab="Page",ylab="Word Importance (TF-IDF)")
lines(M[rownames(M)=="jim"],t="l",lwd=2,lty=2,col="orange")
lines(M[rownames(M)=="duke"],t="l",lwd=2,lty=3,col="navy")
lines(M[rownames(M)=="grangerford"],t="l",lwd=2,lty=4,col="green")
lines(M[rownames(M)=="pap"],t="l",lwd=2,lty=5,col="red")
legend("topright",bty="n",lwd=2,lty=c(1,2,3,4,5),
       col=c("black","orange","navy","green","red"),
       legend=c("\"River\"","\"Jim\"","\"Duke\"",
                "\"Grangerford\"","\"Pap\""))
dev.off()

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Analyzing Text...                                  ####
#
# Sentiment Analysis...                             ####
#
# Example: Speeches by every UN High Commissioner
# for Refugees, 1970-2016...
#
# Get the data from the Github repo:

UN <- read.csv("https://github.com/PrisonRodeo/PLSC504-2026-git/raw/main/Data/UNHCRSpeeches.csv")

# Now do a bunch of text cleaning and preprocessing
# to get it in shape for analysis:

UN$content <- removeNumbers(UN$content) # no numbers
UN$content <- gsub("\\\\n", " ", UN$content) # remove line breaks
UN$content <- removeWords(UN$content,stopwords("en")) # remove stopwords
UN$Year <- as.numeric(str_sub(UN$by, -4)) # Year of the speech
UN$foo <- str_extract(UN$by, '\\b[^,]+$')
UN$Date <- as.Date(UN$foo, format="%d %B %Y") # date of speech
UN$foo <- NULL
# Speech authors:
UN$Author <- "Goedhart"  # Fix names
UN$Author <- ifelse(UN$author=="lindt",paste("Lindt"),UN$Author)
UN$Author <- ifelse(UN$author=="schnyder",paste("Schnyder"),UN$Author)
UN$Author <- ifelse(UN$author=="khan",paste("Khan"),UN$Author)
UN$Author <- ifelse(UN$author=="hartling",paste("Hartling"),UN$Author)
UN$Author <- ifelse(UN$author=="hocké",paste("Hocké"),UN$Author)
UN$Author <- ifelse(UN$author=="stoltenberg",paste("Stoltenberg"),UN$Author)
UN$Author <- ifelse(UN$author=="ogata",paste("Ogata"),UN$Author)
UN$Author <- ifelse(UN$author=="lubbers",paste("Lubbers"),UN$Author)
UN$Author <- ifelse(UN$author=="guterres",paste("Guterres"),UN$Author)

# Create a corpus:

UN2 <- with(UN, data.frame(doc_id = id,
                           text = content))
ds <- DataframeSource(UN2) 
UNC <- Corpus(ds)
NLP::meta(UNC)

UNCount<-countWords(UNC,removeStopwords=FALSE)
summary(UNCount$WordCount)

pdf("UNHCR-Hist-26.pdf",6,5)
par(mar=c(4,4,2,2))
hist(UNCount$WordCount,main=" ",xlab="Word Count",
     col="grey32")
dev.off()

# Do a simple sentiment analysis on those speeches:

UNSent <- analyzeSentiment(UNC)
summary(UNSent)

# Plot: sentiment vs. word count: Are longer speeches
# happier or sadder?
#
# Plots, etc.:

rSC<-with(UNSent, cor(log(WordCount),SentimentGI))

pdf("UNHCRSentVsCount-26.pdf",6,5)
par(mar=c(4,4,2,2))
scatterplot(SentimentGI~WordCount,data=UNSent,log="x",
            pch=20,grid=FALSE,xlab="ln(Word Count)",
            ylab="Sentiment",spread=FALSE)
abline(h=0,lty=2,lwd=1.5)
text(100,0.25,paste0("r = ",round(rSC,2)))
dev.off()

# How does speech sentiment vary over time?

pdf("UNHCRSentOverTime-26.pdf",6,5)
par(mar=c(4,4,2,2))
plot(UN$Date,UNSent$SentimentGI,t="l",lwd=1.5,
     xlab="Date",ylab="Speech Sentiment")
lines(lowess(UN$Date,UNSent$SentimentGI),lwd=2,col="red")
abline(h=0,lty=2)
dev.off()

# Same plot, but aggregated by year...

AnnMeans<-aggregate(UNSent$SentimentGI,list(UN$Year),mean)

pdf("UNHCRAnnMeans-26.pdf",6,5)
par(mar=c(4,4,2,2))
plot(AnnMeans$Group.1,AnnMeans$x,t="l",lwd=1.5,
     xlab="Year",ylab="Average Sentiment",ylim=c(0.04,0.17))
lines(lowess(AnnMeans$Group.1,AnnMeans$x),lwd=2,col="red")
dev.off()

# Sentiment by speech author / speaker; do different
# UNHCRs have different levels of sentiment?:

UN$Author<-ordered(UN$Author,levels=c("Goedhart","Lindt",
                                      "Schnyder","Khan","Hartling",
                                      "Hocké","Stoltenberg","Ogata",
                                      "Lubbers","Guterres"))

pdf("UNHCR-by-Author-26.pdf",6,5)
par(mar=c(6,4,2,2))
boxplot(UNSent$SentimentGI~UN$Author,las=2,
        xlab="",ylab="Sentiment")
abline(h=0,lty=2)
dev.off()

# Next: Does the choice of sentiment dictionary 
# "matter"?
#
# Compare "General Inquirer" to "QDAP":

GI<-loadDictionaryGI()
QD<-loadDictionaryQDAP()

compareDictionaries(GI,QD)

# Plot the differences:

r.GI.QDAP <- with(UNSent, cor(SentimentGI,SentimentQDAP))

pdf("UNHCR-Dict-Scatter-26.pdf",6,5)
par(mar=c(4,4,2,2))
scatterplot(SentimentGI~SentimentQDAP,data=UNSent,
            xlab="QDAP",ylab="General Inquirer",pch=20,
            grid=FALSE)
text(0,0.20,paste0("r = ",round(r.GI.QDAP,2)))
dev.off()

# "Custom" dictionary -- here, useful for topic
# identification:

# Custom dictionary by-hand:

YugoWords <- c("yugoslavia","serbia","bosnia","herzegovina",
               "kosovo","montenegro","macedonia","croatia",
               "vojvodina","balkans")

FmrYugo <- SentimentDictionaryWordlist(YugoWords)

UNHCRYugo <- analyzeSentiment(UNC,
                              rules=list("YugoTopic"=list(
                                ruleRatio,FmrYugo)))

summary(UNHCRYugo$YugoTopic)

# Plot the extent of Fmr. Yugoslavia content over
# time:

pdf("UNHCRYugoOverTime-26.pdf",6,5)
par(mar=c(4,4,2,2))
plot(UN$Date,UNHCRYugo$YugoTopic,t="l",lwd=1.5,
     xlab="Date",ylab="Fmr. Yugoslavia Content")
dev.off()

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Inductive Methods: Topic Models                    ####
#
# Once again, get the UNHCR data (we could use the
# same file we did above, but this way I can demon-
# strate a different text processor):

UN <- read.csv("https://github.com/PrisonRodeo/PLSC504-2026-git/raw/main/Data/UNHCRSpeeches.csv")

# Clean things up a bit:

UN$Year <- as.numeric(str_sub(UN$by, -4)) # Year of the speech
UN$foo <- str_extract(UN$by, '\\b[^,]+$')
UN$Date <- as.Date(UN$foo, format="%d %B %Y") # date of speech
UN$content <- gsub("\\\\n", " ", UN$content) # remove line breaks
UN$foo <- NULL
UN$Author <- "Goedhart"  # Fix names
UN$Author <- ifelse(UN$author=="lindt",paste("Lindt"),UN$Author)
UN$Author <- ifelse(UN$author=="schnyder",paste("Schnyder"),UN$Author)
UN$Author <- ifelse(UN$author=="khan",paste("Khan"),UN$Author)
UN$Author <- ifelse(UN$author=="hartling",paste("Hartling"),UN$Author)
UN$Author <- ifelse(UN$author=="hocké",paste("Hocké"),UN$Author)
UN$Author <- ifelse(UN$author=="stoltenberg",paste("Stoltenberg"),UN$Author)
UN$Author <- ifelse(UN$author=="ogata",paste("Ogata"),UN$Author)
UN$Author <- ifelse(UN$author=="lubbers",paste("Lubbers"),UN$Author)
UN$Author <- ifelse(UN$author=="guterres",paste("Guterres"),UN$Author)

# Process text (this time using textProcessor from stm):
#
# Note that default to converting cases, removing stopwords / 
# punctuation / words < 3 characters / extra white space, 
# and stemming the words.

UNHCR <- textProcessor(UN$content, metadata=UN) 

# Create stm corpus. Note that this defaults to dropping
# words that only appear in one document:

UNCorp <- prepDocuments(UNHCR$documents,UNHCR$vocab,UNHCR$meta)

# Next: Basic LDA (latent dirichlet allocation) 
# using the -topicmodels- package...
#
# Convert the corpus format:

UNLDACorp <- convertCorpus(UNCorp$documents,UNCorp$vocab,
                           type="slam")

# Basic LDA, with six topics:

UN.LDAV.6 <- LDA(UNLDACorp,6,method="VEM",
                 seed=7222009)

# Check out the terms / topics:

terms(UN.LDAV.6,10)

# Which of the six topics is the highest-probability
# one for each of the 703 documents?

pdf("UNTopicBarplot-26.pdf",8,4)
par(mar=c(4,4,2,2))
barplot(table(topics(UN.LDAV.6,10)[1,]),
        xlab="Topic Number",ylab="Frequency")
dev.off()

# Generate posterior probabilities of the topics 
# for each document and the terms for each topic:

V.6.Post <- posterior(UN.LDAV.6)
# cor(V.6.Post$topics)

# Plot those:

pdf("LDA-Posteriors-26.pdf",9,7)
scatterplotMatrix(V.6.Post$topics,pch=".",smooth=FALSE,
                  col="black",regLine=FALSE,
                  var.labels=paste0("Topic ",
                                    colnames(V.6.Post$topics)))
dev.off()

# How do topics vary across authors / speech-givers?

pdf("LDA-By-Author-26.pdf",8,6)
par(mar=c(6,4,2,2))
par(mfrow=c(2,3))
boxplot(V.6.Post$topic[,1]~UN$Author,xlab="",ylab="Proportion",
        las=2,main="Topic One")
boxplot(V.6.Post$topic[,2]~UN$Author,xlab="",ylab="Proportion",
        las=2,main="Topic Two")
boxplot(V.6.Post$topic[,3]~UN$Author,xlab="",ylab="Proportion",
        las=2,main="Topic Three")
boxplot(V.6.Post$topic[,4]~UN$Author,xlab="",ylab="Proportion",
        las=2,main="Topic Four")
boxplot(V.6.Post$topic[,5]~UN$Author,xlab="",ylab="Proportion",
        las=2,main="Topic Five")
boxplot(V.6.Post$topic[,6]~UN$Author,xlab="",ylab="Proportion",
        las=2,main="Topic Six")
dev.off()


#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Inductive Methods: Text Scaling                 ####
#
# We'll stick with the UNHCR speech data for some 
# minimal examples of text scaling. 
#
# Reread + clean the data again:

UN <- read.csv("https://github.com/PrisonRodeo/PLSC504-2026-git/raw/main/Data/UNHCRSpeeches.csv")

UN$Year <- as.numeric(str_sub(UN$by, -4)) # Year of the speech
UN$foo <- str_extract(UN$by, '\\b[^,]+$')
UN$Date <- as.Date(UN$foo, format="%d %B %Y") # date of speech
UN$content <- gsub("\\\\n", " ", UN$content) # remove line breaks
UN$foo <- NULL
UN$Author <- "Goedhart"  # Fix names
UN$Author <- ifelse(UN$author=="lindt",paste("Lindt"),UN$Author)
UN$Author <- ifelse(UN$author=="schnyder",paste("Schnyder"),UN$Author)
UN$Author <- ifelse(UN$author=="khan",paste("Khan"),UN$Author)
UN$Author <- ifelse(UN$author=="hartling",paste("Hartling"),UN$Author)
UN$Author <- ifelse(UN$author=="hocké",paste("Hocké"),UN$Author)
UN$Author <- ifelse(UN$author=="stoltenberg",paste("Stoltenberg"),UN$Author)
UN$Author <- ifelse(UN$author=="ogata",paste("Ogata"),UN$Author)
UN$Author <- ifelse(UN$author=="lubbers",paste("Lubbers"),UN$Author)
UN$Author <- ifelse(UN$author=="guterres",paste("Guterres"),UN$Author)

# Create a quanteda corpus:

UNs<-data.frame(doc_id=1:nrow(UN),
                text=UN$content,
                Author=UN$Author,
                Year=UN$Year)

UNC<-corpus(UNs)       # corpus
UN.token <- tokens(UNC) # "tokenize"
UN.DFM <- dfm(UN.token)

# Wordscores require "training" (human-coded) data, which we don't have 
# for the UNHCR speeches; and Wordfish doesn't seem to like these data 
# very much. In the interest of having *something* here, I'll fit a 
# couple alterative models instead.
#
# Estimate a latent semantic analysis model:

UN.LSM<-textmodel_lsa(UN.DFM,nd=0)
plot(UN.LSM)

# Estimate correspondence analysis scaling:

UN.CA<-textmodel_ca(UN.DFM)

# etc.
#
# /fin
