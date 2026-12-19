#install.packages("tm")
#install.packages("topicmodels") and ("wordcloud")
#method for unsupervised classification of such documents, similar to clustering on numeric data
#type of statistical model that is use to discover more or less abstract topics in a given selection of documents



#1 Tasks for Install and load the three packages that will be needed: “tm”, “topicmodels”, “wordcloud”
install.packages("tm")
install.packages("topicmodels")
install.packages("wordcloud")
install.packages("SnowballC")
install.packages("nTerm")
install.packages("min.freq")
library(tm)
library(topicmodels)
library(wordcloud)


#2 Import the data into R. Take the following steps:
#textdata is data frame variable
textdata<- read.csv("News.csv")


#Corpus 
corp<- Corpus(DataframeSource(textdata))
#tmmapfunction to perform text preprocessing and cleaning
#3. Perform the following preprocessing of the text
#supply corpus variable and function
processedCorp<-tm_map(corp, stripWhitespace)
processedCorp<-tm_map(processedCorp, removePunctuation)
processedCorp<-tm_map(processedCorp, removeNumbers)
processedCorp<-tm_map(processedCorp, removeWords, stopwords("english"))
#Stem Words Description Stem words in a text document using Porter's stemming algorithm.
processedCorp<-tm_map(processedCorp, stemDocument)

#4Based on the processed corpus, construct the document-term matrix using the DocumentTermMatrix() function. Set the minimum frequency for terms to be included to be 3. Display the dimension of the matrix and explain what the numbers of rows and 


#Term-Document MatrixDescriptionConstructs or coerces to a term-document matrix or a document-term matrix.
DTM<- DocumentTermMatrix(processedCorp, control = list(bounds = list(global = c(3, Inf))))
dim(DTM)
nTerms(DTM)
nDocs(DTM)
DTM$dimnames$Terms[1:50]

#data structure algorithm for Sparse Lightweight Arrays and Matrices
row.indx<-slam::row_sums(DTM) > 0
DTM<- DTM[row.indx, ]
textdata<-textdata[row.indx,]
dim(DTM)

#Latent Dirichlet Allocation Description Estimate a LDA model using for example the VEM algorithm or Gibbs Sampling.
#method	The method to be used for fitting; currently method = "VEM" or method= "Gibbs" are supported.
#control	A named list of the control parameters for estimation or an object of class "LDAcontrol".
#verbose means to print out information every 50iterations
#iter is number of iterations, sampling cycles to be run
#Gibbs indicates sampling based method, markov chain and monte carlo.

set.seed(1000)

tm <- LDA(DTM, 20, method="Gibbs", control=list(iter= 1000, verbose = 50))

tm.res<-posterior(tm)

beta<- tm.res$terms
dim(beta)
beta[,1:5]
rowSums(beta)


theta<- tm.res$topics
dim(theta)
theta[1:7]
rowSums(theta)[1:10]

terms(tm, 10)  

as.character(corp[2]$content)
barplot(theta[2,])

  top.term.prob<- sort(beta[1,], decreasing=TRUE)[1:50]
wordcloud(names(top.term.prob), top.term.prob, random.order = FALSE)

top.term.prob<- sort(beta[19,], decreasing=TRUE)[1:50]
wordcloud(names(top.term.prob), top.term.prob, random.order = FALSE)

top.term.prob<- sort(beta[12,], decreasing=TRUE)[1:50]
wordcloud(names(top.term.prob), top.term.prob, random.order = FALSE)




