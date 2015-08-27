Welcome to the Twitter_Sentiment_Analysis wiki!

The following R code is used to perform sentiment analysis with Twitter data. Twitter historical data is only available for one week and Tweets older than 7 days are unavailable from Twitter.

This code snippet has omitted the secret keys required for pulling data via the Twitter API.

    ## Asics

ls()

rm(list=setdiff(ls(), c("accessURL", "authURL", "consumerKey","consumerSecret", "neg", "neg.words", "pos", "pos.words", "requestURL", "score.sentiment", "tryTolower", "accessToken", "accessSecret")))

library(twitteR)
library(ROAuth)
library(dplyr)
library(plyr)
library(stringr)
library(ggplot2)
library(RColorBrewer)
library(tm)
library(wordRToud)
library(httr)
library(ROAuth)
library(devtools)
library(httpuv)

install.packages("twitteR")
install.packages("ROAuth")
install.packages("dplyr")
install.packages("plyr")
install.packages("stringr")
install.packages("ggplot2")
install.packages("RColorBrewer")
install.packages("tm")
install.packages("wordRToud")
install.packages("httr")
install.packages("ROAuth")
install.packages("devtools")
install.packages("httpuv")

#get oauth set up
## demo code
#reqURL <- "https://api.twitter.com/oauth/request_token"
#accessURL <- "https://api.twitter.com/oauth/access_token"
#authURL <- "https://api.twitter.com/oauth/authorize"
consumerKey <- c("ZxHBbrGe14MzdfsSmXNZ3hWj7")
consumerSecret <- c("ZLsjuOVRDoRPXZ7cIXKeN7D2ixdFCcSCxQUIPB4CbfWRXhOUE0")
accessToken<- c("1308844794-u5HwmVe6pOGYyjGxtmt6Uor0WMrXzaxc8Xzg3o8")
accessSecret<- c("NFSsTwsKhw56FH3lw93JkNGQVfnx29yeTpwDCQ9mNqTu9")

setup_twitter_oauth(consumerKey, consumerSecret, accessToken, accessSecret)

# registerTwitterOAuth(twitCred) function deprecated
# see side code to get connection enabled
# (apparently unneeded for mac) >> download.file(url="http://curl.haxx.se/ca/cacert.pem", destfile="cacert.pem")

# twitCred <- OAuthFactory$new(consumerKey=consumerKey,
#                             consumerSecret=consumerSecret,
#                            requestURL=requestURL,
#                             accessURL=accessURL,
 #                            authURL=authURL)



twitCred$handshake() #account info user: conviveomobile  pw:conviveo123


# retrieve tweets
RTtweets<-searchTwitter("@asicsamerica", n=3000 )

# testing TwitterR package (optional)
tweet1<-RTtweets[[1]]
RTass(tweet1)
tweet1$getScreenName()
tweet1$getText()

# get text
RTtext<-laply(RTtweets, function(t) t$getText())
#Clean text of weird characters
RTtextOK<-as.data.frame(RTtext)
RTtextOK <- sapply(RTtextOK,function(row) iconv(row, "latin1", "ASCII", sub=""))

# GET TOP TWEETERS ####
#get handle
RThandle<-laply(RTtweets, function(t) t$getScreenName())

# get top tweeters
RThandleS<-as.data.frame(RThandle) 
RThandleSDF<-as.data.frame(table(RThandleS))
RThandleSDF<-arrange(RThandleSDF,-Freq)

# continue with text sentiment ####
# change names to match function
pos.words<-pos
neg.words<-neg

# add function
score.sentiment = function(sentences, pos.words, neg.words, .progress='none')
{
  require(plyr)
  require(stringr)
  
  # we got a vector of sentences. plyr will handle a list
  # or a vector as an "l" for us
  # we want a simple array ("a") of scores back, so we use 
  # "l" + "a" + "ply" = "laply":
  scores = laply(sentences, function(sentence, pos.words, neg.words) {
    
    # clean up sentences with R's regex-driven global substitute, gsub():
    sentence = gsub('[[:punct:]]', '', sentence)
    sentence = gsub('[[:cntrl:]]', '', sentence)
    sentence = gsub('\\d+', '', sentence)
    # and convert to lower case:
    sentence = tolower(sentence)
    
    # split into words. str_split is in the stringr package
    word.list = str_split(sentence, '\\s+')
    # sometimes a list() is one level of hierarchy too much
    words = unlist(word.list)
    
    # compare our words to the dictionaries of positive & negative terms
    pos.matches = match(words, pos.words)
    neg.matches = match(words, neg.words)
    
    # match() returns the position of the matched term or NA
    # we just want a TRUE/FALSE:
    pos.matches = !is.na(pos.matches)
    neg.matches = !is.na(neg.matches)
    
    # and conveniently enough, TRUE/FALSE will be treated as 1/0 by sum():
    score = sum(pos.matches) - sum(neg.matches)
    
    return(score)
  }, pos.words, neg.words, .progress=.progress )
  
  scores.df = data.frame(score=scores, text=sentences)
  return(scores.df)
}

#run function
RTresult<-score.sentiment(RTtextOK, pos.words, neg.words, .progress='text')

# plot results
ggplot(RTresult, aes(score))+geom_histogram()+labs(x="Sentiment Score", y= "Tweet Count") +theme(axis.title=element_text(size=18,face="bold"))


# get mean score
RTmean<- summarize(RTresult, mean=mean(score))

# change tweets to data frame
RTtweetstoDF<-twListToDF(RTtweets)

# count retweets 
count(RTtweetstoDF$isRetweet == T)

#count scores 
count(RTresult$score)

# drop outlier
SRresult<-arrange(SRresult, score)
SRresult<-slice(SRresult,2:1028)