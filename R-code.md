Welcome to the R-code wiki!
positive = scan('positive-words.txt',what='character', comment.char=';')
negative = scan('negative-words.txt',what='character', comment.char=';')

pos.words = c(positive, 'upgrade')
neg.words = c(negative, 'wait', 'waiting','epicfail', 'mechanical')


pos.matches = match(words, pos.words)
neg.matches = match(words, neg.words)
score.sentiment = function(sentences, pos.words, neg.words, .progress='none')
{
require(plyr)
require(stringr)    
scores = laply(sentences, function(sentence, pos.words, neg.words) {
sentence = gsub('[[:punct:]]', '', sentence)
sentence = gsub('[[:cntrl:]]', '', sentence)
sentence = gsub('\\d+', '', sentence)
sentence = tolower(sentence)
word.list = str_split(sentence, '\\s+')
words = unlist(word.list)
pos.matches = match(words, pos.words)
neg.matches = match(words, neg.words)
pos.matches = !is.na(pos.matches)
neg.matches = !is.na(neg.matches)
score = sum(pos.matches) - sum(neg.matches)
return(score)
},
pos.words, neg.words, .progress=.progress )
scores.df = data.frame(score=scores, text=sentences)
return(scores.df)
}
tweet=readLines("test 2")
word_list = str_split(tweet, " ")
word=unlist(word_list,recursive = TRUE)
result = score.sentiment(word, pos.words, neg.words)
hist(result$score,main="Sentiment of verizon customers ",border="black",col="lavender")