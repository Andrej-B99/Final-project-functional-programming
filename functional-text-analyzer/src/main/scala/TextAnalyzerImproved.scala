//> using scala "3.4.1"

import scala.util.Using

object TextAnalyzerImproved:

  // list of common words we skip because they don't add meaning
  val stopWords = Set(
    "the", "is", "and", "for", "a", "an", "of", "to", "in",
    "it", "this", "that", "on", "at", "by", "from", "with",
    "as", "be", "are", "was", "were", "but", "or", "so", "i",
    "me", "my", "you", "we", "they", "when", "then", "what"
  )

  // positive and negative word lists
  val positive = Set(
    "good", "great", "amazing", "love", "fantastic", "excellent",
    "happy", "enjoy", "wonderful", "awesome", "beautiful",
    "positive", "success", "perfect", "nice", "cool", "exciting"
  )

  val negative = Set(
    "bad", "terrible", "hate", "sad", "poor", "awful", "frustrating",
    "angry", "disappointing", "worse", "hard", "boring",
    "negative", "annoying", "upset", "tired"
  )

  // counts how many times each word appears (ignores stop words)
  def wordCount(text: String): Map[String, Int] =
    text
      .toLowerCase
      .replaceAll("[^a-zа-я0-9\\s]", "")
      .split("\\s+")
      .filter(w => w.nonEmpty && !stopWords.contains(w))
      .groupBy(identity)
      .map { case (k, v) => (k, v.length) }

  // calculates some simple text statistics
  def textStats(text: String): Map[String, Double] =
    val words = text
      .toLowerCase
      .replaceAll("[^a-zа-я0-9\\s]", "")
      .split("\\s+")
      .filter(_.nonEmpty)

    val total = words.length.toDouble
    val unique = words.distinct.length.toDouble
    val avgLength = words.map(_.length).sum / total

    // Map stores the results as name -> value pairs
    Map(
      "total_words" -> total,
      "unique_words" -> unique,
      "lexical_diversity" -> (unique / total),
      "average_word_length" -> avgLength
    )

  // structure for storing sentiment analysis results
  case class SentimentResult(score: Int, positives: Seq[String], negatives: Seq[String])

  // analyzes text for positive and negative words
  // also checks for negations like "not good" or "not bad"
  def sentimentAnalysis(text: String): SentimentResult =
    val words = text
      .toLowerCase
      .replaceAll("[^a-zа-я0-9\\s]", "")
      .split("\\s+")
      .filter(_.nonEmpty)

    var positives = Seq[String]()
    var negatives = Seq[String]()

    val negationWords = Set(
      "not", "no", "never", "none", "isnt", "wasnt",
      "dont", "doesnt", "didnt", "cant", "couldnt"
    )

    // go through all words and check their meaning
    for (i <- words.indices) do
      val word = words(i)
      val prev = if i > 0 then words(i - 1) else ""

      if positive.contains(word) then
        if negationWords.contains(prev) then
          negatives :+= s"not($word)" // inverted meaning
        else
          positives :+= word
      else if negative.contains(word) then
        if negationWords.contains(prev) then
          positives :+= s"not($word)"
        else
          negatives :+= word

    // final result with score and lists
    SentimentResult(positives.length - negatives.length, positives, negatives)

  // gets the top N most common words
  def topWords(counts: Map[String, Int], n: Int): List[(String, Int)] =
    counts.toList.sortBy(-_._2).take(n)

  // formats words and numbers for nice display
  def formatOutput(top: List[(String, Int)]): String =
    top.map { case (word, freq) => f"$word%-15s $freq" }.mkString("\n")

  // main program that runs everything
  @main def run(path: String = "input.txt", mode: String = "all"): Unit =
    println("Choose input mode:\n1 - Use text from file (input.txt)\n2 - Enter text manually")
    print("Your choice: ")
    val choice = scala.io.StdIn.readLine().trim

    // choose input: file or manual text
    val text =
      if choice == "2" then
        println("\nEnter your text below (press ENTER twice to finish):")
        Iterator
          .continually(scala.io.StdIn.readLine())
          .takeWhile(line => line != null && line.nonEmpty)
          .mkString(" ")
      else
        Using(scala.io.Source.fromFile(path))(_.mkString).get

    // show top 10 words
    if mode == "count" || mode == "all" then
      println("\nTop 10 words:\n" + formatOutput(topWords(wordCount(text), 10)))

    // show text stats
    if mode == "stats" || mode == "all" then
      println("\nText statistics:")
      textStats(text).foreach { case (k, v) => println(f"$k%-25s $v%.3f") }

    // run sentiment analysis
    if mode == "sentiment" || mode == "all" then
      val s = sentimentAnalysis(text)
      val positiveScore = s.positives.length
      val negativeScore = s.negatives.length
      val totalScore = positiveScore - negativeScore

      val label =
        if totalScore > 0 then "Positive"
        else if totalScore < 0 then "Negative"
        else "Neutral"

      println(s"\nPositive words ($positiveScore) → +$positiveScore")
      println(if s.positives.isEmpty then "none" else s.positives.mkString(", "))

      println(s"\nNegative words ($negativeScore) → -$negativeScore")
      println(if s.negatives.isEmpty then "none" else s.negatives.mkString(", "))

      println(f"\nTotal sentiment score: $totalScore ($label)")
