package tbank.academy.scala.hangman

case class ModelWord(letter: Set[Char]) extends AnyVal

case class UnguessedLetters(letter: Set[Char]) extends AnyVal

case class GameState(
    answer: String,
    hint: String,
    modelWord: ModelWord,
    unguessedLetters: UnguessedLetters,
    maxAttempts: Int,
    attempts: Int = 0,
    hintRequested: Boolean = false
) {

  def isWordGuessed: Boolean = {
    answer.forall(c => modelWord.letter.contains(c.toLower))
  }

  def isGameOver: Boolean = attempts >= maxAttempts || isWordGuessed

  def guessLetter(letter: Char): GameState = {
    val lowerLetter = letter.toLower
    if (answer.toLowerCase.contains(lowerLetter)) {
      copy(modelWord = ModelWord(modelWord.letter + lowerLetter))
    } else {
      copy(unguessedLetters = UnguessedLetters(modelWord.letter + lowerLetter), attempts = attempts + 1)
    }
  }

  def currentState: String = {
    answer.toSeq.map(c => if (modelWord.letter.contains(c.toLower)) c else '*').mkString
  }

  def requestHint: GameState = {
    copy(hintRequested = true)
  }
}
