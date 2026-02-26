package tbank.academy.scala.hangman

import scala.annotation.tailrec
import scala.io.StdIn.readLine
import scala.util.Random

sealed trait GuessResult
case class ValidGuess(letter: Char) extends GuessResult
case object InvalidGuess            extends GuessResult
case object HintGuess               extends GuessResult

case class Game(
    gallows: GallowsRendering = new GallowsRenderingImpl,
    listWords: ListWords = new ListWordsImpl,
    rendering: Rendering = new RenderingImpl
) {

  def startGame(): Unit = {
    println("Welcome to Hangman!")
    val level = checkLevelComp()
    println(s"You chose $level mistakes")
    val category = readCategory()
    println(s"You chose category: $category")
    val gameEngine = createGameEngine(level, category)
    play(gameEngine)
  }

  @tailrec
  private def readCategory(): Category = {
    println("Choose a category words: 1. Car Brands, 2. Countries, 3. Programming Languages")
    readLine().toIntOption match {
      case Some(1) => CarBrands
      case Some(2) => Countries
      case Some(3) => ProgrammingLanguages
      case Some(n) =>
        println(s"Invalid category number: $n." +
          "\nTry selecting the category again or press Enter to select a random directory.")
        readCategory()
      case None => getRandomCategory
    }
  }

  def createGameEngine(level: Int, category: Category): GameState = {
    val words          = listWords.categories(category)
    val (answer, hint) = words.toSeq(Random.nextInt(words.toSeq.length))
    GameState(answer, hint, ModelWord(Set.empty), UnguessedLetters(Set.empty), level)
  }

  private def getRandomCategory: Category = {
    val categories = List(CarBrands, Countries, ProgrammingLanguages)
    categories(Random.nextInt(categories.length))
  }

  @tailrec
  private def checkLevelComp(): Int = {
    println(s"Choose count of mistakes (1 to ${gallows.gallowsStages.length - 1}):")
    val validated = readLine().toIntOption.filter(level => level >= 1 && level <= gallows.gallowsStages.length - 1)
    validated match {
      case Some(level) => level
      case None        =>
        println(s"Invalid input. Please enter a number between 1 and ${gallows.gallowsStages.length - 1}:")
        checkLevelComp()
    }
  }

  def readGuess(input: String): GuessResult = {
    if (input.equalsIgnoreCase("hint")) HintGuess
    else if (input.length != 1) InvalidGuess
    else {
      input.headOption match {
        case Some(value) if value.isLetter => ValidGuess(value)
        case _                             => InvalidGuess
      }
    }
  }

  @tailrec
  private def startAgainGame(): Boolean = {
    println("Do you want to play again? (Yes/No):")
    readLine().trim.toLowerCase match {
      case "yes" | "y" => true
      case "no" | "n"  => false
      case _           =>
        println("Invalid input. Please enter Yes or No.")
        startAgainGame()
    }
  }

  @tailrec
  private def play(game: GameState): Unit = {
    rendering.draw(game.maxAttempts - game.attempts, gallows)
    if (game.isGameOver) {
      if (game.isWordGuessed) {
        println(s"Congratulations! You've guessed the word: ${game.answer}")
      } else {
        println(s"Game Over! The correct word was: ${game.answer}")
      }
      val isAgain = startAgainGame()
      if (isAgain) startGame() else println("Thank you for playing Hangman! Goodbye!")
    } else {
      if (game.hintRequested) println(s"Hint: ${game.hint}")
      println(s"Current word: ${game.currentState}")
      println(s"Attempts left: ${game.maxAttempts - game.attempts}")
      println(s"Guessed letters: ${game.modelWord.letter.mkString(", ")}")
      println(s"Unguessed letters: ${game.unguessedLetters.letter.mkString(", ")}")
      println("Enter your guess: ")
      readGuess(readLine()) match {
        case HintGuess          => play(game.requestHint)
        case ValidGuess(letter) => play(game.guessLetter(letter))
        case InvalidGuess       =>
          println("Invalid input. Please enter a single letter.")
          play(game)
      }
    }
  }
}
