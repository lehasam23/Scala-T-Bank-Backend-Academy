package tbank.academy.scala.hangman

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers._

class MyHangmanSpec extends AnyFlatSpec {
  val initialGame: GameState = GameState(
    answer = "scala",
    hint = "",
    modelWord = ModelWord(Set.empty),
    unguessedLetters = UnguessedLetters(Set.empty),
    maxAttempts = 6,
  )
  "Game Engine" should "correctly initialize the game answer" in {
    initialGame.answer shouldBe "scala"
  }
  it should "correctly initialize the current state" in {
    initialGame.currentState shouldBe "*****"
  }
  it should "correctly initialize the game state (Set.empty)" in {
    initialGame.modelWord.letter shouldBe Set.empty
  }
  it should "correctly initialize the game state (Level of Mistakes)" in {
    initialGame.maxAttempts shouldBe 6
  }
  it should "correctly initialize the game state (Attempts)" in {
    initialGame.attempts shouldBe 0
  }
  it should "correctly initialize the game state (Current state)" in {
    initialGame.currentState shouldBe "*****"
  }

  "A letter guess" should "correctly process valid guesses" in {
    val afterGuessS = initialGame.guessLetter('s')
    val _           = afterGuessS.modelWord.letter shouldBe Set('s')
    val _           = afterGuessS.attempts shouldBe initialGame.attempts
    val _           = afterGuessS.currentState shouldBe "s****"
    val _           = afterGuessS.isWordGuessed shouldBe false
    val _           = afterGuessS.isGameOver shouldBe false

    val afterGuessC = afterGuessS.guessLetter('c')
    val _           = afterGuessC.modelWord.letter shouldBe Set('s', 'c')
    val _           = afterGuessC.attempts shouldBe afterGuessS.attempts
    val _           = afterGuessC.currentState shouldBe "sc***"
    val _           = afterGuessC.isWordGuessed shouldBe false
    val _           = afterGuessC.isGameOver shouldBe false

    val afterGuessA = afterGuessC.guessLetter('a')
    val _           = afterGuessA.modelWord.letter shouldBe Set('s', 'c', 'a')
    val _           = afterGuessA.attempts shouldBe afterGuessC.attempts
    val _           = afterGuessA.currentState shouldBe "sca*a"
    val _           = afterGuessA.isWordGuessed shouldBe false
    val _           = afterGuessA.isGameOver shouldBe false

    val finalGame = afterGuessA.guessLetter('l')
    val _         = finalGame.modelWord.letter shouldBe Set('s', 'c', 'a', 'l')
    val _         = finalGame.attempts shouldBe afterGuessA.attempts
    val _         = finalGame.currentState shouldBe "scala"
    val _         = finalGame.isWordGuessed shouldBe true
    val _         = finalGame.isGameOver shouldBe true
  }

  it should "be case insensitive" in {
    val afterGuessS = initialGame.guessLetter('S')
    val _           = afterGuessS.modelWord.letter shouldBe Set('s')
    val _           = afterGuessS.attempts shouldBe initialGame.attempts
    val _           = afterGuessS.currentState shouldBe "s****"
  }
  it should "not increase attempts for correct guesses" in {
    val afterGuessS = initialGame.guessLetter('s')
    afterGuessS.attempts shouldBe initialGame.attempts
  }
  it should "increase attempts for incorrect guesses" in {
    val afterGuessX = initialGame.guessLetter('x')
    afterGuessX.attempts shouldBe (initialGame.attempts + 1)
  }

  "The Game" should "Game ends after attempts exceeded" in {
    val gameAfter6Wrong = (1 to 6).foldLeft(initialGame) { (game, _) => game.guessLetter('x') }
    gameAfter6Wrong.isGameOver shouldBe true

  }
  it should "Guessed word after losing the game" in {
    val gameAfter6Wrong = (1 to 6).foldLeft(initialGame) { (game, _) => game.guessLetter('x') }
    gameAfter6Wrong.isWordGuessed shouldBe false
  }
  it should "Game ends when word is guessed" in {
    val gameAfterGuessing = "scal".foldLeft(initialGame) { (game, letter) => game.guessLetter(letter) }
    gameAfterGuessing.isGameOver shouldBe true

  }
  it should "Guessed word after winning the game" in {
    val gameAfterGuessing = "scal".foldLeft(initialGame) { (game, letter) => game.guessLetter(letter) }
    gameAfterGuessing.isWordGuessed shouldBe true
  }

  "User input" should "uncorrected symbol input" in {
    val gameInstance = Game()
    val _            = gameInstance.readGuess("hi") shouldBe InvalidGuess
  }

  it should "corrected symbol input" in {
    val gameInstance = Game()
    gameInstance.readGuess("a") shouldBe ValidGuess('a')
  }

  "Creation game engine" should "create game engine with correct parameters" in {
    val gameInstance = Game()
    val gameEngine   = gameInstance.createGameEngine(6, CarBrands)
    gameInstance.listWords.categories(CarBrands).contains(gameEngine.answer) shouldBe true
  }
}
