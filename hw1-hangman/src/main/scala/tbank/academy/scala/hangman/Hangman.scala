package tbank.academy.scala.hangman

import tbank.academy.scala.hangman.error._

object Hangman {

  // main для scala 2.13, если вы используете scala 3, то перепишите этот main на main с парсингом аргументов консоли как аргументов функции (нововведение scala 3)
  def main(args: Array[String]): Unit = {
    args.length match {
      case 0 => Game().startGame()
      case 2 => hangmanTest(args(0), args(1)) match {
          case Right(result) => println(result)
          case Left(error)   => println(s"Error: $error")
        }
      case _ => println("This application support only 0 or 2 arguments.")
    }
  }

  /** NonInteractive mode. Это функция которую вам необходимо реализовать, она необходима для наших примитивных тестов
    * не интерактивного режима вашего приложения. Реализуйте эту функцию через вашу "универсальную" функцию с движком
    * игры (которую вы будете использовать в main)
    *
    * @param wordToGuess
    *   загаданное слово
    * @param guess
    *   буквы, которые вводит пользователь
    * @return
    *   - если угадано слово полностью, то возвращается "угаданное слово;POS", иначе "частично у***анное слово;NEG"
    *   - если произошла ошибка, то возвращается Left(DomainError)
    */
  def hangmanTest(wordToGuess: String, guess: String): Either[DomainError, String] = {
    if (!guess.forall(_.isLetter)) Left(InvalidCharacterError("Guess contains invalid characters"))
    else {
      val initGame = GameState(
        answer = wordToGuess,
        hint = "",
        modelWord = ModelWord(Set.empty),
        unguessedLetters = UnguessedLetters(Set.empty),
        maxAttempts = 6
      )
      val finalState = guess.foldLeft(initGame)(_.guessLetter(_))
      if (finalState.isWordGuessed)
        Right(s"${finalState.currentState};POS")
      else
        Right(s"${finalState.currentState};NEG")
    }
  }

}
