package tbank.academy.scala.hangman

sealed trait Category
case object CarBrands            extends Category
case object Countries            extends Category
case object ProgrammingLanguages extends Category

trait ListWords {
  def categories: Map[Category, Map[String, String]]
}

class ListWordsImpl extends ListWords {
  val categories: Map[Category, Map[String, String]] = Map(
    CarBrands -> Map(
      "toyota"     -> "Японский производитель, известен моделями Camry и Corolla",
      "ford"       -> "Американский производитель, 'Model T' изменила мир",
      "bmw"        -> "Немецкий производитель из Баварии",
      "audi"       -> "Немецкий производитель, известен системой 'Quattro'",
      "mercedes"   -> "Немецкий люксовый бренд",
      "honda"      -> "Японский производитель, также делает мотоциклы",
      "kia"        -> "Южнокорейский производитель",
      "hyundai"    -> "Крупнейший южнокорейский производитель",
      "volkswagen" -> "Немецкий 'народный автомобиль'",
      "nissan"     -> "Японский производитель, известен моделью Leaf"
    ),
    Countries -> Map(
      "russia"    -> "Самая большая страна в мире по площади",
      "france"    -> "Страна с Эйфелевой башней",
      "germany"   -> "Страна, известная пивом и автомобилями",
      "italy"     -> "Страна в форме сапога",
      "spain"     -> "Страна корриды и фламенко",
      "china"     -> "Самая населенная страна в мире",
      "japan"     -> "Страна восходящего солнца",
      "brazil"    -> "Самая большая страна в Южной Америке",
      "canada"    -> "Страна с кленовым листом на флаге",
      "australia" -> "Континент, где живут кенгуру"
    ),
    ProgrammingLanguages -> Map(
      "scala"      -> "Функционально-объектный язык на JVM",
      "java"       -> "Объектно-ориентированный язык, 'Write Once, Run Anywhere'",
      "python"     -> "Популярный язык для data science",
      "ruby"       -> "Динамический язык, известен фреймворком 'on Rails'",
      "kotlin"     -> "Язык от JetBrains, 'улучшенная Java'",
      "swift"      -> "Язык от Apple для разработки под iOS",
      "go"         -> "Язык, разработанный в Google",
      "rust"       -> "Язык, фокусирующийся на безопасности памяти",
      "perl"       -> "Язык, известный обработкой текста (регулярные выражения)",
      "javascript" -> "Основной язык веб-браузеров"
    )
  )
}
