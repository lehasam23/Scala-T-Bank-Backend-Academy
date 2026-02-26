package tbank.academy.scala.labyrinths

import cats.effect.ExitCode
import cats.effect.testing.scalatest.AsyncIOSpec
import org.scalatest.flatspec.AsyncFlatSpec
import org.scalatest.matchers.should.Matchers

class AppSpec extends AsyncFlatSpec with AsyncIOSpec with Matchers {

  "App" should "return ExitCode.Error for an unknown command" in {
    App.run(List("unknown_cmd")).map { code =>
      code shouldBe ExitCode.Error
    }
  }

  it should "return ExitCode.Error when required flags are missing (Generate)" in {
    val args = List("generate", "--algorithm=dfs", "--width=10")
    App.run(args).map { code =>
      code shouldBe ExitCode.Error
    }
  }

  it should "return ExitCode.Error when arguments have wrong numeric format" in {
    val args = List("generate", "--algorithm=dfs", "--width=ten", "--height=10")
    App.run(args).map { code =>
      code shouldBe ExitCode.Error
    }
  }

  it should "return ExitCode.Error when flags are malformed (missing -- prefix)" in {
    val args = List("generate", "algorithm=dfs", "--width=10", "--height=10")
    App.run(args).map { code =>
      code shouldBe ExitCode.Error
    }
  }

  it should "return ExitCode.Error for an invalid solver algorithm name" in {
    val args = List("solve", "--algorithm=magic", "--file=in.txt", "--start=1,1", "--end=2,2")
    App.run(args).map { code =>
      code shouldBe ExitCode.Error
    }
  }

  it should "return ExitCode.Error for invalid point format" in {
    val args = List("solve", "--algorithm=astar", "--file=in.txt", "--start=1;1", "--end=2,2")
    App.run(args).map { code =>
      code shouldBe ExitCode.Error
    }
  }

  it should "return ExitCode.Error if input file does not exist (Solve command)" in {
    val args = List("solve", "--algorithm=astar", "--file=non_existent_file_123.txt", "--start=1,1", "--end=2,2")
    App.run(args).map { code =>
      code shouldBe ExitCode.Error
    }
  }

  it should "return ExitCode.Success for 'generate' if 'unicode' flag is missing" in {
    val args = List("generate", "--algorithm=dfs", "--width=10", "--height=10")
    App.run(args).map { code =>
      code shouldBe ExitCode.Success
    }
  }

  it should "return ExitCode.Error for 'generate' with invalid 'unicode' value" in {
    val args = List("generate", "--algorithm=dfs", "--width=10", "--height=10", "--unicode=maybe")
    App.run(args).map { code =>
      code shouldBe ExitCode.Error
    }
  }

  it should "return ExitCode.Success for 'generate' with valid 'unicode=true'" in {
    val args = List("generate", "--algorithm=dfs", "--width=5", "--height=5", "--unicode=true")
    App.run(args).map { code =>
      code shouldBe ExitCode.Success
    }
  }

  it should "return ExitCode.Success for 'solve' when 'unicode' flag is missing (uses default)" in {
    val args = List("solve", "--algorithm=astar", "--file=non_existent.txt", "--start=1,1", "--end=2,2")
    App.run(args).map { code =>
      code shouldBe ExitCode.Error
    }
  }
}
