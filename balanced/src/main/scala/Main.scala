import parser.*
import algorithm.*
import java.nio.file.{Files,Paths}

object Main:

  /** Main entry point. */
  def main(args: Array[String]): Unit =
    //Reads arguments from files as necessary
    if args.size == 0 then println("Illegal command line: more arguments expected")
    else if args(0) == "-f" || args(0) == "--file" then
      if args.size == 1 then println("Illegal command line: more arguments expected")
      else
        val path = Paths.get(args(1))
        if !Files.exists(path) then println("Invalid path")
        else
          val Parser = TypeParser()
          Parser.parseType(Files.readString(path)) match
            case Right(err) => println(err)
            case Left(g) => check(g, Parser.roleMap)
    else
      val Parser = TypeParser()
      Parser.parseType(args(0)) match
        case Right(err) => println(err)
        case Left(g) => check(g, Parser.roleMap)