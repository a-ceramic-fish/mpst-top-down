import parser.*
import algorithm.*
import scala.util.parsing.combinator._
import java.nio.file.{Files,Paths}

object Main:
  /** Main entry point */
  def main(args: Array[String]): Unit =

    //reads arguments from files where indicated
    var argsList = args.toList
    var paramList: List[String] = List.empty

    var failure = false

    while !argsList.isEmpty && !failure do
      if argsList.head == "-f" || argsList.head == "--file" then
        if argsList.size == 1 then
          println("Illegal command line: more arguments expected")
          failure = true
        else
          argsList = argsList.tail
          val path = Paths.get(argsList.head)
          if !Files.exists(path) then
            println("Invalid path")
            failure = true
          else
            paramList = Files.readString(path) :: paramList
      else paramList = argsList.head :: paramList
      argsList = argsList.tail

    paramList = paramList.reverse

    if !failure then
      if paramList.size == 0 then println("Illegal command line: more arguments expected")
      else
        val Parser = TypeParser()
        Parser.parseType(paramList.head) match
          case Right(err) => println(err)
          case Left(g) =>
                var parseFailure = false
                var word: Array[Types.Message] = paramList.tail.toArray.map(
                  x => Parser.parseAll(Parser.message, x) match
                    case Parser.Success(m) => m
                    case failure =>
                      parseFailure = true
                      Types.Message(0,0,0)
                )
                if !parseFailure then
                  println("G = " ++ paramList.head)
                  println("w = " ++ paramList.tail.map( x => "( " ++ x ++ " )" ).mkString )
                  check(g, word)
                else println("Word cannot be parsed")