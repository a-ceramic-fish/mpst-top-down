import parser.*
import algorithm.*
import scala.util.parsing.combinator._
import java.nio.file.{Files,Paths}

object Main:
  def main(args: Array[String]): Unit =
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
            case Left(g) =>
              var failIndex: List[Int] = List.empty
              var word: Array[Types.Message] = Array.tabulate(args.size-2)(
                i => Parser.parseAll(Parser.message, args(i+2)) match
                  case Parser.Success(m) => m
                  case failure =>
                    failIndex = i :: failIndex
                    Types.Message(0,0,0)
              )
              if failIndex.isEmpty then
                println("w = " ++ args.toList.tail.tail.map( x => "( " ++ x ++ " )" ).mkString )
                check(g, word)
              else println("Word cannot be parsed at positions: " ++ failIndex.mkString(","))
    else
      val Parser = TypeParser()
      Parser.parseType(args(0)) match
        case Right(err) => println(err)
        case Left(g) => var failIndex: List[Int] = List.empty
              var word: Array[Types.Message] = Array.tabulate(args.size-1)(
                i => Parser.parseAll(Parser.message, args(i+1)) match
                  case Parser.Success(m) => m
                  case failure =>
                    failIndex = i :: failIndex
                    Types.Message(0,0,0)
              )
              if failIndex.isEmpty then
                println("G = " ++ args(0))
                println("w = " ++ args.toList.tail.map( x => "( " ++ x ++ " )" ).mkString )
                check(g, word)
              else println("Word cannot be parsed at positions: " ++ failIndex.mkString(","))