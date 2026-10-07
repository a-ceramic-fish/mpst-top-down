import parser.*
import algorithm.*
import scala.util.parsing.combinator._
import java.nio.file.{Files,Paths}

object Main:

  /** Main entry point. */
  def main(args: Array[String]): Unit =
    //reads arguments from files where indicated
    var args2 = args.toList
    var args3: List[String] = List.empty

    var failure = false

    while !args2.isEmpty && !failure do
      if args2.head == "-f" || args2.head == "--file" then
        if args2.size == 1 then
          println("Illegal command line: more arguments expected")
          failure = true
        else
          args2 = args2.tail
          val path = Paths.get(args2.head)
          if !Files.exists(path) then
            println("Invalid path")
            failure = true
          else
            args3 = Files.readString(path) :: args3
      else args3 = args2.head :: args3
      args2 = args2.tail
    args3 = args3.reverse

    if !failure then
      if args3.size < 2 then println("Illegal command line: more arguments expected")
      else
        val Parser = TypeParser()
        Parser.Types.parseType(args3(0)) match
          case Right(err) => println(err)
          case Left(g) =>
            Parser.Processes.parseSession(args3(1)) match
              case Right(err) => println(err)
              case Left(m) =>
                //Attempt typing for each of the four main projections
                //Variant of excluding parallel composition is a syntactic restriction and is unnecessary to include here since users input the global types.
                val projections = List(
                    ("plain coinductive", (g => Types.projectContextGraph(Types.plainCoinductiveGraph, g))),
                    ("full coinductive",(g => Types.projectContextGraph(Types.fullCoinductiveGraph, g))),
                    ("plain inductive", (g => Types.projectContextAnnot(Types.plainInductiveAnnot, g))),
                    ("full inductive",(g => Types.projectContextAnnot(Types.fullInductiveAnnot, g)))
                )

                for (projName, proj) <- projections do
                  println("Projection : "++projName)
                  if TypingSystem.typeCheck(proj, m, g) then
                      println("Success")
                  else
                      println("Failure")