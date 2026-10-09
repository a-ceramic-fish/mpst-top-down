package parser

import scala.util.parsing.combinator._
import scala.collection.immutable.Map
import scala.collection.mutable.{Map as MMap}
import scala.collection.mutable.{Set as MSet}
import algorithm.*

/** Parser class for types. */
class TypeParser extends RegexParsers:

    //identifiers are lowercase alphanumeric strings possibly including '_' and ''' and '<' and '>'
    def ident: Parser[String] = """[a-z0-9_'<>]+""".r

    //roles and labels are internally integers
    //keep track of role and label string identifiers to map them to integers
    var roleMap: MMap[String, Int] = MMap.empty
    var labelMap: MMap[String, Int] = MMap.empty

    /** Parses roles from string identifiers, recording the string identifier to integer identifier mapping */
    def role: Parser[Int] = ident ^^ {
        idString =>
            roleMap.get(idString) match
                case Some(idInt) => idInt
                case None =>
                    val idInt = roleMap.size
                    roleMap(idString) = idInt
                    idInt
    }
    
    /** Parses labels from string identifiers, recording the string identifier to integer identifier mapping. */
    def label: Parser[Int] = ident ^^ {
        idString =>
            labelMap.get(idString) match
                case Some(idInt) => idInt
                case None =>
                    val idInt = labelMap.size
                    labelMap(idString) = idInt
                    idInt
    }

    /** trait for parsed global types */
    sealed trait GlobalType
    case object End extends GlobalType
    case class RecVar(id: Int) extends GlobalType
    case class Rec(id: Int, cont: GlobalType) extends GlobalType
    case class Par(left: GlobalType, right: GlobalType) extends GlobalType
    case class Comm(source: Int, dest: Int, choices: List[Tuple2[Int, GlobalType]]) extends GlobalType

    /** Namespace for global types. */
    object GlobalType:

        /** Checks if a global type is well-formed.
          * @param t is the global type to check.
          * @param boundVar (default MSet.empty) is the set of variables that are permitted to appear.
          * @param guardedVar (default MSet.empty) is the set of variables that cannot appear prior to a communication.
          * @return is whether guarded(t, guardedVar), roles(t) is a subset of boundVar, parallel components are closed and labels in a communication are distinct.
          */
        def wellFormed(t: GlobalType, boundVar: MSet[Int] = MSet.empty, guardedVar: MSet[Int] = MSet.empty): Boolean = t match
            case End => true
            case RecVar(id) => boundVar.contains(id) && !guardedVar.contains(id)
            case Rec(id, cont) =>
                val recall1 = boundVar.add(id)
                val recall2 = guardedVar.add(id)
                val res = wellFormed(cont, boundVar, guardedVar)
                if !recall1 then boundVar -= id
                if !recall2 then guardedVar -= id
                res
            case Par(left, right) => wellFormed(left, MSet.empty, MSet.empty) && wellFormed(right, MSet.empty, MSet.empty)
            case Comm(_,_,choices) =>
                val labels = choices.map(_._1)
                labels.distinct.size == labels.size && labels.size > 0 && choices.forall( pair => wellFormed(pair._2, boundVar) )

        /** Converts a parsed global type into one from the Types namespace.
          * @param t the globsal type to convert assuming wellFormed(t).
          * @return the corresponding global type in the Types namespace.
          */
        def toRealGlobal(t: GlobalType): Types.GlobalType = t match
            case End => Types.End
            case RecVar(id) => Types.RecVar(id)
            case Rec(id, cont) => Types.Rec(id, toRealGlobal(cont))
            case Par(left, right) => Types.Par(toRealGlobal(left),toRealGlobal(right))
            case Comm(source, dest, choices) => Types.Comm(source, dest, choices.map( (lbl, cont) => (lbl, toRealGlobal(cont))).toMap )

    var recvarMap: MMap[String, Int] = MMap.empty
    /** Parses recursive variables from string identifiers, recording the string identifier to integer identifier mapping. */
    def recvar: Parser[Int]  = "t" ~> """[a-z0-9_']*""".r ^^ {
        case idString =>
            recvarMap.get(idString) match
                case Some(idInt) => idInt
                case None =>
                    val idInt = recvarMap.size
                    recvarMap(idString) = idInt
                    idInt
    }

    def end: Parser[End.type] = "end" ^^ { _ => End }

    def recvartyp: Parser[RecVar] = recvar ^^ { RecVar(_) }

    def rec: Parser[Rec] = ("mu" ~> recvar <~ ".") ~ typ ^^ { case a~b => Rec(a,b) }

    def par: Parser[Par] = "(" ~> ( ( typ ~ ( "||" ~> typ ) ) ^^ { case a~b => Par(a,b) } ) <~ ")"

    def comm: Parser[Comm] = ( ( "@" ~> role ) ~ ( "->" ~> role ) ~ ( ":" ~> "{" ~> typelist <~ "}"  ) ) ^^ { case p~q~xs => Comm(p,q,xs) }

    def typ: Parser[GlobalType] = end | recvartyp | rec | par | comm

    def action: Parser[Int] = label

    def typelist: Parser[List[Tuple2[Int, GlobalType]]] = repsep(
            (action ~ ( "." ~> typ ) ^^ {
                case a~b => (a,b)
            }) | (action ^^ { case a => (a,End) }),
            ","
        )

    def message: Parser[Types.Message] = ( role ~ ( "->" ~> role ) ~ ( ":" ~> label ) ) ^^ { case p~q~m => Types.Message(p,q,m) }

    /** Parses a global type from a string.
      * Returns an Either, with Left being a success and Right being a failure with error message.
      * Requires types to be well-formed and closed.
      */
    def parseType(string: String): Either[Types.GlobalType, String] = parseAll(typ, string) match
        case Success(t) =>
            if GlobalType.wellFormed(t) then Left(GlobalType.toRealGlobal(t)) else Right("Type is not closed or not well-formed")
        case failure => Right("Type cannot be parsed")
