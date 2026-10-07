package parser

import scala.util.parsing.combinator._
import scala.collection.immutable.Map
import scala.collection.mutable.{Map as MMap}
import scala.collection.immutable.Set
import scala.collection.mutable.{Set as MSet}
import algorithm.*

sealed trait Mode
case object Send extends Mode
case object Recv extends Mode

/** Parser class for types, processes and sessions. */
class TypeParser extends RegexParsers:

    //identifiers are lowercase alphanumeric strings possibly including '_' and '''
    def ident: Parser[String] = """[a-z0-9_']+""".r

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

    //basic types
    def basic: Parser[TypingSystem.BasicType] =
        "Int" ^^ { _ => TypingSystem.BasicInt } |
        "Bool" ^^ { _ => TypingSystem.BasicBool } |
        "String" ^^ { _ => TypingSystem.BasicString } |
        "Unit" ^^ { _ => TypingSystem.BasicUnit }

    def mode: Parser[Mode] = "!" ^^ { _ => Send } | "?" ^^ { _ => Recv }

    /** Namespace for parsing global types. */
    object Types:

        /** GlobalType trait. */
        sealed trait GlobalType
        case object End extends GlobalType
        case class RecVar(id: Int) extends GlobalType
        case class Rec(id: Int, cont: GlobalType) extends GlobalType
        case class Par(left: GlobalType, right: GlobalType) extends GlobalType
        case class Comm(choices: List[Tuple5[Int, Int, Int, TypingSystem.BasicType, GlobalType]]) extends GlobalType

        /** Determines the set of roles of a global type.
          * @param g is the global type.
          * @return is roles(g).
          */
        def getRoles(g: GlobalType): Set[Int] =
            var set: Set[Int] = Set.empty
            def helper(g: GlobalType): Unit = g match
                case End => ()
                case RecVar(_) => ()
                case Rec(_,cont) => helper(cont)
                case Par(left,right) =>
                    helper(left)
                    helper(right)
                case Comm(choices) => for (p,q,_,_,cont) <- choices do
                    set = set + p + q
                    helper(cont)
            helper(g)
            set

        /** WellFormedResult trait indicating the possible issues with a parsed global type. */
        sealed trait WellFormedResult
        case object WellFormed extends WellFormedResult
        case object NotClosed extends WellFormedResult
        case object NotGuarded extends WellFormedResult
        case object NotDirected extends WellFormedResult
        case object ParallelNotClosed extends WellFormedResult
        case object LabelsIndistinct extends WellFormedResult
        case object ParallelSharedRole extends WellFormedResult

        /** Converts a global type to a global type from the TypingSystem namespace.
          * @param g is the global type to convert assuming wellFormed(g).
          * @return the corresponding global type from the TypingSystem namespace.
          */
        def toTypes(g: GlobalType): TypingSystem.GlobalType = g match
            case End => TypingSystem.End
            case RecVar(id) => TypingSystem.RecVar(id)
            case Rec(id, cont) => TypingSystem.Rec(id, toTypes(cont))
            case Par(left, right) => TypingSystem.Par(toTypes(left), toTypes(right))
            case Comm(choices) =>
                val role1 = choices.head._1
                val role2 = choices.head._2
                var choice12: Map[Int, Tuple2[TypingSystem.BasicType,TypingSystem.GlobalType]] = Map.empty
                var choice21: Map[Int, Tuple2[TypingSystem.BasicType,TypingSystem.GlobalType]] = Map.empty

                for choice <- choices do
                    if choice._1 == role1 then choice12 = choice12.updated(choice._3, (choice._4, toTypes(choice._5)))
                    if choice._1 == role2 then choice21 = choice21.updated(choice._3, (choice._4, toTypes(choice._5)))
                TypingSystem.Comm(role1,role2, choice12, choice21)

        /** Checks if a global type is well formed and closed.
          * @param g is the global type.
          * @param boundVars (default MSet.empty) is the set of variables that may occur free.
          * @param unguardedVars (default MSet.empty) is the set of variables that cannot occur prior to a communication.
          * @return a value of type WellFormedResult.
          */
        def wellFormed(g: GlobalType, boundVars: MSet[Int] = MSet.empty, unguardedVars: MSet[Int] = MSet.empty): WellFormedResult = g match
            case End => WellFormed
            case RecVar(id) => if unguardedVars.contains(id) then NotGuarded
                else if boundVars.contains(id) then WellFormed
                else NotClosed
            case Rec(id, cont) =>
                val recall1 = boundVars.add(id)
                val recall2 = unguardedVars.add(id)
                val res = wellFormed(cont, boundVars, unguardedVars)
                if recall1 then boundVars -= id
                if recall2 then unguardedVars -= id
                res
            case Par(left, right) => wellFormed(left) match
                case WellFormed => wellFormed(right) match
                    case WellFormed =>
                        if getRoles(left).intersect(getRoles(right)).isEmpty then WellFormed
                        else ParallelSharedRole
                    case NotClosed => ParallelNotClosed
                    case res: WellFormedResult => res
                case NotClosed => ParallelNotClosed
                case res: WellFormedResult => res
            case Comm(choices) =>
                val isDirected = ( choices.map(_._1).toSet ++ choices.map(_._2).toSet ).size == 2 && choices.forall( x => x._1 != x._2 )

                val actions = choices.map( (a,b,c,_,_) => (a,b,c) )
                val isDistinct = actions.distinct.size == actions.size

                var acc: WellFormedResult = if !isDirected then NotDirected else if !isDistinct then LabelsIndistinct else WellFormed
                var remainingChoices = choices
                while !remainingChoices.isEmpty && acc == WellFormed do
                    val res = wellFormed( remainingChoices.head._5, boundVars)
                    remainingChoices = remainingChoices.tail
                    acc = res
                
                acc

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

        def par: Parser[Par] = "(" ~> ( (typ <~ "||" ) ~ typ ^^ { case a~b => Par(a,b) } ) <~ ")"

        def comm: Parser[Comm] = "Sum" ~> "{" ~> typelist <~ "}" ^^ { Comm(_) }

        def typ: Parser[GlobalType] = end | recvartyp | rec | comm | par

        def typelist: Parser[List[Tuple5[Int, Int, Int, TypingSystem.BasicType, GlobalType]]] = repsep(
            role ~ ( "->" ~> role <~ ":" ) ~ label~(
                ( "<" ~> basic <~ ">" ) | ( "" ^^ { _ => TypingSystem.BasicUnit } )
            )~(
                ("." ~> typ) | ( "" ^^ { _ => End } )
            ) ^^ { case a~b~c~d~e => (a,b,c,d,e) }
            ,
            ","
        )

        /** Parses a global type from a string.
        * Returns an Either, with Left being a success and Right being a failure with error message.
        * Requires types to be well-formed, closed and directed.
        */
        def parseType(string: String): Either[TypingSystem.GlobalType, String] = parseAll(typ, string) match
            case Success(g) => wellFormed(g) match
                case NotClosed => Right("Global type is not closed")
                case NotGuarded => Right("Global type is not guarded")
                case NotDirected => Right("Global type is not directed")
                case ParallelNotClosed => Right("Global type contains a parallel composition with components that are not closed")
                case LabelsIndistinct => Right("Global type has a communication with indistinct actions")
                case ParallelSharedRole => Right("Global type contains a parallel composition with components that share a participant")
                case WellFormed => Left(toTypes(g))
            case failure => Right("Global type cannot be parsed")

    /** Namespace for parsing processes. */
    object Processes:

        /** Process trait. */
        sealed trait Process

        case object NilProc extends Process
        case class VarProc( id: Int ) extends Process
        case class RecProc( id: Int, cont: Process ) extends Process
        case class CondProc( e: Calculus.Expression, trueProc: Process, falseProc: Process ) extends Process
        case class SumProc( choices: List[Either[Tuple4[Int,Int,Int,Process],Tuple4[Int,Int,Calculus.Expression, Process]]] ) extends Process

        /** WellFormedResult trait indicating the possible issues with a parsed process. */
        sealed trait WellFormedResult
        case object WellFormed extends WellFormedResult
        case object NotGuarded extends WellFormedResult
        case object NotDirected extends WellFormedResult
        case object LabelsIndistinct extends WellFormedResult

        /** Converts a process to a process from the Calculus namespace.
          * @param p is the process to convert assuming wellFormed(p).
          * @return the corresponding process from the Calculus namespace.
          */
        def toCalculus(p: Process): Calculus.Process = p match
            case NilProc => Calculus.NilProc
            case VarProc(id) => Calculus.VarProc(id)
            case RecProc(id, cont) => Calculus.RecProc(id, toCalculus(cont))
            case CondProc(e, p1, p2) => Calculus.CondProc(e, toCalculus(p1), toCalculus(p2))
            case SumProc(choices) =>
                val subject = choices.head match
                    case Left((subj,_,_,_)) => subj
                    case Right((subj,_,_,_)) => subj

                var extChoices: Map[Int, Tuple2[Int,Calculus.Process]] = Map.empty
                var intChoices: Map[Int, Tuple2[Calculus.Expression, Calculus.Process]] = Map.empty

                for choice <- choices do choice match
                    case Left((_,lab,vari,cont)) => extChoices = extChoices.updated(lab,(vari,toCalculus(cont)))
                    case Right((_,lab,expr,cont)) => intChoices = intChoices.updated(lab,(expr,toCalculus(cont)))

                Calculus.SumProc(subject, extChoices, intChoices)

        /** Checks if a process is well formed.
          * @param p is the process.
          * @param unguardedVars (default MSet.empty) is the set of process variables that cannot occur prior to a sum constructor.
          * @return a value of type WellFormedResult.
          */
        def wellFormed(p: Process, unguardedVars: MSet[Int] = MSet.empty): WellFormedResult = p match
            case NilProc => WellFormed
            case VarProc(id) => if unguardedVars.contains(id) then NotGuarded else WellFormed
            case RecProc(id, cont) =>
                val recall = unguardedVars.add(id)
                val res = wellFormed(cont, unguardedVars)
                if recall then unguardedVars -= id
                res
            case CondProc(_,p1,p2) =>
                val res1 = wellFormed(p1, unguardedVars)
                if res1 == WellFormed then
                    val res2 = wellFormed(p2, unguardedVars)
                    if res2 == WellFormed then WellFormed
                    else res2
                else res1
            case SumProc(choices) =>
                val actions = choices.map(
                    _ match
                        case Left((a,b,_,_)) => Left((a,b))
                        case Right((a,b,_,_)) => Right((a,b))
                )
                val distinct = actions.distinct.size == actions.size
                val directed = choices.map(
                    _ match
                        case Left((a,_,_,_)) => a
                        case Right((a,_,_,_)) => a
                ).distinct.size == 1
                var acc: WellFormedResult = if !distinct then LabelsIndistinct else if !directed then NotDirected else WellFormed
                var remainingChoices = choices
                while acc == WellFormed && !remainingChoices.isEmpty do
                    val cont = remainingChoices.head match
                        case Left((_,_,_,cont)) => cont
                        case Right((_,_,_,cont)) => cont
                    remainingChoices = remainingChoices.tail
                    acc = wellFormed(cont)
                acc

        var exprVarMap: MMap[String, Int] = MMap.empty
        def exprvar: Parser[Int]  = "x" ~> """[a-z0-9_']*""".r ^^ {
            case idString =>
                exprVarMap.get(idString) match
                    case Some(idInt) => idInt
                    case None =>
                        val idInt = exprVarMap.size
                        exprVarMap(idString) = idInt
                        idInt
        }

        def value: Parser[Calculus.Value] =
            "true" ^^ { _ => Calculus.BoolValue(true) } |
            "false" ^^ { _ => Calculus.BoolValue(false) } |
            """-?\d+""".r ^^ ( x => Calculus.IntValue(x.toInt)) |
            "'" ~> """[a-z0-9_]+""".r <~ "'" ^^ ( x => Calculus.StringValue(x) ) |
            "()" ^^ { _ => Calculus.UnitValue }

        def expression: Parser[Calculus.Expression] = exprvar ^^ { x => Calculus.ExprVar(x) } | value | add | eq | ineq | neg | sub

        def add: Parser[Calculus.ExprAdd] = "(" ~> ( expression ~ ("+" ~> expression) ^^ { case a~b => Calculus.ExprAdd(a,b) } ) <~ ")"
        
        def sub: Parser[Calculus.ExprSub] = "(" ~> ( expression ~ ("-" ~> expression) ^^ { case a~b => Calculus.ExprSub(a,b) } ) <~ ")"

        def eq: Parser[Calculus.ExprEq] = "(" ~> ( expression ~ ("=" ~> expression) ^^ { case a~b => Calculus.ExprEq(a,b) } ) <~ ")"
        
        def ineq: Parser[Calculus.ExprLeq] = "(" ~> ( expression ~ ("<" ~> expression) ^^ { case a~b => Calculus.ExprLeq(a,b) } ) <~ ")"
        
        def neg: Parser[Calculus.ExprNeg] = "neg " ~> expression ^^ { Calculus.ExprNeg(_) }

        def process: Parser[Process] = nil | call | rec | ite | sum

        def nil: Parser[NilProc.type] = "0" ^^ ( _ => NilProc )

        var procVarMap: MMap[String, Int] = MMap.empty
        def procvar: Parser[Int]  = "X" ~> """[a-z0-9_']*""".r ^^ {
            case idString =>
                procVarMap.get(idString) match
                    case Some(idInt) => idInt
                    case None =>
                        val idInt = procVarMap.size
                        procVarMap(idString) = idInt
                        idInt
        }

        def call: Parser[VarProc] = procvar ^^ { VarProc(_) }

        def rec: Parser[RecProc] = ( ("mu" ~> procvar <~ ".") ~ process ) ^^ { case a~b => RecProc(a,b) }

        def ite: Parser[CondProc] = ( "if" ~> expression ) ~ ( "then" ~> process ) ~ ( "else" ~> process ) ^^ { case e~p1~p2 => CondProc(e,p1,p2) }

        def sendproc: Parser[Right[Tuple4[Int,Int,Int, Process],Tuple4[Int,Int,Calculus.Expression, Process]]] =
            (
                role ~ ( "!" ~> label ) ~ ( "<" ~> expression ) ~ ( ">" ~>
                ( "." ~> process | ( "" ^^ {_ => NilProc} ) ) )
            ) ^^ { case p~l~e~proc => Right((p,l,e,proc)) }

        def recvproc: Parser[Left[Tuple4[Int,Int,Int, Process],Tuple4[Int,Int,Calculus.Expression, Process]]] =
            (
                role ~ ( "?" ~> label ) ~ ( "(" ~> exprvar ) ~ ( ")" ~>
                ( "." ~> process | ( "" ^^ {_ => NilProc} ) ) )
            ) ^^ { case p~l~x~proc => Left((p,l,x,proc)) }

        def sum: Parser[SumProc] = ( "(" ~> repsep(recvproc | sendproc,"+") <~ ")" ) ^^ { SumProc(_) }

        def session: Parser[List[Tuple2[Int, Process]]] = repsep( (role <~ ":" ) ~ process ^^ { case a~b => (a,b) }, "," )

        /** Parses a session from a string.
        * Returns an Either, with Left being a success and Right being a failure with error message.
        * Requires processes to be well-formed and directed.
        */
        def parseSession(string: String): Either[Map[Int,Calculus.Process], String] = parseAll(session, string) match
            case Success(m) =>
                var acc: Map[Int, Calculus.Process] = Map.empty
                var repeatedRole = false
                var errorMessage = ""
                for (role,proc) <- m do
                    if acc.contains(role) then repeatedRole = true
                    wellFormed(proc) match
                        case NotGuarded => errorMessage = "Process is not guarded"
                        case NotDirected => errorMessage = "Process is not directed"
                        case LabelsIndistinct => errorMessage = "Process has a communication with indistinct actions"
                        case WellFormed => acc = acc.updated(role, toCalculus(proc))
                if repeatedRole then Right("Participant is repeated in session")
                else if errorMessage != "" then Right(errorMessage)
                else Left(acc)
            case failure => Right("Session cannot be parsed")