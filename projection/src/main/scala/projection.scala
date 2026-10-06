package algorithm

import scala.collection.mutable.{Set as MSet}
import scala.collection.mutable.{Map as MMap}
import scala.collection.immutable.Map
import scala.collection.mutable.Queue
import scala.math
import java.io.{FileWriter,File}

object Calculus:

    sealed trait Expression

    sealed trait Value extends Expression
    case class IntValue( value: Int ) extends Value:
        override def toString: String = value.toString
    case class BoolValue( value: Boolean ) extends Value:
        override def toString: String = value.toString
    case class StringValue( value: String ) extends Value:
        override def toString: String = "'" ++ value ++ "'"
    case object UnitValue extends Value:
        override def toString: String = "()"

    case class ExprVar( id: Int ) extends Expression:
        override def toString: String = "x_"++id.toString
    case class ExprEq( left: Expression, right: Expression ) extends Expression:
        override def toString: String = "(" ++ left.toString ++ " = " ++ right.toString ++ ")"
    case class ExprLeq( left: Expression, right: Expression ) extends Expression:
        override def toString: String = "(" ++ left.toString ++ " < " ++ right.toString ++ ")"
    case class ExprAdd( left: Expression, right: Expression ) extends Expression:
        override def toString: String = "(" ++ left.toString ++ " + " ++ right.toString ++ ")"
    case class ExprSub( left: Expression, right: Expression ) extends Expression:
        override def toString: String = "(" ++ left.toString ++ " - " ++ right.toString ++ ")"
    case class ExprNeg( e: Expression ) extends Expression:
        override def toString: String = " neg " ++ e.toString

    sealed trait Process

    private var labelStrings: Map[Int, String] = Map()

    private def labelToString( label: Int ): String = labelStrings.getOrElse( label, "m"++ ("'"*label) )

    def setLabels( mp: Map[Int, String] ): Unit = labelStrings = mp

    private var roleStrings: Map[Int, String] = Map()

    private def roleToString( role: Int ): String = roleStrings.getOrElse( role, "p_("++role.toString++")" )
    
    def setRoles( mp: Map[Int, String] ): Unit = roleStrings = mp

    case object NilProc extends Process:
        override def toString: String = "0"
    case class VarProc( id: Int ) extends Process:
        override def toString: String = "X" ++ "'"*id
    case class RecProc( id: Int, cont: Process ) extends Process:
        override def toString: String = "mu X" ++ "'"*id ++ " . " ++ cont.toString
    case class CondProc( e: Expression, trueProc: Process, falseProc: Process ) extends Process:
        override def toString: String = "if " ++ e.toString ++ " then\n  " ++ trueProc.toString.replaceAll("\n", "\n  ") ++ "\nelse\n  " ++ falseProc.toString.replaceAll("\n", "\n  ")
    case class SumProc( subject: Int, extChoices: Map[Int, Tuple2[Int,Process]], intChoices: Map[Int, Tuple2[Expression, Process]] ) extends Process:
        override def toString: String =
            val roleString = roleToString(subject)
            "(\n" ++ (extChoices.toList.map(
                (label,pair) =>
                    val (evar,cont) = pair
                    "  " ++ roleString ++ " ? " ++ labelToString(label) ++ "( x_"++evar.toString++" ) . " ++ cont.toString.replaceAll("\n", "\n  ")
            ) ++ intChoices.toList.map(
                (label,pair) =>
                    val (expr,cont) = pair
                    "  " ++ roleString ++ " ! " ++ labelToString(label) ++ "< " ++ expr.toString ++ " > . " ++ cont.toString.replaceAll("\n", "\n  ")
            )).mkString(" +\n") ++ "\n)"

    object Examples:

        val OAuth2Roles = Map(
            (0, "s"), (1, "c"), (2, "a")
        )

        val OAuth2Labels = Map(
            (0, "login"),
            (1, "cancel"),
            (2, "password"),
            (3, "auth"),
            (4, "quit")
        )

        val OAuth2: Map[Int, Process] =
            //s = 0, c = 1, a = 2
            //Login = 0, Cancel = 1, Password = 2, Auth = 3, Quit = 4

            // s < c ! Cancel . 0
            // c < s ? {Login . a ! Password<"asdf"> . 0, Cancel . a ! Quit . 0 }
            // a < c ? {Password(x) . s ! Auth<x == "asdf"> . end, Quit . 0}
            Map(
                (
                    0,
                    SumProc( 1, Map(), Map( (1, (UnitValue, NilProc)) ) )
                ),
                (
                    1,
                    SumProc(
                        0,
                        Map(
                            (
                                0,
                                (
                                    0,
                                    SumProc(
                                        2,
                                        Map(),
                                        Map(
                                            (2, (StringValue("asdf"),NilProc))
                                        )
                                    )
                                )
                            ),
                            (
                                1,
                                (
                                    0,
                                    SumProc(
                                        2,
                                        Map(),
                                        Map( (4, (UnitValue, NilProc)) )
                                    )
                                )
                            )
                        ),
                        Map()
                    )
                ),
                (
                    2,
                    SumProc(
                        1,
                        Map(
                            (
                                2,
                                (
                                    0,
                                    SumProc(
                                        0,
                                        Map(),
                                        Map(
                                            (
                                                3,
                                                (
                                                    ExprEq(ExprVar(0), StringValue("asdf")),
                                                    NilProc
                                                )
                                            )
                                        )
                                    )
                                )
                            ),
                            (
                                4, (0, NilProc)
                            )
                        ),
                        Map()
                    )
                )
            )

        val RecursiveTwoBuyersRoles = Map(
            (0, "a"),(1,"s"),(2,"b")
        )

        val RecursiveTwoBuyersLabels = Map(
            (0, "query"),(1,"price"),(2,"split"),(3, "cancel"),(4,"yes"),(5, "no"),(6,"buy")
        )

        val RecursiveTwoBuyersOne: Map[Int, Process] =
            // a = 0, s = 1, b = 2
            // Query = 0
            // Price = 1
            // Split = 2
            // Yes = 4
            // Buy = 6
            // Cancel = 3
            // No = 5
            Map(
                (
                    0,
                    SumProc(
                        1,Map(),
                        Map(
                            (
                                0,
                                (
                                    StringValue("tapl"),
                                    SumProc(
                                        1,
                                        Map(
                                            (
                                                1,
                                                ((0,
                                                    SumProc(
                                                        2,
                                                        Map(),
                                                        Map(
                                                            (
                                                                3,
                                                                (
                                                                    UnitValue,
                                                                    SumProc(
                                                                        1,
                                                                        Map(),
                                                                        Map(
                                                                            (
                                                                                5,
                                                                                (
                                                                                    UnitValue,
                                                                                    NilProc
                                                                                )
                                                                            )
                                                                        )
                                                                    )
                                                                )
                                                            )
                                                        )
                                                    )
                                                ))
                                            )
                                        ),
                                        Map()
                                    )
                                )
                            )
                        )
                    )
                ),
                (
                    1,
                    SumProc(
                        0,
                        Map(
                            (
                                0,
                                (
                                    0,
                                    CondProc(
                                        ExprEq(ExprVar(0),StringValue("tapl")),
                                        SumProc(
                                            0,
                                            Map(),
                                            Map(
                                                (
                                                    1,
                                                    (
                                                        IntValue(20),
                                                        SumProc(
                                                            0,
                                                            Map(
                                                                (6, (0, NilProc)),
                                                                (5, (0, NilProc))
                                                            ),
                                                            Map()
                                                        )
                                                    )
                                                )
                                            )
                                        ),
                                        SumProc(
                                            0,
                                            Map(),
                                            Map(
                                                (
                                                    1,
                                                    (
                                                        IntValue(100),
                                                        SumProc(
                                                            0,
                                                            Map(
                                                                (6, (0, NilProc)),
                                                                (5, (0, NilProc))
                                                            ),
                                                            Map()
                                                        )
                                                    )
                                                )
                                            )
                                        )
                                    )
                                )
                            )
                        ),
                        Map()
                    )
                ),
                (
                    2,
                    SumProc(
                        0,
                        Map(
                            (
                                2,
                                (
                                    0,
                                    SumProc(
                                        0,
                                        Map(),
                                        Map(
                                            (
                                                4,
                                                (
                                                    UnitValue,
                                                    NilProc
                                                )
                                            )
                                        )
                                    )
                                )
                            ),
                            (
                                3, (0, NilProc)
                            )
                        ),
                        Map()
                    )
                )
            )

        val RecursiveTwoBuyersTwo: Map[Int, Process] =
            // a = 0, s = 1, b = 2
            // Query = 0
            // Price = 1
            // Split = 2
            // Yes = 4
            // Buy = 6
            // Cancel = 3
            // No = 5
            Map(
                (
                    0,
                    SumProc(
                        1,Map(),
                        Map(
                            (
                                0,
                                (
                                    StringValue("tapl"),
                                    SumProc(
                                        1,
                                        Map(
                                            (
                                                1,
                                                (
                                                    (
                                                        0,
                                                        RecProc(
                                                            0,
                                                            SumProc(
                                                                2,
                                                                Map(),
                                                                Map((
                                                                    2,
                                                                    (
                                                                        ExprVar(0),
                                                                        SumProc(
                                                                            2,
                                                                            Map(
                                                                                (
                                                                                    4,
                                                                                    (
                                                                                        0,
                                                                                        SumProc(
                                                                                            1,
                                                                                            Map(),
                                                                                            Map((
                                                                                                6, (UnitValue, NilProc)
                                                                                            ))
                                                                                        )
                                                                                    )
                                                                                ),
                                                                                (
                                                                                    5,
                                                                                    (
                                                                                        1,
                                                                                        VarProc(0)
                                                                                    )
                                                                                )
                                                                            ),
                                                                            Map()
                                                                        )
                                                                    )
                                                                ))
                                                            )
                                                        )
                                                    )
                                                )
                                            )
                                        ),
                                        Map()
                                    )
                                )
                            )
                        )
                    )
                ),
                (
                    1,
                    SumProc(
                        0,
                        Map(
                            (
                                0,
                                (
                                    0,
                                    CondProc(
                                        ExprEq(ExprVar(0),StringValue("tapl")),
                                        SumProc(
                                            0,
                                            Map(),
                                            Map(
                                                (
                                                    1,
                                                    (
                                                        IntValue(20),
                                                        SumProc(
                                                            0,
                                                            Map(
                                                                (6, (0, NilProc)),
                                                                (5, (0, NilProc))
                                                            ),
                                                            Map()
                                                        )
                                                    )
                                                )
                                            )
                                        ),
                                        SumProc(
                                            0,
                                            Map(),
                                            Map(
                                                (
                                                    1,
                                                    (
                                                        IntValue(100),
                                                        SumProc(
                                                            0,
                                                            Map(
                                                                (6, (0, NilProc)),
                                                                (5, (0, NilProc))
                                                            ),
                                                            Map()
                                                        )
                                                    )
                                                )
                                            )
                                        )
                                    )
                                )
                            )
                        ),
                        Map()
                    )
                ),
                (
                    2,
                    SumProc(
                        0,
                        Map(
                            (
                                2,
                                (
                                    0,
                                    SumProc(
                                        0,
                                        Map(),
                                        Map(
                                            (
                                                4,
                                                (
                                                    UnitValue,
                                                    NilProc
                                                )
                                            )
                                        )
                                    )
                                )
                            ),
                            (
                                3, (0, NilProc)
                            )
                        ),
                        Map()
                    )
                )
            )

        def RecursiveMapReduceRoles(n: Int) = Map(
            (0, "m"), (n+1,"r")
        ) ++ (for i <- 1 to n yield (i, "w"++i.toString)).toMap

        val RecursiveMapReduceLabels = Map(
            (0,"datum"), (1,"result"), (2, "continue"), (3, "stop")
        )

        //0 = m, n+1 = r, i = worker_i
        //0 = Datum, 1 = Result, 2 = continue, 3 = stop

        def RecursiveMapReduce(n: Int): Map[Int, Process] =
            var mapper: Process = NilProc
            for i <- n to 1 by -1 do
                mapper = SumProc(
                    i,
                    Map(),
                    Map(
                        (
                            3,
                            (UnitValue, mapper)
                        )
                    )
                )
            mapper = SumProc(
                n+1,
                Map(
                    (
                        2,
                        (
                            0,
                            VarProc(0)
                        )
                    ),
                    (
                        3,
                        (
                            0,
                            mapper
                        )
                    )
                ),
                Map()
            )
            for i <- n to 1 by -1 do
                mapper = SumProc(
                    i,
                    Map(),
                    Map(
                        (
                            0,
                            (
                                IntValue(123),
                                mapper
                            )
                        )
                    )
                )
            mapper = RecProc(0, mapper)

            var reducer: Process = CondProc(
                BoolValue(true),
                SumProc(
                    0,
                    Map(),
                    Map(
                        (
                            3, (UnitValue, NilProc)
                        )
                    )
                ),
                SumProc(
                    0,
                    Map(),
                    Map(
                        (
                            2, (IntValue(1), VarProc(0))
                        )
                    )
                )
            )
            for i <- n to 1 by -1 do
                reducer = SumProc(
                    i,
                    Map(
                        (1,(i,reducer))
                    ),
                    Map()
                )
            reducer = RecProc(0, reducer)

            val worker: Process =
                RecProc(
                    0,
                    SumProc(
                        0,
                        Map(
                            (
                                0,
                                (
                                    0,
                                    SumProc(
                                        n+1,
                                        Map(),
                                        Map(
                                            (
                                                1,
                                                (
                                                    ExprVar(0),
                                                    VarProc(0)
                                                )
                                            )
                                        )
                                    )
                                )
                            ),
                            (3, (0, NilProc))
                        ),
                        Map()
                    )
                )
            Map(
                (0, mapper), (n+1, reducer)
            ) ++ (for i <- 1 to n yield (i, worker)).toMap

        def MultipartyWorkersRoles(n: Int) =
            Map( (0,"s") ) ++ (
                for i <- 0 until n yield (3*i+1, "wa"++i.toString)
            ).toMap ++ (
                for i <- 0 until n yield (3*i+2, "wb"++i.toString)
            ).toMap ++ (
                for i <- 0 until n yield (3*i+3, "wc"++i.toString)
            ).toMap

        val MultipartyWorkersLabels = Map(
            (0, "datum"), (1, "result"), (2, "stop")
        )

        def MultipartyWorkers(n: Int): Map[Int, Process] =
            var starter: Process = NilProc
            for i <- n-1 to 0 by -1 do
                starter = SumProc(
                    3*i+1,
                    Map(),
                    Map(
                        (
                            0,
                            (
                                IntValue(123*i),
                                starter
                            )
                        )
                    )
                )
            def procA(i: Int): Process = SumProc(
                0,
                Map(
                    (
                        0,
                        (
                            0,
                            SumProc(
                                3*i+2,
                                Map(),
                                Map(
                                    (
                                        2,
                                        (UnitValue, NilProc)
                                    )
                                )
                            )
                        )
                    )
                ),
                Map()
            )
            def procB(i: Int): Process = RecProc(0,SumProc(
                3*i+1,
                Map(
                    (
                        0,
                        (
                            0,
                            SumProc(
                                3*i+3,
                                Map(),
                                Map(
                                    (
                                        0,
                                        (
                                            ExprVar(0),
                                            VarProc(0)
                                        )
                                    )
                                )
                            )
                        )
                    ),
                    (
                        2,
                        (
                            0,
                            SumProc(
                                3*i+3,
                                Map(),
                                Map(
                                    (
                                        2,
                                        (UnitValue, NilProc)
                                    )
                                )
                            )
                        )
                    )
                ),
                Map()
            ))
            def procC(i: Int): Process = RecProc(0,SumProc(
                3*i+2,
                Map(
                    (
                        0,
                        (
                            0,
                            SumProc(
                                3*i+1,
                                Map(),
                                Map(
                                    (
                                        1,
                                        (
                                            ExprVar(0),
                                            VarProc(0)
                                        )
                                    )
                                )
                            )
                        )
                    ),
                    (
                        2,
                        (
                            0,
                            NilProc
                        )
                    )
                ),
                Map()
            ))
            Map( (0, starter) ) ++ (
                for i <- 0 to n-1 yield (3*i+1, procA(i))
            ).toMap ++ (
                for i <- 0 to n-1 yield (3*i+2, procB(i))
            ).toMap ++ (
                for i <- 0 to n-1 yield (3*i+3, procC(i))
            ).toMap

        val sendBalOddEvenRoles = Map(
            (0, "starter"), (1, "middleman"), (2, "guesser")
        )

        val sendBalOddEvenLabels = Map(
            (0, "ping"),
            (1, "pong"),
            (2, "guess")
        )

        val sendBalOddEven =
            val starter = SumProc(
                1,
                Map(),
                Map(
                    (
                        1,
                        (
                            UnitValue,
                            SumProc(
                                2,
                                Map(
                                    (
                                        1,
                                        (
                                            0,
                                            NilProc
                                        )
                                    )
                                ),
                                Map()
                            )
                        )
                    )
                )
            )

            val guesser = RecProc(
                0,
                SumProc(
                    1,
                    Map(
                        (
                            0,
                            (
                                0,
                                SumProc(
                                    1,
                                    Map(
                                        (
                                            0,
                                            (
                                                0,
                                                VarProc(0)
                                            )
                                        ),
                                        (
                                            2,
                                            (
                                                0,
                                                SumProc(
                                                    0,
                                                    Map(),
                                                    Map(
                                                        (
                                                            0,
                                                            (
                                                                UnitValue,
                                                                NilProc
                                                            )
                                                        )
                                                    )
                                                )
                                            )
                                        )
                                    ),
                                    Map()
                                )
                            )
                        ),
                        (
                            2,
                            (
                                0,
                                SumProc(
                                    0,
                                    Map(),
                                    Map(
                                        (
                                            1,
                                            (
                                                UnitValue,
                                                NilProc
                                            )
                                        )
                                    )
                                )
                            )
                        )
                    ),
                    Map()
                )
            )

            var middleman: Process = CondProc(
                ExprEq(ExprSub(IntValue(5),IntValue(3)),BoolValue(false)),
                RecProc(
                    0,
                    SumProc(
                        2,
                        Map(),
                        Map(
                            (
                                0,
                                (UnitValue, VarProc(0))
                            )
                        )
                    )
                ),
                SumProc(
                    2,
                    Map(),
                    Map(
                        (
                            0,
                            (
                                UnitValue,
                                SumProc(
                                    2,
                                    Map(),
                                    Map(
                                        (
                                            2,
                                            (UnitValue, NilProc)
                                        )
                                    )
                                )
                            )
                        )
                    )
                )
            )

            middleman = SumProc(
                0,
                Map(
                    (0,(0, middleman)),
                    (
                        1,
                        (0,SumProc(
                            2,
                            Map(),
                            Map(
                                (
                                    2,(UnitValue, NilProc)
                                )
                            )
                        ))
                    )
                ),
                Map()
            )

            Map( (0, starter), (1, middleman), (2, guesser) )

        val TwoClientsRoles = Map(
            (0, "p_0"), (1, "p_1") 
        )

        val TwoClientsLabels = Map(
            (0, "query"), (1, "res"), (2, "quit")
        )

        val TwoClients = Map(
            (
                0,
                RecProc(0,
                SumProc(
                    1,
                    Map(
                        (
                            0,
                            (
                                0,
                                SumProc(
                                    1,
                                    Map(),
                                    Map(
                                        (
                                            1,
                                            (
                                                ExprVar(0),
                                                VarProc(0)
                                            )
                                        )
                                    )
                                )
                            )
                        ),
                        (
                            2,
                            (0,NilProc)
                        )
                    ),
                    Map(
                        (
                            0,
                            (
                                StringValue("hi"),
                                SumProc(
                                    1,
                                    Map(
                                        (
                                            1,
                                            (
                                                0,
                                                VarProc(0)
                                            )
                                        )
                                    ),
                                    Map()
                                )
                            )
                        )
                    )
                ))
            ),
            (
                1,
                RecProc(0,
                SumProc(
                    0,
                    Map(
                        (
                            0,
                            (
                                0,
                                SumProc(
                                    0,
                                    Map(),
                                    Map(
                                        (
                                            1,
                                            (
                                                ExprVar(0),
                                                VarProc(0)
                                            )
                                        )
                                    )
                                )
                            )
                        ),
                        (
                            2,
                            (0,NilProc)
                        )
                    ),
                    Map(
                        (
                            0,
                            (
                                StringValue("hi"),
                                SumProc(
                                    0,
                                    Map(
                                        (
                                            1,
                                            (
                                                0,
                                                VarProc(0)
                                            )
                                        )
                                    ),
                                    Map()
                                )
                            )
                        )
                    )
                ))
            )
        )

        val TimeoutRoles = Map(
            (0, "a"), (1, "b"), (2, "c")
        )

        val TimeoutLabels = Map(
            (1, "a_1"), (2, "a_2"), (3, "a_3"), (4, "a_4"), (5, "a_5"),
            (6, "toa"), (7, "toc")
        )

        val Timeout = Map(
            (
                0,
                SumProc(
                    1,
                    Map((
                        6,
                        (
                            0,
                            SumProc(
                                2,
                                Map(),
                                Map(
                                    (
                                        7,
                                        (
                                            UnitValue,
                                            NilProc
                                        )
                                    )
                                )
                            )
                        ))
                    ),
                    Map(
                        (
                            1,
                            (
                                UnitValue,
                                SumProc(
                                    2,
                                    Map(),
                                    Map(
                                        (
                                            2,
                                            (
                                                UnitValue,
                                                SumProc(
                                                    1,
                                                    Map(
                                                        (
                                                            4,
                                                            (
                                                                0,
                                                                SumProc(
                                                                    2,
                                                                    Map(
                                                                        (
                                                                            5,
                                                                            (
                                                                                0,
                                                                                NilProc
                                                                            )
                                                                        )
                                                                    ),
                                                                    Map()
                                                                )
                                                            )
                                                        )
                                                    ),
                                                    Map()
                                                )
                                            )
                                        )
                                    )
                                )
                            )
                        )
                    )
                )
            ),
            (
                1,
                SumProc(
                    0,
                    Map(
                        (
                            1,
                            (
                                0,
                                SumProc(
                                    2,
                                    Map(),
                                    Map(
                                        (
                                            3,
                                            (
                                                UnitValue,
                                                SumProc(
                                                    0,
                                                    Map(),
                                                    Map(
                                                        (
                                                            4,
                                                            (UnitValue, NilProc)
                                                        )
                                                    )
                                                )
                                            )
                                        )
                                    )
                                )
                            )
                        )
                    ),
                    Map(
                        (6,(UnitValue,NilProc))
                    )
                )
            ),
            (
                2,
                SumProc(
                    0,
                    Map(
                        (
                            7,
                            (
                                0,
                                NilProc
                            )
                        ),
                        (
                            2,
                            (
                                0,
                                SumProc(
                                    1,
                                    Map(
                                        (
                                            3,
                                            (
                                                0,
                                                SumProc(
                                                    0,
                                                    Map(),
                                                    Map(
                                                        (
                                                            5,
                                                            (UnitValue, NilProc)
                                                        )
                                                    )
                                                )
                                            )
                                        )
                                    ),
                                    Map()
                                )
                            )
                        )
                    ),
                    Map()
                )
            )
        )

object Types:

    sealed trait GlobalType:
        def size: Int
        def roles: Set[Int]

    case object End extends GlobalType:
        def size: Int = 1
        def roles: Set[Int] = Set.empty
        override def toString: String = "end"
    case class RecVar(id: Int) extends GlobalType:
        def size: Int = 0
        def roles: Set[Int] = Set.empty
        override def toString: String = "t" ++ "'"*id

    case class Rec(id: Int, cont: GlobalType) extends GlobalType:
        def size: Int = cont.size
        def roles: Set[Int] = cont.roles
        override def toString: String = "mu t" ++ "'"*id  ++ " . " ++ cont.toString

    case class Par(left: GlobalType, right: GlobalType) extends GlobalType:
        def size: Int = 1 + left.size + right.size
        def roles: Set[Int] = left.roles.union(right.roles)
        override def toString: String = "( " ++ left.toString ++ " || " ++ right.toString ++ ")"

    case class Comm(role1: Int, role2: Int, choice12: Map[Int, GlobalType], choice21: Map[Int, GlobalType]) extends GlobalType:
        def size: Int = choice21.foldRight(choice12.foldRight(1)( _._2.size + _ ))( _._2.size + _ )
        def roles: Set[Int] = choice21.foldRight(choice12.foldRight(Set(role1,role2))( _._2.roles.union(_) ))( _._2.roles.union(_) )
        override def toString: String =
            "\\Sigma{ " ++ (
                    choice12.map( (lbl, cont) => "p_(" ++ role1.toString ++ ") -> p_(" ++ role2.toString ++ "):m" ++ "'"*lbl ++ "." ++cont.toString )
                    ++
                    choice21.map( (lbl, cont) => "p_(" ++ role2.toString ++ ") -> p_(" ++ role1.toString ++ "):m" ++ "'"*lbl ++ "." ++cont.toString )
                ).mkString(", ") ++ " }"

    sealed trait AnnotatedGlobalType:
        def roles: Set[Int]
        def fv: Set[Int]

    case object AEnd extends AnnotatedGlobalType:
        def roles: Set[Int] = Set()
        def fv: Set[Int] = Set()

    case class ARecVar(id: Int) extends AnnotatedGlobalType:
        def roles: Set[Int] = Set()
        def fv: Set[Int] = Set(id)

    case class ARec(id: Int, cont: AnnotatedGlobalType, roleSet: Set[Int], freeVar: Set[Int]) extends AnnotatedGlobalType:
        def roles: Set[Int] = roleSet
        def fv: Set[Int] = freeVar

    case class APar(left: AnnotatedGlobalType, right: AnnotatedGlobalType, roleSet: Set[Int], freeVar: Set[Int]) extends AnnotatedGlobalType:
        def roles: Set[Int] = roleSet
        def fv: Set[Int] = freeVar

    case class AComm(role1: Int, role2: Int, choice12: Map[Int, AnnotatedGlobalType], choice21: Map[Int, AnnotatedGlobalType], roleSet: Set[Int], freeVar: Set[Int]) extends AnnotatedGlobalType:
        def roles: Set[Int] = roleSet
        def fv: Set[Int] = freeVar

    sealed trait PartitionGlobalType:
        def roles: Map[Int,Int]
        //map from roles to partition
        def fv: Set[Int]

    case object PEnd extends PartitionGlobalType:
        def roles: Map[Int,Int] = Map()
        def fv: Set[Int] = Set()

    case class PRecVar(id: Int) extends PartitionGlobalType:
        def roles: Map[Int,Int] = Map()
        def fv: Set[Int] = Set(id)

    case class PRec(id: Int, cont: PartitionGlobalType, roleMap: Map[Int,Int], freeVar: Set[Int]) extends PartitionGlobalType:
        def roles: Map[Int,Int] = roleMap
        def fv: Set[Int] = freeVar

    case class PPar(left: PartitionGlobalType, right: PartitionGlobalType, roleMap: Map[Int,Int]) extends PartitionGlobalType:
        def roles: Map[Int,Int] = roleMap
        def fv: Set[Int] = Set()

    case class PComm(role1: Int, role2: Int, choice12: Map[Int, PartitionGlobalType], choice21: Map[Int, PartitionGlobalType], roleMap: Map[Int,Int], freeVar: Set[Int]) extends PartitionGlobalType:
        def roles: Map[Int,Int] = roleMap
        def fv: Set[Int] = freeVar

    sealed trait Node

    object Empty extends Node

    object Leaf extends Node

    case class Parallel(left: Int, right: Int) extends Node

    case class PParallel(left: Int) extends Node

    case class Choice(role1: Int, role2: Int, choice12: Map[Int,Int], choice21: Map[Int,Int]) extends Node

    sealed trait LNode

    case object LEmpty extends LNode

    case object LLeaf extends LNode

    case class LChoice(subject: Int, extChoices: Map[Int,Int], intChoices: Map[Int,Int]) extends LNode

    sealed trait LocalType:
        def size: Int

    case object LEnd extends LocalType:
        override def toString: String = "End"
        def size: Int = 1

    case class LRecVar(id: Int) extends LocalType:
        override def toString: String = "t" ++ "'"*id
        def size: Int = 0

    case class LRec(id: Int, cont: LocalType) extends LocalType:
        override def toString: String = "mu t" ++ "'"*id ++ " . "++cont.toString
        def size: Int = cont.size

    case class LComm(subject: Int, extChoices: Map[Int, LocalType], intChoices: Map[Int, LocalType]) extends LocalType:
        override def toString: String =
            val send = !intChoices.isEmpty
            val recv = !extChoices.isEmpty

            var result = ""

            if recv then
                result = "p_("++subject.toString++")&:{ " ++ extChoices.map( (lbl,cont) => "m"++"'"*lbl ++ "." ++ cont.toString ).mkString(", ") ++ " }"
                if send then
                    result = "p_("++subject.toString++")(+):{ " ++ intChoices.map( (lbl,cont) => "m"++"'"*lbl ++ "." ++ cont.toString ).mkString(", ") ++ " } + " ++ result

            else result = "p_("++subject.toString++")(+):{ " ++ intChoices.map( (lbl,cont) => "m"++"'"*lbl ++ "." ++ cont.toString ).mkString(", ") ++ " }"

            result
        def size: Int =
            var acc = 1
            for (_,cont) <- extChoices do acc += cont.size
            for (_,cont) <- intChoices do acc += cont.size
            acc

    def plainInductiveMerge( types: Set[LocalType] ): Option[LocalType] =
        if types.isEmpty then
            None
        else
            val result = types.head
            if types.forall( _ == result ) then
                Some(result)
            else
                None

    def fullInductiveMerge( types: Set[LocalType] ): Option[LocalType] =
        if types.isEmpty then
            None
        else
            types.head match
                case LEnd =>
                    if types.forall( _ == LEnd ) then
                        Some(LEnd)
                    else
                        None
                case LRecVar(id) =>
                    if types.forall( _ == LRecVar(id) ) then
                        Some(LRecVar(id))
                    else
                        None
                case LRec(id, cont) =>
                    var failure = false
                    val contTypes = types.map( 
                        t =>
                            t match
                                case LRec(id2, cont2) =>
                                    if id2 != id then
                                        failure = true
                                    cont2
                                case _ =>
                                    failure = true
                                    LEnd
                    )
                    if failure then
                        None
                    else fullInductiveMerge(contTypes).map( LRec(id, _) )
                case LComm(subject, extChoices, intChoices) =>
                    var failure = false
                    val isRecv = !extChoices.isEmpty
                    var intLabels: Map[Int, Set[LocalType]] = intChoices.keySet.map( (_,Set.empty) ).toMap
                    var extLabels: Map[Int, Set[LocalType]] = extChoices.keySet.map( (_,Set.empty) ).toMap
                    for t <- types do
                        t match
                            case LComm(subject2, extChoices2, intChoices2) =>
                                if subject2 != subject || intChoices2.keySet != intChoices.keySet || extChoices2.isEmpty == isRecv then
                                    failure = true
                                else
                                    for (label, cont) <- intChoices2 do
                                        intLabels = intLabels.updated(label, intLabels(label) + cont)
                                    for (label, cont) <- extChoices2 do
                                        extLabels = extLabels.updated(label, (extLabels.get(label) match
                                            case None => Set(cont)
                                            case Some( set ) => set + cont
                                        ))
                            case _ => failure = true
                    if failure then
                        None
                    else
                        val extChoices3 = extLabels.view.mapValues(
                            set =>
                                fullInductiveMerge(set) match
                                    case None =>
                                        failure = true
                                        LEnd
                                    case Some(result) => result
                        ).toMap
                        val intChoices3 = intLabels.view.mapValues(
                            set =>
                                fullInductiveMerge(set) match
                                    case None =>
                                        failure = true
                                        LEnd
                                    case Some(result) => result
                        ).toMap
                        if failure then
                            None
                        else
                            Some(LComm(subject, extChoices3, intChoices3))

    def annotateGlobal(g: GlobalType): AnnotatedGlobalType =
        g match
            case End => AEnd
            case RecVar(id) => ARecVar(id)
            case Par(left, right) =>
                val aleft = annotateGlobal(left)
                val aright = annotateGlobal(right)
                APar(aleft, aright, aleft.roles.union( aright.roles ), aleft.fv.union( aright.fv ))
            case Rec(id, cont) =>
                val acont = annotateGlobal(cont)
                ARec(id, acont, acont.roles, acont.fv - id)
            case Comm(role1, role2, choice12, choice21) =>
                var roles: Set[Int] = Set(role1,role2)
                var fv: Set[Int] = Set()
                val achoice12 = choice12.view.mapValues(
                    cont =>
                        val acont = annotateGlobal(cont)
                        roles = roles.union( acont.roles )
                        fv = fv.union( acont.fv )
                        acont
                ).toMap
                val achoice21 = choice21.view.mapValues(
                    cont =>
                        val acont = annotateGlobal(cont)
                        roles = roles.union( acont.roles )
                        fv = fv.union( acont.fv )
                        acont
                ).toMap
                AComm(role1,role2,achoice12,achoice21, roles, fv)

    def combinePartitions( p1: Map[Int,Int], p2: Map[Int,Int] ): Map[Int,Int] =
        var newP = p2
        for (role, pId) <- p1 do
            newP.get(role) match
                case None =>
                    newP.get(role) match
                        case None =>
                            newP = newP.updated( role, pId ).updated( pId, pId )
                        case Some(pId2) =>
                            newP = newP.updated( role, pId2 )
                case Some(pId2) =>
                    newP.get(pId) match
                        case None =>
                            newP = newP.updated( pId, pId2 )
                        case Some(pId3) =>
                            if pId2 != pId3 then
                                newP = newP.view.mapValues( x => if x == pId2 then pId3 else x ).toMap
        newP    

    def partitionGlobal(g: GlobalType): PartitionGlobalType =             
        g match
            case End => PEnd
            case RecVar(id) => PRecVar(id)
            case Par(left, right) =>
                val pleft = partitionGlobal(left)
                val pright = partitionGlobal(right)
                PPar(pleft, pright, pleft.roles ++ pright.roles)
            case Rec(id, cont) =>
                val pcont = partitionGlobal(cont)
                PRec(id, pcont, pcont.roles, pcont.fv - id)
            case Comm(role1, role2, choice12, choice21) =>
                var roles: Map[Int,Int] = Map( (role1, role1 min role2), (role2, role1 min role2) )
                var fv: Set[Int] = Set()
                val pchoice12 = choice12.view.mapValues(
                    cont =>
                        val pcont = partitionGlobal(cont)
                        roles = combinePartitions( roles, pcont.roles )
                        fv = fv ++ pcont.fv
                        pcont
                ).toMap
                val pchoice21 = choice21.view.mapValues(
                    cont =>
                        val pcont = partitionGlobal(cont)
                        roles = combinePartitions( roles, pcont.roles )
                        fv = fv ++ pcont.fv
                        pcont
                ).toMap
                PComm(role1,role2,pchoice12,pchoice21, roles, fv)

    def selectPartition( g: PartitionGlobalType, partition: Map[Int,Int], pIds: Set[Int] ): Map[Int, PartitionGlobalType] =
        //assuming g is balanced
        g match
            case PEnd => pIds.map( x => (x,PEnd) ).toMap
            case PRecVar(id) => pIds.map( x => (x,PRecVar(id)) ).toMap
            case PRec(id, cont, roleMap, freeVar) =>
                selectPartition( cont, partition, pIds ).map( (part, res) =>
                    if res == PRecVar(id) then
                        (part, PEnd)
                    else if res.fv.contains(id) then
                        (part, PRec( id, res, res.roles, res.fv - id ))
                    else
                        (part, res)
                )
            case PPar(left, right, roleMap) =>
                val leftm = selectPartition( left, partition, pIds )
                val rightm = selectPartition( left, partition, pIds )
                pIds.map(
                    x =>
                        val leftRes = leftm(x)
                        val rightRes = rightm(x)
                        if leftRes == PEnd then
                            (x, rightRes)
                        else if rightRes == PEnd then
                            (x, leftRes)
                        else
                            (x, PPar(leftRes,rightRes,leftRes.roles ++ rightRes.roles))
                ).toMap
            case PComm(role1, role2, choice12, choice21, roleMap, freeVar) =>
                val unrel = if choice12.isEmpty then choice21.head._2 else choice12.head._2
                val otherRes = selectPartition( unrel, partition, pIds - partition(role1) )
                
                var newPart = Map( (role1,role1), (role2,role1) )
                var free: Set[Int] = Set()
                val newChoice12 = choice12.view.mapValues(
                    cont =>
                        val res = deleteOtherPartitions( cont, partition, partition(role1) )
                        free = free ++ res.fv
                        newPart = combinePartitions( newPart, res.roles )
                        res
                ).toMap
                val newChoice21 = choice21.view.mapValues(
                    cont =>
                        val res = deleteOtherPartitions( cont, partition, partition(role1) )
                        free = free ++ res.fv
                        newPart = combinePartitions( newPart, res.roles )
                        res
                ).toMap
                val thisRes = PComm(role1,role2,newChoice12,newChoice21,newPart, free)
                otherRes.updated( partition(role1), thisRes )

    def deleteOtherPartitions( g: PartitionGlobalType, partition: Map[Int,Int], pId: Int ): PartitionGlobalType =
        g match
            case PEnd => PEnd
            case PRecVar(id) => PRecVar(id)
            case PRec(id, cont, roleMap, freeVar) =>
                if roleMap.exists( _._2 == pId ) || !freeVar.isEmpty then
                    val res = deleteOtherPartitions( cont, partition, pId )
                    if res.fv.contains(id) then PRec(id, res, res.roles, res.fv - id)
                    else res
                else PEnd
            case PPar(left, right, roleMap) =>
                val leftRes = deleteOtherPartitions( left, partition, pId )
                val rightRes = deleteOtherPartitions( right, partition, pId )
                if leftRes == PEnd then rightRes
                else if rightRes == PEnd then leftRes
                else PPar(leftRes, rightRes, leftRes.roles ++ rightRes.roles)
            case PComm(role1, role2, choice12, choice21, roleMap, freeVar) =>
                if partition(role1) == pId then
                    var newPart = Map( (role1,role1), (role2,role1) )
                    var free: Set[Int] = Set()
                    val newChoice12 = choice12.view.mapValues(
                        cont =>
                            val res = deleteOtherPartitions( cont, partition, partition(role1) )
                            free = free ++ res.fv
                            newPart = combinePartitions( newPart, res.roles )
                            res
                    ).toMap
                    val newChoice21 = choice21.view.mapValues(
                        cont =>
                            val res = deleteOtherPartitions( cont, partition, partition(role1) )
                            free = free ++ res.fv
                            newPart = combinePartitions( newPart, res.roles )
                            res
                    ).toMap
                    PComm(role1,role2,newChoice12,newChoice21,newPart, free)
                else
                    val cont = if choice12.isEmpty then choice21.head._2 else choice12.head._2
                    deleteOtherPartitions( cont, partition, pId )

    def recurseSplitToPar(g: PartitionGlobalType): GlobalType =
        //assume g is closed
        val parts = selectPartition( g, g.roles, g.roles.values.toSet ).view.mapValues(
            g2 =>
                g2 match
                    case PPar(left, right, roleMap) => Par(recurseSplitToPar(left),recurseSplitToPar(right))
                    case PComm(role1, role2, choice12, choice21, _, _) =>
                        Comm(role1,role2, choice12.view.mapValues( recurseSplitToPar ).toMap, choice21.view.mapValues( recurseSplitToPar ).toMap)
                    case _ => partitionToGlobal( g2 )
        )
        var res: GlobalType = End
        for glb <- parts.values do
            if res == End then res = glb
            else res = Par(res, glb)
        res

    def partitionToGlobal(g: PartitionGlobalType): GlobalType =
        g match
            case PEnd => End
            case PRecVar(id) => RecVar(id)
            case PRec(id, cont, _, _) => Rec(id, partitionToGlobal(cont))
            case PPar(left, right, _) => Par(partitionToGlobal(left), partitionToGlobal(right))
            case PComm(role1, role2, choice12, choice21, _, _) => Comm(role1,role2,choice12.view.mapValues(partitionToGlobal).toMap,choice21.view.mapValues(partitionToGlobal).toMap)

    def addParToGlobal(g: GlobalType): GlobalType =
        recurseSplitToPar( partitionGlobal(g) )

    def inductiveProj(merge: Set[LocalType] => Option[LocalType], g: GlobalType, role: Int): Option[LocalType] =
        inductiveProjAnnot(merge, annotateGlobal(g), role)
    
    def inductiveProjAnnot(merge: Set[LocalType] => Option[LocalType], g: AnnotatedGlobalType, role: Int): Option[LocalType] =
        if g.roles.contains( role ) || !g.fv.isEmpty then
            g match
                case AEnd => Some(LEnd)
                case ARecVar(id) => Some(LRecVar(id))
                case ARec(id, cont, _, _) =>
                    inductiveProjAnnot(merge, cont, role).map( LRec(id, _) )
                case APar(left, right, roleSet, _) =>
                    if left.roles.contains( role ) then
                        inductiveProjAnnot(merge, left, role)
                    else
                        inductiveProjAnnot(merge, right, role)
                case AComm(role1, role2, choice12, choice21, _, _) =>
                    var fail = false
                    val pchoice12 = choice12.view.mapValues(
                        cont =>
                            inductiveProjAnnot(merge, cont, role) match
                                case None =>
                                    fail = true
                                    LEnd
                                case Some(t) => t
                    ).toMap
                    val pchoice21 = choice21.view.mapValues(
                        cont =>
                            inductiveProjAnnot(merge, cont, role) match
                                case None =>
                                    fail = true
                                    LEnd
                                case Some(t) => t
                    ).toMap
                    if fail then
                        None
                    else
                        if role == role1 then
                            Some(LComm(role2,pchoice21,pchoice12))
                        else if role == role2 then
                            Some(LComm(role1,pchoice12,pchoice21))
                        else
                            merge( pchoice12.values.toSet.union( pchoice21.values.toSet ) )
        else
            Some(LEnd)

    def plainInductiveAnnot(g: AnnotatedGlobalType, role: Int): Option[LocalType] = inductiveProjAnnot( plainInductiveMerge, g, role )
    def fullInductiveAnnot(g: AnnotatedGlobalType, role: Int): Option[LocalType] = inductiveProjAnnot( fullInductiveMerge, g, role )
    def plainInductive(g: GlobalType, role: Int): Option[LocalType] = inductiveProj( plainInductiveMerge, g, role )
    def fullInductive(g: GlobalType, role: Int): Option[LocalType] = inductiveProj( fullInductiveMerge, g, role )

    def projectContextAnnot(proj: (AnnotatedGlobalType, Int) => Option[LocalType],g: GlobalType): Map[Int, Option[LocalType]] =
        val annotG = annotateGlobal(g)
        g.roles.map( role => (role,proj(annotG, role)) ).toMap

    private def strip(g: GlobalType): Tuple2[GlobalType, List[Int]] =
        g match
            case Rec(id, cont) =>
                val res = strip(cont)
                (res._1,id :: res._2)
            case _ => (g,List())

    def typeToGraph(g: GlobalType): Array[Node] =

        sealed trait StackCommands
        case class Handle(global: GlobalType, parent: Int, label: Int, onetwo: Boolean) extends StackCommands
        case class Remove(id: Int) extends StackCommands
        case class Recall(id: Int, ref: Int) extends StackCommands

        var graph: Array[Node] = Array.fill(g.size)(Empty)
        var count: Int = 0
        var stack: List[StackCommands] = List(Handle(g, -1, -1, false))

        var recMap: MMap[Int, Int] = MMap.empty

        def linkParent(id: Int, parentId: Int, label:Int, onetwo: Boolean): Unit =
            if parentId != -1 then
                graph(parentId) match
                    case PParallel(left) => graph(parentId) = Parallel(left, id)
                    case Choice(role1, role2, choice12, choice21) =>
                        if onetwo then
                            graph(parentId) = Choice(role1, role2, choice12.updated(label, id), choice21)
                        else
                            graph(parentId) = Choice(role1, role2, choice12, choice21.updated(label,id))
                    case _ => graph(parentId) = PParallel(id)

        while !stack.isEmpty do
            val command = stack.head
            stack = stack.tail
            command match
                case Remove(id) => recMap.remove(id)
                case Recall(id, ref) => recMap.put(id, ref)
                case Handle(global, parent, label, onetwo) =>
                    val (glb,vars) = strip(global)
                    glb match
                        case End =>
                            graph(count) = Leaf
                            linkParent(count, parent, label, onetwo)
                            count += 1
                        case Par(left, right) =>
                            linkParent(count, parent, label, onetwo)
                            stack = Handle(left, count, -1, false) :: Handle(right, count, -1, false) :: stack
                            count += 1
                        case RecVar(id) =>
                            linkParent(recMap(id),parent, label, onetwo)
                        case Comm(role1, role2, choice12, choice21) =>
                            graph(count) = Choice(role1, role2, Map(), Map())
                            linkParent(count, parent, label, onetwo)
                            for id <- vars do
                                recMap.put(id, count) match
                                    case None => stack = Remove(id) :: stack
                                    case Some(oldId) => stack = Recall(id, oldId) :: stack
                            for (label2,cont) <- choice12 do
                                stack = Handle(cont, count, label2, true) :: stack
                            for (label2,cont) <- choice21 do
                                stack = Handle(cont, count, label2, false) :: stack
                            count += 1
                        case Rec(id, cont) => ()
        graph

    def invertGraph(graph: Array[Node]): Array[List[Int]] =
        var invert: Array[List[Int]] = Array.fill(graph.size)(List.empty)
        for i <- 0 until graph.size do
            graph(i) match
                case Parallel(left, right) =>
                    invert(left) = i :: invert(left)
                    invert(right) = i :: invert(right)
                case Choice(role1, role2, choice12, choice21) =>
                    for (_,j) <- choice12 do
                        invert(j) = i :: invert(j)
                    for (_,j) <- choice21 do
                        invert(j) = i :: invert(j)
                case _ => ()
        invert

    def graphToLocalPar(graph: Array[LNode], head: Int): LocalType =
        var seen: Array[Boolean] = Array.fill(graph.size)(false)
        var isRec: Array[Boolean] = Array.fill(graph.size)(false)
        def nodeToLocal(id: Int): LocalType =
            if seen(id) then
                isRec(id) = true
                LRecVar(id)
            else
                graph(id) match
                    case LEmpty => LEnd
                    case LLeaf => LEnd
                    case LChoice(subject, extChoices, intChoices) =>
                        seen(id) = true
                        val extConts = extChoices.map( (lbl, i) => (lbl, nodeToLocal(i)) )
                        val intConts = intChoices.map( (lbl, i) => (lbl, nodeToLocal(i)) )
                        var result: LocalType = LComm(subject, extConts, intConts)
                        if isRec(id) then result = LRec(id, result)
                        seen(id) = false
                        isRec(id) = false
                        result
        nodeToLocal(head)

    def graphToLocal(graph: Array[LNode]): LocalType =
        var seen: Array[Boolean] = Array.fill(graph.size)(false)
        var isRec: Array[Boolean] = Array.fill(graph.size)(false)
        def nodeToLocal(id: Int): LocalType =
            if seen(id) then
                isRec(id) = true
                LRecVar(id)
            else
                graph(id) match
                    case LEmpty => LEnd
                    case LLeaf => LEnd
                    case LChoice(subject, extChoices, intChoices) =>
                        seen(id) = true
                        val extConts = extChoices.map( (lbl, i) => (lbl, nodeToLocal(i)) )
                        val intConts = intChoices.map( (lbl, i) => (lbl, nodeToLocal(i)) )
                        var result: LocalType = LComm(subject, extConts, intConts)
                        if isRec(id) then result = LRec(id, result)
                        seen(id) = false
                        isRec(id) = false
                        result
        nodeToLocal(0)

    def localToGraph(t: LocalType): Array[LNode] =
        //produce a local type graph with 0 being the head
        var graph: Array[LNode] = Array.fill(t.size)(LEmpty)
        var recMap: Map[Int,Int] = Map()
        var count = 0

        def partLocalToGraph(t2: LocalType): Int =
            var oldNodes: List[Tuple2[Int, Int]] = List()
            var t3 = t2
            var stripped = false
            while !stripped do
                t3 match
                    case LRec(id, cont) =>
                        oldNodes = (id, recMap.getOrElse(id,0)) :: oldNodes
                        t3 = cont
                    case _ => stripped = true
            t3 match
                case LEnd =>
                    val node = count
                    count += 1
                    graph(node) = LLeaf
                    node
                case LComm(subject, extChoices, intChoices) =>
                    val node = count
                    count += 1
                    for (id, _) <- oldNodes do recMap = recMap.updated(id, node)

                    graph(node) = LChoice(subject, extChoices.view.mapValues( partLocalToGraph ).toMap, intChoices.view.mapValues( partLocalToGraph ).toMap)

                    for (id, oldNode) <- oldNodes do recMap = recMap.updated(id, oldNode)
                    node
                case LRecVar(id) =>
                    //by guardedness, id is not in oldNodes.keys
                    recMap.getOrElse(id, 0)
                case LRec(id, cont) =>
                    //cannot occur
                    0
        partLocalToGraph(t)
        graph

    def subtype( t1: Tuple2[Int, Array[LNode]], t2: Tuple2[Int, Array[LNode]] ): Boolean =
        val graph1 = t1._2
        val graph2 = t2._2
        var seen = Array.fill(graph1.size, graph2.size)(false)
        var stack = List( (t1._1,t2._1) )
        seen(t1._1)(t2._1) = true

        var fail = false
        while !stack.isEmpty && !fail do
            val (node1,node2) = stack.head
            stack = stack.tail
            graph1(node1) match
                case LLeaf =>
                    graph2(node2) match
                        case LLeaf => ()
                        case _ => fail = true
                case LChoice(subject1, extChoices1, intChoices1) =>
                    graph2(node2) match
                        case LChoice(subject2, extChoices2, intChoices2) =>
                            if subject1 == subject2 && extChoices1.isEmpty == extChoices2.isEmpty && intChoices1.isEmpty == intChoices2.isEmpty then
                                for (label, cont2) <- extChoices2 do
                                    extChoices1.get(label) match
                                        case Some(cont1) =>
                                            if !seen(cont1)(cont2) then
                                                seen(cont1)(cont2) = true
                                                stack = (cont1,cont2) :: stack
                                        case None => fail = true
                                for (label, cont1) <- intChoices1 do
                                    intChoices2.get(label) match
                                        case Some(cont2) =>
                                            if !seen(cont1)(cont2) then
                                                seen(cont1)(cont2) = true
                                                stack = (cont1,cont2) :: stack
                                        case None => fail = true
                            else
                                fail = true
                        case _ => fail = true
                case _ => fail = true
        !fail

    def localInf( set: Set[Int], graph: Array[LNode] ): Option[ Array[LNode] ] =
        val num = graph.size
        def subsetToInt( s: Set[Int] ): Int =
            var res = 0
            for i <- s do res = res | ( 1 << i )
            res
        def intToSubset( i: Int ): Set[Int] =
            var j = i
            var count = 0
            var res: Set[Int] = Set()
            while j > 0 do
                if (j & 1) == 1 then res = res + count
                count += 1
                j = j >> 1
            res

        var newType: Map[Int, LNode] = Map( (subsetToInt(set), LEmpty) )
        var fail = false
        var stack = List( subsetToInt(set) )
        while !stack.isEmpty && !fail do
            val id = stack.head
            val subset = intToSubset(id)
            stack = stack.tail
            graph(subset.head) match
                case LEmpty => fail = true
                case LLeaf =>
                    //require all to be LLeaf
                    if subset.forall( graph(_) == LLeaf ) then
                        newType = newType.updated( id, LLeaf )
                    else
                        fail = true
                case LChoice(subject, extChoices, intChoices) =>
                    //require all to be LChoice with same subject and either all have extchoice/intchoice or none do
                    var extChoiceConts: Map[Int, Set[Int]] = Map()
                    var intChoiceConts: Map[Int, Set[Int]] = intChoices.map( (label, _) => (label, Set.empty[Int]) )
                    for node <- subset do
                        graph(node) match
                            case LChoice(subject2, ext2, int2) =>
                                if subject == subject2 && extChoices.isEmpty == ext2.isEmpty && intChoices.isEmpty == int2.isEmpty then
                                    for (label, cont) <- ext2 do
                                        extChoiceConts = extChoiceConts.updated( label, extChoiceConts.getOrElse(label, Set()) + cont )
                                    intChoiceConts = (for (label, cont) <- int2 if intChoiceConts.contains(label) yield (label, intChoiceConts(label) + cont)).toMap
                                else
                                    fail = true
                            case _ => fail = true
                    if intChoiceConts.isEmpty != intChoices.isEmpty then
                        fail = true
                    else
                        val newExt = extChoiceConts.view.mapValues(subsetToInt).toMap
                        val newInt = intChoiceConts.view.mapValues(subsetToInt).toMap
                        newType = newType.updated( id, LChoice(subject, newExt, newInt ) )
                        for (_, i) <- newExt if !newType.contains(i) do
                            newType = newType.updated( i, LEmpty )
                            stack = i :: stack
                        for (_, i) <- newInt if !newType.contains(i) do
                            newType = newType.updated( i, LEmpty )
                            stack = i :: stack
        if fail then
            None
        else
            //newType from subsetToInt(set) is our type
            //reoranise into array from 0
            var newIndexes = newType.keySet.zipWithIndex.toMap
            val temp = newIndexes.find( _._2 == 0 )
            val temp2 = newIndexes( subsetToInt(set) )
            newIndexes = newIndexes.updated( subsetToInt(set), 0 )
            temp match
                case Some(pair) => newIndexes = newIndexes.updated( pair._1, temp2 )
                case _ => ()
            var result: Array[LNode] = Array.fill(newIndexes.size)(LEmpty)
            for (oldIndex, node) <- newType do
                node match
                    case LChoice(subject, ext, int) =>
                        result( newIndexes(oldIndex) ) = LChoice( subject, ext.view.mapValues( newIndexes(_) ).toMap, int.view.mapValues( newIndexes(_) ).toMap )
                    case _ => result( newIndexes(oldIndex) ) = node
            Some(result)

    def plainCoinductiveGuess(graph: Array[Node], role: Int): Array[LNode] =
        val invert = invertGraph(graph)
        //for each node, record one of the next nodes containing role if one exists
        var next: Array[Int] = Array.fill(graph.size)(-1)
        var stack: List[Int] = List.empty
        for i <- 0 until graph.size do
            graph(i) match
                case Choice(role1, role2, choice12, choice21) =>
                    if role1 == role || role2 == role then
                        next(i) = i
                        stack = i :: stack
                case _ => ()

        while !stack.isEmpty do
            val index = stack.head
            stack = stack.tail
            for i <- invert(index) if next(i) == -1 do
                next(i) = next(index)
                stack = i :: stack

        var graphToLocal: Array[Option[Int]] = Array.fill(graph.size+1)(None)
        
        var count = 2
        var tempLocal: Array[LNode] = Array.fill(graph.size+1)(LEmpty)
        var lStack = List( (-1, 1), (next(0), 0) )
        graphToLocal(next(0)) = Some(0)

        while !lStack.isEmpty do
            val (index, id) = lStack.head
            lStack = lStack.tail

            if index == -1 then
                tempLocal(id) = LLeaf
            else
                var sendList: List[Tuple2[Int,Int]] = List.empty
                var recvList: List[Tuple2[Int,Int]] = List.empty
                var subject = 0
                graph(index) match
                    case Choice(role1, role2, choice12, choice21) =>
                        if role1 == role then
                            subject = role2
                            for (lbl,i) <- choice12 do
                                if next(i) != -1 then
                                    graphToLocal(next(i)) match
                                        case None =>
                                            graphToLocal(next(i)) = Some(count)
                                            sendList = (lbl,count) :: sendList
                                            lStack = (next(i),count) :: lStack
                                            count += 1
                                        case Some(j) =>
                                            sendList = (lbl,j) :: sendList
                                else
                                    sendList = (lbl,1) :: sendList
                            for (lbl,i) <- choice21 do
                                if next(i) != -1 then
                                    graphToLocal(next(i)) match
                                        case None =>
                                            graphToLocal(next(i)) = Some(count)
                                            recvList = (lbl,count) :: recvList
                                            lStack = (next(i),count) :: lStack
                                            count += 1
                                        case Some(j) =>
                                            recvList = (lbl,j) :: recvList
                                else
                                    recvList = (lbl,1) :: recvList
                        if role2 == role then
                            subject = role1
                            for (lbl,i) <- choice21 do
                                if next(i) != -1 then
                                    graphToLocal(next(i)) match
                                        case None =>
                                            graphToLocal(next(i)) = Some(count)
                                            sendList = (lbl,count) :: sendList
                                            lStack = (next(i),count) :: lStack
                                            count += 1
                                        case Some(j) =>
                                            sendList = (lbl,j) :: sendList
                                else
                                    sendList = (lbl,1) :: sendList
                            for (lbl,i) <- choice12 do
                                if next(i) != -1 then
                                    graphToLocal(next(i)) match
                                        case None =>
                                            graphToLocal(next(i)) = Some(count)
                                            recvList = (lbl,count) :: recvList
                                            lStack = (next(i),count) :: lStack
                                            count += 1
                                        case Some(j) =>
                                            recvList = (lbl,j) :: recvList
                                else
                                    recvList = (lbl,1) :: recvList
                    case _ => ()
                tempLocal(id) = LChoice(subject, recvList.toMap, sendList.toMap)
        tempLocal.take(count).toArray

    def reachRole(graph: Array[Node], role: Int): Array[Boolean] =
        val invert = invertGraph(graph)
        var reach = Array.fill(graph.size)(false)
        var stack: List[Int] = List()
        for i <- 0 until graph.size do
            graph(i) match
                case Choice(r1, r2, _, _) =>
                    if r1 == role || r2 == role then
                        reach(i) = true
                        stack = i :: stack
                case _ => ()

        while !stack.isEmpty do
            val head = stack.head
            stack = stack.tail
            for i <- invert(head) if !reach(i) do
                reach(i) = true
                stack = i :: stack
            
        reach

    def checkPlainCoinductive(gGraph: Array[Node], lGraph: Array[LNode], role: Int): Boolean =
        val nodeRole = reachRole(gGraph, role)

        var checked = Array.fill(gGraph.size, lGraph.size)(false)
        var stack: List[Tuple2[Int,Int]] = List((0,0))
        checked(0)(0) = true
        var failure = false

        while !stack.isEmpty && !failure do
            val gNode = gGraph( stack.head._1 )
            val lNode = lGraph( stack.head._2 )
            val lId = stack.head._2
            stack = stack.tail
            gNode match
                case Empty => failure = true
                case Leaf =>
                    if lNode != LLeaf then failure = true
                case PParallel(left) => failure = true
                case Parallel(left, right) =>
                    if nodeRole(left) then
                        if !checked(left)(lId) then
                            stack = (left, lId) :: stack
                            checked(left)(lId) = true
                    else
                        if !checked(right)(lId) then
                            stack = (right, lId) :: stack
                            checked(right)(lId) = true
                case Choice(role1, role2, choice12, choice21) =>
                    if role1 == role then
                        lNode match
                            case LChoice(subject, extChoices, intChoices) =>
                                if choice12.keySet == intChoices.keySet && choice21.keySet == extChoices.keySet then
                                    for (lbl, gCont) <- choice12 do
                                        val lCont = intChoices(lbl)
                                        if !checked(gCont)(lCont) then
                                            stack = (gCont,lCont) :: stack
                                            checked(gCont)(lCont) = true
                                    for (lbl, gCont) <- choice21 do
                                        val lCont = extChoices(lbl)
                                        if !checked(gCont)(lCont) then
                                            stack = (gCont,lCont) :: stack
                                            checked(gCont)(lCont) = true
                                else failure = true
                            case _ => failure = true
                    else if role2 == role then
                        lNode match
                            case LChoice(subject, extChoices, intChoices) =>
                                if choice12.keySet == extChoices.keySet && choice21.keySet == intChoices.keySet then
                                    for (lbl, gCont) <- choice21 do
                                        val lCont = intChoices(lbl)
                                        if !checked(gCont)(lCont) then
                                            stack = (gCont,lCont) :: stack
                                            checked(gCont)(lCont) = true
                                    for (lbl, gCont) <- choice12 do
                                        val lCont = extChoices(lbl)
                                        if !checked(gCont)(lCont) then
                                            stack = (gCont,lCont) :: stack
                                            checked(gCont)(lCont) = true
                                else failure = true
                            case _ => failure = true
                    else
                        for (_,gId) <- choice12 if !checked(gId)(lId) do
                            stack = (gId,lId) :: stack
                            checked(gId)(lId) = true
                        for (_,gId) <- choice21 if !checked(gId)(lId) do
                            stack = (gId,lId) :: stack
                            checked(gId)(lId) = true
        !failure

    def plainCoinductiveGraph(graph: Array[Node], role: Int): Option[LocalType] =
        val lGraph = plainCoinductiveGuess(graph, role)
        if checkPlainCoinductive(graph, lGraph, role) then
            Some(graphToLocal(lGraph))
        else
            None

    def plainCoinductive(g: GlobalType, role: Int): Option[LocalType] =
        plainCoinductiveGraph(typeToGraph(g), role)

    def subsetConstruction(graph: Array[Node], role: Int): Option[Array[LNode]] =
        val hasRole = reachRole(graph, role)
        //every choice excluding role must be followed by either only nodes seeing role or only roles not seeing role
        if
            (0 until graph.size).forall(
                i => graph(i) match
                    case Choice(role1, role2, choice12, choice21) =>
                        if role1 != role && role2 != role then
                            (choice12.forall( p => hasRole(p._2) ) && choice21.forall( p => hasRole(p._2) )) || (choice12.forall( p => !hasRole(p._2) ) && choice21.forall( p => !hasRole(p._2) ))
                        else true
                    case _ => true
            )
        then
            val invert = invertGraph(graph)
            var nextNodes = Array.fill(graph.size, graph.size)(false)
            var containsRole: Array[Boolean] = Array.fill(graph.size)(false)

            for i <- 0 until graph.size do
                graph(i) match
                    case Choice(role1, role2, choice12, choice21) =>
                        if role1 == role || role2 == role then
                            containsRole(i) = true
                    case _ => ()

            for i <- 0 until graph.size if containsRole(i) do
                nextNodes(i)(i) = true
                var stack: List[Int] = List(i)
                while !stack.isEmpty do
                    val head = stack.head
                    stack = stack.tail
                    for j <- invert(head) if (!containsRole(j) && !nextNodes(j)(i)) do
                        nextNodes(j)(i) = true
                        stack = j :: stack

            var enumerationToNode: Array[Int] = Array.fill(containsRole.count(p => p))(0)
            var nodeToEnumeration: Array[Int] = Array.fill(graph.size)( -1 )
            var count = 0
            var index = 0
            while count < enumerationToNode.size do
                if containsRole(index) then
                    enumerationToNode(count) = index
                    nodeToEnumeration(index) = count
                    count += 1
                index += 1

            val localSize = scala.math.pow(2, enumerationToNode.size).toInt
            var subsetConstruction: Array[LNode] = Array.fill(localSize)(LEmpty)

            def intToSubset(n: Int): List[Int] =
                var m = n
                var count = 0
                var result: List[Int] = List()
                while m > 0 do
                    if (m&1) == 1 then result = count :: result
                    m = m >> 1
                    count += 1
                result

            def subsetToInt(xs: List[Int]): Int =
                xs.foldRight( 0 )( (e,acc) => acc | (1 << e) )

            def nodeToSubset(node: Int): List[Int] =
                var result: List[Int] = List()
                for i <- 0 until graph.size if nextNodes(node)(i) do result = nodeToEnumeration(i) :: result
                result

            var cannotMerge = false

            val initialNode = subsetToInt(nodeToSubset(0))

            var seenNodes = Array.fill(subsetConstruction.size)(false)
            seenNodes(initialNode) = true
            var stack = List(initialNode)

            while !stack.isEmpty && !cannotMerge do
                val head = stack.head
                val subset = intToSubset(head).map( enumerationToNode(_) )
                stack = stack.tail

                if subset.isEmpty then
                    subsetConstruction(head) = LLeaf
                else
                    val constructors = subset.map(
                            i => graph(i) match
                                case Choice(role1, role2, choice12, choice21) =>
                                    if role1 == role then (role2, choice12, choice21)//role, int choice, ext choice
                                    else (role1, choice21, choice12)
                                case _ => // cannot occur
                                    (0,Map(),Map())
                            
                        )

                    val other = constructors.head._1

                    sealed trait Mode
                    object Send extends Mode
                    object Receive extends Mode
                    object SendAndReceive extends Mode

                    def tupleToMode( triple: Tuple3[Int, Map[Int,Int], Map[Int,Int]]): Mode =
                        val send = !triple._2.isEmpty
                        val receive = !triple._3.isEmpty
                        if send && receive then SendAndReceive
                        else if send then Send
                        else Receive

                    val mode = tupleToMode(constructors.head)

                    if constructors.exists( _._1 != other ) && constructors.exists( tupleToMode(_) != mode ) then
                        cannotMerge = true
                    else
                        val internalChoices = constructors.head._2.keySet
                        if constructors.exists( _._2.keySet != internalChoices ) then
                            cannotMerge = true
                        else
                            val intChoices = (for label <- internalChoices yield
                                (label,constructors.foldRight( 0 )(
                                    (xs, acc) =>
                                        subsetToInt(nodeToSubset(xs._2(label))) | acc
                                ))).toMap

                            for (_, cont) <- intChoices if !seenNodes(cont) do
                                seenNodes(cont) = true
                                stack = cont :: stack

                            val externalChoices = constructors.foldRight( Set() )(
                                (xs, acc: Set[Int]) => acc.union( xs._3.keySet )
                            )

                            val extChoices: Map[Int,Int] = (for label <- externalChoices yield
                                (label, constructors.foldRight(0)(
                                    (xs, acc) =>
                                        xs._3.get(label) match
                                            case Some(i) => subsetToInt(nodeToSubset(i)) | acc
                                            case None => acc
                                ))
                                ).toMap

                            for (_, cont) <- extChoices if !seenNodes(cont) do
                                seenNodes(cont) = true
                                stack = cont :: stack

                            subsetConstruction(head) = LChoice(other, extChoices, intChoices)
            if cannotMerge then None
            else
                //swap 0 and initialNode
                for i <- 0 until subsetConstruction.size do
                    subsetConstruction(i) match
                        case LChoice(subject, extChoices, intChoices) =>
                            val newExtChoices = extChoices.map(
                                (key, value) =>
                                    if value == 0 then (key, initialNode)
                                    else if value == initialNode then (key, 0)
                                    else (key, value)
                            )
                            val newIntChoices = intChoices.map(
                                (key, value) =>
                                    if value == 0 then (key, initialNode)
                                    else if value == initialNode then (key, 0)
                                    else (key, value)
                            )
                            subsetConstruction(i) = LChoice(subject,newExtChoices,newIntChoices)
                        case _ => ()
                val temp = subsetConstruction(0)
                subsetConstruction(0) = subsetConstruction(initialNode)
                subsetConstruction(initialNode) = temp
                Some(subsetConstruction)
        else 
            None

    def fullCoinductiveGraph(graph: Array[Node], role: Int): Option[LocalType] =
        subsetConstruction(graph, role) match
            case Some(value) => Some(graphToLocal(value))
            case None => None

    def fullCoinductive(g: GlobalType, role: Int): Option[LocalType] =
        fullCoinductiveGraph(typeToGraph(g), role)

    def projectContextGraph(proj: (Array[Node], Int) => Option[LocalType],g: GlobalType): Map[Int, Option[LocalType]] =
        val graph = typeToGraph(g)
        g.roles.map( role => (role,proj(graph, role)) ).toMap

    object Examples:

        val OAuth2 =
            Comm(0,1,Map(
                (0,
                    Comm(1,2,Map(
                        (2,
                            Comm(2,0,Map(
                                (3, End)
                            ),
                            Map())
                        )
                    ),
                    Map())
                ),
                (1,Comm(1,2,Map(
                    (4,End)
                ),Map()))
            ),Map())

        val RecursiveTwoBuyers =
            Comm(0,1,Map(
                (0,
                    Comm(0,1,Map(
                        (1,
                            Rec(0,
                                Comm(0,2,Map(
                                    (2,
                                        Comm(2,0,Map(
                                            (4,
                                                Comm(0,1,Map(
                                                    (6,End)
                                                ),
                                                Map())
                                            ),
                                            (5,
                                                RecVar(0)
                                            )
                                        ),
                                        Map())
                                    ),
                                    (3,
                                        Comm(0,1,Map(
                                            (5,End)
                                        ),
                                        Map())
                                    )
                                ),Map())
                            )
                        )
                    ),
                    Map())
                )
            ),
            Map())

        def RecursiveMapReduce(n: Int): GlobalType =
            var endResult: GlobalType = End
            for i <- n to 1 by -1 do
                endResult = Comm( 0, i, Map( (3, endResult) ), Map() )
            var contResult: GlobalType = RecVar(0)
            for i <- n to 1 by -1 do
                contResult = Comm( 0, i, Map( (0, contResult) ),Map() )
            var result: GlobalType = Comm(n+1,0,Map(
                    (2,contResult),
                    (3,endResult)
                ),
                Map()
            )
            for i <- n to 1 by -1 do
                result = Comm( i, n+1, Map( (1, result) ),Map() )
            result = Rec(0, result)
            for i <- n to 1 by -1 do
                result = Comm( 0, i, Map( (0, result) ),Map() )
            result

        def CoindRecursiveMapReduce(n: Int): GlobalType =
            var result: GlobalType = End
            for i <- n to 1 by -1 do
                result = Comm( 0, i, Map( (3, result) ), Map() )
            result = Comm(n+1,0,Map(
                    (2,RecVar(0)),
                    (3,result)
                ),
                Map()
            )
            for i <- n to 1 by -1 do
                result = Comm( i, n+1, Map( (1, result) ),Map() )
            for i <- n to 1 by -1 do
                result = Comm( 0, i, Map( (0, result) ),Map() )
            result = Rec(0, result)
            result

        def MultipartyWorkers(n: Int): GlobalType =
            def component(i : Int): GlobalType =
                Rec(0,
                    Comm(3*i+1, 3*i+2, Map(
                        (0,
                            Comm(3*i+2,3*i+3, Map(
                                (0,
                                    Comm(3*i+3,3*i+1,Map(
                                        (2, RecVar(0))
                                    ),
                                    Map())
                                )
                            ),
                            Map())
                        ),
                        (1,
                            Comm(3*i+2,3*i+3,Map(
                                (1, End)
                            ),Map())
                        )
                    ),
                    Map())
                )
            var result = component(0)
            for i <- 1 until n do result = Par(result, component(i))
            for i <- n-1 to 0 by -1 do
                result = Comm(0, 3*i+1, Map(
                    (0, result)
                ),Map())
            result

        val notWeakBalanced = Rec(0,
                        Comm(0, 1, Map(
                            (0,RecVar(0)),
                            (1,
                                Comm(2,3,Map(
                                    (0, RecVar(0))
                                ),Map())
                            )
                        ), Map())
                    )

        val sendBalOddEven =
            Comm(0,1,Map(
                (0,
                    Rec(0,
                        Comm(1,2,Map(
                            (0,
                                Comm(1,2,Map(
                                    (0,RecVar(0)),
                                    (2,
                                        Comm(2,0,Map(
                                            (0,End)
                                        ),Map())
                                    )
                                ),Map())
                            )
                        ),Map())
                    )
                ),
                (1,
                    Rec(0,
                        Comm(1,2,Map(
                            (0,
                                Comm(1,2,Map(
                                    (0,RecVar(0))
                                ),Map())
                            ),
                            (2,
                                Comm(2,0,Map(
                                    (1,End)
                                ),Map())
                            )
                        ),Map())
                    )
                )
            ),Map())

object TypingSystem:

    sealed trait BasicType
    case object BasicInt extends BasicType:
        override def toString: String = "<Int>"
    case object BasicString extends BasicType:
        override def toString: String = "<String>"
    case object BasicBool extends BasicType:
        override def toString: String = "<Bool>"
    case object BasicUnit extends BasicType:
        override def toString: String = ""

    def flattenMessage( label: Int, basic: BasicType ): Int =
        (label << 2) | (
            basic match
                case BasicInt => 0
                case BasicString => 1
                case BasicBool => 2
                case BasicUnit => 3
        )

    def raiseMessage( label: Int ): Tuple2[Int, BasicType] =
        (label >> 2,
            (label & 3) match
                case 0 => BasicInt
                case 1 => BasicString
                case 2 => BasicBool
                case _ => BasicUnit
        )

    private var labelStrings: Map[Int, String] = Map()

    private def labelToString( label: Int ): String = labelStrings.getOrElse( label, "m"++ ("'"*label) )

    def setLabels( mp: Map[Int, String] ): Unit = labelStrings = mp

    private var roleStrings: Map[Int, String] = Map()

    private def roleToString( role: Int ): String = roleStrings.getOrElse( role, "p_("++role.toString++")" )
    
    def setRoles( mp: Map[Int, String] ): Unit = roleStrings = mp

    sealed trait GlobalType
    case object End extends GlobalType:
        override def toString: String = "end"
    case class RecVar(id: Int) extends GlobalType:
        override def toString: String = "t" ++ "'"*id
    case class Rec(id: Int, cont: GlobalType) extends GlobalType:
        override def toString: String = "mu t" ++ "'"*id  ++ " . " ++ cont.toString
    case class Par(left: GlobalType, right: GlobalType) extends GlobalType:
        override def toString: String = "(\n  " ++ left.toString.replaceAll("\n","\n  ") ++ "\n||\n  " ++ right.toString.replaceAll("\n","\n  ") ++ "\n)"
    case class Comm(role1: Int, role2: Int, choice12: Map[Int, Tuple2[BasicType,GlobalType]], choice21: Map[Int, Tuple2[BasicType,GlobalType]]) extends GlobalType:
        override def toString: String =
            val roleString1 = roleToString(role1)
            val roleString2 = roleToString(role2)

            "Sum {\n" ++ (choice12.toList.map(
                (lbl,pair) =>
                    val (sort,cont) = pair
                    "  " ++ roleString1 ++ " -> " ++ roleString2 ++ " : " ++ labelToString(lbl) ++ sort.toString ++ " . " ++ cont.toString.replaceAll("\n","\n  ")
            ) ++ choice21.toList.map(
                (lbl,pair) =>
                    val (sort,cont) = pair
                    "  " ++ roleString2 ++ " -> " ++ roleString1 ++ " : " ++ labelToString(lbl) ++ sort.toString ++ " . " ++ cont.toString.replaceAll("\n","\n  ")
            )).mkString(",\n") ++ "\n}"

    def getRoles(g: GlobalType): Set[Int] =
        var set: Set[Int] = Set.empty
        def helper(g: GlobalType): Unit = g match
            case End => ()
            case RecVar(_) => ()
            case Rec(_,cont) => helper(cont)
            case Par(left, right) =>
                helper(left)
                helper(right)
            case Comm(role1,role2,m1,m2) =>
                set = set + role1
                set = set + role2
                for (_,(_,cont)) <- m1 do helper(cont)
                for (_,(_,cont)) <- m2 do helper(cont)
        helper(g)
        set

    def flattenGlobal( g: GlobalType ): Types.GlobalType =
        g match
            case End => Types.End
            case RecVar(id) => Types.RecVar(id)
            case Rec(id,cont) => Types.Rec(id, flattenGlobal(cont))
            case Par(left,right) => Types.Par(flattenGlobal(left), flattenGlobal(right))
            case Comm(role1, role2, choices12, choices21) =>
                Types.Comm(role1,role2,
                    choices12.map( triple => (flattenMessage(triple._1,triple._2._1), flattenGlobal(triple._2._2)) ),
                    choices21.map( triple => (flattenMessage(triple._1,triple._2._1), flattenGlobal(triple._2._2)) )
                )

    def project( proj: Types.GlobalType => Map[Int,Option[Types.LocalType]], g: GlobalType ): Option[Map[Int, Types.LocalType]] =
        var fail = false
        val result = proj( flattenGlobal(g) ).view.mapValues(
            x => x match
                case None =>
                    fail = true
                    Types.LEnd
                case Some(t) =>
                    t
        ).toMap
        if fail then None
        else
            Some(result)

    def typeInferExpr( env: Map[Int, BasicType], e: Calculus.Expression ): Option[BasicType] =
        e match
            case Calculus.IntValue(_) => Some(BasicInt)
            case Calculus.BoolValue(_) => Some(BasicBool)
            case Calculus.UnitValue => Some(BasicUnit)
            case Calculus.StringValue(_) => Some(BasicString)
            case Calculus.ExprVar( id ) => env.get(id)
            case Calculus.ExprEq( left, right ) =>
                if typeInferExpr(env,left) != None && typeInferExpr(env,right) != None then Some(BasicBool)
                else None
            case Calculus.ExprLeq( left, right ) =>
                if typeInferExpr(env,left) == Some(BasicInt) && typeInferExpr(env,right) == Some(BasicInt) then Some(BasicBool)
                else None
            case Calculus.ExprAdd( left, right ) =>
                if typeInferExpr(env,left) == Some(BasicInt) && typeInferExpr(env,right) == Some(BasicInt) then Some(BasicInt)
                else None
            case Calculus.ExprSub( left, right ) =>
                if typeInferExpr(env,left) == Some(BasicInt) && typeInferExpr(env,right) == Some(BasicInt) then Some(BasicInt)
                else None
            case Calculus.ExprNeg( e2 ) =>
                val res = typeInferExpr(env,e2)
                if res == Some(BasicInt) || res == Some(BasicBool) then res
                else None

    def findRedPaths( p: Calculus.Process, id: Int ): Set[ List[Tuple2[Int,Either[Int,Int]]] ] =
        //list of labels on paths from p to X_id
        //Left is send, Right is receive
        p match
            case Calculus.VarProc(id2) =>
                if id2 == id then Set(List())
                else Set()
            case Calculus.CondProc(_, l, r) => findRedPaths(l,id) ++ findRedPaths(r,id)
            case Calculus.RecProc(id2, cont) =>
                if id == id2 then Set()
                else findRedPaths(cont,id)
            case Calculus.SumProc(subject, extChoices, intChoices) =>
                var res: Set[List[Tuple2[Int,Either[Int,Int]]]] = Set()
                for triple <- extChoices do
                    res = res ++ findRedPaths( triple._2._2, id ).map(
                            xs => (subject, Right(triple._1)) :: xs
                        )
                for triple <- intChoices do
                    res = res ++ findRedPaths( triple._2._2, id ).map(
                            xs => (subject, Left(triple._1)) :: xs
                        )
                res
            case _ => Set()

    def typeCheckProc( exprEnv: Map[Int, BasicType], procEnv: Map[Int, Tuple2[Int,Array[Types.LNode]]], p: Calculus.Process, t: Tuple2[Int,Array[Types.LNode]]): Boolean =
        p match
            case Calculus.NilProc => t._2( t._1 ) == Types.LLeaf
            case Calculus.VarProc(id) => procEnv.get(id) match
                case None => false
                case Some(t2) => Types.subtype(t2, t)
            case Calculus.CondProc(e, trueProc, falseProc) =>
                typeInferExpr( exprEnv, e ) == Some(BasicBool) && typeCheckProc(exprEnv,procEnv,trueProc,t) && typeCheckProc(exprEnv,procEnv,falseProc,t)
            case Calculus.SumProc(subject,extChoices,intChoices) => t._2( t._1 ) match
                case Types.LChoice(subject2, extChoices2, intChoices2) =>
                    subject == subject2 && extChoices.isEmpty == extChoices2.isEmpty && intChoices.isEmpty == intChoices2.isEmpty &&
                    extChoices2.forall(
                        pair =>
                            val (label,basic) = raiseMessage(pair._1)
                            val cont = pair._2
                            extChoices.get(label) match
                                case None => false
                                case Some(contPair) => typeCheckProc(exprEnv.updated(contPair._1,basic),procEnv, contPair._2,(cont, t._2))
                    ) &&
                    intChoices.forall(
                        triple =>
                            val label = triple._1
                            val expr = triple._2._1
                            val contProc = triple._2._2
                            typeInferExpr(exprEnv, expr) match
                                case None => false
                                case Some(basic) =>
                                    val lbl = flattenMessage(label, basic)
                                    intChoices2.get(lbl) match
                                        case None => false
                                        case Some(cont) =>
                                            typeCheckProc(exprEnv,procEnv,contProc,(cont, t._2))
                    )
                case _ => false
            case Calculus.RecProc(id, cont) =>
                //find the set of reduction labels to occurences of id
                val paths = findRedPaths( cont, id )
                //let tset be the closure of {t} under these reductions
                var tSet = Array.fill( t._2.size )(false)
                tSet(t._1) = true
                var stack = (for vec <- paths yield (t._1, vec)).toList
                while !stack.isEmpty do
                    val head = stack.head
                    stack = stack.tail
                    var cNode = head._1
                    var path = head._2
                    var break = false
                    while !path.isEmpty && !break do
                        t._2(cNode) match
                            case Types.LChoice(subject, extChoices, intChoices) =>
                                if path.head._1 == subject then
                                    path.head._2 match
                                        case Left(sendLabel) =>
                                            val possibleFlat = List(BasicInt, BasicBool, BasicString, BasicUnit).map( flattenMessage(sendLabel, _) )
                                            possibleFlat.map( intChoices.get ).find( _ != None ) match
                                                case Some( Some(cont) ) =>
                                                    path = path.tail
                                                    cNode = cont
                                                case _ => break = true
                                        case Right(recvLabel) =>
                                            val possibleFlat = List(BasicInt, BasicBool, BasicString, BasicUnit).map( flattenMessage(recvLabel, _) )
                                            possibleFlat.map( extChoices.get ).find( _ != None ) match
                                                case Some( Some(cont) ) =>
                                                    path = path.tail
                                                    cNode = cont
                                                case _ => break = true
                                else
                                    break = true
                            case _ =>
                                break = true
                    if path.isEmpty && !tSet(cNode) then
                        tSet(cNode) = true
                        stack = (for vec <- paths yield (cNode, vec)).toList ++ stack
                //let t' = inf tset
                Types.localInf( (for i <- 0 until tSet.size if tSet(i) yield i).toSet, t._2 ) match
                    case None =>
                        false
                    case Some(inf) =>
                        typeCheckProc(exprEnv,procEnv.updated( id, (0,inf) ), cont, (0,inf))
                //check if gamma, X_id |- cont : t'

    def typeCheck( proj: Types.GlobalType => Map[Int,Option[Types.LocalType]], session: Map[Int, Calculus.Process], g: GlobalType ): Boolean =
        getRoles(g).subsetOf( session.keySet ) && ( project( proj, g ) match
            case None => false
            case Some(ctx) =>
                session.forall(
                pair =>
                    val role = pair._1
                    val proc = pair._2
                    ctx.get(role) match
                        case None =>typeCheckProc( Map(), Map(), proc, (0, Array(Types.LLeaf)) )
                        case Some(t) =>typeCheckProc( Map(), Map(), proc, (0,Types.localToGraph(t)) )
            ) )

    object Examples:

        //s = 0, c = 1, a = 2
        //Login = 0, Cancel = 1, Password = 2, Auth = 3, Quit = 4
        val OAuth2 =
            Comm(0,1,Map(
                (0,
                    (BasicUnit,Comm(1,2,Map(
                        (2,
                            (BasicString,Comm(2,0,Map(
                                (3, (BasicBool,End))
                            ),
                            Map()))
                        )
                    ),
                    Map()))
                ),
                (1,(BasicUnit,Comm(1,2,Map(
                    (4,(BasicUnit,End))
                ),Map())))
            ),Map())

        // a = 0, s = 1, b = 2
        // Query = 0
        // Price = 1
        // Split = 2
        // Yes = 4
        // Buy = 6
        // Cancel = 3
        // No = 5
        val RecursiveTwoBuyers =
            Comm(0,1,Map(
                (0,
                    (BasicString,Comm(1,0,Map(
                        (1,
                            (BasicInt,Rec(0,
                                Comm(0,2,Map(
                                    (2,
                                        (BasicInt,Comm(2,0,Map(
                                            (4,
                                                (BasicUnit,Comm(0,1,Map(
                                                    (6,(BasicUnit,End))
                                                ),
                                                Map()))
                                            ),
                                            (5,
                                                (BasicUnit,RecVar(0))
                                            )
                                        ),
                                        Map()))
                                    ),
                                    (3,
                                        (BasicUnit,Comm(0,1,Map(
                                            (5,(BasicUnit,End))
                                        ),
                                        Map()))
                                    )
                                ),Map())
                            ))
                        )
                    ),
                    Map()))
                )
            ),
            Map())

        def RecursiveMapReduce(n: Int): GlobalType =
            //0 = m, n+1 = r, i = worker_i
            //0 = Datum, 1 = Result, 2 = continue, 3 = stop
            var endResult: GlobalType = End
            for i <- n to 1 by -1 do
                endResult = Comm( 0, i, Map( (3, (BasicUnit, endResult)) ), Map() )
            var contResult: GlobalType = RecVar(0)
            for i <- n to 1 by -1 do
                contResult = Comm( 0, i, Map( (0, (BasicInt,contResult)) ),Map() )
            var result: GlobalType = Comm(n+1,0,Map(
                    (2,(BasicInt,contResult)),
                    (3,(BasicUnit,endResult))
                ),
                Map()
            )
            for i <- n to 1 by -1 do
                result = Comm( i, n+1, Map( (1, (BasicInt,result)) ),Map() )
            result = Rec(0, result)
            for i <- n to 1 by -1 do
                result = Comm( 0, i, Map( (0, (BasicInt,result)) ),Map() )
            result

        def CoindRecursiveMapReduce(n: Int): GlobalType =
            var result: GlobalType = End
            for i <- n to 1 by -1 do
                result = Comm( 0, i, Map( (3, (BasicUnit,result)) ), Map() )
            result = Comm(n+1,0,Map(
                    (2,(BasicInt,RecVar(0))),
                    (3,(BasicUnit,result))
                ),
                Map()
            )
            for i <- n to 1 by -1 do
                result = Comm( i, n+1, Map( (1, (BasicInt,result)) ),Map() )
            for i <- n to 1 by -1 do
                result = Comm( 0, i, Map( (0, (BasicInt,result)) ),Map() )
            result = Rec(0, result)
            result

        def MultipartyWorkers(n: Int): GlobalType =
            def component(i : Int): GlobalType =
                Rec(0,
                    Comm(3*i+1, 3*i+2, Map(
                        (0,
                            (BasicInt,Comm(3*i+2,3*i+3, Map(
                                (0,
                                    (BasicInt,Comm(3*i+3,3*i+1,Map(
                                        (1, (BasicInt,RecVar(0)))
                                    ),
                                    Map())
                                ))
                            ),
                            Map())
                        )),
                        (2,
                            (BasicUnit,Comm(3*i+2,3*i+3,Map(
                                (2, (BasicUnit,End))
                            ),Map()))
                        )
                    ),
                    Map())
                )
            var result = component(0)
            for i <- 1 until n do result = Par(result, component(i))
            for i <- n-1 to 0 by -1 do
                result = Comm(0, 3*i+1, Map(
                    (0, (BasicInt,result))
                ),Map())
            result

        val sendBalOddEven =
            Comm(0,1,Map(
                (0,
                    (BasicUnit,Rec(0,
                        Comm(1,2,Map(
                            (0,
                                (BasicUnit,Comm(1,2,Map(
                                    (0,(BasicUnit,RecVar(0))),
                                    (2,
                                        (BasicUnit,Comm(2,0,Map(
                                            (0,(BasicUnit,End))
                                        ),Map()))
                                    )
                                ),Map())
                            ))
                        ),Map())
                    )
                )),
                (1,
                    (BasicUnit,Rec(0,
                        Comm(1,2,Map(
                            (0,
                                (BasicUnit,Comm(1,2,Map(
                                    (0,(BasicUnit,RecVar(0)))
                                ),Map()))
                            ),
                            (2,
                                (BasicUnit,Comm(2,0,Map(
                                    (1,(BasicUnit,End))
                                ),Map())
                            ))
                        ),Map())
                    )
                ))
            ),Map())

        val TwoClients = Rec(0,
            Comm(0,1,
            Map(
                (
                    0,(
                        BasicString,
                        Comm(1,0,Map(
                            (
                                1,(BasicString,RecVar(0))
                            )
                        ),Map())
                    )
                )
            ),
            Map(
                (
                    0,(
                        BasicString,
                        Comm(0,1,Map(
                            (
                                1,(BasicString,RecVar(0))
                            )
                        ),Map())
                    )
                )
            )
            )
        )

        val Timeout = Comm(0,1,
            Map(
                (
                    1,
                    (
                        BasicUnit,
                        Comm(0,2,Map(
                            (
                                2,
                                (
                                    BasicUnit,
                                    Comm(1,2,Map(
                                        (
                                            3,
                                            (
                                                BasicUnit,
                                                Comm(1,0,Map(
                                                    (
                                                        4,
                                                        (
                                                            BasicUnit,
                                                            Comm(2,0,Map(
                                                                (5,(BasicUnit,End))
                                                            ),Map())
                                                        )
                                                    )
                                                ),Map())
                                            )
                                        )
                                    ),Map())
                                )
                            )
                        ),Map())
                    )
                )
            ),
            Map(
                (
                    6,
                    (
                        BasicUnit,
                        Comm(0,2,Map(
                            (
                                7,
                                (BasicUnit, End)
                            )
                        ),Map())
                    )
                )
            )
        )

/*
object Main:
    def main(args: Array[String]): Unit =

        val exampleGlobals = List(
            ("OAuth2", TypingSystem.Examples.OAuth2, Calculus.Examples.OAuth2Labels, Calculus.Examples.OAuth2Roles),
            ("RecursiveTwo-Buyers", TypingSystem.Examples.RecursiveTwoBuyers, Calculus.Examples.RecursiveTwoBuyersLabels, Calculus.Examples.RecursiveTwoBuyersRoles),
            ("RecursiveMapReduce2", TypingSystem.Examples.RecursiveMapReduce(2), Calculus.Examples.RecursiveMapReduceLabels, Calculus.Examples.RecursiveMapReduceRoles(2)),
            ("RecursiveMapReduce3", TypingSystem.Examples.RecursiveMapReduce(3), Calculus.Examples.RecursiveMapReduceLabels, Calculus.Examples.RecursiveMapReduceRoles(3)),
            ("CoinductiveRecursiveMapReduce2", TypingSystem.Examples.CoindRecursiveMapReduce(2), Calculus.Examples.RecursiveMapReduceLabels, Calculus.Examples.RecursiveMapReduceRoles(2)),
            ("IndependentMultipartyWorkers2", TypingSystem.Examples.MultipartyWorkers(2), Calculus.Examples.MultipartyWorkersLabels, Calculus.Examples.MultipartyWorkersRoles(2)),
            ("IndependentMultipartyWorkers3", TypingSystem.Examples.MultipartyWorkers(3), Calculus.Examples.MultipartyWorkersLabels, Calculus.Examples.MultipartyWorkersRoles(3)),
            ("SendBalancedOddEven", TypingSystem.Examples.sendBalOddEven, Calculus.Examples.sendBalOddEvenLabels, Calculus.Examples.sendBalOddEvenRoles),
            ("TwoClients", TypingSystem.Examples.TwoClients, Calculus.Examples.TwoClientsLabels, Calculus.Examples.TwoClientsRoles),
            ("Timeout", TypingSystem.Examples.Timeout, Calculus.Examples.TimeoutLabels, Calculus.Examples.TimeoutRoles)
        )

        for (str, g, labs, roles) <- exampleGlobals do
            TypingSystem.setLabels(labs)
            TypingSystem.setRoles(roles)
            val fileWriter = new FileWriter(new File("examples/"++str++".global"))
            fileWriter.write(g.toString)
            fileWriter.close()

        val exampleProcs = List(
            ("OAuth2", Calculus.Examples.OAuth2, Calculus.Examples.OAuth2Labels, Calculus.Examples.OAuth2Roles),
            ("RecursiveTwo-Buyers", Calculus.Examples.RecursiveTwoBuyersOne, Calculus.Examples.RecursiveTwoBuyersLabels, Calculus.Examples.RecursiveTwoBuyersRoles),
            ("RecursiveTwo-BuyersAlt", Calculus.Examples.RecursiveTwoBuyersTwo, Calculus.Examples.RecursiveTwoBuyersLabels, Calculus.Examples.RecursiveTwoBuyersRoles),
            ("RecursiveMapReduce2", Calculus.Examples.RecursiveMapReduce(2), Calculus.Examples.RecursiveMapReduceLabels, Calculus.Examples.RecursiveMapReduceRoles(2)),
            ("RecursiveMapReduce3", Calculus.Examples.RecursiveMapReduce(3), Calculus.Examples.RecursiveMapReduceLabels, Calculus.Examples.RecursiveMapReduceRoles(3)),
            ("IndependentMultipartyWorkers2", Calculus.Examples.MultipartyWorkers(2), Calculus.Examples.MultipartyWorkersLabels, Calculus.Examples.MultipartyWorkersRoles(2)),
            ("IndependentMultipartyWorkers3", Calculus.Examples.MultipartyWorkers(3), Calculus.Examples.MultipartyWorkersLabels, Calculus.Examples.MultipartyWorkersRoles(3)),
            ("SendBalancedOddEven", Calculus.Examples.sendBalOddEven, Calculus.Examples.sendBalOddEvenLabels, Calculus.Examples.sendBalOddEvenRoles),
            ("TwoClients", Calculus.Examples.TwoClients, Calculus.Examples.TwoClientsLabels, Calculus.Examples.TwoClientsRoles),
            ("Timeout", Calculus.Examples.Timeout, Calculus.Examples.TimeoutLabels, Calculus.Examples.TimeoutRoles)
        )

        for (str, m, labs, roles) <- exampleProcs do
            Calculus.setLabels(labs)
            Calculus.setRoles(roles)
            val fileWriter = new FileWriter(new File("examples/"++str++".session"))
            fileWriter.write(m.map( (role, proc) => roles.getOrElse(role, "p_"++role.toString) ++ " : " ++ proc.toString ).mkString(",\n") )
            fileWriter.close()

        /*
        val projections = List(
            ("plain coinductive", (g => Types.projectContextGraph(Types.plainCoinductiveGraph, g))),
            ("full coinductive",(g => Types.projectContextGraph(Types.fullCoinductiveGraph, g))),
            ("plain inductive", (g => Types.projectContextAnnot(Types.plainInductiveAnnot, g))),
            ("full inductive",(g => Types.projectContextAnnot(Types.fullInductiveAnnot, g)))
        )

        val exampleProcs = List(
            ("OAuth2 Fragment", Calculus.Examples.OAuth2, Calculus.Examples.OAuth2Labels, Calculus.Examples.OAuth2Roles),
            ("Recursive Two-Buyers - 1", Calculus.Examples.RecursiveTwoBuyersOne, Calculus.Examples.RecursiveTwoBuyersLabels, Calculus.Examples.RecursiveTwoBuyersRoles),
            ("Recursive Two-Buyers - 2", Calculus.Examples.RecursiveTwoBuyersTwo, Calculus.Examples.RecursiveTwoBuyersLabels, Calculus.Examples.RecursiveTwoBuyersRoles),
            ("Recursive Map/Reduce (n=2)", Calculus.Examples.RecursiveMapReduce(2), Calculus.Examples.RecursiveMapReduceLabels, Calculus.Examples.RecursiveMapReduceRoles(2)),
            ("Recursive Map/Reduce (n=3)", Calculus.Examples.RecursiveMapReduce(3), Calculus.Examples.RecursiveMapReduceLabels, Calculus.Examples.RecursiveMapReduceRoles(3)),
            ("Independent Multiparty Workers (n=2)", Calculus.Examples.MultipartyWorkers(2), Calculus.Examples.MultipartyWorkersLabels, Calculus.Examples.MultipartyWorkersRoles(2)),
            ("Independent Multiparty Workers (n=3)", Calculus.Examples.MultipartyWorkers(3), Calculus.Examples.MultipartyWorkersLabels, Calculus.Examples.MultipartyWorkersRoles(3)),
            ("Send Balanced Odd Even", Calculus.Examples.sendBalOddEven, Calculus.Examples.sendBalOddEvenLabels, Calculus.Examples.sendBalOddEvenRoles),
            ("Two Clients", Calculus.Examples.TwoClients, Calculus.Examples.TwoClientsLabels, Calculus.Examples.TwoClientsRoles),
            ("Timeout", Calculus.Examples.Timeout, Calculus.Examples.TimeoutLabels, Calculus.Examples.TimeoutRoles)
        )

        val exampleGlobals = List(
            ("OAuth2 Fragment", TypingSystem.Examples.OAuth2),
            ("Recursive Two-Buyers", TypingSystem.Examples.RecursiveTwoBuyers),
            ("Recursive Map/Reduce (n=2)", TypingSystem.Examples.RecursiveMapReduce(2)),
            ("Recursive Map/Reduce (n=3)", TypingSystem.Examples.RecursiveMapReduce(3)),
            ("Coinductive Recursive Map/Reduce (n=2)", TypingSystem.Examples.CoindRecursiveMapReduce(2)),
            ("Independent Multiparty Workers (n=2)", TypingSystem.Examples.MultipartyWorkers(2)),
            ("Independent Multiparty Workers (n=3)", TypingSystem.Examples.MultipartyWorkers(3)),
            ("Send Balanced Odd Even", TypingSystem.Examples.sendBalOddEven),
            ("Two Clients", TypingSystem.Examples.TwoClients),
            ("Timeout", TypingSystem.Examples.Timeout)
        )

        if args.size < 2 then println("Two arguments required (Example Session Number, Example Global Type Number)")
        else if !(0 until exampleProcs.size).map(_.toString).contains(args(0)) then println("Argument 1 must be integer between 0 and "++(exampleProcs.size-1).toString)
        else if !(0 until exampleGlobals.size).map(_.toString).contains(args(1)) then println("Argument 2 must be integer between 0 and "++(exampleGlobals.size-1).toString)
        else
            val (exName, m, l, r) = exampleProcs( args(0).toInt )
            val (exNameG, g) = exampleGlobals( args(1).toInt )

            println("Example Session: "++exName)
            println("Session:")
            Calculus.setLabels(l)
            Calculus.setRoles(r)
            TypingSystem.setLabels(l)
            TypingSystem.setRoles(r)
            println( "{\n" ++ m.map( (role, proc) => r.getOrElse(role, "p("++role.toString++")") ++ " : " ++ proc.toString ).mkString(",\n") ++ "\n}" )
            println("Example Global: "++exNameG)
            println("Global:")
            println(g)
            for (projName, proj) <- projections do
                println("Projection : "++projName)
                if TypingSystem.typeCheck(proj, m, g) then
                    println("Success")
                else
                    println("Failure")
        */
*/