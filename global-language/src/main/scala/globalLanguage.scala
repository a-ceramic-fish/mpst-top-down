package algorithm

import scala.collection.mutable.{Set as MSet}
import scala.collection.mutable.{Map as MMap}
import scala.collection.immutable.Map
import scala.collection.mutable.Queue

/** Namespace for global types. */
object Types:
    
    /** Global Type trait */
    sealed trait GlobalType:
        /** Size of global type.
          * @return number of nodes in the type graph of the global type.
          */
        def size: Int

        /** Roles of global type.
          * @return set of roles, represented as integers, occurring in the global type.
          */
        def roles: Set[Int]

    case object End extends GlobalType:
        def size: Int = 1
        def roles: Set[Int] = Set.empty
    case class RecVar(id: Int) extends GlobalType:
        def size: Int = 0
        def roles: Set[Int] = Set.empty

    case class Rec(id: Int, cont: GlobalType) extends GlobalType:
        def size: Int = cont.size
        def roles: Set[Int] = cont.roles

    case class Par(left: GlobalType, right: GlobalType) extends GlobalType:
        def size: Int = 1 + left.size + right.size
        def roles: Set[Int] = left.roles.union(right.roles)

    case class Comm(source: Int, dest: Int, choices: Map[Int, GlobalType]) extends GlobalType:
        def size: Int = choices.foldRight(1)( _._2.size + _ )
        def roles: Set[Int] = choices.foldRight(Set(source,dest))( _._2.roles.union(_) )

    /** Node trait for type graphs */
    sealed trait Node

    object Empty extends Node

    object Leaf extends Node

    case class Parallel(left: Int, right: Int) extends Node

    case class PParallel(left: Int) extends Node

    case class Choice(source: Int, dest: Int, choices: List[Tuple2[Int,Int]]) extends Node

    /** Removes recursion constructors from the head of a global type.
      * @param g is the GlobalType to be 'stripped'.
      * @return (g2, xs) where g2 is the continuation of g having removed recursions at the head and xs is the list of recursive variable that where removed.
      */
    private def strip(g: GlobalType): Tuple2[GlobalType, List[Int]] =
        g match
            case Rec(id, cont) =>
                val res = strip(cont)
                (res._1,id :: res._2)
            case _ => (g,List())

    /** Converts a closed and well-formed global type to a type graph.
      * @param g is the closed and well-formed global type.
      * @return is the type graph where index 0 represents g.
      */
    def typeToGraph(g: GlobalType): Array[Node] =

        sealed trait StackCommands
        case class Handle(global: GlobalType, parent: Int, lbl: Int) extends StackCommands
        case class Remove(id: Int) extends StackCommands
        case class Recall(id: Int, ref: Int) extends StackCommands

        var graph: Array[Node] = Array.fill(g.size)(Empty)
        var count: Int = 0
        var stack: List[StackCommands] = List(Handle(g, -1, -1))

        var recMap: MMap[Int, Int] = MMap.empty

        def linkParent(id: Int, parentId: Int, lbl: Int): Unit =
            if parentId != -1 then
                graph(parentId) match
                    case PParallel(left) => graph(parentId) = Parallel(left, id)
                    case Choice(source, dest, choices) => graph(parentId) = Choice(source, dest, (lbl,id) :: choices)
                    case _ => graph(parentId) = PParallel(id)

        while !stack.isEmpty do
            val command = stack.head
            stack = stack.tail
            command match
                case Remove(id) => recMap.remove(id)
                case Recall(id, ref) => recMap.put(id, ref)
                case Handle(global, parent,lbl) =>
                    val (glb,vars) = strip(global)
                    glb match
                        case End =>
                            graph(count) = Leaf
                            linkParent(count, parent,lbl)
                            count += 1
                        case Par(left, right) =>
                            linkParent(count, parent, lbl)
                            stack = Handle(left, count,-1) :: Handle(right, count,-1) :: stack
                            count += 1
                        case RecVar(id) =>
                            linkParent(recMap(id),parent,lbl)
                        case Comm(source, dest, choices) =>
                            graph(count) = Choice(source, dest, List())
                            linkParent(count, parent,lbl)
                            for id <- vars do
                                recMap.put(id, count) match
                                    case None => stack = Remove(id) :: stack
                                    case Some(oldId) => stack = Recall(id, oldId) :: stack
                            for (lbl,cont) <- choices do
                                stack = Handle(cont, count,lbl) :: stack
                            count += 1
                        case Rec(id, cont) => ()
        graph

    /** Inverts the edges of a type graph.
      * @param graph is the type graph to be inverted.
      * @return is the inverted graph where node i has adjacent nodes given in index i of the array.
      */
    def invertGraph(graph: Array[Node]): Array[List[Int]] =
        var invert: Array[List[Int]] = Array.fill(graph.size)(List.empty)
        for i <- 0 until graph.size do
            graph(i) match
                case Parallel(left, right) =>
                    invert(left) = i :: invert(left)
                    invert(right) = i :: invert(right)
                case Choice(source, dest, choices) =>
                    for j <- choices do
                        invert(j._2) = i :: invert(j._2)
                case _ => ()
        invert

    /** Determines the subgraph of a type graph of nodes that can reach a node containing a specified role.
      * @param graph is the type graph.
      * @param role is the role.
      * @return is a subgraph mask for graph.
      */
    def roleSubgraph(graph: Array[Node], role: Int): Array[Boolean] =
        var subgraph: Array[Boolean] = Array.fill(graph.size)(false)
        val invert: Array[List[Int]] = invertGraph(graph)
        var containsRole: List[Int] = List.empty
        for i <- 0 until graph.size do
            graph(i) match
                case Choice(source, dest, _) =>
                    if source == role || dest == role then
                        containsRole = i :: containsRole
                        subgraph(i) = true
                case _ => ()
        var stack = containsRole
        while !stack.isEmpty do
            val adj = invert(stack.head)
            stack = stack.tail
            for i <- adj if !subgraph(i) do
                subgraph(i) = true
                stack = i :: stack
        subgraph

    /** Message class.
      * These are the elements of the language alphabet.
      */
    case class Message(source: Int, dest: Int, label: Int)

    /** Determines which global types, represented by nodes in a type graph, can make a specified transition.
      * @param graph is the type graph.
      * @param m is the transition label.
      * @return is a subgraph mask.
      */
    def transition(graph: Array[Node], m: Message): Array[Boolean] =
        val invert = invertGraph(graph)
        var active: Array[Boolean] = Array.fill(graph.size)(false)
        var stack: List[Int] = List.empty
        for i <- 0 until graph.size do
            graph(i) match
                case Choice(source, dest, choices) =>
                    if source == m.source && dest == m.dest && choices.exists( _._1 == m.label ) then
                        active(i) = true
                        stack = i :: stack
                case _ => ()
        while !stack.isEmpty do
            val node = stack.head
            stack = stack.tail
            for i <- invert(node) if !active(i) do
                graph(i) match
                    case Choice(source, dest, choices) =>
                        if source != m.source && dest != m.dest then
                            active(i) = true
                            stack = i :: stack
                    case _ =>
                        active(i) = true
                        stack = i :: stack
        active

    /** Determines if a word is in the trace of a global type.
      * @param g is the closed and well-formed global type.
      * @param w is the word.
      * @return the truth value of w in Tr(g).
      */
    def inTrace(g: GlobalType, w: Array[Message]): Boolean =
        val graph = typeToGraph(g)
        // 0 is g
        val transitions =
            w.toSet.map( m => (m,transition(graph, m)) ).toMap
        val graphRoles =
            g.roles.map( role => (role, roleSubgraph(graph, role))).toMap

        var mask = Array.fill(w.size)(true)
        def inTraceMask(node: Int, left: Int, right: Int): Boolean =
            //is w[left..right-1] * mask in the trace of node?

            //if w[left..right-1] * mask is empty, then yes
            (left until right).find( mask(_) ) match
                case None =>
                    // empty so in trace
                    true
                case Some(index) =>
                    if
                        transitions(w(index))(node)
                    then
                        //first message can be sent at this node
                        //it is parallel or choice
                        graph(node) match
                            case Parallel(leftNode, rightNode) =>
                                //hide messages with participants in right branch
                                val rightRoles = graphRoles.filter( pair => pair._2(rightNode) ).keySet
                                var hidden: List[Int] = List.empty
                                for
                                    i <- left until right
                                    if mask(i) && ( rightRoles.contains(w(i).dest) || rightRoles.contains(w(i).source) )
                                do
                                    mask(i) = false
                                    hidden = i :: hidden
                                val resLeft = inTraceMask(leftNode, left, right)
                                var hidden2: List[Int] = List.empty
                                for i <- left until right if mask(i) do
                                    mask(i) = false
                                    hidden2 = i :: hidden2
                                for i <- hidden do mask(i) = true
                                //delete hidden
                                hidden = List.empty
                                val resRight = inTraceMask(rightNode, left, right)
                                for i <- hidden2 do mask(i) = true
                                resLeft && resRight
                            case Choice(source, dest, choices) =>
                                var mid = left
                                while
                                    mid < right &&
                                    (
                                        Set(w(mid).source, w(mid).dest).intersect(
                                        Set(source, dest)
                                        ).isEmpty ||
                                        !mask(mid)
                                    )
                                do mid += 1
                                val preResult =
                                    choices.map(_._2).forall(inTraceMask(_, left, mid))
                                if
                                    mid == right
                                then
                                    preResult
                                else
                                    if
                                        source != w(mid).source || dest != w(mid).dest
                                    then
                                        false
                                    else
                                        choices.find(
                                            pair => pair._1 == w(mid).label
                                        ) match
                                            case None => false
                                            case Some((_,cont)) =>
                                                mask(mid) = false
                                                val postResult = inTraceMask(cont, left, right)
                                                mask(mid) = true
                                                preResult && postResult
                            case _ => false
                    else
                        //first message cannot be sent at this node
                        false
        inTraceMask(0, 0, w.size)

    /** Namespace for examples.
      * Depreciated in favour of example files.
      */
    object Examples:
        //language (0->1:0+0->1:1)* | (2->3:2)*
        //exponential time to decide (2->3:2)^n
        val g1 = Rec(0,
            Comm(0,1,Map(
                (0,
                    Comm(2,3,Map((2,RecVar(0))))
                ),
                (1,
                    Comm(2,3,Map((2,RecVar(0))))
                )
            )
            )
        )

        //language (0->1:0+0->1:1)* | (2->3:2)*
        //linear time to decide inclusion
        val g2 = Par( Rec(0,Comm(0,1,Map( (0,RecVar(0)), (1,RecVar(0)) ))), Rec(0,Comm(2,3,Map((2,RecVar(0))))) )

        def w1(n: Int) = (for _ <- 0 until n yield Message(2,3,2)).toArray

        val g3 =
            Par(
                Rec(0,
                    Comm(0,1,Map(
                        (0,
                            Comm(2,3, Map((2,RecVar(0))))
                        ),
                        (1,
                            Comm(2,3, Map((2,RecVar(0)),(3,RecVar(0))))
                        )
                    ))
                ),
                Rec(0,
                    Comm(4,5,Map(
                        (0,
                            Comm(6,7, Map((2,RecVar(0))))
                        ),
                        (1,
                            Comm(6,7, Map((2,RecVar(0)),(3,RecVar(0))))
                        )
                    ))
                )
            )

        def w2(n: Int) =
            Array.tabulate(4*n)(
                i =>
                    if i < n then
                        Message(0,1,1)
                    else if i < 2*n then
                        Message(4,5,1)
                    else if i < 3*n then
                        Message(2,3,3)
                    else
                        Message(6,7,3)
            )

        def w3(n: Int) =
            Array.tabulate(4*n+1)(
                i =>
                    if i < n then
                        Message(0,1,1)
                    else if i < 2*n then
                        Message(4,5,1)
                    else if i < 3*n then
                        Message(2,3,3)
                    else
                        Message(6,7,3)
            )

        def w4(n: Int) =
            Array.tabulate(4*n+1)(
                i =>
                    if i < n then
                        Message(0,1,1)
                    else if i < 2*n then
                        Message(4,5,1)
                    else if i < 3*n+1 then
                        Message(2,3,3)
                    else
                        Message(6,7,3)
            )

def check(global: Types.GlobalType, word: Array[Types.Message]): Unit =
    if Types.inTrace(global, word) then println("w is in Tr(G)")
    else println("w is not in Tr(G)")

/*
object Main:
    def main(args: Array[String]): Unit =
        println(Types.inTrace(Types.Examples.g1, Types.Examples.w1(args(0).toInt)))
        println(Types.inTrace(Types.Examples.g2, Types.Examples.w1(args(1).toInt)))
        println(Types.inTrace(Types.Examples.g3, Types.Examples.w2(args(2).toInt)))
        println(Types.inTrace(Types.Examples.g3, Types.Examples.w3(args(3).toInt)))
        println(Types.inTrace(Types.Examples.g3, Types.Examples.w4(args(4).toInt)))
*/