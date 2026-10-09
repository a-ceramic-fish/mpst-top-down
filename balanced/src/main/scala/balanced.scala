package algorithm

import scala.collection.mutable.{Set as MSet}
import scala.collection.mutable.{Map as MMap}
import scala.collection.immutable.Map
import scala.collection.mutable.Queue
import java.io.{FileWriter,File}

/** Namespace for types and their algorithms */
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
        override def toString: String = "end"

    case class RecVar(id: Int) extends GlobalType:
        def size: Int = 0
        def roles: Set[Int] = Set.empty
        override def toString: String = "t" ++ ("'"*id)

    case class Rec(id: Int, cont: GlobalType) extends GlobalType:
        def size: Int = cont.size
        def roles: Set[Int] = cont.roles
        override def toString: String = "mu " ++ "t" ++ ("'"*id) ++ " . " ++ cont.toString

    case class Par(left: GlobalType, right: GlobalType) extends GlobalType:
        def size: Int = 1 + left.size + right.size
        def roles: Set[Int] = left.roles.union(right.roles)
        override def toString: String = "( " ++ left.toString ++ " || " ++ right.toString ++  " )"

    case class Comm(source: Int, dest: Int, choices: Map[Int, GlobalType]) extends GlobalType:
        def size: Int = choices.foldRight(1)( _._2.size + _ )
        def roles: Set[Int] = choices.foldRight(Set(source,dest))( _._2.roles.union(_) )
        override def toString: String = "@ " ++ "p_" ++ source.toString ++ " -> " ++ "p_" ++ dest.toString ++ ":{" ++ choices.map(
             (lbl, cont) => "\n  m_" ++ lbl.toString ++ " . " ++ cont.toString.replaceAll("\n", "\n  ")
        ).mkString(",") ++ "\n}"

    /** Node trait for type graphs */
    sealed trait Node

    object Empty extends Node

    object Leaf extends Node

    case class Parallel(left: Int, right: Int) extends Node

    case class PParallel(left: Int) extends Node

    case class Choice(source: Int, dest: Int, choices: List[Int]) extends Node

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

        //Constructs type graph by DFS over g
        sealed trait StackCommands
        case class Handle(global: GlobalType, parent: Int) extends StackCommands
        case class Remove(id: Int) extends StackCommands
        case class Recall(id: Int, ref: Int) extends StackCommands

        var graph: Array[Node] = Array.fill(g.size)(Empty)
        var count: Int = 0
        var stack: List[StackCommands] = List(Handle(g, -1))

        var recMap: MMap[Int, Int] = MMap.empty

        def linkParent(id: Int, parentId: Int): Unit =
            if parentId != -1 then
                graph(parentId) match
                    case PParallel(left) => graph(parentId) = Parallel(left, id)
                    case Choice(source, dest, choices) => graph(parentId) = Choice(source, dest, id :: choices)
                    case _ => graph(parentId) = PParallel(id)

        while !stack.isEmpty do
            val command = stack.head
            stack = stack.tail
            command match
                case Remove(id) => recMap.remove(id)
                case Recall(id, ref) => recMap.put(id, ref)
                case Handle(global, parent) =>
                    val (glb,vars) = strip(global)
                    glb match
                        case End =>
                            graph(count) = Leaf
                            linkParent(count, parent)
                            count += 1
                        case Par(left, right) =>
                            linkParent(count, parent)
                            stack = Handle(left, count) :: Handle(right, count) :: stack
                            count += 1
                        case RecVar(id) =>
                            linkParent(recMap(id),parent)
                        case Comm(source, dest, choices) =>
                            graph(count) = Choice(source, dest, List())
                            linkParent(count, parent)
                            for id <- vars do
                                recMap.put(id, count) match
                                    case None => stack = Remove(id) :: stack
                                    case Some(oldId) => stack = Recall(id, oldId) :: stack
                            for (_,cont) <- choices do
                                stack = Handle(cont, count) :: stack
                            count += 1
                        case Rec(id, cont) => ()
        graph

    /** Identifies the nodes in a type graph where a specified role can be reached and does not appear in said node.
      * @param graph is the type graph.
      * @param role is the role.
      * @return is an array of Booleans of size graph.size, which is true at index i iff role can be reached from node i and node i does not include role.
      */
    def roleReachableSubgraph(graph: Array[Node], role: Int): Array[Boolean] =
        //Performs DFS

        var subgraph: Array[Boolean] = Array.fill(graph.size)(false)

        //invert the edges
        var invert: Array[List[Int]] = Array.fill(graph.size)(List.empty)

        //recall which nodes contain role
        var containsRole: List[Int] = List.empty

        for i <- 0 until graph.size do
            graph(i) match
                case Parallel(left, right) =>
                    invert(left) = i :: invert(left)
                    invert(right) = i :: invert(right)
                case Choice(source, dest, choices) =>
                    if source == role || dest == role then
                        containsRole = i :: containsRole
                        subgraph(i) = true
                    for j <- choices do
                        invert(j) = i :: invert(j)
                case _ => ()
        var stack = containsRole
        while !stack.isEmpty do
            val adj = invert(stack.head)
            stack = stack.tail
            for i <- adj if !subgraph(i) do
                subgraph(i) = true
                stack = i :: stack
        for i <- containsRole do subgraph(i) = false
        subgraph

    /** Identifies the nodes in a type graph where a specified role1 -> role2 can be reached and does not appear in said node.
      * @param graph is the type graph.
      * @param role1 is the sender role.
      * @param role2 is the receiving role.
      * @return is an array of Booleans of size graph.size, which is true at index i iff role1 -> role2 can be reached from node i and node i does not include role1 -> role2.
      */
    def weakReachableSubgraph(graph: Array[Node], role1: Int, role2: Int): Array[Boolean] =
        //Performs DFS

        var subgraph: Array[Boolean] = Array.fill(graph.size)(false)

        //invert will not move to nodes that deactivate weak(G, role1, role2) i.e. a->b where {a,b} \cap {role1,role2} != \emptyset
        var invert: Array[List[Int]] = Array.fill(graph.size)(List.empty)

        //recall which nodes contain role1 -> role2
        var containsRole: List[Int] = List.empty

        for i <- 0 until graph.size do
            graph(i) match
                case Parallel(left, right) =>
                    invert(left) = i :: invert(left)
                    invert(right) = i :: invert(right)
                case Choice(source, dest, choices) =>
                    if source == role1 && dest == role2 then
                        containsRole = i :: containsRole
                        subgraph(i) = true
                    if Set(source,dest).intersect(Set(role1,role2)).isEmpty then
                        for j <- choices do
                            invert(j) = i :: invert(j)
                case _ => ()
        var stack = containsRole
        while !stack.isEmpty do
            val adj = invert(stack.head)
            stack = stack.tail
            for i <- adj if !subgraph(i) do
                subgraph(i) = true
                stack = i :: stack
        for i <- containsRole do subgraph(i) = false
        subgraph

    /** Identifies the nodes in a type graph where a specified role can be reached as a receiver and does not appear in said node as a receiver.
      * @param graph is the type graph.
      * @param role is the role.
      * @return is an array of Booleans of size graph.size, which is true at index i iff role1 -> role can be reached from node i and node i does not include role1 -> role.
      */
    def receiveReachableSubgraph(graph: Array[Node], role: Int): Array[Boolean] =
        //performs DFS

        var subgraph: Array[Boolean] = Array.fill(graph.size)(false)

        //invert will not move to nodes that deactivate role \in rRoles i.e. a->b where role \in {a,b}
        var invert: Array[List[Int]] = Array.fill(graph.size)(List.empty)

        var containsRole: List[Int] = List.empty

        for i <- 0 until graph.size do
            graph(i) match
                case Parallel(left, right) =>
                    invert(left) = i :: invert(left)
                    invert(right) = i :: invert(right)
                case Choice(source, dest, choices) =>
                    if dest == role then
                        containsRole = i :: containsRole
                        subgraph(i) = true
                    if role != source && role != dest then
                        for j <- choices do
                            invert(j) = i :: invert(j)
                case _ => ()
        var stack = containsRole
        while !stack.isEmpty do
            val adj = invert(stack.head)
            stack = stack.tail
            for i <- adj if !subgraph(i) do
                subgraph(i) = true
                stack = i :: stack
        for i <- containsRole do subgraph(i) = false
        subgraph

    /** Checks if a global type is p-receive balanced.
      * @param g is the global type to check.
      * @param p is the role to check.
      * @return is whether g is p-receive balanced.
      */
    def receiveRoleBalanced(g: GlobalType, p: Int): Boolean = receiveRoleBalancedG(typeToGraph(g),p)

    /** Checks if a global type is receive balanced.
      * @param g is the global type to check.
      * @return is whether g is receive balanced.
      */
    def receiveBalanced(g: GlobalType): Boolean =
        val graph = typeToGraph(g)
        g.roles.forall( receiveRoleBalancedG(graph,_) )

    /** Checks if a global type graph is p-receive balanced.
      * @param g is the global type graph to check.
      * @param p is the role to check.
      * @return is whether g is p-receive balanced.
      */
    def receiveRoleBalancedG(graph: Array[Node], role: Int): Boolean =
            var failure = false
            val subgraph = receiveReachableSubgraph(graph, role)

            val roleNodes = roleReachableSubgraph(graph, role)
            //want subgraph of roleNodes reachable from subgraph
            var roleSubgraph: Array[Boolean] = subgraph.clone
            var stack: List[Int] =
                (for i <- 0 until graph.size if subgraph(i) yield i).toList
            while !stack.isEmpty do
                val cNode = graph(stack.head)
                stack = stack.tail
                cNode match
                    case Parallel(left, right) =>
                        if !roleSubgraph(left) && roleNodes(left) then
                            roleSubgraph(left) = true
                            stack = left :: stack
                        if !roleSubgraph(right) && roleNodes(right) then
                            roleSubgraph(right) = true
                            stack = right :: stack
                    case Choice(_, _, choices) =>
                        for i <- choices do
                            if !roleSubgraph(i) && roleNodes(i) then
                                roleSubgraph(i) = true
                                stack = i :: stack
                    case _ => ()
            //roleSubgraph is now the set of nodes, where role is visible but not in the node, that are reachable from a node where role \in rRoles but is not q->role
            //now check that roleSubgraph has no cycles
            failure = failure || subgraphCycle(graph, roleSubgraph)
            !failure

    /** Identifies the nodes in a type graph where a specified role can be reached as a sender and does not appear in said node as a sender.
      * @param graph is the type graph.
      * @param role is the role.
      * @return is an array of Booleans of size graph.size, which is true at index i iff role -> role2 can be reached from node i and node i does not include role -> role2.
      */
    def sendReachableSubgraph(graph: Array[Node], role: Int): Array[Boolean] =
        //nodes where role \in sRoles and constructor is not role->role2
        var subgraph: Array[Boolean] = Array.fill(graph.size)(false)
        //invert will not move to nodes that deactivate role \in sRoles i.e. a->b where role \in {a,b}
        var invert: Array[List[Int]] = Array.fill(graph.size)(List.empty)
        var containsRole: List[Int] = List.empty
        for i <- 0 until graph.size do
            graph(i) match
                case Parallel(left, right) =>
                    invert(left) = i :: invert(left)
                    invert(right) = i :: invert(right)
                case Choice(source, dest, choices) =>
                    if source == role then
                        containsRole = i :: containsRole
                        subgraph(i) = true
                    if role != source && role != dest then
                        for j <- choices do
                            invert(j) = i :: invert(j)
                case _ => ()
        var stack = containsRole
        while !stack.isEmpty do
            val adj = invert(stack.head)
            stack = stack.tail
            for i <- adj if !subgraph(i) do
                subgraph(i) = true
                stack = i :: stack
        for i <- containsRole do subgraph(i) = false
        subgraph

    /** Checks if a global type is p-send balanced.
      * @param g is the global type to check.
      * @param p is the role to check.
      * @return is whether g is p-send balanced.
      */
    def sendRoleBalanced(g: GlobalType, p: Int): Boolean = sendRoleBalancedG(typeToGraph(g),p)

    /** Checks if a global type is send balanced.
      * @param g is the global type to check.
      * @return is whether g is send balanced.
      */
    def sendBalanced(g: GlobalType): Boolean =
        val graph = typeToGraph(g)
        g.roles.forall( sendRoleBalancedG(graph,_) )

    /** Checks if a global type graph is p-send balanced.
      * @param g is the global type graph to check.
      * @param p is the role to check.
      * @return is whether g is p-send balanced.
      */
    def sendRoleBalancedG(graph: Array[Node], role: Int): Boolean =
            var failure = false
            val subgraph = sendReachableSubgraph(graph, role)

            val roleNodes = roleReachableSubgraph(graph, role)
            //want subgraph of roleNodes reachable from subgraph
            var roleSubgraph: Array[Boolean] = subgraph.clone
            var stack: List[Int] =
                (for i <- 0 until graph.size if subgraph(i) yield i).toList
            while !stack.isEmpty do
                val cNode = graph(stack.head)
                stack = stack.tail
                cNode match
                    case Parallel(left, right) =>
                        if !roleSubgraph(left) && roleNodes(left) then
                            roleSubgraph(left) = true
                            stack = left :: stack
                        if !roleSubgraph(right) && roleNodes(right) then
                            roleSubgraph(right) = true
                            stack = right :: stack
                    case Choice(_, _, choices) =>
                        for i <- choices do
                            if !roleSubgraph(i) && roleNodes(i) then
                                roleSubgraph(i) = true
                                stack = i :: stack
                    case _ => ()
            //roleSubgraph is now the set of nodes, where role is visible but not in the node, that are reachable from a node where role \in sRoles but is not role->q
            //now check that roleSubgraph has no cycles
            failure = failure || subgraphCycle(graph, roleSubgraph)
            !failure

    /** Checks if a global type is weak balanced.
      * @param g is the global type to check.
      * @return is whether g is weak balanced.
      */
    def weakBalanced(g: GlobalType): Boolean = weakBalancedG(typeToGraph(g),g.roles)

    /** Checks if a global type graph is weak balanced.
      * @param g is the global type graph to check.
      * @return is whether g is weak balanced.
      */
    def weakBalancedG(graph: Array[Node], roles: Set[Int]): Boolean =
        var failure = false
        for
            p <- roles
            q <- roles
            if p != q
        do
            val subgraph = weakReachableSubgraph(graph, p, q)

            val pNodes = roleReachableSubgraph(graph, p)
            //want subgraph of pNodes reachable from subgraph
            var pSubgraph: Array[Boolean] = subgraph.clone
            var stack: List[Int] =
                (for i <- 0 until graph.size if subgraph(i) yield i).toList
            while !stack.isEmpty do
                val cNode = graph(stack.head)
                stack = stack.tail
                cNode match
                    case Parallel(left, right) =>
                        if !pSubgraph(left) && pNodes(left) then
                            pSubgraph(left) = true
                            stack = left :: stack
                        if !pSubgraph(right) && pNodes(right) then
                            pSubgraph(right) = true
                            stack = right :: stack
                    case Choice(_, _, choices) =>
                        for i <- choices do
                            if !pSubgraph(i) && pNodes(i) then
                                pSubgraph(i) = true
                                stack = i :: stack
                    case _ => ()
            //pSubgraph is now the set of nodes, where p is visible but not in the node, that are reachable from a node where weak(G,p,q) is true but is not p->q
            //now check that pSubgraph has no cycles
            failure = failure || subgraphCycle(graph, pSubgraph)

            val qNodes = roleReachableSubgraph(graph, q)
            //want subgraph of pNodes reachable from subgraph
            var qSubgraph: Array[Boolean] = subgraph.clone
            stack =
                (for i <- 0 until graph.size if subgraph(i) yield i).toList
            while !stack.isEmpty do
                val cNode = graph(stack.head)
                stack = stack.tail
                cNode match
                    case Parallel(left, right) =>
                        if !qSubgraph(left) && qNodes(left) then
                            qSubgraph(left) = true
                            stack = left :: stack
                        if !qSubgraph(right) && qNodes(right) then
                            qSubgraph(right) = true
                            stack = right :: stack
                    case Choice(_, _, choices) =>
                        for i <- choices do
                            if !qSubgraph(i) && qNodes(i) then
                                qSubgraph(i) = true
                                stack = i :: stack
                    case _ => ()
            //qSubgraph is now the set of nodes, where q is visible but not in the node, that are reachable from a node where weak(G,p,q) is true but is not p->q
            //now check that qSubgraph has no cycles
            failure = failure || subgraphCycle(graph, qSubgraph)
        !failure

    /** Checks if a subgraph of a type graph contains a cycle.
      * @param graph is the graph.
      * @param subgraph is a subgraph mask for graph.
      * @return is whether subgraph of graph has a cycle.
      */
    def subgraphCycle(graph: Array[Node], subgraph: Array[Boolean]): Boolean =
            var cycle = false
            var visited: Array[Boolean] = Array.fill(graph.size)(false)
            var finished: Array[Boolean] = Array.fill(graph.size)(false)
            sealed trait StackVal
            case class StackInt(id: Int) extends StackVal
            case class ReturnInt(id: Int) extends StackVal
            var stack: List[StackVal] =
                (for i <- 0 until graph.size if subgraph(i) yield StackInt(i)).toList
            while !stack.isEmpty && !cycle do
                val cNode = stack.head
                stack = stack.tail
                cNode match
                    case ReturnInt(id) => finished(id) = true
                    case StackInt(id) =>
                        if !finished(id) then
                            if visited(id) then cycle = true
                            else
                                visited(id) = true
                                stack = ReturnInt(id) :: stack
                                graph(id) match
                                    case Parallel(left, right) =>
                                        if subgraph(left) then
                                            stack = StackInt(left) :: stack
                                        if subgraph(right) then
                                            stack = StackInt(right) :: stack
                                    case Choice(_, _, choices) =>
                                        for i <- choices if subgraph(i) do
                                            stack = StackInt(i) :: stack
                                    case _ => ()
            cycle

    /** Checks if a global type is balanced.
      * @param g is the global type to check.
      * @return is whether g is balanced.
      */
    def balanced(g: GlobalType): Boolean = balancedG(typeToGraph(g),g.roles)

    /** Checks if a global type graph is balanced.
      * @param g is the global type graph to check.
      * @return is whether g is balanced.
      */
    def balancedG(graph: Array[Node], roles: Set[Int]): Boolean =
        var failure = false
        for p <- roles do
            var subgraph = roleReachableSubgraph(graph, p)
            //not p balanced iff subgraph has cycle
            failure = failure || subgraphCycle(graph, subgraph)
        !failure

    /** Namespace for examples.
      * Depreciated for exampe files.
      */
    object Examples:

        def recTwoBuyers: GlobalType =
            // Alice = 0
            // Bob = 1
            // Store = 2

            // Query = 0
            // Price = 1
            // Split = 2
            // Cancel = 3
            // Yes = 4
            // No = 5
            // Buy = 6

            Comm(0,2,
                Map(
                    (0,
                        Comm(0,2,
                            Map(
                                (1,
                                    Rec(
                                        0,
                                        Comm(0,1,
                                            Map(
                                                (2,
                                                    Comm(1,0,
                                                        Map(
                                                            (4,
                                                                Comm(0,2,
                                                                    Map(
                                                                        (6, End)
                                                                    )
                                                                )
                                                            ),
                                                            (5, RecVar(0))
                                                        )
                                                    )
                                                ),
                                                (3,
                                                    Comm(0,2,
                                                        Map(
                                                            (5,End)
                                                        )
                                                    )
                                                )
                                            )
                                        )
                                    )
                                )
                            )
                        )
                    )
                )
            )

        def mapReduce(n: Int): GlobalType =
            Rec(0,
                (n to 1 by -1).foldLeft(
                    (n to 1 by -1).foldLeft(
                        Comm(n+1,0,
                            Map(
                                (2,RecVar(0)),
                                (3,
                                    (n to 1 by -1).foldLeft(End)(
                                        (cont: GlobalType, i) =>
                                            Comm(0,i,Map((3,cont)))
                                    )
                                )
                            )
                        )
                    )(
                        (cont, i) =>
                            Comm(i,n+1,Map((1,cont)))
                    )
                )(
                    (cont, i) =>
                        Comm(0,i,Map((0,cont)))
                )
            )

        def mpWorkers(n: Int): GlobalType =
            def workers(i: Int): GlobalType =
                Rec(0,
                    Comm(3*i-2,3*i-1,
                        Map(
                            (0,
                                Comm(
                                    3*i-1,3*i,
                                    Map(
                                        (0,
                                            Comm(
                                                3*i,3*i-2,
                                                Map(
                                                    (2,RecVar(0))
                                                )
                                            )
                                        )
                                    )
                                )
                            ),
                            (1,
                                Comm(
                                    3*i-1,3*i,
                                    Map(
                                        (1, End)
                                    )
                                )
                            )
                        )
                    )
                )

            (n to 1 by -1).foldLeft(
                (n-1 to 1 by -1).foldLeft(workers(n))( (cont, i) => Par(workers(i),cont) )
            )(
                (cont, i) =>
                    Comm(0,3*i-2,
                        Map((0,cont))
                    )
            )

        val mxBean = java.lang.management.ManagementFactory.getPlatformMXBean(classOf[java.lang.management.ThreadMXBean])

/** Performs all checks for balancedness and outputs on standard output.
  * @param g is the global type to check.
  */
def check(g: Types.GlobalType, roleMap: MMap[String, Int]): Unit =
            val roleMapRev = roleMap.map( (x,y) => (y,x) ).toMap
            println("Balanced:")
            println(Types.balanced(g))
            println("Weak Balanced:")
            println(Types.weakBalanced(g))
            println("Send Balanced")
            if Types.sendBalanced(g) then
                println(true)
            else
                println(false)
                for p <- g.roles do
                    println(roleMapRev(p)++"-Send Balanced")
                    println(Types.sendRoleBalanced(g, p))
            println("Receive Balanced")
            if Types.receiveBalanced(g) then
                println(true)
            else
                println(false)
                for p <- g.roles do
                    println(roleMapRev(p)++"-Receive Balanced")
                    println(Types.receiveRoleBalanced(g, p))

/*
object Main:
    def main(args: Array[String]): Unit = 
        val examples = List(
            ("recursive-two-buyers", Types.Examples.recTwoBuyers),
            ("map-reduce-5", Types.Examples.mapReduce(5)),
            ("mp-workers-5", Types.Examples.mpWorkers(5))
        )
        for (str, g) <- examples do
            val fileWriter = new FileWriter(new File("examples/"++str))
            fileWriter.write(g.toString)
            fileWriter.close()
*/
/*
object Main:
    def main(args: Array[String]): Unit =
        val examples = List(
            ("Recursive Two Buyers", Types.Examples.recTwoBuyers),
            ("Map Reduce", Types.Examples.mapReduce(5)),
            ("MP Workers", Types.Examples.mpWorkers(5))
        )
        for (str, g) <- examples do
            println(str)
            println("Balanced:")
            println(Types.balanced(g))
            println("Weak Balanced:")
            println(Types.weakBalanced(g))
            println("Send Balanced")
            if Types.sendBalanced(g) then
                println(true)
            else
                println(false)
                for p <- g.roles do
                    println(p.toString++"-Send Balanced")
                    println(Types.sendRoleBalanced(g, p))
            println("Receive Balanced")
            if Types.receiveBalanced(g) then
                println(true)
            else
                println(false)
                for p <- g.roles do
                    println(p.toString++"-Receive Balanced")
                    println(Types.receiveRoleBalanced(g, p))
*/