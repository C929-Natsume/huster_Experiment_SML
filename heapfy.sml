 fun printInt (a:int) =
    print(Int.toString(a)^" ");

fun getInt () =
    Option.valOf (TextIO.scanStream (Int.scan StringCvt.DEC) TextIO.stdIn);
    
fun printIntList ( [] ) = ()
  | printIntList ( x::xs ) = 
    let
	val tmp = printInt(x)
    in
	printIntList(xs)
    end;

fun getIntList ( 0 ) = []
  | getIntList ( N:int) = getInt()::getIntList(N-1);

fun split [ ]  = ([ ], [ ]) 
    | split [x] = ([ ], [x])
    | split (x::y::L) =
	let val (A, B) =split L
	in (x::A, y::B) 	
	end;

datatype tree = Empty | Br of tree * int * tree; 

fun trav(Br(t1,a,t2)) = trav(t1)@(a::trav(t2))
    |trav empty = [];

fun listToTree ([] : int list) : tree = Empty
  | listToTree (x::l) = let val (l1, l2) = split l
    	in Br(listToTree l1, x, listToTree l2)
  end;


(*begin*)

fun value(Empty) = 1000000
  | value(Br(_, x, _)) = x;


fun treecompare(Empty, Empty) = EQUAL
  | treecompare(Empty, _) = GREATER
  | treecompare(_, Empty) = LESS
  | treecompare(Br(_, x1, _), Br(_, x2, _)) = Int.compare(x1, x2);


fun SwapDown(Empty) = Empty
  | SwapDown(Br(Empty, x, Empty)) = Br(Empty, x, Empty)
  | SwapDown(Br(L, x, R)) =
    let
        val (minChild, otherChild) = 
            case treecompare(L, R) of
                LESS => (L, R)
              | _ => (R, L)
    in
        if x <= value(minChild) then
            Br(L, x, R)
        else
            case minChild of
                Br(LL, y, LR) => 
                    Br(SwapDown(Br(LL, x, LR)), y, otherChild)
              | _ => Br(L, x, R)
    end;

fun heapify(Empty) = Empty
  | heapify(Br(L, x, R)) =
    let
        val leftHeap = heapify(L)
        val rightHeap = heapify(R)
    in
        SwapDown(Br(leftHeap, x, rightHeap))
    end;
(*end*)

fun testSpecificLeftEmpty() =
    let
        (* 手动构造一个左子树为空的树：根节点为5，左子树为空，右子树为包含6、8和2的树 *)
        val leftEmptyTree = 
            Br(Empty, 5, 
                Br(
                    Br(Empty, 6, Empty), 
                    8, 
                    Br(Empty, 2, Empty)
                )
            )
        
        val heap = heapify(leftEmptyTree)
        
        (* 层序遍历函数 *)
        fun levelOrder(tree) =
            let
                fun traverse(nodes) =
                    if List.all (fn NONE => true | _ => false) nodes then
                        []
                    else
                        let
                            val currentLevel = 
                                map (fn NONE => "_" 
                                      | SOME(Empty) => "_"
                                      | SOME(Br(_, v, _)) => Int.toString v) nodes
                            
                            val nextLevel = 
                                List.concat (map (fn NONE => [NONE, NONE]
                                                  | SOME(Empty) => [NONE, NONE]
                                                  | SOME(Br(l, _, r)) => [SOME l, SOME r]) nodes)
                        in
                            currentLevel @ traverse(nextLevel)
                        end
            in
                traverse([SOME tree])
            end
        
        (* 打印层序遍历结果 *)
        fun printLevelOrder(tree) =
            let
                val traversal = levelOrder(tree)
            in
                List.app (fn s => (print s; print " ")) traversal
            end
    in
        print "原始树层序遍历: ";
        printLevelOrder(leftEmptyTree);
        print "\n堆化后层序遍历: ";
        printLevelOrder(heap);
        print "\n"
    end;

(* 运行测试 *)
val _ = testSpecificLeftEmpty();
