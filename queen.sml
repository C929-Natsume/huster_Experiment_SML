fun conflict (row, col, []) = false
  | conflict (row, col, (r, c)::rest) =
      col = c orelse 
      abs(row - r) = abs(col - c) orelse
      conflict (row, col, rest);

fun queens' n row placed =
  if row > n then [placed]
  else
    let
      fun tryCol col =
        if col > n then []
        else if conflict (row, col, placed) then
          tryCol (col + 1)
        else
          queens' n (row + 1) ((row, col)::placed) @
          tryCol (col + 1)
    in
      tryCol 1
    end;

fun queens n = queens' n 1 [];

val solutions = queens 8;
val total = length solutions;

(* ========== 打印函数 ========== *)

(* 简单的冒泡排序函数，按行号排序 *)
fun sortSolutions [] = []
  | sortSolutions (x::xs) =
    let
      fun insert (x, []) = [x]
        | insert ((r1,c1), (r2,c2)::ys) =
            if r1 <= r2 then (r1,c1)::(r2,c2)::ys
            else (r2,c2)::insert((r1,c1), ys)
    in
      insert(x, sortSolutions xs)
    end;

(* 打印单个棋盘 *)
fun printBoard solution =
  let
    val n = 8
    val sortedSolution = sortSolutions solution
    
    fun printRow row =
      let
        fun printCol col =
          if col > n then ()
          else 
            let
              fun hasQueen [] = false
                | hasQueen ((r,c)::rest) = 
                    (r = row andalso c = col) orelse hasQueen rest
            in
              (if hasQueen sortedSolution then print "Q " else print ". ";
               printCol (col + 1))
            end
      in
        (printCol 1; print "\n")
      end
    
    fun printAllRows current =
      if current > n then ()
      else (printRow current; printAllRows (current + 1))
  in
    print "\n=== 解法 ===\n";
    printAllRows 1;
    print "皇后位置: ";
    
    (* 打印排序后的坐标 *)
    let
      fun printCoords [] = ()
        | printCoords [(r,c)] = print ("(" ^ Int.toString r ^ "," ^ Int.toString c ^ ")")
        | printCoords ((r,c)::rest) = 
            (print ("(" ^ Int.toString r ^ "," ^ Int.toString c ^ ") ");
             printCoords rest)
    in
      printCoords sortedSolution;
      print "\n"
    end
  end;

(* 打印坐标列表 *)
fun printSolution solution =
  let
    val sorted = sortSolutions solution
    fun printCoords [] = ()
      | printCoords [(r,c)] = print ("(" ^ Int.toString r ^ "," ^ Int.toString c ^ ")")
      | printCoords ((r,c)::rest) = 
          (print ("(" ^ Int.toString r ^ "," ^ Int.toString c ^ ") ");
           printCoords rest)
  in
    print "皇后位置: ";
    printCoords sorted;
    print "\n"
  end;

(* 打印所有解 *)
fun printAllSolutions () =
  let
    fun printWithIndex (sol, index) =
      (print ("\n=== 解法 " ^ Int.toString index ^ " ===\n");
       printBoard sol)
  in
    print ("\n八皇后问题共有 " ^ Int.toString total ^ " 个解:\n");
    
    (* 手动实现带索引的遍历 *)
    let
      fun loop ([], _) = ()
        | loop (x::xs, i) = 
            (printWithIndex (x, i);
             loop (xs, i+1))
    in
      loop (solutions, 1)
    end
  end;

(* 简洁打印所有解（只显示坐标） *)
fun printAllSolutionsCompact () =
  let
    fun printWithIndex (sol, index) =
      (print ("解" ^ Int.toString index ^ ": ");
       printSolution sol)
    
    fun loop ([], _) = ()
      | loop (x::xs, i) = 
          (printWithIndex (x, i);
           loop (xs, i+1))
  in
    print ("\n八皇后问题共有 " ^ Int.toString total ^ " 个解:\n");
    loop (solutions, 1)
  end;

(* 执行打印 *)
(* 选择其中一种打印方式： *)

(* 方式1：详细打印（带棋盘图） *)
printAllSolutions();

print ("总解数: " ^ Int.toString total ^ "\n");