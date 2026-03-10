fun toInt_hof digitProcessor b L =
    let
        fun helper [] _ acc = acc
          | helper (d::ds) pow acc = 
            let
                val processedDigit = digitProcessor d
            in
                helper ds (pow * b) (acc + processedDigit * pow)
            end
    in
        helper L 1 0
    end;

fun toBase_hof digitFormatter b n =
    let
        fun helper 0 = []
          | helper num = 
            let
                val digit = num mod b
            in
                digitFormatter digit :: helper (num div b)
            end
    in
        if n = 0 then [digitFormatter 0] else helper n
    end;

fun convert_hof conversionStrategy (b1, b2) L =
    let
        val (digitProcessor, digitFormatter) = conversionStrategy
        val value = toInt_hof digitProcessor b1 L
    in
        toBase_hof digitFormatter b2 value
    end;

(* 基本转换策略 - 与原函数行为相同 *)
val basicStrategy = 
    (fn d => d,  (* digitProcessor: 直接使用数字 *)
     fn d => d)  (* digitFormatter: 直接输出数字 *)

(* 测试基本功能 *)
val test10 = toInt_hof (fn d => d) 2 [0];
val test11 = toInt_hof (fn d => d) 2 [0,1];
val test12 = toInt_hof (fn d => d) 10 [1,2,3];

val test20 = toBase_hof (fn d => d) 2 0;
val test21 = toBase_hof (fn d => d) 2 2;
val test22 = toBase_hof (fn d => d) 10 321;

val test30 = convert_hof basicStrategy (2, 10) [0];
val test31 = convert_hof basicStrategy (2, 10) [1,1,1,1];
val test32 = convert_hof basicStrategy (10, 2) [5,1];

(*
(* 高级用法示例 *)

(* 策略1: 处理字符数字 *)
val charDigitStrategy =
    (fn c => ord c - ord #"0",  (* 将字符转换为数字 *)
     fn d => chr (d + ord #"0")) (* 将数字转换为字符 *)

val charTest = convert_hof charDigitStrategy (10, 2) [#"1", #"2"];

(* 策略2: 验证数字有效性 *)
val validatedStrategy =
    (fn d => if d >= 0 andalso d < 10 then d else raise Fail "Invalid digit",
     fn d => if d >= 0 andalso d < 2 then d else raise Fail "Invalid binary digit")

(* 策略3: 特殊格式化 *)
val formattedStrategy =
    (fn d => d,
     fn d => 
        case d of
            0 => #"0"
          | 1 => #"1"
          | _ => #"X")

(* 创建特定转换器的工厂函数 *)
fun createBinaryToDecimalConverter() =
    convert_hof basicStrategy (2, 10);

fun createCustomConverter (inputMapper, outputMapper) =
    convert_hof (inputMapper, outputMapper);

(* 使用示例 *)
val myConverter = createCustomConverter 
    (fn d => d * 2,  (* 输入时乘以2 *)
     fn d => d div 2); (* 输出时除以2 *)
*)