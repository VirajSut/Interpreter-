type value = Int of int | Bool of bool | Str of string |Name of string | Error | Unit 
type commands = Push of value|Pop|Add|Sub|Mul|Div|Rem|Neg|Swap|To_string|PrintLn|Quit|Cat|And|Or|Not|Equal|LessThan|Bind|If|Fun|Call|Return|Funend|Let|End

let interpreter input output =
    let ic=open_in input in
    let oc=open_out output in
    let rec loop_read acc=
    try
        let l = String.trim (input_line ic) in loop_read(l :: acc)
    with 
    |End_of_file->List.rev acc
in

let string_list = loop_read [] in 

let string_to_stack_val s : value = 
    match s with 
    |":true:" -> Bool true
    |":false:" -> Bool false
    |":error:" -> Error 
    |":unit:" -> Unit
    | _ ->
        match s.[0] with (*Done with Jeremiah in OH*)
        |'0'..'9' | '-' -> (try Int (int_of_string s) with _ -> Error)
        
        |'\"' -> if String.length s >= 2 then 
            Str (String.sub s 1((String.length s )-2))
    else
        Error
        |'a'..'z' |'A'..'Z'|'_' -> Name s
        |_ -> Error
in 

let rec string_to_command s : commands = 
    match s with 
    |"add" -> Add 
    |"sub" -> Sub
    |"mul" -> Mul
    |"div" -> Div
    |"rem" -> Rem
    |"neg" -> Neg
    |"swap" -> Swap
    |"pop" -> Pop
    |"toString" -> To_string
    |"println" -> PrintLn
    |"quit" -> Quit
    |"cat" -> Cat
    |"and" -> And
    |"or" -> Or
    |"not" -> Not
    |"equal" -> Equal
    |"lessThan" -> LessThan
    |"bind" -> Bind
    |"if" -> If
    |"let" -> Let
    |"end" -> End
    |"fun" -> Fun
    |"call" -> Call
    |"return" -> Return
    |"funEnd" -> Funend
    | _ -> Push (string_to_stack_val ((String.sub s 5 ((String.length s) -5))))
in

let cmmd_list = List.map string_to_command string_list in

let stack_val_to_string stack_val: string = 
    match stack_val with 
    |Bool true -> ":true:"
    |Bool false -> ":false:"
    |Error -> ":error:"
    |Unit -> ":unit:"
    |Name x -> x
    |Int x -> string_of_int x
    |Str x -> x 
in


let rec processor command_list stack env =
    match (command_list, stack) with 
    | ((Push sv::rest_of_commands), stack) -> processor rest_of_commands (sv::stack) env
    
    | ((To_string :: rest_of_commands), (x::rest_of_stack))-> processor rest_of_commands ((Str(stack_val_to_string x))::rest_of_stack) env

    | ((PrintLn :: rest_of_commands), (Str x ::rest_of_stack)) -> Printf.fprintf oc "%s\n" x ; processor rest_of_commands rest_of_stack env
    | ((PrintLn :: rest_of_commands), ( x ::rest_of_stack)) ->  processor rest_of_commands (Error :: stack) env

    | (Quit :: rest_of_commands, stack) -> Unit

    | ((Add :: rest_of_commands), (Int(x) :: Int(y) ::rest_of_stack)) -> processor rest_of_commands (( Int(x+y) :: rest_of_stack)) env
    | ((Add :: rest_of_commands), _) -> processor rest_of_commands (( Error :: stack)) env

    | ((Mul :: rest_of_commands), (Int(x) :: Int(y) ::rest_of_stack)) -> processor rest_of_commands (( Int(x*y) :: rest_of_stack)) env
    | ((Mul :: rest_of_commands), _) -> processor rest_of_commands (Error :: stack) env

    | ((Sub :: rest_of_commands), (Int(x) :: Int(y) ::rest_of_stack)) -> processor rest_of_commands (( Int(y-x) :: rest_of_stack)) env
    | ((Sub :: rest_of_commands), _) -> processor rest_of_commands (Error :: stack) env

    | ((Div :: rest_of_commands), (Int(x) :: Int(y) ::rest_of_stack)) ->  
        (match x with 
        | 0-> processor rest_of_commands (Error :: stack) 
        | _ -> processor rest_of_commands (Int(y/x) :: rest_of_stack)) env
    | ((Div :: rest_of_commands), _) -> processor rest_of_commands (Error :: stack) env
        
    | ((Rem ::rest_of_commands), (Int(x) :: Int(y) ::rest_of_stack)) ->
        (match x with
        | 0-> processor rest_of_commands (Error :: stack) 
        | _ -> processor rest_of_commands (Int(y mod x) :: rest_of_stack)) env
    | ((Rem :: rest_of_commands), _) -> processor rest_of_commands (Error :: stack) env
    
    | ((Pop ::rest_of_commands), (x::rest_of_stack)) -> processor rest_of_commands (rest_of_stack) env
    | ((Pop ::rest_of_commands), []) -> processor rest_of_commands (Error :: stack) env

    | ((Swap :: rest_of_commands), (x :: y:: rest_of_stack)) -> processor rest_of_commands (y::x::rest_of_stack) env
    | ((Swap :: rest_of_commands), (x :: rest_of_stack)) -> processor rest_of_commands (Error::x::rest_of_stack) env
    | ((Swap :: rest_of_commands), (rest_of_stack)) -> processor rest_of_commands(Error::rest_of_stack) env

    | ((Neg :: rest_of_commands), (Int(x) :: rest_of_stack))-> processor rest_of_commands (Int( x * -1) ::rest_of_stack) env
    | ((Neg :: rest_of_commands), (x :: rest_of_stack))-> processor rest_of_commands (Error :: x :: rest_of_stack) env

    | ((Cat :: rest_of_commands), (Str x :: Str y :: rest_of_stack)) ->processor rest_of_commands(Str (y^x) ::rest_of_stack)env
    | ((Cat :: rest_of_commands), _) ->processor rest_of_commands(Error:: stack) env

    | ((And :: rest_of_commands), (Bool x :: Bool y :: rest_of_stack)) -> processor rest_of_commands (Bool (x&&y) :: rest_of_stack)env
    | ((And :: rest_of_commands), _) -> processor rest_of_commands (Error :: stack)env

    | ((Or :: rest_of_commands), (Bool x :: Bool y :: rest_of_stack)) -> processor rest_of_commands (Bool (x||y) :: rest_of_stack)env
    | ((Or :: rest_of_commands), _) -> processor rest_of_commands (Error :: stack) env

    | ((Not :: rest_of_commands), (Bool x :: rest_of_stack)) -> processor rest_of_commands (Bool (not x) :: rest_of_stack)env
    | ((Not :: rest_of_commands), _) -> processor rest_of_commands (Error :: stack)env

    | ((Equal :: rest_of_commands), (Int x :: Int y :: rest_of_stack)) -> processor rest_of_commands (Bool (x = y) :: rest_of_stack)env
    | ((Equal :: rest_of_commands), _) -> processor rest_of_commands (Error :: stack) env

    | ((LessThan :: rest_of_commands), (Int x :: Int y :: rest_of_stack)) -> processor rest_of_commands (Bool (y<x) :: rest_of_stack) env
    | ((LessThan :: rest_of_commands), _) -> processor rest_of_commands (Error :: stack) env
    
    | ((Bind :: rest_of_commands), (v :: Name n :: rest_of_stack) ) -> 
        (match v with 
        | Error -> processor rest_of_commands (Error :: v :: Name n ::rest_of_stack)env
        | _ -> processor rest_of_commands (Unit ::rest_of_stack) (update env n v))
    | ((Bind :: rest_of_commands),_ ) -> processor rest_of_commands (Error :: stack) env

    | ((If :: rest_of_commands), (x :: y :: Bool z :: rest_of_stack)) ->
        if z then processor rest_of_commands (x :: rest_of_stack) env
        else processor rest_of_commands (y :: rest_of_stack) env
    | ((If :: rest_of_commands), _) -> processor rest_of_commands (Error :: stack) env

    | _,_ -> raise(Failure "Fail")

    (*Bind and let ... end i could not figure out *)


    
    (*Fuctunality: 
    bind = I dont really get this but my best guess is ( you use the lower val in the stack as a key and the higher val as the value and return something called a :unit:)
    let ... end = makes a scope basiclly making a small stack that can only be used inside the let end aoe

    Fun = takes a name_1 and name_2 name_1 is the name of the function name_2 is the argument 
    funEnd= how you end a function required (anything inbtween this and fun is part of the function)
    call= I think this means you are using the function that you made 
    return = the way to return something from a fucntion 
    *)

in
let _ = processor cmmd_list [] []; in
close_out oc;
close_in ic;
;;

(*
interpreter "./tests_2/part2/input1.txt" "./outputs/test1.txt" ;;
interpreter "./tests_2/part2/input2.txt" "./outputs/test2.txt" ;;
interpreter "./tests_2/part2/input3.txt" "./outputs/test3.txt" ;;
interpreter "./tests_2/part2/input4.txt" "./outputs/test4.txt" ;;
interpreter "./tests_2/part2/input5.txt" "./outputs/test5.txt" ;;

interpreter "./tests_2/part2/input6.txt" "./outputs/test6.txt" ;;

interpreter "./tests_2/part2/input7.txt" "./outputs/test7.txt" ;;

interpreter "./tests_2/part2/input8.txt" "./outputs/test8.txt" ;;*)
