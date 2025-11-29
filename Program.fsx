open System
open System.Collections.Generic


// AST
type id = string

type expr =
    | Int of int
    | Var of id
    | Lam of id * expr
    | App of expr * expr
    | Let of id * expr * expr
    | LetRec of id * expr * expr
    | PFunc of id
    | Closure of expr * env
    | RClosure of expr * env * id
    | Op of id * int * expr list
    | Cond of expr * expr * expr
    // Lazy evaluation
    | Lazy of (unit -> expr)
    | Force of expr
    // Lists
    | List of expr list
    | Cons of expr * expr
    | Head of expr
    | Tail of expr
    | IsEmpty of expr

and env = Map<id,expr>


// Built-in functions
let funof =
    function
    | "+"  -> (function [Int(a);Int(b)] -> Int(a+b))
    | "-"  -> (function [Int(a);Int(b)] -> Int(a-b))
    | "*"  -> (function [Int(a);Int(b)] -> Int(a*b))
    | "/"  -> (function [Int(a);Int(b)] -> Int(a/b))
    | "="  -> (function [Int(a);Int(b)] -> if a=b then Int(1) else Int(0))
    | ">"  -> (function [Int(a);Int(b)] -> if a>b then Int(1) else Int(0))
    | "<"  -> (function [Int(a);Int(b)] -> if a<b then Int(1) else Int(0))
    | "<=" -> (function [Int(a);Int(b)] -> if a<=b then Int(1) else Int(0))
    | _    -> failwith "unknown operator"


// Evaluator
let rec eval expr env =
    match expr with
    | Int _ -> expr
    | Var x -> Map.find x env
    | Lam _ -> Closure(expr, env)
    | Let(id,e1,e2) ->
        let v = eval e1 env
        eval e2 (Map.add id v env)
    | LetRec(id,e1,e2) ->
        let newEnv = Map.add id (RClosure(e1,env,id)) env
        eval e2 newEnv
    | App(e1,e2) ->
        apply (eval e1 env) (eval e2 env)
    | PFunc f -> Op(f, 2, [])
    | Op(f,n,args) -> Op(f,n,args)
    | Cond(p,e1,e2) ->
        match eval p env with
        | Int 1 -> eval e1 env
        | _ -> eval e2 env
    | Lazy f -> eval (f()) env
    | Force e -> eval e env
    | List l -> List (List.map (fun x -> eval x env) l)
    | Cons(h,t) ->
        match eval t env with
        | List tl -> List ((eval h env)::tl)
        | _ -> failwith "tail must be list"
    | Head e ->
        match eval e env with
        | List(x::_) -> x
        | List([]) -> failwith "empty list"
        | _ -> failwith "head expects list"
    | Tail e ->
        match eval e env with
        | List(_::xs) -> List xs
        | List([]) -> failwith "empty list"
        | _ -> failwith "tail expects list"
    | IsEmpty e ->
        match eval e env with
        | List([]) -> Int 1
        | List(_)  -> Int 0
        | _ -> failwith "isempty expects list"

and apply f x =
    match f with
    | Closure(Lam(v,body), env) ->
        eval body (Map.add v x env)

    | RClosure(Lam(v,body), env, name) ->
        eval body (Map.add v x (Map.add name f env))

    | Op(f,n,args) ->
        if n = 1 then (funof f)(args @ [x])
        else Op(f, n-1, args @ [x])

    | _ -> failwith $"Cannot apply {f}"


// factorial using LetRec
let myFactorial =
    LetRec(
        "fact",
        Lam(
            "x",
            Cond(
                App(App(PFunc("<="), Var "x"), Int 1),
                Int 1,
                App(
                    App(PFunc("*"), Var "x"),
                    App(Var "fact", App(App(PFunc("-"), Var "x"), Int 1))
                )
            )
        ),
        App(Var "fact", Int 5)
    )

// Lazy example
let lazyExample =
    Let(
        "a",
        Lazy(fun () -> App(App(PFunc("+"), Int 2), Int 3)),
        Force(Var "a") // triggers evaluation
    )

// List example: [1;2;3]
let listExample =
    Cons(
        Int 1,
        Cons(
            Int 2,
            Cons(Int 3, List [])
        )
    )

let testHead = Head listExample
let testTail = Tail listExample
let testIsEmpty = IsEmpty listExample

// Run examples
printfn "Factorial = %A" (eval myFactorial Map.empty)
printfn "Lazy eval = %A" (eval lazyExample Map.empty)
printfn "List      = %A" (eval listExample Map.empty)
printfn "Head      = %A" (eval testHead Map.empty)
printfn "Tail      = %A" (eval testTail Map.empty)
printfn "IsEmpty   = %A" (eval testIsEmpty Map.empty)
