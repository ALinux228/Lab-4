open System

type 't btree =
    | Node of 't * 't btree * 't btree
    | Nil

let iterh trav f t =
    let rec tr t h =
        match t with
        | Node (x,L,R) -> 
            trav (fun () -> (f x h))      // Корень
                 (fun () -> tr L (h+1))   // Левое поддерево
                 (fun () -> tr R (h+1))   // Правое поддерево
        | Nil -> ()
    tr t 0

let infix root left right = 
    (left(); root(); right())

let rec insert t x =
    match t with
    | Nil -> Node(x,Nil,Nil)
    | Node(z,L,R) -> 
        if x<z then Node(z, insert L x, R)    // Влево
        else Node(z, L, insert R x)           // Вправо

let spaces n = 
    List.fold (fun s _ -> s+"  ") "" [0..n]

let print_tree T = 
    let rec preorder node level =
        match node with
        | Nil -> ()
        | Node(value, left, right) ->
            // Выводим текущий узел с количеством пробелов = уровень
            printfn "%s%A" (spaces level) value
            // Рекурсивно выводим левое и правое поддеревья
            preorder left (level + 1)
            preorder right (level + 1)
    
    preorder T 0
    printfn ""

// Преобразование чисел в строки
let rec formNum tree format =
    match tree with
    | Nil -> Nil
    | Node(value, left, right) ->
        Node(format value, 
             formNum left format, 
             formNum right format)


[<EntryPoint>]
let main args =
    
    let A =
        [
            let r = new Random()                  
            printfn "Введите количество элементов: "
            let n = Console.ReadLine() |> Convert.ToInt32  
            for i in 1..n do                         
                yield r.Next(-200, 200)             
        ]
    
    let binTree = A |> List.fold insert Nil  // Сворачиваем список в дерево

    printfn "\nИсходное дерево: "
    print_tree binTree

    printfn "\nВведите символ для добавления к числам:"
    let input = Console.ReadLine()
    
    let symbol = 
        match input with
        | null | "" -> ' '
        | _ -> input.[0]
    
    let formTree = formNum binTree (fun n -> string symbol + string n)
    
    printfn "\nДерево после добавления символа '%c': " symbol
    print_tree formTree

    0
    