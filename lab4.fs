open System

type 't btree =
    | Node of 't * 't btree * 't btree
    | Nil

// Map
let rec map f tree =
    match tree with
    | Nil -> Nil
    | Node(value, left, right) ->
        Node(f value, map f left, map f right)

// Fold
let rec fold f acc tree =
    match tree with
    | Nil -> acc
    | Node(value, left, right) ->
        let accLeft = fold f acc left
        let accMid = f accLeft value
        let accRight = fold f accMid right
        accRight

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
        if x<z then 
            Node(z, insert L x, R)    // Влево
        else 
            Node(z, L, insert R x)    // Вправо

let spaces n = 
    List.fold (fun s _ -> s+"  ") "" [0..n]

let printTree T = 
    let rec preorder node level =
        match node with
        | Nil -> ()
        | Node(value, left, right) ->
            // Выводим текущий узел с кол-вом пробелов: уровень
            printfn "%s%A" (spaces level) value
            // Рекурсивно выводим левое и правое поддеревья
            preorder left (level + 1)
            preorder right (level + 1)
    
    preorder T 0
    printfn ""

let compareSums tree =
    let (evenSum, oddSum) = 
        fold (fun (even, odd) value ->
            if value % 2 = 0 then
                (even + value, odd)
            else
                (even, odd + value)
        ) (0, 0) tree
    
    if evenSum > oddSum then
        printfn "Сумма четных чисел (%d) 
        больше суммы нечетных (%d)" evenSum oddSum
    elif oddSum > evenSum then
        printfn "Сумма нечетных чисел (%d) 
        больше суммы четных (%d)" oddSum evenSum
    else
        printfn "Суммы равны (%d)" evenSum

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
    
    let binTree = A |> List.fold insert Nil

    printfn "\nИсходное дерево чисел: "
    printTree binTree

    compareSums binTree

    printfn "\nВведите строки для создания дерева:"
    printfn "Введите количество строк: "
    let m = Console.ReadLine() |> Convert.ToInt32
    
    let stringList = 
        [ for i in 1..m do
            printfn "Введите строку %d:" i
            yield Console.ReadLine() ]
    
    let stringTree = stringList |> List.fold insert Nil
    
    printfn "\nИсходное дерево строк: "
    printTree stringTree

    printfn "\nВведите символ для добавления к строкам:"
    let input = Console.ReadLine()
    
    let symbol = 
        match input with
        | null | "" -> ' '
        | _ -> input.[0]
    
    let modifiedTree = map (fun str -> 
        string symbol + str) stringTree
    
    printfn "\nДерево после добавления символа 
    '%c' в начало каждой строки: " symbol
    printTree modifiedTree

    0
