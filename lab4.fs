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

let printTree T = 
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

// Функция для сравнения сумм с использованием iterh
let sumTree tree =
    let rec collectRes node (evenAcc, oddAcc) =
        match node with
        | Nil -> (evenAcc, oddAcc)
        | Node(value, left, right) ->
            // Обрабатываем текущий узел
            let newEven, newOdd = 
                if value % 2 = 0 then
                    (evenAcc + value, oddAcc)
                else
                    (evenAcc, oddAcc + value)
            
            // Обрабатываем левое и правое поддеревья
            let leftEven, leftOdd = collectRes left (newEven, newOdd)
            collectRes right (leftEven, leftOdd)

    let evenSum, oddSum = collectRes tree (0, 0)
    
    (evenSum, oddSum)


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
    printTree binTree

    let evenSum, oddSum = sumTree binTree

    if evenSum > oddSum then
        printfn "Сумма четных (%d) больше нечетных (%d)" 
            evenSum 
            oddSum
    elif oddSum > evenSum then
        printfn "Сумма нечетных (%d) больше четных (%d)" 
            oddSum 
            evenSum
    else
        printfn "Суммы равны (%d)" evenSum

    printfn "\nВведите символ для добавления к числам:"
    let input = Console.ReadLine()
    
    let symbol = 
        match input with
        | null | "" -> ' '
        | _ -> input.[0]
    
    let formTree = formNum binTree (fun n -> string symbol + string n)
    
    printfn "\nДерево после добавления символа '%c': " symbol
    printTree formTree

    0
    
