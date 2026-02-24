// Аблаева Алина КМБ-2

// Создание списка из n одинаковых элементов
let dub_list len element =
    let mutable result = []
    for i in 0 .. len-1 do
        result <- int element :: result
    result  

// Вычисление произведения цифр числа рекурсивно
let rec mul_digit n =
    if n = 0 then
        1
    else
        (n % 10) * mul_digit (n / 10)

// Вставка элемента в список на указанную позицию
let rec insert pos elem list =
    if list = [] then
        // Пустой список
        if pos = 0 then
            [elem]
        else
            failwith "Ошибка: выход за диапазон допустимых значений"
    else
        // Непустой список
        let head = list.Head
        let tail = list.Tail
        
        if pos = 0 then
            elem :: head :: tail
        else
            head :: insert (pos - 1) elem tail

// Удаление элемента из списка на указанной позиции
let rec remove pos list =
    if list = [] then
        // Пустой список
        failwith "Ошибка: список пуст, нельзя удалить элемент"
    else
        // Непустой список
        let head = list.Head
        let tail = list.Tail
        
        if pos = 0 then
            // Удаляем первый элемент - возвращаем хвост
            tail
        else
            // Сохраняем голову и рекурсивно удаляем из хвоста с позицией pos-1
            head :: remove (pos - 1) tail

// Получение элемента из списка по указанной позиции
let rec get pos list =
    if list = [] then
        // Пустой список
        failwith "Ошибка: список пуст"
    else
        // Непустой список
        let head = list.Head
        let tail = list.Tail
        
        if pos = 0 then
            head  // Возвращаем первый элемент
        else
            get (pos - 1) tail  // Ищем дальше

// Поиск первой позиции элемента в списке по значению
let rec find value list =
    if list = [] then
        // Пустой список - элемент не найден
        failwith "Элемент не найден"
    else
        // Непустой список
        let head = list.Head
        let tail = list.Tail
        
        if head = value then
            0  // Нашли - возвращаем позицию 0
        else
            // Ищем дальше, прибавляем 1 к результату
            let pos = find value tail
            pos + 1

// Сцепка двух списков
let rec concat list1 list2 =
    if list1 = [] then
        // Первый список пуст - возвращаем второй список
        list2
    else
        // Первый список не пуст
        let head = list1.Head
        let tail = list1.Tail
        
        // Сохраняем голову первого списка и рекурсивно сцепляем хвост с list2
        head :: concat tail list2

// Точка входа
[<EntryPoint>]
let main argv =

    // Обработка данных: список
    printf "Введите элемент: "
    let element = System.Console.ReadLine()

    printf "Введите количество элементов: "
    let len = int(System.Console.ReadLine())

    let list = dub_list len element

    printfn "Созданный список: %A" list

    // Обработка данных: число
    printfn "Введите число: "

    let number = int(System.Console.ReadLine())

    if number <> 0 then
        let result = mul_digit number
        printfn "Произведение цифр числа: %d" result
    else 
        printfn "0"

     // Функции основных операций над списками
    let mutable cur_list = [10; 20; 30; 40; 50]
    printfn "Исходный список: %A" cur_list
    printf "Введите позицию для вставки: "
    let pos = int(System.Console.ReadLine())
    printf "Введите элемент для вставки: "
    let elem = int(System.Console.ReadLine())
    cur_list <- insert pos elem cur_list
    printfn "Итоговый список: %A" cur_list

    printfn "Исходный список: %A" cur_list
    printf "Введите позицию для удаления: "
    let pos = int(System.Console.ReadLine())
    cur_list <- remove pos cur_list
    printfn "Итоговый список: %A" cur_list

    printf "Введите позицию элемента: "
    let pos = int(System.Console.ReadLine())
    let result = get pos cur_list
    printfn "Значение элемента: %d" result

    printf "Введите значение элемента: "
    let element = int(System.Console.ReadLine())
    let result = find element cur_list
    printfn "Позиция элемента: %d" result

    // Сцепление двух списков
    let listA = [1; 2; 3]
    let listB = [4; 5; 6]

    printfn "Список А: %A" listA
    printfn "Список B: %A" listB

    let result1 = concat listA listB
    printfn "Сцепление списка А + B: %A" result1  // [1; 2; 3; 4; 5; 6]

    0
