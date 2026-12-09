namespace Fuzzy

// Модуль лингвистических переменных
module LinguisticVariable =

    // Создание универсальных записей с ограничением требований к обобщенному типу (объекты должны сравниваться между собой)
    type LinguisticVariable<'T when 'T : comparison> = {
        Name: string
        Terms: Map<'T, MembershipFunc>
    }

    // Сбор готовой лингвистической переменной с проверкой дубликатов
    let create (name: string) (pairs: ('T * (MembershipFunc)) list) : LinguisticVariable<'T> =
        let keys = List.map fst pairs
        if keys |> List.distinct |> List.length < keys.Length then
            failwith "Обнаружены дублирующиеся термы в списке"
        
        { Name = name; Terms = Map.ofList pairs }

    // Получение функции принадлежности по имени терма
    let getMembership (var: LinguisticVariable<'T>) (term: 'T) : float -> Degree =
        match var.Terms.TryFind term with
        | Some f -> f
        | None -> failwith $"Терм '{term}' не найден в переменной '{var.Name}'"

    /// Фаззификация: по входному числу возвращает степени принадлежности для всех термов
    let fuzzify (var: LinguisticVariable<'T>) (x: float) : ('T * Degree) list =
        var.Terms 
        // Обход и добавление всех элементов по порядку
        |> Map.fold (fun acc term membershipFunc -> (term, membershipFunc x) :: acc) []
        // Разворот списка (т.к. на предыдущем шаге элементы были в обратном порядке)
        |> List.rev