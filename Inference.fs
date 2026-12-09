namespace Fuzzy

// Модуль нечеткого логического вывода
module Inference =

    // Способ активизации (импликации) выходного графика
    type ImplicationMethod =
        | MamdaniMin    // Обрезка верхушки графика по уровню истинности (min)
        | LarsenProduct // Масштабирование высоты графика умножением (product)

    // Дерево условий (посылка правила "ЕСЛИ...")
    type Antecedent<'T> =

        // Базовое утверждение (varName = term)
        | Is of varName: string * term: 'T

        // Пересечение двух условий 
        | And of left: Antecedent<'T> * right: Antecedent<'T>

        // Объединение двух условий
        | Or of left: Antecedent<'T> * right: Antecedent<'T>

        // Отрицание
        | Not of expr: Antecedent<'T>

    // Заключение правила ("ТО...")
    type Consequent<'T> = {
        VarName: string
        Term: 'T
    }

    // Полное нечеткое правило с весом важности (по умолчанию 1.0)
    type FuzzyRule<'T> = {
        Condition: Antecedent<'T>
        Conclusion: Consequent<'T>
        Weight: float
    }

    // Вспомогательная функция создания правила со стандартным весом 1.0
    let createRule (condition: Antecedent<'T>) (outVar: string) (outTerm: 'T) : FuzzyRule<'T> =
        {
            Condition = condition
            Conclusion = {VarName = outVar; Term = outTerm}
            Weight = 1.0
        }

    // Вспомогательная функция: применяет T-норму напрямую к двум числам
    let private evalTNorm (tnorm: FuzzyOps.TNorm) (a: Degree) (b: Degree) : Degree =
        match tnorm with
        | FuzzyOps.Min -> min a b
        | FuzzyOps.Product -> a * b
        | FuzzyOps.BoundedProduct -> max 0.0 (a + b - 1.0)
        | FuzzyOps.WeightedMin w -> w * min a b + (1.0 - w) * (a * b)

    // Вспомогательная функция: применяет T-конорму напрямую к двум числам
    let private evalTConorm (tconorm: FuzzyOps.TConorm) (a: Degree) (b: Degree) : Degree =
        match tconorm with
        | FuzzyOps.Max -> max a b
        | FuzzyOps.ProbabilisticSum -> a + b - (a * b)
        | FuzzyOps.BoundedSum -> min 1.0 (a + b)
        | FuzzyOps.WeightedMax w -> w * max a b + (1.0 - w) * (a + b - a * b)

    // Вспомогательная функция: достает степень принадлежности из фаззифицированных входных данных
    let private findDegree (inputs: (string * ('T * Degree) list) list) (varName: string) (term: 'T) : Degree =
        match inputs |> List.tryFind (fun (name, _) -> name = varName) with
        | None -> failwithf "Входная переменная '%s' не найдена в данных фаззификации" varName
        | Some (_, terms) ->
            match terms |> List.tryFind (fun (t, _) -> t = term) with
            | None -> failwithf "Терм '%A' не найден во входной переменной '%s'" term varName
            | Some (_, degree) -> degree

    // Оценка условия (агрегирование посылки правила) с рекурсией (rec)
    let rec evaluateAntecedent
        (tnorm: FuzzyOps.TNorm)
        (tconorm: FuzzyOps.TConorm)
        (inputs: (string * ('T * Degree) list) list)
        (antecedent: Antecedent<'T>) : Degree =
        match antecedent with
        // Если базовое утверждение - находим элемент в списке
        | Is (varName, term) ->
            findDegree inputs varName term
        // Если отрицание - рекурсивно вычисляем expr и вычитаем из 1
        | Not expr ->
            1.0 - evaluateAntecedent tnorm tconorm inputs expr
        // Если И - применяем нечеткую операцию из T-нормы
        | And (left, right) ->
            let a = evaluateAntecedent tnorm tconorm inputs left
            let b = evaluateAntecedent tnorm tconorm inputs right
            evalTNorm tnorm a b
        // Если ИЛИ - применяем нечеткую операцию из T-конормы
        | Or (left, right) ->
            let a = evaluateAntecedent tnorm tconorm inputs left
            let b = evaluateAntecedent tnorm tconorm inputs right
            evalTConorm tconorm a b

    // Активизация вывода (импликация на выходную функцию принадлежности)
    let applyImplication (method: ImplicationMethod) (activation: Degree) (muOut: MembershipFunc) : MembershipFunc =
        // Если правило не сработало, сразу возвращаем нулевую функцию
        if activation <= 0.0 then
            fun _ -> 0.0
        else
            match method with
            | MamdaniMin ->
                fun x -> min activation (muOut x)
            | LarsenProduct ->
                fun x -> activation * (muOut x)

    // Вычисление одного правила целиком
    let evaluateRule
        (tnorm: FuzzyOps.TNorm)
        (tconorm: FuzzyOps.TConorm)
        (implication: ImplicationMethod)
        (outputVar: LinguisticVariable.LinguisticVariable<'T>)
        (inputs: (string * ('T * Degree) list) list)
        (rule: FuzzyRule<'T>) : MembershipFunc =
        
        let rawActivation = evaluateAntecedent tnorm tconorm inputs rule.Condition
        let weightedActivation = Degree.clamp (rawActivation * rule.Weight)
        
        if weightedActivation <= 0.0 then
            fun _ -> 0.0
        else
            let muOut = LinguisticVariable.getMembership outputVar rule.Conclusion.Term
            applyImplication implication weightedActivation muOut

    // Аккумуляция (объединение урезанных графиков всех правил в одну функцию)
    let accumulate (tconorm: FuzzyOps.TConorm) (activatedFuncs: MembershipFunc list) : MembershipFunc =
        match activatedFuncs with
        | [] -> fun _ -> 0.0
        | [ single ] -> single
        | x :: xs ->
            xs |> List.fold (fun accMu currentMu -> FuzzyOps.union tconorm accMu currentMu) x

    // Главная точка входа модуля: выполняет весь цикл нечеткого вывода по базе правил
    let infer
        (tnorm: FuzzyOps.TNorm)
        (tconorm: FuzzyOps.TConorm)
        (implication: ImplicationMethod)
        (outputVar: LinguisticVariable.LinguisticVariable<'T>)
        (inputs: (string * ('T * Degree) list) list)
        (rules: FuzzyRule<'T> list) : MembershipFunc =
        
        rules
        |> List.map (evaluateRule tnorm tconorm implication outputVar inputs)
        |> accumulate tconorm
