namespace Fuzzy

// Модуль нечетких операций
module FuzzyOps = 
    type TConorm =
        | Max                           //максимум из принадлежностей
        | ProbabilisticSum              //вероятностная сумма
        | BoundedSum                    //ограниченная сумма
        | WeightedMax of weight: float  //насколько сильно доверяем макс относительно суммы

    let union (tconorm: TConorm) (muA: float -> float) (muB: float -> float) : float -> float =
        match tconorm with
        | Max -> fun x -> max (muA x) (muB x)
        | ProbabilisticSum -> fun x ->
            let a = muA x
            let b = muB x
            a + b - (a * b)
        | BoundedSum -> fun x ->
            let s = muA x + muB x
            if s > 1.0 then 1.0 else s
        | WeightedMax w ->
            fun x ->
                let a = muA x
                let b = muB x
                w * max a b + (1.0 - w) * (a + b - a * b)

    type TNorm =
        | Min                               //минимум из принадлежностей
        | Product                           //алгебраическое произведение
        | BoundedProduct                    //ограниченная разность (Лукасевича)
        | WeightedMin of weight: float      //насколько доверяем мин относительно произведения
    
    let intersect (tnorm : TNorm) (muA : float -> float) (muB: float -> float) : float -> float =
        match tnorm with
        | Min -> fun x -> min (muA x) (muB x)
        | Product -> fun x -> (muA x) * (muB x)
        | BoundedProduct -> fun x -> max 0.0 (muA x + muB x - 1.0)
        | WeightedMin w ->
            fun x ->
                let a = muA x
                let b = muB x
                w * min a b + (1.0 - w) * (a * b)
