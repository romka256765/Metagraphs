namespace Fuzzy

open System

// Модуль создания и изменения функций принадлежности
module Membership =

    // Треугольная функция
    let triangle (a: float) (b: float) (c: float) : MembershipFunc =
        fun x ->
            if x <= a || x >= c then 0.0
            elif x = b then 1.0
            elif x < b then (x - a) / (b - a)
            else (c - x) / (c - b)

    // Трапециевидная функция 
    let trapezoid (a: float) (b: float) (c: float) (d: float) : MembershipFunc =
        fun x ->
            if x <= a || x >= d then 0.0
            elif x >= b && x <= c then 1.0
            elif x < b then (x - a) / (b - a)
            else (d - x) / (d - c)

    // Гауссова функция
    let gaussian (mean: float) (sigma: float) : MembershipFunc =
        if sigma <= 0.0 then failwith "Значение сигма должно быть строго положительным" // Отвечает за ширину распределения
        let denom = 2.0 * sigma * sigma // Промежуточное вычисление 
        fun x ->
            let diff = x - mean
            Math.Exp(-(diff * diff) / denom)


    // Альфа-срез
    let alphaCut (alpha: float) (mu: MembershipFunc) : MembershipFunc = 
            if alpha < 0.0 || alpha > 1.0 then
                failwith "Уровень alpha должен быть в пределах [0.0; 1.0]"
            fun x -> 
                let a = mu x
                if a >= alpha then a else 0.0