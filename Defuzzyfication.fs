namespace Fuzzy

// Модуль дефаззификации (перевода итоговой функции принадлежности в одно четкое число)
module Defuzzification =

    // 1. Метод центра тяжести (Centroid / Center of Gravity - COG)
    // Самый популярный и точный метод: находит геометрический центр масс фигуры
    // под кривой итоговой функции принадлежности на отрезке [minX; maxX] с шагом step.
    let centroid (minX: float) (maxX: float) (step: float) (mu: MembershipFunc) : float =
        if step <= 0.0 then
            failwith "Шаг интегрирования (step) должен быть строго положительным"
        if minX >= maxX then
            failwith "Левая граница (minX) должна быть меньше правой границы (maxX)"

        let mutable numerator = 0.0   // Числитель: сумма произведений (x * mu(x))
        let mutable denominator = 0.0 // Знаменатель: сумма значений mu(x) (площадь фигуры)
        let mutable x = minX

        // Проходим по сетке от minX до maxX без создания промежуточных списков (без нагрузки на GC)
        while x <= maxX do
            let y = mu x
            if y > 0.0 then
                numerator <- numerator + (x * y)
                denominator <- denominator + y
            x <- x + step

        // Защита от деления на ноль (если ни одно правило не сработало и площадь равна 0)
        if denominator = 0.0 then
            (minX + maxX) / 2.0 // Возвращаем середину диапазона по умолчанию
        else
            numerator / denominator

    // 2. Метод среднего максимума (Mean of Maxima - MOM)
    // Находит все точки x, в которых функция принадлежности достигает своего
    // максимального значения, и вычисляет их среднее арифметическое.
    // Работает быстрее центра тяжести, хорошо подходит для задач классификации.
    let meanOfMaxima (minX: float) (maxX: float) (step: float) (mu: MembershipFunc) : float =
        if step <= 0.0 then
            failwith "Шаг сетки (step) должен быть строго положительным"
        if minX >= maxX then
            failwith "Левая граница (minX) должна быть меньше правой границы (maxX)"

        let mutable maxDegree = 0.0
        let mutable sumMaxX = 0.0
        let mutable countMax = 0
        let mutable x = minX
        let epsilon = 1e-9 // Допуск для сравнения чисел с плавающей точкой

        while x <= maxX do
            let y = mu x
            if y > maxDegree + epsilon then
                // Нашли новый, более высокий максимум — сбрасываем счетчики
                maxDegree <- y
                sumMaxX <- x
                countMax <- 1
            elif abs (y - maxDegree) <= epsilon && y > 0.0 then
                // Нашли еще одну точку на том же плато максимума — добавляем к среднему
                sumMaxX <- sumMaxX + x
                countMax <- countMax + 1
            x <- x + step

        if countMax = 0 || maxDegree = 0.0 then
            (minX + maxX) / 2.0
        else
            sumMaxX / float countMax

    // 3. Метод бисектрисы (Bisector / Center of Area - COA)
    // Находит такую точку x, которая делит площадь под графиком ровно на две равные части.
    let bisector (minX: float) (maxX: float) (step: float) (mu: MembershipFunc) : float =
        if step <= 0.0 then
            failwith "Шаг сетки (step) должен быть строго положительным"
        if minX >= maxX then
            failwith "Левая граница (minX) должна быть меньше правой границы (maxX)"

        // Первый проход: вычисляем общую площадь под кривой
        let mutable totalArea = 0.0
        let mutable x = minX
        while x <= maxX do
            totalArea <- totalArea + (mu x)
            x <- x + step

        if totalArea = 0.0 then
            (minX + maxX) / 2.0
        else
            // Второй проход: ищем точку, в которой накопленная площадь достигнет половины от общей
            let halfArea = totalArea / 2.0
            let mutable currentArea = 0.0
            let mutable currentX = minX
            let mutable found = false

            while currentX <= maxX && not found do
                currentArea <- currentArea + (mu currentX)
                if currentArea >= halfArea then
                    found <- true
                else
                    currentX <- currentX + step

            currentX
