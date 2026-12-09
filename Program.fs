namespace Fuzzy

open System
open System.Diagnostics
open System.Globalization

// Модуль основной программы для бенчмарка производительности
module Program =

    [<EntryPoint>]
    let main argv =
        // Настраиваем инвариантную культуру (точка как разделитель дробей при выводе, как в C# и Rust)
        CultureInfo.CurrentCulture <- CultureInfo.InvariantCulture

        // Чтение управляющих параметров нагрузки из argv
        let iterations = if argv.Length > 0 then int argv.[0] else 100_000 // Основное число итераций
        let gridStep = if argv.Length > 1 then float argv.[1] else 0.1 // Шаг дефаззификации
        let weight = if argv.Length > 2 then float argv.[2] else 0.7 // Вес для WeightedMin / WeightedMax
        let alphaLevel = if argv.Length > 3 then float argv.[3] else 0.2 // Порог альфа-среза
        let warmupIterations = if argv.Length > 4 then int argv.[4] else 10_000  // Число прогревочных итераций

        // Инициализация лингвистических переменных и базы правил (вне замера)
        let tempVar =
            LinguisticVariable.create "Температура" [
                "Холодно", Membership.gaussian 5.0 5.0
                "Тепло",   Membership.gaussian 15.0 5.0
                "Жарко",   Membership.gaussian 25.0 5.0
            ]

        let humidityVar =
            LinguisticVariable.create "Влажность" [
                "Сухо",      Membership.gaussian 20.0 15.0
                "Нормально", Membership.gaussian 50.0 15.0
                "Влажно",    Membership.gaussian 85.0 15.0
            ]

        let powerVar =
            LinguisticVariable.create "Мощность" [
                "Низкая",  Membership.gaussian 10.0 17.0
                "Средняя", Membership.gaussian 50.0 17.0
                "Высокая", Membership.gaussian 85.0 17.0
            ]

        let rules = [
            Inference.createRule (Inference.Is ("Температура", "Холодно")) "Мощность" "Низкая"
            Inference.createRule 
                (Inference.And (Inference.Is ("Температура", "Тепло"), Inference.Is ("Влажность", "Нормально"))) 
                "Мощность" "Средняя"
            Inference.createRule 
                (Inference.Or (Inference.Is ("Температура", "Жарко"), Inference.Is ("Влажность", "Влажно"))) 
                "Мощность" "Высокая"
        ]

        // Предварительно создаем операторы с заданным весом
        let tnorm = FuzzyOps.WeightedMin weight
        let tconorm = FuzzyOps.WeightedMax weight

        // Функция одного полного цикла вывода (детерминированная генерация входов)
        let runSingleIteration (i: int) : float =
            // Детерминированные входы по индексу i (одинаковая формула для F#, C# и Rust)
            let tempInput = float (i % 450) * 0.1 // Диапазон от 0.0 до 44.9°C
            let humidityInput = float ((i * 7) % 1000) * 0.1 // Диапазон от 0.0 до 99.9%

            // Фаззификация
            let fuzzifiedTemp = LinguisticVariable.fuzzify tempVar tempInput
            let fuzzifiedHumidity = LinguisticVariable.fuzzify humidityVar humidityInput

            let inputs = [
                "Температура", fuzzifiedTemp
                "Влажность",   fuzzifiedHumidity
            ]

            // Логический вывод (Inference)
            let rawResultCurve =
                Inference.infer
                    tnorm
                    tconorm
                    Inference.LarsenProduct
                    powerVar
                    inputs
                    rules

            // Альфа-срез
            let filteredResultCurve = Membership.alphaCut alphaLevel rawResultCurve

            // Дефаззификация
            Defuzzification.centroid 0.0 100.0 gridStep filteredResultCurve

        // Прогрев (Warmup) 
        let mutable warmupSink = 0.0
        for i = 0 to warmupIterations - 1 do
            warmupSink <- warmupSink + runSingleIteration i

        // Очищаем мусор после прогрева перед началом чистого замера
        GC.Collect()
        GC.WaitForPendingFinalizers()
        GC.Collect()

        // Основной замер времени, памяти и расчет контрольной суммы
        let allocBefore = GC.GetAllocatedBytesForCurrentThread()
        let sw = Stopwatch.StartNew()

        let mutable checksum = 0.0
        for i = 0 to iterations - 1 do
            checksum <- checksum + runSingleIteration i

        sw.Stop()
        let allocAfter = GC.GetAllocatedBytesForCurrentThread()

        // Расчет метрик производительности
        let elapsedMs = sw.Elapsed.TotalMilliseconds
        let allocatedMb = float (allocAfter - allocBefore) / (1024.0 * 1024.0)
        let peakWorkingSetMb = float (Process.GetCurrentProcess().PeakWorkingSet64) / (1024.0 * 1024.0)

        // Вывод
        printfn "lang=FSharp"
        printfn "iterations=%d" iterations
        printfn "step=%.4f" gridStep
        printfn "time_ms=%.2f" elapsedMs
        printfn "alloc_mb=%.2f" allocatedMb
        printfn "peak_ram_mb=%.2f" peakWorkingSetMb
        printfn "checksum=%.6f" checksum
                 
        0 // Код успешного завершения программы
