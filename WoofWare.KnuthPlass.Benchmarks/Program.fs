namespace WoofWare.KnuthPlass.Benchmarks

open BenchmarkDotNet.Running

module Program =

    [<EntryPoint>]
    let main args =
        let benchmarks =
            BenchmarkSwitcher.FromAssembly typeof<LineBreakingBenchmarks>.Assembly

        let args = if Array.isEmpty args then [| "--filter" ; "*" |] else args
        benchmarks.Run args |> Seq.iter ignore
        0
