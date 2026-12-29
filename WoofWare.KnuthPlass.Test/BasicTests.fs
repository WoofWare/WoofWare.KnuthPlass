namespace WoofWare.KnuthPlass.Test

open NUnit.Framework
open WoofWare.KnuthPlass
open FsUnitTyped

[<TestFixture>]
module BasicTests =

    [<Test>]
    let ``Unavoidable overflow stays local to the oversized words`` () =
        let words = [ "abcde" ; "abcdef" ; "abcdef" ; "xyz" ; "abcdef" ; "123" ]

        Text.format
            (LineBreakOptions.DefaultMonospace 5.f)
            Text.defaultWordWidth
            Items.monospaceGlue
            Hyphenation.DEFAULT_PENALTY
            TestHelpers.noHyphenation
            (String.concat " " words)
        |> shouldEqual (String.concat System.Environment.NewLine words)

    [<Test>]
    let ``Rescue makes progress across a run of oversized words`` () =
        let count = 512

        let items =
            Array.init
                (count * 2 - 1)
                (fun i ->
                    if i % 2 = 0 then
                        Items.box 6.f
                    else
                        Glue Items.monospaceGlue
                )

        LineBreaker.breakLines (LineBreakOptions.DefaultMonospace 5.f) items
        |> Array.map (fun line -> line.End)
        |> shouldEqual (Array.init count (fun i -> min items.Length (2 * i + 2)))

    [<Test>]
    let ``Single word fits on one line`` () =
        let items = [| Items.box 50.0f |]
        let options = LineBreakOptions.Default 100.0f
        let lines = LineBreaker.breakLines options items

        lines.Length |> shouldEqual 1
        lines.[0].Start |> shouldEqual 0
        lines.[0].End |> shouldEqual 1

    [<Test>]
    let ``Two words with space fit on one line`` () =
        let items = [| Items.box 30.0f ; Items.glue 10.0f 5.0f 3.0f ; Items.box 40.0f |]
        let options = LineBreakOptions.Default 100.0f
        let lines = LineBreaker.breakLines options items

        lines.Length |> shouldEqual 1
        lines.[0].Start |> shouldEqual 0
        lines.[0].End |> shouldEqual 3

    [<Test>]
    let ``Empty paragraph returns empty lines`` () =
        let items = [||]
        let options = LineBreakOptions.Default 100.0f
        let lines = LineBreaker.breakLines options items

        lines.Length |> shouldEqual 0

    [<Test>]
    let ``Single box wider than line width produces overfull line`` () =
        // TeX does not fail on an overfull box. On the final pass it keeps an active node
        // and allows an overfull box rather than aborting (tex.web:16815-16829).
        // The paragraph succeeds with an overfull line.
        let items = [| Items.box 150.0f |]
        let options = LineBreakOptions.Default 100.0f

        let lines = LineBreaker.breakLines options items

        lines.Length |> shouldEqual 1
        lines.[0].Start |> shouldEqual 0
        lines.[0].End |> shouldEqual 1
        // Overfull with no shrink: we return -1.0f as our convention (maximally compressed)
        lines.[0].AdjustmentRatio |> shouldEqual -1.0f

    [<Test>]
    let ``Large paragraph with 50000 items completes without error`` () =
        let rng = System.Random 42 // Fixed seed for reproducibility

        let items = ResizeArray<Item> ()

        for _ in 1..50000 do
            // Add word with random width
            let wordWidth = 3.0f + rng.NextSingle () * 5.0f
            items.Add (Items.box wordWidth)

            // 10% chance of a hyphenation point
            if rng.NextDouble () < 0.1 then
                items.Add (Items.penalty 0.0f 50.0f true) // Flagged penalty for hyphen
                items.Add (Items.box (rng.NextSingle () * 5.0f))

            // Add space
            items.Add (Items.glue 1.0f 0.5f 0.2f)

        LineBreaker.breakLines (LineBreakOptions.Default 100.0f) (items.ToArray ())
        |> ignore

        ()

    /// Regression test: the algorithm should not produce an overfull line when a feasible solution exists.
    /// This case was found by property-based testing with text:
    /// "snwzmxz noume iuvwqqfwtl ppvrmgekwx aofpb xwtiycijr eiejo kmtwvjtgb ooantpfhnq bzlazhoxra rpjrglpvn fyyflb rxxeavtfcv toh nlzainy coygriefm"
    /// at line width 97.
    [<Test>]
    let ``No overfull line when feasible solution exists - regression`` () =
        // Explicit items equivalent to Text.format output for the string below
        // for text = "snwzmxz noume iuvwqqfwtl ppvrmgekwx aofpb xwtiycijr eiejo kmtwvjtgb ooantpfhnq bzlazhoxra rpjrglpvn fyyflb rxxeavtfcv toh nlzainy coygriefm"
        // Glue: width=1, stretch=0.5, shrink=1/3
        let items =
            [|
                Items.box 7.0f // snwzmxz
                Items.glue 1.0f 0.5f (1.0f / 3.0f)
                Items.box 5.0f // noume
                Items.glue 1.0f 0.5f (1.0f / 3.0f)
                Items.box 2.0f // iu (hyphen point)
                Items.penalty 1.0f 50.0f true
                Items.box 8.0f // vwqqfwtl
                Items.glue 1.0f 0.5f (1.0f / 3.0f)
                Items.box 7.0f // ppvrmge (hyphen point)
                Items.penalty 1.0f 50.0f true
                Items.box 3.0f // kwx
                Items.glue 1.0f 0.5f (1.0f / 3.0f)
                Items.box 2.0f // ao (hyphen point)
                Items.penalty 1.0f 50.0f true
                Items.box 3.0f // fpb
                Items.glue 1.0f 0.5f (1.0f / 3.0f)
                Items.box 5.0f // xwtiy (hyphen point)
                Items.penalty 1.0f 50.0f true
                Items.box 4.0f // cijr
                Items.glue 1.0f 0.5f (1.0f / 3.0f)
                Items.box 5.0f // eiejo
                Items.glue 1.0f 0.5f (1.0f / 3.0f)
                Items.box 9.0f // kmtwvjtgb
                Items.glue 1.0f 0.5f (1.0f / 3.0f)
                Items.box 3.0f // ooa (hyphen point)
                Items.penalty 1.0f 50.0f true
                Items.box 7.0f // ntpfhnq
                Items.glue 1.0f 0.5f (1.0f / 3.0f)
                Items.box 4.0f // bzla (hyphen point)
                Items.penalty 1.0f 50.0f true
                Items.box 3.0f // zho (hyphen point)
                Items.penalty 1.0f 50.0f true
                Items.box 3.0f // xra
                Items.glue 1.0f 0.5f (1.0f / 3.0f)
                Items.box 9.0f // rpjrglpvn
                Items.glue 1.0f 0.5f (1.0f / 3.0f)
                Items.box 3.0f // fyy (hyphen point)
                Items.penalty 1.0f 50.0f true
                Items.box 3.0f // flb
                Items.glue 1.0f 0.5f (1.0f / 3.0f)
                Items.box 5.0f // rxxea (hyphen point)
                Items.penalty 1.0f 50.0f true
                Items.box 5.0f // vtfcv
                Items.glue 1.0f 0.5f (1.0f / 3.0f)
                Items.box 3.0f // toh
                Items.glue 1.0f 0.5f (1.0f / 3.0f)
                Items.box 7.0f // nlzainy
                Items.glue 1.0f 0.5f (1.0f / 3.0f)
                Items.box 3.0f // coy (hyphen point)
                Items.penalty 1.0f 50.0f true
                Items.box 6.0f // griefm
                Items.glue 0.0f System.Single.PositiveInfinity 0.0f
                Items.forcedBreak ()
            |]

        let lineWidth = 97.0f
        let options = LineBreakOptions.Default lineWidth

        let lines = LineBreaker.breakLines options items

        // Helper: compute line width excluding trailing glue, including penalty width
        let computeLineWidth (startIdx : int) (endIdx : int) : float32 =
            let mutable width = 0.0f

            for i = startIdx to endIdx - 1 do
                match items.[i] with
                | Box b -> width <- width + b.Width
                | Glue g -> width <- width + g.Width
                | Penalty _ -> ()

            // Exclude trailing glue, but include penalty width (for hyphens)
            if endIdx > 0 && endIdx <= items.Length then
                match items.[endIdx - 1] with
                | Glue g -> width <- width - g.Width
                | Penalty p -> width <- width + p.Width
                | _ -> ()

            width

        // Helper: compute shrink available on a line, excluding trailing glue
        let computeLineShrink (startIdx : int) (endIdx : int) : float32 =
            let mutable shrink = 0.0f

            for i = startIdx to endIdx - 1 do
                match items.[i] with
                | Glue g -> shrink <- shrink + g.Shrink
                | _ -> ()

            // Exclude trailing glue
            if endIdx > 0 && endIdx <= items.Length then
                match items.[endIdx - 1] with
                | Glue g -> shrink <- shrink - g.Shrink
                | _ -> ()

            shrink

        // Check if any line is overfull (width exceeds target even with maximum shrink)
        let isOverfull (startIdx : int) (endIdx : int) : bool =
            let width = computeLineWidth startIdx endIdx
            let shrink = computeLineShrink startIdx endIdx
            let minPossibleWidth = width - shrink
            minPossibleWidth > lineWidth + 1e-6f

        // Assert no line is overfull - a feasible solution exists for this input
        for line in lines do
            if isOverfull line.Start line.End then
                failwithf
                    "Overfull line from %d to %d: width=%.2f, shrink=%.2f, min=%.2f > lineWidth=%.2f"
                    line.Start
                    line.End
                    (computeLineWidth line.Start line.End)
                    (computeLineShrink line.Start line.End)
                    (computeLineWidth line.Start line.End - computeLineShrink line.Start line.End)
                    lineWidth

    /// Regression test for floating-point precision issue in ratio >= -1.0 check.
    /// Cumulative sums can accumulate small errors (e.g., shrink=0.9999998808 instead of 1.0),
    /// causing ratio to be -1.0000001 instead of -1.0, which incorrectly fails the feasibility check.
    [<Test>]
    let ``Floating-point precision does not cause feasible break to be rejected`` () =
        // This test case was found by property-based testing.
        // The issue: line breaks at boundaries can have ratio exactly at -1.0, but due to
        // accumulated floating-point errors in shrink, the ratio becomes slightly less than -1.0,
        // which incorrectly fails the feasibility check.
        let text = "zaonlji divdvp w yduxqrk hajq kqqgyr wtvbukx bvupitzy zbood lqgqfffk"
        let lineWidth = 23.0f

        let items = TestHelpers.fromStringNoHyphenation text
        let options = LineBreakOptions.Default lineWidth
        let lines = LineBreaker.breakLines options items

        // The algorithm should find a multi-line solution, not fall back to a single overfull line.
        lines.Length |> shouldBeGreaterThan 1

        // Lines should partition the input
        lines.[0].Start |> shouldEqual 0
        lines.[lines.Length - 1].End |> shouldEqual items.Length

        // No line should be overfull (min width > line width)
        for line in lines do
            let mutable width = 0.0f
            let mutable shrink = 0.0f

            for i = line.Start to line.End - 1 do
                match items.[i] with
                | Box b -> width <- width + b.Width
                | Glue g ->
                    width <- width + g.Width
                    shrink <- shrink + g.Shrink
                | Penalty _ -> ()

            // Exclude trailing glue, add penalty width
            if line.End > 0 && line.End <= items.Length then
                match items.[line.End - 1] with
                | Glue g ->
                    width <- width - g.Width
                    shrink <- shrink - g.Shrink
                | Penalty p -> width <- width + p.Width
                | _ -> ()

            let minWidth = width - shrink
            // Allow small epsilon for floating-point comparison
            (minWidth <= lineWidth + 1e-5f) |> shouldEqual true

    [<Test>]
    let ``Shrink tolerance cannot make negative shrink expand a natural fit`` () =
        let items =
            [|
                Items.box 10.f
                Glue (Items.defaultGlue -3.f)
                Items.box 2.f
                Items.penalty 2.f 50.f true
                Items.box 1.f
            |]

        LineBreaker.breakLines (LineBreakOptions.DefaultMonospace 10.f) items
        |> Array.map (fun line -> line.End, line.AdjustmentRatio)
        |> shouldEqual [| 5, 0.f |]

    [<Test>]
    let ``A fully compressed line can round to the target width`` () =
        let items = [| Items.box 10.1f ; Glue (Items.defaultGlue 1.5f) ; Items.box 68.9f |]

        LineBreaker.breakLines (LineBreakOptions.Default 80.f) items
        |> Array.map (fun l -> l.End, l.AdjustmentRatio)
        |> shouldEqual [| 3, -1.f |]

    [<TestCase(80.f, 1.1f)>]
    [<TestCase(62.5f, 0.3f)>]
    [<TestCase(10.4f, 1.f)>]
    let ``A fractional space cannot prevent a full width box fitting on its own`` (width : float32, space : float32) =
        let items =
            Array.init
                199
                (fun i ->
                    if i % 2 = 0 then
                        Items.box width
                    else
                        Items.glue space 0.f 0.f
                )

        let lines = LineBreaker.breakLines (LineBreakOptions.Default width) items

        lines
        |> Array.map (fun line -> line.End, line.AdjustmentRatio)
        |> shouldEqual (Array.init 100 (fun i -> min items.Length (2 * i + 2), 0.f))

    [<Test>]
    let ``Measurements that round to the target width are exact fits`` () =
        let items = [| Items.box 10.1f ; Items.glue 1.f 0.f 0.f ; Items.box 68.9f |]

        LineBreaker.breakLines (LineBreakOptions.Default 80.f) items
        |> Array.map (fun l -> l.End, l.AdjustmentRatio)
        |> shouldEqual [| 3, 0.f |]

    [<Test>]
    let ``Pruning allows the same shrink tolerance as feasibility`` () =
        let items =
            [|
                Items.box 32.4f
                Items.glue 6.3f 0.f 6.f
                Items.box 67.3f
                Items.penalty 1.f 50.f true
                Items.box 0.f
            |]

        LineBreaker.breakLines (LineBreakOptions.Default 100.f) items
        |> Array.map (fun l -> l.End, l.AdjustmentRatio)
        |> shouldEqual [| 5, -1.f |]

    [<Test>]
    let ``Full stretch at target precision stays in the same fitness class`` () =
        let items =
            [|
                Items.box 10.4f
                Items.glue 1.f 0.5f 0.f
                Items.box 68.1f
                Items.penalty 0.f 0.f false
                Items.penalty 0.5f 100.f true
                Items.box 80.f
            |]

        LineBreaker.breakLines (LineBreakOptions.Default 80.f) items
        |> Array.map (fun l -> l.End, l.AdjustmentRatio)
        |> shouldEqual [| 4, 1.f ; 6, 0.f |]

    [<Test>]
    let ``Half stretch and half shrink round at the target resolution`` () =
        let check second expected =
            let items = [| Items.box 10.4f ; Items.glue 1.f 0.5f 0.5f ; Items.box second |]

            LineBreaker.breakLines (LineBreakOptions.Default 80.f) items
            |> Array.map (fun line -> line.AdjustmentRatio)
            |> shouldEqual [| expected |]

        check 68.35f 0.5f
        check 68.85f -0.5f

    [<Test>]
    let ``A tiny stretch cannot make a large ratio look like full stretch`` () =
        let options = LineBreakOptions.DefaultWithRightSkip 1.f 2e-8f
        let lines = LineBreaker.breakLines options [| Items.box 0.999999f |]
        lines.[0].AdjustmentRatio |> shouldEqual ((1.f - 0.999999f) / 2e-8f)

    [<Test>]
    let ``A large earlier shrink cannot eliminate an exact compressed line`` () =
        let items =
            [|
                Items.box 10.3f
                Items.glue 0.f 0.f 1e11f
                Items.forcedBreak ()
                Items.box 10.3f
                Items.glue 0.f 0.f 1.f
                Items.penalty 2.f 50.f true
                Items.box 1.f
            |]

        LineBreaker.breakLines (LineBreakOptions.Default 10.3f) items
        |> Array.map (fun l -> l.End)
        |> shouldEqual [| 3 ; 7 |]

    [<Test>]
    let ``A shorter extension beats an overfull discretionary hyphen`` () =
        let items =
            [|
                Items.box 6.f
                Items.penalty 2.f 50.f true
                Items.box 1.f
                Items.forcedBreak ()
            |]

        LineBreaker.breakLines (LineBreakOptions.Default 5.f) items
        |> Array.map (fun l -> l.End)
        |> shouldEqual [| 4 |]

    [<Test>]
    let ``Rescue ranks retained boxes and respects later fitting endpoints`` () =
        let hard = Items.forcedBreak ()
        let space = Items.glue 1.f 0.f 0.f

        let ends items =
            LineBreaker.breakLines (LineBreakOptions.Default 5.f) items
            |> Array.map (fun l -> l.End)

        ends [| space ; Items.penalty 0.f 0.f false ; Items.box 6.f |]
        |> shouldEqual [| 3 |]

        ends
            [|
                Items.box 4.1f
                hard
                Items.box 5.f
                Items.penalty 1.f 0.f false
                Items.box 0.f
                hard
            |]
        |> shouldEqual [| 2 ; 6 |]

        ends
            [|
                Items.box 6.f
                Items.glue 0.f 0.f 0.f
                Items.box 1.f
                Items.penalty -2.f -infinityf false
                Items.box 4.f
            |]
        |> shouldEqual [| 4 ; 5 |]

    [<Test>]
    let ``Equally overfull continuations prefer the cheaper prefix`` () =
        let space = Glue Items.monospaceGlue

        let items =
            [|
                Items.box 1.f
                space
                Items.box 1.f
                space
                Items.box 2.f
                space
                Items.box 7.f
                Items.glue 0.f infinityf 0.f
                Items.forcedBreak ()
            |]

        LineBreaker.breakLines (LineBreakOptions.DefaultMonospace 5.f) items
        |> Array.map (fun line -> line.End)
        |> shouldEqual [| 4 ; 6 ; 9 |]

    [<Test>]
    let ``A costly hyphen must improve unavoidable overflow`` () =
        let afterFive _ =
            FilteredPriorities.unfiltered [| 0uy ; 0uy ; 0uy ; 0uy ; 1uy |]

        Text.format
            (LineBreakOptions.DefaultMonospace 5.f)
            Text.defaultWordWidth
            Items.monospaceGlue
            9999.f
            afterFive
            "abcdef"
        |> shouldEqual "abcdef"

    [<Test>]
    let ``Retiring equivalent predecessors cannot remove the last rescue`` () =
        let optional = Items.penalty 0.f 0.f false
        let items = [| optional ; optional ; Items.box 1.f |]
        let lines = LineBreaker.breakLines (LineBreakOptions.Default -1.f) items
        (Array.last lines).End |> shouldEqual items.Length

    [<Test>]
    let ``An already rejected breakpoint cannot suppress its own rescue`` () =
        let items =
            [|
                Items.box 2.f
                Items.penalty 0.f infinityf false
                Items.glue 1.0000015f 0.f 1.f
                Items.box 3.f
                Items.glue 1.f 0.f 0.f
                Items.box 5.f
            |]

        LineBreaker.breakLines (LineBreakOptions.Default 5.f) items
        |> Array.map (fun line -> line.End)
        |> shouldEqual [| 5 ; 6 |]

    [<Test>]
    let ``An empty trailing line cannot justify deferring a rescue`` () =
        let items =
            [|
                Items.box 6.f
                Items.penalty 2.f 50.f true
                Items.box 1.f
                Items.glue 3.f 0.f 0.f
                Items.glue 0.f infinityf 0.f
                Items.forcedBreak ()
            |]

        LineBreaker.breakLines (LineBreakOptions.Default 5.f) items
        |> Array.map (fun line -> line.End)
        |> shouldEqual [| 2 ; 6 |]
