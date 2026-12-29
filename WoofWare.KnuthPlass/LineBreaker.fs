namespace WoofWare.KnuthPlass

open System

[<Struct>]
type private BreakNode =
    {
        Position : int
        Demerits : float
        Ratio : float32
        /// -1 for a sentinel None
        PreviousNode : int
        Fitness : FitnessClass
        WasFlagged : bool
    }

/// Sum in double precision. A prefix can be much wider than a single line,
/// and rounding it to single precision can make an exact fit look overfull.
type private CumulativeSums =
    {
        Width : float[]
        // Infinite glue is counted separately. Subtracting two infinite
        // prefix sums would lose the finite stretch between them.
        Stretch : float[]
        Fills : int[]
        InfiniteShrink : int[]
        Shrink : float[]
    }

[<Struct>]
type internal WidthTriple =
    {
        Width : float
        Stretch : float
        Shrink : float
    }

[<RequireQualifiedAccess>]
module internal WidthTriple =
    let finitePart (value : float32) =
        if Single.IsPositiveInfinity value then 0.0 else float value

    let zero : WidthTriple =
        {
            Width = 0.0
            Stretch = 0.0
            Shrink = 0.0
        }

    let inline add (a : WidthTriple) (b : WidthTriple) : WidthTriple =
        {
            Width = a.Width + b.Width
            Stretch = a.Stretch + b.Stretch
            Shrink = a.Shrink + b.Shrink
        }

    let inline subtract (minuend : WidthTriple) (subtrahend : WidthTriple) : WidthTriple =
        {
            Width = minuend.Width - subtrahend.Width
            Stretch = minuend.Stretch - subtrahend.Stretch
            Shrink = minuend.Shrink - subtrahend.Shrink
        }

    let inline ofItem (item : Item) : WidthTriple =
        match item with
        | Box box ->
            {
                Width = float box.Width
                Stretch = 0.0
                Shrink = 0.0
            }
        | Glue glue ->
            {
                Width = float glue.Width
                Stretch = finitePart glue.Stretch
                Shrink = finitePart glue.Shrink
            }
        | Penalty _ -> zero

type private ActiveEntryKind =
    | Sentinel
    | ActiveNode of nodeIndex : int
    | Delta of WidthTriple

type private ActiveEntry =
    {
        mutable Prev : int
        mutable Next : int
        mutable Kind : ActiveEntryKind
    }

/// Precomputed state that is shared between passes.
/// This is computed once at the start of breakLines and reused for both passes.
type private PrecomputedState =
    {
        Sums : CumulativeSums
        FutureWidths : struct (float * float * int)[]
        ForcedBreakAhead : bool[]
        /// EffectiveStart.[p] is the index of the first Box at or after position p (or the
        /// paragraph end if there is none). A line starting at p only renders items from
        /// EffectiveStart.[p] onwards: leading glue and penalties are discardable (TeX's
        /// post_line_break discards them, and break_width excludes them, tex.web:838-845).
        EffectiveStart : int[]
    }

/// The module holding the heart of the Knuth-Plass algorithm.
[<RequireQualifiedAccess>]
module LineBreaker =

#if DEBUG
    /// Debug tracing controlled by WOOFWARE_KNUTH_PLASS_DEBUG environment variable.
    /// Set to "1" or "true" to enable tracing to stderr.
    /// Only available in DEBUG builds.
    let private debugEnabled =
        match Environment.GetEnvironmentVariable "WOOFWARE_KNUTH_PLASS_DEBUG" with
        | null -> false
        | s -> s = "1" || String.Equals (s, "true", StringComparison.OrdinalIgnoreCase)

    let inline private trace (msgFn : unit -> string) =
        if debugEnabled then
            Console.Error.WriteLine (msgFn ())
#else
    let inline private trace (_msgFn : unit -> string) = ()
#endif

    /// Special sentinel ratio value indicating that a line has no glue available to stretch.
    /// This signals to badness() that it should return infBad directly (matching TeX's behavior
    /// when s <= 0). We use infinity as a sentinel since it's never a valid adjustment ratio.
    let private noStretchRatio = Single.PositiveInfinity

    // Measure intervals in double precision, then respect the resolution
    // of the single-precision target. Keep the absolute tolerance near zero.
    let private fitsExactly (target : float32) (width : float) =
        float32 width = target || abs (float target - width) < 1e-6

    // Snap only near a fitness boundary, and only when the adjusted
    // width really rounds to the requested single-precision width.
    // The absolute width tolerance would distort ratios for tiny glue.
    let private adjustmentRatio (target : float32) width capacity =
        let ratio = (float target - width) / capacity
        let boundary = if abs ratio < 0.75 then 0.5 else 1.0
        let boundary = if ratio < 0.0 then -boundary else boundary

        if abs (ratio - boundary) < 1e-4 && float32 (width + boundary * capacity) = target then
            float32 boundary
        else
            float32 ratio

    let private minimumRatio = -1.0f - 1e-6f
    // A ratio just below the cutoff can round up to minimumRatio. Allow
    // one further representable step when bounding future compression.
    let private maxCompression = -float(MathF.BitDecrement minimumRatio)

    let private computeCumulativeSums (items : Item[]) : CumulativeSums =
        let n = items.Length
        let width = Array.zeroCreate (n + 1)
        let stretch = Array.zeroCreate (n + 1)
        let fills = Array.zeroCreate (n + 1)
        let infiniteShrink = Array.zeroCreate (n + 1)
        let shrink = Array.zeroCreate (n + 1)

        for i in 0 .. n - 1 do
            width.[i + 1] <- width.[i]
            stretch.[i + 1] <- stretch.[i]
            fills.[i + 1] <- fills.[i]
            infiniteShrink.[i + 1] <- infiniteShrink.[i]
            shrink.[i + 1] <- shrink.[i]

            match items.[i] with
            | Box b -> width.[i + 1] <- width.[i + 1] + float b.Width
            | Glue g ->
                width.[i + 1] <- width.[i + 1] + float g.Width
                stretch.[i + 1] <- stretch.[i + 1] + WidthTriple.finitePart g.Stretch

                if Single.IsPositiveInfinity g.Stretch then
                    fills.[i + 1] <- fills.[i + 1] + 1

                shrink.[i + 1] <- shrink.[i + 1] + WidthTriple.finitePart g.Shrink

                if Single.IsPositiveInfinity g.Shrink then
                    infiniteShrink.[i + 1] <- infiniteShrink.[i + 1] + 1
            | Penalty _ -> ()

        {
            Width = width
            Stretch = stretch
            Fills = fills
            InfiniteShrink = infiniteShrink
            Shrink = shrink
        }

    /// In Knuth-Plass/TeX, we can break at the following positions (tex.web references):
    /// 0. Start of paragraph (tex.web:16999-17035 creates an active breakpoint here)
    /// 1. After glue that follows a box (tex.web:17109-17118, 16969-16971)
    /// 2. At any penalty with finite cost (tex.web:16350-16408)
    /// 3. At the end of the paragraph
    let isValidBreakpoint (itemsArray : Item array) (idx : int) : bool =
        if idx = 0 then
            true // Start of paragraph (tex.web:16999-17035)
        elif idx = itemsArray.Length then
            true // End of paragraph - always a valid breakpoint
        elif idx > 0 && idx < itemsArray.Length then
            // Look at the item just before this position
            match itemsArray.[idx - 1] with
            | Glue _ ->
                // Can break after glue, but only if preceded by a box (tex.web:17109-17118)
                // "If |type(cur_p)=glue_node| then |cur_p| is a legal breakpoint
                // if and only if |auto_breaking| is true and |prev_p| does not
                // point to a glue node, penalty node, explicit kern node, or math node"
                // Note: TeX only looks backward, not forward. If multiple glues follow a box,
                // only the first one is a legal breakpoint. Subsequent glues at line start
                // are pruned later (tex.web:17297, 17304).
                if idx >= 2 then
                    match itemsArray.[idx - 2] with
                    | Box _ -> true
                    | _ -> false // Glue not preceded by Box
                else
                    false // At position 1, glue at position 0 has no preceding box
            | Penalty p ->
                // Can break at penalty only if cost < infinity (tex.web:16407-16408)
                // "if abs(pi)>=inf_penalty then if pi>0 then return"
                not (Single.IsPositiveInfinity p.Cost)
            | Box _ -> false // Cannot break after a box
        else
            false

    let private getPenaltyAt (itemsArray : Item array) (idx : int) : float32 * bool =
        if idx >= itemsArray.Length then
            // End of paragraph - implicit forced break (TeX behavior)
            Single.NegativeInfinity, false
        elif idx > 0 then
            match itemsArray.[idx - 1] with
            | Penalty p -> p.Cost, p.Flagged
            | _ -> 0.0f, false
        else
            0.0f, false

    // Subtracting two large compressed prefixes can lose the last few
    // bits of a line. Round each operation outwards for pruning only.
    let private lowerCompressed compression width shrink =
        if compression = 1.0 then
            width - shrink
        else
            Math.BitDecrement (width - Math.BitIncrement (compression * shrink))

    let private upperCompressed compression width shrink =
        if compression = 1.0 then
            width - shrink
        else
            Math.BitIncrement (width - Math.BitDecrement (compression * shrink))

    // For signed shrink, min(width, width - shrink) is the narrowest
    // possible line. Minimise both expressions separately over *legal*
    // endpoints. Subtract the corresponding prefix only after taking
    // each minimum, so opposite signed adjustments can still cancel.
    let private futureWidths (items : Item[]) (sums : CumulativeSums) compression =
        let n = items.Length
        let bounds = Array.zeroCreate (n + 1)
        let mutable natural = infinity
        let mutable compressed = infinity
        let mutable shrinkCount = 0

        for j = n downto 1 do
            if isValidBreakpoint items j then
                let past, extra =
                    match items.[j - 1] with
                    | Glue _ -> j - 1, 0.0
                    | Penalty p when not (Single.IsPositiveInfinity p.Cost) -> j, float p.Width
                    | _ -> j, 0.0

                // A positive discretionary width disappears if we skip
                // this break. Keep that unbroken prefix eligible. Rescue
                // comparisons use actual endpoint widths.
                let extra =
                    if compression = 1.0 || fst (getPenaltyAt items j) = Single.NegativeInfinity then
                        extra
                    else
                        min 0.0 extra

                let width = sums.Width.[past] + extra
                let shrunk = lowerCompressed compression width sums.Shrink.[past]

                if fst (getPenaltyAt items j) = Single.NegativeInfinity then
                    // A candidate cannot cross a mandatory break.
                    natural <- width
                    compressed <- shrunk
                    // The mandatory endpoint is the furthest reachable one.
                    shrinkCount <- sums.InfiniteShrink.[past]
                else
                    natural <- min natural width
                    compressed <- min compressed shrunk

            bounds.[j - 1] <- struct (natural, compressed, shrinkCount)

        bounds

    let private minimumWidth (sums : CumulativeSums) compression startIdx (struct (natural, compressed, shrinkCount)) =
        if shrinkCount > sums.InfiniteShrink.[startIdx] then
            -infinity
        else
            min
                (natural - sums.Width.[startIdx])
                (compressed
                 - upperCompressed compression sums.Width.[startIdx] sums.Shrink.[startIdx])

    let private computePrecomputedState (items : Item[]) : PrecomputedState =
        let n = items.Length
        let sums = computeCumulativeSums items

        // Track whether there is an EXPLICIT forced break at or after each position.
        // This lets us preserve active nodes when an upcoming -infinity penalty could
        // rescue an overfull line. The TERMINAL paragraph-end sequence (glue(0,inf,0) +
        // penalty(-inf), added by Text.format or test helpers) is NOT counted here - it's
        // handled by the rescue logic at forced breaks separately. This distinction is
        // crucial for O(n) performance: if we counted the terminal paragraph-end forced
        // break, forcedBreakInTail would be true for ALL positions, preventing node
        // deactivation and causing O(n²) behavior.
        //
        // A Penalty(-inf) at position idx is the "terminal paragraph-end" (and should be
        // skipped) if and only if:
        // 1. It's at the last position (idx = n-1), AND
        // 2. It's preceded by glue with infinite stretch (the paragraph-end marker)
        //
        // Any other Penalty(-inf) is an intentional mid-paragraph forced break.
        let forcedBreakAhead : bool[] =
            // Check if the last item is the terminal paragraph-end sequence
            let isTerminalParagraphEnd =
                n >= 2
                && match items.[n - 1] with
                   | Penalty p -> p.Cost = Single.NegativeInfinity
                   | _ -> false
                && match items.[n - 2] with
                   | Glue g -> Single.IsPositiveInfinity g.Stretch
                   | _ -> false

            // Array indexed by position; arr.[pos] is true if there's a forced break
            // at or after position pos (but before the terminal paragraph-end).
            // We only need indices 0..n-1 since nodes at position n are end nodes
            // and never become predecessors, but we allocate n+1 for simpler indexing.
            let arr = Array.zeroCreate (n + 1)
            let mutable seen = false

            for idx = n - 1 downto 0 do
                let isForced =
                    match items.[idx] with
                    | Penalty p when p.Cost = Single.NegativeInfinity ->
                        // Skip only if this is the terminal paragraph-end sequence
                        not (isTerminalParagraphEnd && idx = n - 1)
                    | _ -> false

                seen <- seen || isForced
                arr.[idx] <- seen

            arr

        let effectiveStart = Array.zeroCreate (n + 1)
        effectiveStart.[n] <- n

        for i = n - 1 downto 0 do
            effectiveStart.[i] <-
                match items.[i] with
                | Box _ -> i
                | Glue _
                | Penalty _ -> effectiveStart.[i + 1]

        {
            Sums = sums
            FutureWidths = futureWidths items sums maxCompression
            ForcedBreakAhead = forcedBreakAhead
            EffectiveStart = effectiveStart
        }

    // Include only fills strictly inside the retained range. A break on
    // glue discards that last glue, even when its stretch is infinite.
    let private lineAdjustment (counts : int[]) (items : Item[]) startIdx endIdx finite =
        let past =
            match items.[endIdx - 1] with
            | Glue _ -> endIdx - 1
            | _ -> endIdx

        if counts.[past] > counts.[startIdx] then
            infinity
        else
            finite

    let inline private fitnessClass (ratio : float32) : FitnessClass =
        if ratio < -0.5f then FitnessClass.Tight
        elif ratio <= 0.5f then FitnessClass.Normal
        elif ratio <= 1.0f then FitnessClass.Loose
        else FitnessClass.VeryLoose

    let inline private badness (ratio : float32) : float32 =
        // Following TeX's badness function (tex.web:16108-16118):
        // - If no stretch/shrink available (signaled by noStretchRatio sentinel): return inf_bad
        // - If ratio too extreme: cap at inf_bad
        // - Otherwise: compute as 100 * ratio³
        if ratio = noStretchRatio || ratio = -noStretchRatio then
            LineBreakOptions.infBad
        else
            let r = abs ratio
            min (100.0f * (r ** 3.0f)) LineBreakOptions.infBad

    let private computeDemerits
        (options : LineBreakOptions)
        (ratio : float32)
        (penaltyCost : float32)
        (prevFitness : FitnessClass)
        (currFitness : FitnessClass)
        (prevWasFlagged : bool)
        (currIsFlagged : bool)
        (isLastLine : bool)
        : float
        =
        // Square in double precision so every finite single-precision penalty
        // has a finite cost, including after accumulation over the paragraph.
        let bad = float (badness ratio)
        let penaltyCost = float penaltyCost
        // TeX formula (tex.web:16901): d := line_penalty + badness
        let linePenalty = float options.LinePenalty + bad

        // Compute base demerits according to TeX formula (tex.web:16901-16905):
        // - d := (line_penalty + badness)²
        // - if penalty > 0 then d := d + penalty²
        // - else if penalty > eject_penalty then d := d - penalty² (encourages breaking)
        // - Forced breaks (penalty = eject_penalty = -10000): no penalty term added
        let mutable demerits =
            let baseDemerits = linePenalty * linePenalty

            if penaltyCost = Double.NegativeInfinity then
                // Forced break (eject_penalty): no penalty term
                baseDemerits
            elif penaltyCost >= 0.0 then
                // Positive penalty: add penalty² (tex.web:16904)
                baseDemerits + (penaltyCost * penaltyCost)
            else
                // Negative penalty reduces demerits (tex.web:16905)
                baseDemerits - (penaltyCost * penaltyCost)

        // Penalty for consecutive flagged breaks (double hyphen)
        if prevWasFlagged && currIsFlagged then
            demerits <- demerits + float options.DoubleHyphenDemerits

        // Penalty for fitness class mismatch (tex.web:16909)
        // TeX only adds adj_demerits when |fit_class - fitness(r)| > 1
        // Adjacent classes (diff = 1) do NOT incur a penalty in TeX
        let fitnessDiff = abs (int prevFitness - int currFitness)

        if fitnessDiff > 1 then
            demerits <- demerits + float options.AdjacentLooseTightDemerits

        // Penalty for ending a paragraph with a hyphen.
        // We check prevWasFlagged (not currIsFlagged) because: the last line ends at the
        // paragraph end, which is never a flagged penalty. The hyphen we're penalizing is
        // on the second-to-last line, detected by checking if the break that *starts* the
        // last line was flagged.
        if isLastLine && prevWasFlagged then
            demerits <- demerits + float options.FinalHyphenDemerits

        demerits

    type private PendingCandidate =
        {
            PrevNodeIdx : int
            Ratio : float32
            Demerits : float
        }

    /// Try to break a paragraph into lines.
    /// Returns ValueSome lines on success, ValueNone if no valid breaking is possible.
    ///
    /// This implements TeX's line-breaking algorithm with a two-pass structure:
    /// - Pass 1 (isFinalPass=false): Normal tolerance check, deactivate nodes that can't fit
    /// - Pass 2 (isFinalPass=true): Same tolerance, but with "artificial demerits" guard
    ///
    /// The artificial demerits guard (tex.web:16815-16831) prevents losing the last active node
    /// on the final pass. When about to deactivate the ONLY remaining active node, it instead:
    /// - Suppresses the deactivation (keeps the node active)
    /// - Records a break with demerits = 0 in the pending slot
    ///
    /// This ensures the algorithm always produces output on the final pass, even if it
    /// requires overfull or severely underfull lines.
    ///
    /// Note on hyphenation: TeX has a pre-tolerance pass that runs without hyphenation,
    /// only enabling it if that fails. Since hyphenation is handled externally to this
    /// algorithm (items already include hyphenation points), we effectively always have
    /// hyphenation enabled. This means we may hyphenate in cases where TeX wouldn't.
    let private tryBreakLines
        (options : LineBreakOptions)
        (isFinalPass : bool)
        (items : Item[])
        (precomputed : PrecomputedState)
        : Line[] voption
        =
        trace (fun () -> $"=== Starting tryBreakLines: isFinalPass=%b{isFinalPass} ===")
        let n = items.Length
        let sums = precomputed.Sums
        // Include the current legal endpoint when pruning. In particular,
        // an underfull line above tolerance is still a viable rescue.
        let bounds = precomputed.FutureWidths
        let forcedBreakAhead = precomputed.ForcedBreakAhead
        let effectiveStart = precomputed.EffectiveStart

        // Track the best node at each position for each fitness class.
        // A value of IntMin means "not set".
        let bestNodes = Array.create<int> (4 * (n + 1)) Int32.MinValue

        let inline getBestNode (f : FitnessClass) (pos : int) =
            bestNodes.[(n + 1) * int<FitnessClass> f + pos]

        let inline setBestNode (f : FitnessClass) (pos : int) (v : int) =
            bestNodes.[(n + 1) * int<FitnessClass> f + pos] <- v

        // All nodes for backtracking
        let nodes = ResizeArray<BreakNode> ()

        // Start node at position 0
        nodes.Add
            {
                Position = 0
                Demerits = 0.0
                Ratio = 0.0f
                PreviousNode = -1
                Fitness = FitnessClass.Normal
                WasFlagged = false
            }

        setBestNode FitnessClass.Normal 0 0

        // Active list of candidate predecessors
        let activeEntries = ResizeArray<ActiveEntry> ()

        let addEntry (kind : ActiveEntryKind) =
            let idx = activeEntries.Count

            activeEntries.Add
                {
                    Prev = idx
                    Next = idx
                    Kind = kind
                }

            idx

        let insertAfter (existingIdx : int) (newIdx : int) =
            let nextIdx = activeEntries.[existingIdx].Next
            activeEntries.[newIdx].Prev <- existingIdx
            activeEntries.[newIdx].Next <- nextIdx
            activeEntries.[existingIdx].Next <- newIdx
            activeEntries.[nextIdx].Prev <- newIdx

        let removeEntry (idx : int) =
            let prevIdx = activeEntries.[idx].Prev
            let nextIdx = activeEntries.[idx].Next
            activeEntries.[prevIdx].Next <- nextIdx
            activeEntries.[nextIdx].Prev <- prevIdx
            activeEntries.[idx].Prev <- -1
            activeEntries.[idx].Next <- -1

        let activeHead = addEntry ActiveEntryKind.Sentinel
        activeEntries.[activeHead].Prev <- activeHead
        activeEntries.[activeHead].Next <- activeHead

        let nodeActiveEntry = ResizeArray<int> ()

        let ensureNodeEntry (idx : int) =
            while nodeActiveEntry.Count <= idx do
                nodeActiveEntry.Add -1

        let appendActiveEntryForNode (nodeIdx : int) (nodePos : int) =
            ensureNodeEntry nodeIdx

            let lastActiveIdx = activeEntries.[activeHead].Prev

            let entryIdx =
                if lastActiveIdx = activeHead then
                    let idx = addEntry (ActiveEntryKind.ActiveNode nodeIdx)
                    insertAfter activeHead idx
                    idx
                else
                    match activeEntries.[lastActiveIdx].Kind with
                    | ActiveEntryKind.ActiveNode prevNodeIdx ->
                        let prevPos = nodes.[prevNodeIdx].Position

                        let delta =
                            {
                                Width = sums.Width.[nodePos] - sums.Width.[prevPos]
                                Stretch = sums.Stretch.[nodePos] - sums.Stretch.[prevPos]
                                Shrink = sums.Shrink.[nodePos] - sums.Shrink.[prevPos]
                            }

                        let deltaIdx = addEntry (ActiveEntryKind.Delta delta)
                        insertAfter lastActiveIdx deltaIdx

                        let idx = addEntry (ActiveEntryKind.ActiveNode nodeIdx)
                        insertAfter deltaIdx idx
                        idx
                    | _ -> failwith "Invariant violation: last active entry should always be an active node."

            nodeActiveEntry.[nodeIdx] <- entryIdx

        let mutable activeWidth = WidthTriple.zero

        let rec removeActiveEntry (entryIdx : int) =
            if entryIdx = -1 then
                ()
            else
                match activeEntries.[entryIdx].Kind with
                | ActiveEntryKind.ActiveNode nodeIdx ->
                    nodeActiveEntry.[nodeIdx] <- -1
                    let prevIdx = activeEntries.[entryIdx].Prev
                    let nextIdx = activeEntries.[entryIdx].Next

                    match activeEntries.[prevIdx].Kind, activeEntries.[nextIdx].Kind with
                    | ActiveEntryKind.Sentinel, ActiveEntryKind.Sentinel ->
                        activeWidth <- WidthTriple.zero
                        removeEntry entryIdx
                    | ActiveEntryKind.Sentinel, ActiveEntryKind.Delta deltaAfter ->
                        activeWidth <- WidthTriple.subtract activeWidth deltaAfter
                        removeEntry nextIdx
                        removeEntry entryIdx
                    | ActiveEntryKind.Delta deltaBefore, ActiveEntryKind.Delta deltaAfter ->
                        let combined = WidthTriple.add deltaBefore deltaAfter
                        activeEntries.[prevIdx].Kind <- ActiveEntryKind.Delta combined
                        removeEntry nextIdx
                        removeEntry entryIdx
                    | ActiveEntryKind.Delta _, ActiveEntryKind.Sentinel ->
                        removeEntry prevIdx
                        removeEntry entryIdx
                    | ActiveEntryKind.Sentinel, ActiveEntryKind.ActiveNode _
                    | ActiveEntryKind.Delta _, ActiveEntryKind.ActiveNode _ ->
                        // No delta separating entries; simply remove this node.
                        removeEntry entryIdx
                    | ActiveEntryKind.ActiveNode _, _ ->
                        failwith "Invariant violation: active nodes should be separated by delta nodes."
                | _ -> ()

        let clearActiveList () =
            let mutable entryIdx = activeEntries.[activeHead].Next

            while entryIdx <> activeHead do
                let nextIdx = activeEntries.[entryIdx].Next

                match activeEntries.[entryIdx].Kind with
                | ActiveEntryKind.ActiveNode nodeIdx -> nodeActiveEntry.[nodeIdx] <- -1
                | _ -> ()

                activeEntries.[entryIdx].Prev <- -1
                activeEntries.[entryIdx].Next <- -1
                entryIdx <- nextIdx

            activeEntries.[activeHead].Next <- activeHead
            activeEntries.[activeHead].Prev <- activeHead
            activeWidth <- WidthTriple.zero

        /// Check if an entry is the only ActiveNode in the active list (not counting delta entries).
        /// This is used for TeX's artificial demerits guard (tex.web:16815-16831).
        let isOnlyActiveNode (entryIdx : int) : bool =
            let inline isDelta idx =
                match activeEntries.[idx].Kind with
                | Delta _ -> true
                | _ -> false

            // Walk backwards from entryIdx, skipping Delta entries
            let mutable prev = activeEntries.[entryIdx].Prev

            while prev <> activeHead && isDelta prev do
                prev <- activeEntries.[prev].Prev

            // Walk forwards from entryIdx, skipping Delta entries
            let mutable next = activeEntries.[entryIdx].Next

            while next <> activeHead && isDelta next do
                next <- activeEntries.[next].Next

            // It's the only active node if prev is sentinel and next is sentinel
            prev = activeHead && next = activeHead

        // Seed the active list with the start node
        appendActiveEntryForNode 0 0

        let inline computeRatioFromTriple (widthTriple : WidthTriple) (startIdx : int) (endIdx : int) =
            // Exclude leading discardable items (glue and penalties before the first box):
            // they are discarded from the output (post_line_break), and TeX's break_width
            // (tex.web:838-845) excludes them when measuring subsequent lines, so break
            // selection must not count them either. Clamp to endIdx so that a line consisting
            // entirely of discardables is measured as empty rather than reaching past its end.
            let discardEnd = min effectiveStart.[startIdx] endIdx

            let mutable adjustedWidth =
                widthTriple.Width - (sums.Width.[discardEnd] - sums.Width.[startIdx])

            let mutable adjustedStretch =
                widthTriple.Stretch - (sums.Stretch.[discardEnd] - sums.Stretch.[startIdx])

            let mutable adjustedShrink =
                widthTriple.Shrink - (sums.Shrink.[discardEnd] - sums.Shrink.[startIdx])

            // Exclude trailing glue: if we're breaking right after a glue at endIdx-1,
            // that glue should not contribute to this line's width (TeX behavior: glue
            // is added to active_width AFTER try_break is called). Skip this if the glue
            // was already excluded as a leading discardable.
            if endIdx > 0 && endIdx <= items.Length then
                match items.[endIdx - 1] with
                | Glue g when endIdx - 1 >= discardEnd ->
                    adjustedWidth <- adjustedWidth - float g.Width
                    adjustedStretch <- adjustedStretch - WidthTriple.finitePart g.Stretch
                    adjustedShrink <- adjustedShrink - WidthTriple.finitePart g.Shrink
                | Glue _ -> ()
                | Penalty p when not (Single.IsPositiveInfinity p.Cost) ->
                    // A forbidden final penalty is passed over on the way
                    // to the implicit paragraph end. Its hyphen is unused.
                    adjustedWidth <- adjustedWidth + float p.Width
                | _ -> ()

            let adjustedShrink =
                lineAdjustment sums.InfiniteShrink items discardEnd endIdx adjustedShrink

            let diff = float options.LineWidth - adjustedWidth

            // Add RightSkip stretch to provide baseline stretchability for single-word lines.
            // This prevents all underfull single-word lines from being treated as equally bad.
            let totalStretch =
                lineAdjustment sums.Fills items discardEnd endIdx adjustedStretch
                + float options.RightSkip.Stretch

            let ratio =
                if fitsExactly options.LineWidth adjustedWidth then
                    ValueSome 0.0f
                elif diff > 0.0 then
                    if totalStretch > 0.0 then
                        ValueSome (adjustmentRatio options.LineWidth adjustedWidth totalStretch)
                    else
                        ValueSome noStretchRatio
                elif adjustedShrink > 0.0 then
                    ValueSome (adjustmentRatio options.LineWidth adjustedWidth adjustedShrink)
                else
                    ValueNone

            ratio, adjustedWidth, adjustedShrink

        // For each position, find the best predecessor
        let pendingNodes : PendingCandidate option array = Array.create 4 None
        let nodesToDeactivate = System.Collections.Generic.HashSet<int> ()
        let newlyCreatedNodes = ResizeArray<int> ()
        // All predecessors that start at the same retained box and agree
        // on fitness and flaggedness have identical future line costs.
        // At a given breakpoint we only need to compare the current flag.
        let equivalentEntries = Array.create 4 -1

        // On pass 2, track high-badness but non-overfull breaks as rescue candidates.
        // If no feasible break is found, we use the best rescue candidate.
        // This ensures non-overfull paths aren't completely lost due to tolerance filtering.
        let mutable rescueCandidate : PendingCandidate voption = ValueNone

        for i in 1..n do
            newlyCreatedNodes.Clear ()
            nodesToDeactivate.Clear ()
            rescueCandidate <- ValueNone

            for j = 0 to pendingNodes.Length - 1 do
                pendingNodes.[j] <- None
                equivalentEntries.[j] <- -1

            // Update the active width to include the contribution from the previous item
            let itemTriple = WidthTriple.ofItem items.[i - 1]
            activeWidth <- WidthTriple.add activeWidth itemTriple

            if isValidBreakpoint items i then
                let penaltyCost, isFlagged = getPenaltyAt items i
                let isForced = penaltyCost = Single.NegativeInfinity

                let mutable entryIdx = activeEntries.[activeHead].Next
                let mutable curActiveWidth = activeWidth

                while entryIdx <> activeHead do
                    match activeEntries.[entryIdx].Kind with
                    | ActiveEntryKind.Delta delta ->
                        curActiveWidth <- WidthTriple.subtract curActiveWidth delta
                        entryIdx <- activeEntries.[entryIdx].Next
                    | ActiveEntryKind.ActiveNode prevNodeIdx ->
                        let currentEntryIdx = entryIdx
                        entryIdx <- activeEntries.[entryIdx].Next

                        let prevNode = nodes.[prevNodeIdx]
                        let prevPos = prevNode.Position

                        let ratioResult, actualWidth, _ = computeRatioFromTriple curActiveWidth prevPos i

                        let effStart = effectiveStart.[prevPos]

                        if not isForced && effStart = effectiveStart.[i] && prevNode.WasFlagged = isFlagged then
                            equivalentEntries.[int prevNode.Fitness] <- currentEntryIdx

                        let minPossibleWidth =
                            // Within a discardable run the next break can
                            // still precede the first retained box.
                            if effStart >= i then
                                0.0
                            else
                                minimumWidth sums maxCompression effStart bounds.[i - 1]

                        let forcedBreakInTail = forcedBreakAhead.[prevPos]

                        let noFutureFit =
                            minPossibleWidth > float options.LineWidth
                            && not (fitsExactly options.LineWidth minPossibleWidth)

                        trace (fun () ->
                            let ratioStr =
                                match ratioResult with
                                | ValueSome r -> $"%.4f{r}"
                                | ValueNone -> "None"

                            $"  Considering break %d{prevPos}->%d{i}: ratio=%s{ratioStr}, width=%.2f{actualWidth}, isForced=%b{isForced}, forcedBreakInTail=%b{forcedBreakInTail}"
                        )

                        match ratioResult with
                        // Use small epsilon for ratio >= -1 check to handle floating-point precision issues.
                        // Cumulative sums can accumulate small errors (e.g., shrink=0.9999998808 instead of 1.0),
                        // causing ratio to be -1.0000001 instead of -1.0, which would incorrectly fail the check.
                        //
                        // Feasibility check: require ratio >= -1 AND badness <= tolerance.
                        // This applies on BOTH passes to maintain O(N) complexity.
                        // The artificial_demerits guard (elsewhere) handles rescue when needed.
                        | ValueSome ratio when ratio >= minimumRatio && badness ratio <= options.Tolerance ->
                            // Feasibility: accept if non-overfull AND within tolerance
                            let fitness = fitnessClass ratio
                            let isLast = i = n

                            let demerits =
                                prevNode.Demerits
                                + computeDemerits
                                    options
                                    ratio
                                    penaltyCost
                                    prevNode.Fitness
                                    fitness
                                    prevNode.WasFlagged
                                    isFlagged
                                    isLast

                            let fitnessIdx = int<FitnessClass> fitness

                            let shouldUpdate =
                                match pendingNodes.[fitnessIdx] with
                                | None -> true
                                | Some existing -> demerits < existing.Demerits

                            trace (fun () ->
                                $"    FEASIBLE: ratio=%.4f{ratio}, badness=%.2f{badness ratio}, demerits=%.2f{demerits}, fitness=%d{int fitness}, shouldUpdate=%b{shouldUpdate}"
                            )

                            if shouldUpdate then
                                pendingNodes.[fitnessIdx] <-
                                    Some
                                        {
                                            PrevNodeIdx = prevNodeIdx
                                            Ratio = ratio
                                            Demerits = demerits
                                        }
                        | ValueNone ->
                            // No shrink available (line is overfull and cannot shrink).
                            // This is always infeasible - we don't bypass for forced breaks.
                            // The artificial_demerits guard handles rescue when needed.
                            trace (fun () -> "    INFEASIBLE (ValueNone): no shrink available")

                            if noFutureFit && not forcedBreakInTail then
                                // This node can never fit and there's no forced break ahead where it
                                // might be rescued. Consider deactivating it.
                                // TeX's artificial demerits guard (tex.web:16815-16831):
                                // On the final pass, when about to deactivate the ONLY remaining active node,
                                // suppress the deactivation and record a break with demerits = 0.
                                // This ensures at least one path survives to the paragraph end.
                                if isFinalPass && isOnlyActiveNode currentEntryIdx then
                                    // Use ratio = -infinity for no-shrink case, fitness = Tight
                                    let artificialRatio = Single.NegativeInfinity
                                    let fitness = FitnessClass.Tight
                                    let fitnessIdx = int<FitnessClass> fitness

                                    // Artificial demerits: line demerits = 0, but carry forward parent's total
                                    let artificialDemerits = prevNode.Demerits

                                    trace (fun () ->
                                        $"    ARTIFICIAL DEMERITS (ValueNone): suppressing deactivation, recording d=%.2f{artificialDemerits}"
                                    )

                                    let shouldUpdate =
                                        match pendingNodes.[fitnessIdx] with
                                        | None -> true
                                        | Some existing -> artificialDemerits < existing.Demerits

                                    if shouldUpdate then
                                        pendingNodes.[fitnessIdx] <-
                                            Some
                                                {
                                                    PrevNodeIdx = prevNodeIdx
                                                    Ratio = artificialRatio
                                                    Demerits = artificialDemerits
                                                }
                                // DON'T deactivate - keep the node active
                                else
                                    nodesToDeactivate.Add currentEntryIdx |> ignore
                        // else: noFutureFit is false or forcedBreakInTail is true - keep the node active
                        | ValueSome ratio ->
                            // Ratio doesn't meet feasibility conditions (overfull or badness > tolerance)
                            let isNonOverfull = ratio >= minimumRatio

                            trace (fun () ->
                                $"    INFEASIBLE: ratio=%.4f{ratio} (>= -1: %b{isNonOverfull}), badness=%.2f{badness ratio} (<= tol: %b{badness ratio <= options.Tolerance}), noFutureFit=%b{noFutureFit}, forcedBreakInTail=%b{forcedBreakInTail}"
                            )

                            // On pass 2, if this break is non-overfull but high-badness, track it as a rescue candidate.
                            // We'll use it if no feasible break is found at this position.
                            // Include noStretchRatio breaks - even severely underfull lines are better than
                            // overfull lines according to the feasibility definition (minWidth <= lineWidth).
                            if isFinalPass && isNonOverfull then
                                let fitness = fitnessClass ratio
                                let isLast = i = n

                                let candidateDemerits =
                                    prevNode.Demerits
                                    + computeDemerits
                                        options
                                        ratio
                                        penaltyCost
                                        prevNode.Fitness
                                        fitness
                                        prevNode.WasFlagged
                                        isFlagged
                                        isLast

                                let isBetter =
                                    match rescueCandidate with
                                    | ValueNone -> true
                                    | ValueSome existing -> candidateDemerits < existing.Demerits

                                if isBetter then
                                    rescueCandidate <-
                                        ValueSome
                                            {
                                                PrevNodeIdx = prevNodeIdx
                                                Ratio = ratio
                                                Demerits = candidateDemerits
                                            }

                            // Consider deactivating if the line can never fit and there's no forced break ahead
                            if noFutureFit && not isForced && not forcedBreakInTail then
                                // TeX's artificial demerits guard (tex.web:16815-16831):
                                // On the final pass, when about to deactivate the ONLY remaining active node,
                                // suppress the deactivation and record a break with demerits = 0.
                                // This ensures at least one path survives even when all breaks are infeasible.
                                if isFinalPass && isOnlyActiveNode currentEntryIdx then
                                    let fitness = fitnessClass ratio
                                    let fitnessIdx = int<FitnessClass> fitness

                                    // Artificial demerits: line demerits = 0, but carry forward parent's total
                                    let artificialDemerits = prevNode.Demerits

                                    trace (fun () ->
                                        $"    ARTIFICIAL DEMERITS: recording d=%.2f{artificialDemerits} with ratio=%.4f{ratio}"
                                    )

                                    let shouldUpdate =
                                        match pendingNodes.[fitnessIdx] with
                                        | None -> true
                                        | Some existing -> artificialDemerits < existing.Demerits

                                    if shouldUpdate then
                                        pendingNodes.[fitnessIdx] <-
                                            Some
                                                {
                                                    PrevNodeIdx = prevNodeIdx
                                                    Ratio = ratio
                                                    Demerits = artificialDemerits
                                                }
                                // DON'T deactivate - keep the node active
                                else
                                    nodesToDeactivate.Add currentEntryIdx |> ignore
                    // else: node is kept active (could fit later, or there's a forced break ahead)
                    | ActiveEntryKind.Sentinel -> entryIdx <- activeEntries.[entryIdx].Next

                // On pass 2, if no feasible break was found but we have a non-overfull rescue candidate,
                // use it. This allows the algorithm to explore paths through high-badness breaks,
                // which may ultimately lead to non-overfull solutions.
                if isFinalPass then
                    let anyFeasibleFound =
                        pendingNodes
                        |> Array.exists (
                            function
                            | Some _ -> true
                            | None -> false
                        )

                    if not anyFeasibleFound then
                        match rescueCandidate with
                        | ValueSome candidate ->
                            trace (fun () ->
                                $"    RESCUE CANDIDATE: using high-badness non-overfull break with ratio=%.4f{candidate.Ratio}, demerits=%.2f{candidate.Demerits}"
                            )

                            let fitness = fitnessClass candidate.Ratio
                            let fitnessIdx = int<FitnessClass> fitness
                            pendingNodes.[fitnessIdx] <- Some candidate
                        | ValueNone -> ()

                // TeX-style rescue for forced breaks (tex.web:16815-16831):
                // If we're at a forced break on the final pass and NO feasible path was found,
                // we MUST create a rescue break. Otherwise the algorithm would fail.
                // This must run BEFORE deactivations so we can find active nodes to rescue from.
                if isFinalPass && isForced then
                    let anyFeasibleFound =
                        pendingNodes
                        |> Array.exists (
                            function
                            | Some _ -> true
                            | None -> false
                        )

                    if not anyFeasibleFound then
                        trace (fun () -> "    FORCED BREAK RESCUE: no feasible path found, creating rescue break")

                        // Find the active node with lowest accumulated demerits.
                        // This node provides the "best" infeasible path to complete the paragraph.
                        let mutable bestNodeIdx = -1
                        let mutable bestDemerits = Double.PositiveInfinity
                        let mutable rescueEntry = activeEntries.[activeHead].Next

                        while rescueEntry <> activeHead do
                            match activeEntries.[rescueEntry].Kind with
                            | ActiveEntryKind.ActiveNode nodeIdx ->
                                if nodes.[nodeIdx].Demerits < bestDemerits then
                                    bestDemerits <- nodes.[nodeIdx].Demerits
                                    bestNodeIdx <- nodeIdx

                                rescueEntry <- activeEntries.[rescueEntry].Next
                            | _ -> rescueEntry <- activeEntries.[rescueEntry].Next

                        if bestNodeIdx <> -1 then
                            let fitness = FitnessClass.Tight
                            let fitnessIdx = int<FitnessClass> fitness

                            trace (fun () ->
                                $"    RESCUE: creating break from node %d{bestNodeIdx} with demerits %.2f{bestDemerits}"
                            )

                            pendingNodes.[fitnessIdx] <-
                                Some
                                    {
                                        PrevNodeIdx = bestNodeIdx
                                        Ratio = Single.NegativeInfinity
                                        Demerits = bestDemerits
                                    }

                // Final pass guard: prevent deactivating ALL active nodes.
                // The isOnlyActiveNode check during iteration can fail when multiple nodes
                // are all infeasible at the same position - each thinks others are still active,
                // but all get scheduled for deactivation. This guard catches that case.
                if isFinalPass && nodesToDeactivate.Count > 0 then
                    // Count actual active nodes (excluding delta entries)
                    let mutable activeNodeCount = 0
                    let mutable scanEntry = activeEntries.[activeHead].Next

                    while scanEntry <> activeHead do
                        match activeEntries.[scanEntry].Kind with
                        | ActiveEntryKind.ActiveNode _ -> activeNodeCount <- activeNodeCount + 1
                        | _ -> ()

                        scanEntry <- activeEntries.[scanEntry].Next

                    // If we're about to deactivate ALL active nodes, rescue one
                    if nodesToDeactivate.Count >= activeNodeCount && activeNodeCount > 0 then
                        // Find the entry with the lowest accumulated demerits
                        let mutable bestEntry = -1
                        let mutable bestDemerits = Double.PositiveInfinity

                        for entry in nodesToDeactivate do
                            match activeEntries.[entry].Kind with
                            | ActiveEntryKind.ActiveNode nodeIdx ->
                                let d = nodes.[nodeIdx].Demerits

                                if d < bestDemerits then
                                    bestDemerits <- d
                                    bestEntry <- entry
                            | _ -> ()

                        if bestEntry <> -1 then
                            trace (fun () ->
                                $"  FINAL PASS GUARD: preventing deactivation of all %d{activeNodeCount} nodes, keeping entry with demerits=%.2f{bestDemerits}"
                            )

                            nodesToDeactivate.Remove bestEntry |> ignore

                            // Apply artificial demerits rescue if no feasible path found
                            let anyFeasibleFound =
                                pendingNodes
                                |> Array.exists (
                                    function
                                    | Some _ -> true
                                    | None -> false
                                )

                            if not anyFeasibleFound then
                                match activeEntries.[bestEntry].Kind with
                                | ActiveEntryKind.ActiveNode nodeIdx ->
                                    // Artificial demerits: line demerits = 0, but carry forward parent's total
                                    let artificialDemerits = nodes.[nodeIdx].Demerits

                                    trace (fun () ->
                                        $"  ARTIFICIAL DEMERITS (final pass guard): recording d=%.2f{artificialDemerits} from node %d{nodeIdx}"
                                    )

                                    pendingNodes.[int<FitnessClass> FitnessClass.Tight] <-
                                        Some
                                            {
                                                PrevNodeIdx = nodeIdx
                                                Ratio = Single.NegativeInfinity
                                                Demerits = artificialDemerits
                                            }
                                | _ -> ()

                // A run of discardables can offer a breakpoint at each
                // penalty. Keep the cheaper prefix for each equivalent
                // state and preserve the earlier break on ties. A forced
                // break always starts a new active list.
                for fitnessIdx in 0..3 do
                    let entry = equivalentEntries.[fitnessIdx]

                    match pendingNodes.[fitnessIdx] with
                    | Some candidate when entry >= 0 && not (nodesToDeactivate.Contains entry) ->
                        match activeEntries.[entry].Kind with
                        | ActiveNode prev when nodes.[prev].Demerits <= candidate.Demerits ->
                            pendingNodes.[fitnessIdx] <- None
                        | ActiveNode _ -> nodesToDeactivate.Add entry |> ignore
                        | _ -> failwith "Expected an active predecessor."
                    | _ -> ()

                // Now perform deactivations (after forced break rescue has found active nodes)
                for entry in nodesToDeactivate do
                    removeActiveEntry entry

                for fitnessIdx in 0..3 do
                    match pendingNodes.[fitnessIdx] with
                    | Some pending ->
                        let fitness = enum<FitnessClass> fitnessIdx
                        let existingNodeIdx = getBestNode fitness i

                        let shouldAdd =
                            if existingNodeIdx = Int32.MinValue then
                                true
                            else
                                pending.Demerits < nodes.[existingNodeIdx].Demerits

                        if shouldAdd then
                            if existingNodeIdx <> Int32.MinValue then
                                let entry = nodeActiveEntry.[existingNodeIdx]

                                if entry <> -1 then
                                    removeActiveEntry entry

                            let newNode =
                                {
                                    Position = i
                                    Demerits = pending.Demerits
                                    Ratio = pending.Ratio
                                    PreviousNode = pending.PrevNodeIdx
                                    Fitness = fitness
                                    WasFlagged = isFlagged
                                }

                            trace (fun () ->
                                $"  ADDING NODE at %d{i}: from %d{pending.PrevNodeIdx}, ratio=%.4f{pending.Ratio}, demerits=%.2f{pending.Demerits}, fitness=%d{int fitness}"
                            )

                            nodes.Add newNode
                            let nodeIdx = nodes.Count - 1
                            setBestNode fitness i nodeIdx
                            ensureNodeEntry nodeIdx
                            nodeActiveEntry.[nodeIdx] <- -1

                            if isForced then
                                newlyCreatedNodes.Add nodeIdx
                            else
                                appendActiveEntryForNode nodeIdx i
                    | None -> ()

                if isForced then
                    clearActiveList ()

                    for nodeIdx in newlyCreatedNodes do
                        appendActiveEntryForNode nodeIdx i

                    activeWidth <- WidthTriple.zero

        // Find best ending node
        let mutable bestEndIdx = -1
        let mutable minV = Double.PositiveInfinity

        for i = 0 to nodes.Count - 1 do
            let node = nodes.[i]

            if node.Position = n then
                if node.Demerits < minV then
                    minV <- node.Demerits
                    bestEndIdx <- i

        // If no node reached the paragraph end, this pass failed
        if bestEndIdx = -1 then
            ValueNone
        else
            // Backtrack to recover the solution
            let result = ResizeArray ()

            let rec backtrack nodeIdx =
                let node = nodes.[nodeIdx]

                match node.PreviousNode with
                | -1 ->
                    result.Reverse ()
                    result.ToArray ()
                | prevIdx ->
                    let prevNode = nodes.[prevIdx]

                    let line =
                        {
                            Start = prevNode.Position
                            End = node.Position
                            // The selected ratio already excludes discardable glue.
                            // Overfull rescues use -infinity or a ratio below -1.
                            AdjustmentRatio = max -1.f node.Ratio
                        }

                    result.Add line
                    backtrack prevIdx

            ValueSome (backtrack bestEndIdx)

    /// Break a paragraph into lines using the Knuth-Plass algorithm.
    /// Returns a list of lines with their start/end positions and adjustment ratios.
    ///
    /// This implements a two-pass algorithm following TeX's approach:
    /// - Pass 1: Normal tolerance check, may fail if no feasible solution exists
    /// - Pass 2 (final pass): Same tolerance, but with "artificial demerits" guard
    ///   that prevents losing the last active node, ensuring output is always produced
    ///
    /// Note on hyphenation: TeX has a pre-tolerance pass that runs without hyphenation,
    /// only enabling it if that fails. Since hyphenation is handled externally to this
    /// algorithm (items already include hyphenation points), we effectively always have
    /// hyphenation enabled. This means we may hyphenate in cases where TeX wouldn't.
    ///
    /// This function doesn't mutate `items`.
    let breakLines (options : LineBreakOptions) (items : Item[]) : Line[] =
        if items.Length = 0 then
            [||]
        else
            let precomputed = computePrecomputedState items

            // Pass 1: Normal tolerance, no artificial_demerits guard
            match tryBreakLines options false items precomputed with
            | ValueSome lines -> lines
            | ValueNone ->
                // Pass 2: Final pass with artificial_demerits guard
                match tryBreakLines options true items precomputed with
                | ValueSome lines -> lines
                | ValueNone ->
                    // This should be impossible - the final pass should always produce output
                    // because the artificial_demerits guard prevents losing all active nodes
                    failwith "Impossible: final pass should always produce output"
