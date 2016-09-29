    module SeqComposer

        open System
        open System.Collections
        open System.Collections.Generic

        let noReset ()         = failwith "noReset"
        let notStarted ()      = failwith "notStarted"
        let alreadyFinished () = failwith "alreadyFinished"

        let checkNonNull t o   = if isNull o then failwith t

        type ISeqEnumerable<'T> =
            abstract member Fold<'State> : folder:('State->'T->'State) -> state:'State -> 'State

        module private Internals = 
            module Helpers =
                // used for performance reasons; these are not recursive calls, so should be safe
                let inline avoidTailCall x =
                    match x with
                    | true -> true
                    | false -> false

                let inline ComposeFilter f g x = f x && g x

            type [<AbstractClass>] SeqComponent<'T,'U> () =
                abstract ProcessNext : input:'T * halt:byref<bool> * output:byref<'U> -> bool
                abstract OnComplete : unit -> unit

                abstract Composer : SeqComponent<'U,'V> -> SeqComponent<'T,'V>

                abstract ComposeMap<'S>       : Map<'S,'T>       -> SeqComponent<'S,'U>
                abstract ComposeFilter        : Filter<'T>       -> SeqComponent<'T,'U>
                abstract ComposeFilterMap<'S> : FilterMap<'S,'T> -> SeqComponent<'S,'U>
                abstract ComposeMapFilter<'S> : MapFilter<'S,'T> -> SeqComponent<'S,'U>
                abstract ComposeSkip          : Skip<'T>         -> SeqComponent<'T,'U>

                default __.OnComplete () = ()

                default first.Composer          (second:SeqComponent<'U,'V>) : SeqComponent<'T,'V> = upcast Composed (first, second)

                default second.ComposeMap<'S>       (first:Map<'S,'T>)       : SeqComponent<'S,'U> = upcast Composed (first, second)
                default second.ComposeFilter        (first:Filter<'T>)       : SeqComponent<'T,'U> = upcast Composed (first, second)
                default second.ComposeFilterMap<'S> (first:FilterMap<'S,'T>) : SeqComponent<'S,'U> = upcast Composed (first, second)
                default second.ComposeMapFilter<'S> (first:MapFilter<'S,'T>) : SeqComponent<'S,'U> = upcast Composed (first, second)
                default second.ComposeSkip          (first:Skip<'T>)         : SeqComponent<'T,'U> = upcast Composed (first, second)

            and Composed<'T,'U,'V> (first:SeqComponent<'T,'U>, second:SeqComponent<'U,'V>) =
                inherit SeqComponent<'T,'V>()

                override __.ProcessNext (input:'T, halted:byref<bool>, output:byref<'V>) :bool = 
                    let mutable temp = Unchecked.defaultof<'U>
                    if first.ProcessNext (input, &halted, &temp) && not halted then
                         second.ProcessNext (temp, &halted, &output)
                    else
                        false

                override __.Composer (next:SeqComponent<'V,'W>) : SeqComponent<'T,'W> = 
                    upcast Composed (first, second.Composer next)

                override __.OnComplete () =
                    first.OnComplete ()
                    second.OnComplete ()

            and Map<'T,'U> (map:'T->'U) =
                inherit SeqComponent<'T,'U>()

                override first.Composer (second:SeqComponent<'U,'V>) : SeqComponent<'T,'V> =
                    second.ComposeMap first

                override second.ComposeMap<'S> (first:Map<'S,'T>) : SeqComponent<'S,'U> =
                    upcast Map (first.Map >> second.Map)
        
                override second.ComposeFilter (first:Filter<'T>) : SeqComponent<'T,'U> =
                    upcast FilterMap (first.Filter, second.Map)

                override second.ComposeFilterMap<'S> (first:FilterMap<'S,'T>) : SeqComponent<'S,'U> =
                    upcast FilterMap (first.Filter, first.Map >> second.Map)

                override __.ProcessNext (input:'T, halted:byref<bool>, output:byref<'U>) : bool = 
                    output <- map input
                    true

                member __.Map : 'T->'U = map

            and Mapi<'T,'U> (mapi:int->'T->'U) =
                inherit SeqComponent<'T,'U>()

                let mutable idx = 0

                override __.ProcessNext (input:'T, halted:byref<bool>, output:byref<'U>) : bool = 
                    output <- mapi idx input
                    idx <- idx + 1
                    true

                member __.Mapi : int->'T->'U = mapi

            and Filter<'T> (filter:'T->bool) =
                inherit SeqComponent<'T,'T>()

                override this.Composer (next:SeqComponent<'T,'V>) : SeqComponent<'T,'V> =
                    next.ComposeFilter this

                override second.ComposeMap<'S> (first:Map<'S,'T>) : SeqComponent<'S,'T> =
                    upcast MapFilter (first.Map, second.Filter)

                override second.ComposeFilter (first:Filter<'T>) : SeqComponent<'T,'T> =
                    upcast Filter (Helpers.ComposeFilter first.Filter second.Filter)

                override second.ComposeMapFilter<'S> (first:MapFilter<'S,'T>) : SeqComponent<'S,'T> =
                    upcast MapFilter (first.Map, Helpers.ComposeFilter first.Filter second.Filter)

                override __.ProcessNext (input:'T, halted:byref<bool>, output:byref<'T>) : bool = 
                    if filter input then
                        output <- input
                        true
                    else
                        false

                member __.Filter :'T->bool = filter

            and MapFilter<'T,'U> (map:'T->'U, filter:'U->bool) =
                inherit SeqComponent<'T,'U>()

                override __.ProcessNext (input:'T, halted:byref<bool>, output:byref<'U>) :bool = 
                    output <- map input
                    Helpers.avoidTailCall (filter output)

                override first.Composer (second:SeqComponent<'U,'V>):SeqComponent<'T,'V> =
                    second.ComposeMapFilter first

                member __.Map    : 'T->'U = map
                member __.Filter : 'U->bool = filter

            and FilterMap<'T,'U> (filter:'T->bool, map:'T->'U) =
                inherit SeqComponent<'T,'U>()

                override __.ProcessNext (input:'T, halted:byref<bool>, output:byref<'U>) : bool = 
                    if filter input then
                        output <- map input
                        true
                    else
                        false

                override this.Composer (next:SeqComponent<'U,'V>) : SeqComponent<'T,'V> = next.ComposeFilterMap this

                member __.Filter : 'T->bool = filter
                member __.Map    : 'T->'U = map

            and Pairwise<'T> () =
                inherit SeqComponent<'T,'T*'T>()

                let mutable isFirst = true
                let mutable lastValue = Unchecked.defaultof<'T>

                override __.ProcessNext (input:'T, halted:byref<bool>, output:byref<'T*'T>) : bool = 
                    if isFirst then
                        lastValue <- input
                        isFirst <- false
                        false
                    else
                        output <- lastValue, input
                        lastValue <- input
                        true

            and Skip<'T> (skipCount:int) =
                inherit SeqComponent<'T,'T>()

                let mutable count = 0

                override first.Composer (second:SeqComponent<'T,'V>) : SeqComponent<'T,'V> =
                    second.ComposeSkip first

                override second.ComposeSkip (first:Skip<'T>) : SeqComponent<'T,'T> =
                    if System.Int32.MaxValue - second.SkipCount > first.SkipCount then
                        upcast Skip (first.SkipCount + second.SkipCount)
                    else
                        upcast Composed (first, second)

                override __.ProcessNext (input:'T, halted:byref<bool>, output:byref<'T>) : bool = 
                    if count < skipCount then
                        count <- count + 1
                        false
                    else
                        output <- input
                        true

                override __.OnComplete () =
                    if count < skipCount then
                        failwith "invalid number of elements"

                member __.SkipCount = skipCount

            and Take<'T> (takeCount:int) =
                inherit SeqComponent<'T,'T>()

                let mutable count = 0

                override second.ComposeSkip (first:Skip<'T>) : SeqComponent<'T,'T> =
                    if System.Int32.MaxValue - second.TakeCount > first.SkipCount then
                        upcast SkipTake (first.SkipCount, first.SkipCount+second.TakeCount)
                    else
                        upcast Composed (first, second)

                override __.ProcessNext (input:'T, halted:byref<bool>, output:byref<'T>) : bool = 
                    if count < takeCount then
                        count <- count + 1
                        output <- input
                        true
                    else
                        halted <- true
                        false

                override __.OnComplete () =
                    if count < takeCount then
                        failwith "invalid number of elements"

                member __.TakeCount = takeCount

            and SkipTake<'T> (startIdx:int, endIdx:int) =
                inherit SeqComponent<'T,'T>()

                let mutable count = 0

                override __.ProcessNext (input:'T, halted:byref<bool>, output:byref<'T>) : bool = 
                    if count < startIdx then
                        count <- count + 1
                        false
                    elif count < endIdx then
                        count <- count + 1
                        output <- input
                        true
                    else
                        halted <- true
                        false

                override __.OnComplete () =
                    if count < startIdx then
                        failwith "skip invalid number of elements"
                    elif count < endIdx then
                        failwith "take invalid number of elements"

            type SeqProcessNextStates =
            | NotStarted = 1
            | Finished   = 2
            | InProcess  = 3

            type SeqEnumeratorEnumerator<'T,'U>(enumerator:IEnumerator<'T>, t2u:SeqComponent<'T,'U>) =
                let mutable state = SeqProcessNextStates.NotStarted
                let mutable current = Unchecked.defaultof<'U>
                let mutable halted = false

                let mutable source = enumerator

                let rec moveNext () =
                    if (not halted) && source.MoveNext () then
                        if t2u.ProcessNext (source.Current, &halted, &current) then
                            true
                        else
                            moveNext ()
                    else
                        state <- SeqProcessNextStates.Finished
                        t2u.OnComplete ()
                        false

                interface IDisposable with
                    member x.Dispose():unit =
                        match source with
                        | null -> ()
                        | _ -> source.Dispose (); source <- Unchecked.defaultof<_>

                interface IEnumerator with
                    member this.Current : obj = box (this:>IEnumerator<'U>).Current
                    member __.MoveNext () =
                        state <- SeqProcessNextStates.InProcess
                        moveNext ()
                    member __.Reset () : unit = noReset ()

                interface IEnumerator<'U> with
                    member x.Current =
                        match state with
                        | SeqProcessNextStates.NotStarted -> notStarted()
                        | SeqProcessNextStates.Finished -> alreadyFinished()
                        | _ -> ()
                        current

            type SeqArrayEnumerator<'T,'U>(array:array<'T>, t2u:SeqComponent<'T,'U>) =
                let mutable state = SeqProcessNextStates.NotStarted
                let mutable current = Unchecked.defaultof<'U>
                let mutable halted = false

                let mutable idx = 0

                let rec moveNext () =
                    if (not halted) && idx < array.Length then
                        idx <- idx+1
                        if t2u.ProcessNext (array.[idx-1], &halted, &current) then
                            true
                        else
                            moveNext ()
                    else
                        state <- SeqProcessNextStates.Finished
                        t2u.OnComplete ()
                        false

                interface IDisposable with
                    member x.Dispose() : unit = ()

                interface IEnumerator with
                    member this.Current : obj = box (this:>IEnumerator<'U>).Current
                    member __.MoveNext () =
                        state <- SeqProcessNextStates.InProcess
                        moveNext ()
                    member __.Reset () : unit = noReset ()

                interface IEnumerator<'U> with
                    member x.Current =
                        match state with
                        | SeqProcessNextStates.NotStarted -> notStarted()
                        | SeqProcessNextStates.Finished -> alreadyFinished()
                        | _ -> ()
                        current

            [<AbstractClass>]
            type ComposableEnumerable<'T> () =
                abstract member Compose<'U> : (unit -> SeqComponent<'T,'U>) -> IEnumerable<'U>

            type SeqEnumerable<'T,'U>(enumerable:IEnumerable<'T>, current:unit->SeqComponent<'T,'U>) =
                inherit ComposableEnumerable<'U>()

                let getEnumerator () : IEnumerator<'U> =
                    upcast (new SeqEnumeratorEnumerator<'T,'U>(enumerable.GetEnumerator(), current ()))

                interface IEnumerable with
                    member this.GetEnumerator () : IEnumerator = upcast (getEnumerator ())
        
                interface IEnumerable<'U> with
                    member this.GetEnumerator () : IEnumerator<'U> = getEnumerator ()

                override __.Compose (next:unit->SeqComponent<'U,'V>) : IEnumerable<'V> =
                    upcast new SeqEnumerable<'T,'V>(enumerable, fun () -> (current ()).Composer (next ()))

                interface ISeqEnumerable<'U> with
                    member this.Fold<'State> (folder:'State->'U->'State) (initialState:'State) : 'State =
                        let folder' = OptimizedClosures.FSharpFunc<_,_,_>.Adapt folder
                    
                        let enumerator = enumerable.GetEnumerator ()
                        let components = current ()
                        let mutable output = Unchecked.defaultof<'U>
                        let mutable halt = false

                        let mutable state = initialState
                        while (not halt) && enumerator.MoveNext () do
                            if components.ProcessNext (enumerator.Current, &halt, &output) then
                                state <- folder'.Invoke (state, output)

                        state

            type SeqArrayEnumerable<'T,'U>(array:array<'T>, current:unit->SeqComponent<'T,'U>) =
                inherit ComposableEnumerable<'U>()

                let getEnumerator () : IEnumerator<'U> =
                    upcast (new SeqArrayEnumerator<'T,'U>(array, current ()))

                interface IEnumerable with
                    member this.GetEnumerator () : IEnumerator = upcast (getEnumerator ())
        
                interface IEnumerable<'U> with
                    member this.GetEnumerator () : IEnumerator<'U> = getEnumerator ()

                override __.Compose (next:unit->SeqComponent<'U,'V>) : IEnumerable<'V> =
                    upcast new SeqArrayEnumerable<'T,'V>(array, fun () -> (current ()).Composer (next ()))

                interface ISeqEnumerable<'U> with
                    member this.Fold<'State> (folder:'State->'U->'State) (initialState:'State) : 'State =
                        let folder' = OptimizedClosures.FSharpFunc<_,_,_>.Adapt folder
                    
                        let mutable idx = 0
                        let components = current ()
                        let mutable current = Unchecked.defaultof<'U>
                        let mutable halt = false

                        let mutable state = initialState
                        while (not halt) && idx < array.Length do
                            if components.ProcessNext (array.[idx], &halt, &current) then
                                state <- folder'.Invoke(state, current)
                            idx <- idx + 1

                        state

        open Internals

        let private seqFactory createSeqComponent (source:seq<'T>) =
            checkNonNull "source" source
            match source with
            | :? ComposableEnumerable<'T> as s -> s.Compose createSeqComponent
            | :? array<'T> as a -> upcast (new SeqArrayEnumerable<_,_>(a, createSeqComponent))
            | _ -> upcast (new SeqEnumerable<_,_>(source, createSeqComponent))

        let private seqFactoryForImmutable seqComponent (source:seq<'T>) =
            source |> seqFactory (fun () -> seqComponent)

        [<CompiledName("Filter")>]
        let filter<'T> (f:'T->bool) (source:seq<'T>) : seq<'T> =
            source |> seqFactoryForImmutable (Filter f)

        [<CompiledName("Map")>]
        let map<'T,'U> (f:'T->'U) (source:seq<'T>) : seq<'U> =
            source |> seqFactoryForImmutable (Map f)

        [<CompiledName("Mapi")>]
        let mapi<'T,'U> (f:int->'T->'U) (source:seq<'T>) : seq<'U> =
            source |> seqFactory (fun () -> upcast Mapi f)

        [<CompiledName("Pairwise")>]
        let pairwise<'T> (source:seq<'T>) : seq<'T*'T> =
            source |> seqFactory (fun () -> upcast Pairwise ())

        [<CompiledName("Skip")>]
        let skip<'T> (count:int) (source:seq<'T>) : seq<'T> =
            source |> seqFactory (fun () -> upcast Skip count)

        [<CompiledName("Take")>]
        let take<'T> (count:int) (source:seq<'T>) : seq<'T> =
            source |> seqFactory (fun () -> upcast Take count)
        
        [<CompiledName("Sum")>]
        let inline sum (source:seq<'a>) : 'a =
            checkNonNull "source" source
            match source with
            | :? ISeqEnumerable<'a> as s -> s.Fold Checked.(+) LanguagePrimitives.GenericZero
            | _ -> source |> Seq.sum
