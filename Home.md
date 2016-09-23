    // optimized mutation-based implementation. This code is only valid in fslib, where mutation of private
    // tail cons cells is permitted in carefully written library code.
    module OptimizedFilter =
        let rec private copy<'T> (cons:'T list) (finish:'T list) (current:'T list) : 'T list=
            if obj.ReferenceEquals (current, finish) then cons
            else
                match current with
                | hd :: tl ->
                    let cons2 = freshConsNoTail hd
                    setFreshConsTail cons cons2
                    copy cons2 finish tl
                | _ -> failwith "unexpected"

        let rec private mixed<'T> (cons:'T list) (f:'T->bool) (l:'T list) (potentialTail:'T list) : unit = 
            match l with 
            | [] ->
                match potentialTail :> obj with
                | null -> setFreshConsTail cons []
                | _    -> setFreshConsTail cons potentialTail
            | h::t -> 
                if f h then
                    match potentialTail :> obj with
                    | null -> mixed cons f t l
                    | _    -> mixed cons f t potentialTail
                else
                    match potentialTail :> obj with
                    | null -> mixed cons f t Unchecked.defaultof<_>
                    | _ -> 
                        let cons2 = copy cons l potentialTail
                        mixed cons2 f t Unchecked.defaultof<_>

        // we attempt to reuse as much of the list as we can
        let rec filter<'T> (first:'T list) (f:'T->bool) (l:'T list) =
            match l with 
            | [] -> first
            | h::t -> 
                if f h then   
                    filter first f t
                else
                    match first with
                    | hd::tl -> 
                        let cons = freshConsNoTail hd
                        let cons2 = copy cons l tl
                        mixed cons2 f t Unchecked.defaultof<_>
                        cons
                    | _ -> failwith "unexpected"

    let rec filter f l = 
        match l with 
        | [] -> []
        | h::t -> 
            if f h then
                OptimizedFilter.filter l f t 
            else
                filter f t






----------------------




    // optimized mutation-based implementation. This code is only valid in fslib, where mutation of private
    // tail cons cells is permitted in carefully written library code.
    module OptimizedFilter =
        let rec private mixed<'T> (candidateForTail:'T list) (cons:'T list) (f:'T->bool) (l:'T list) (potentialTail:'T list) : unit = 
            match l with 
            | [] ->
                match potentialTail :> obj with
                | null -> setFreshConsTail cons []
                | _    -> setFreshConsTail candidateForTail potentialTail
            | h::t -> 
                if f h then
                    let newCons = freshConsNoTail h
                    setFreshConsTail cons newCons
                    match potentialTail :> obj with
                    | null -> mixed candidateForTail newCons f t l
                    | _    -> mixed candidateForTail newCons f t potentialTail
                else
                    mixed cons cons f t Unchecked.defaultof<_>

        let rec private copy<'T> (cons:'T list) (finish:'T list) (current:'T list) : 'T list=
            if obj.ReferenceEquals (current, finish) then cons
            else
                match current with
                | hd :: tl ->
                    let cons2 = freshConsNoTail hd
                    setFreshConsTail cons cons2
                    copy cons2 finish tl
                | _ -> failwith "unexpected"

        // we attempt to reuse as much of the list as we can
        let rec filter<'T> (first:'T list) (f:'T->bool) (l:'T list) =
            match l with 
            | [] -> first
            | h::t -> 
                if f h then   
                    filter first f t
                else
                    match first with
                    | hd::tl -> 
                        let cons = freshConsNoTail hd
                        let cons2 = copy cons l tl
                        mixed cons2 cons2 f t Unchecked.defaultof<_>
                        cons
                    | _ -> failwith "unexpected"

    let rec filter f l = 
        match l with 
        | [] -> []
        | h::t -> 
            if f h then
                OptimizedFilter.filter l f t 
            else
                filter f t

---

    // optimized mutation-based implementation. This code is only valid in fslib, where mutation of private
    // tail cons cells is permitted in carefully written library code.
    module OptimizedFilter =
        let private mixed<'T> (cons:'T list) (f:'T->bool) (l:'T list)  : unit = 
            let mutable cons = cons
            let mutable current = l
            let mutable candidateForTail = cons
            let mutable potentialTail = Unchecked.defaultof<_>
            let mutable tltl = current.(::).1
            while not (obj.ReferenceEquals (tltl, null)) do
                let hd = current.(::).0
                if f hd then
                    let newCons = freshConsNoTail hd
                    cons.(::).1 <- newCons
                    cons <- newCons
                    if obj.ReferenceEquals (potentialTail, null) then
                        potentialTail <- current
                else
                    candidateForTail <- cons
                    potentialTail <- Unchecked.defaultof<_>
                current <- tltl
                tltl <- current.(::).1

            if obj.ReferenceEquals(potentialTail, null) then
                setFreshConsTail cons []
            else
                setFreshConsTail candidateForTail potentialTail

        let private copy<'T> (cons:'T list) (finish:'T list) (current:'T list) : 'T list=
            let mutable current = current
            let mutable cons = cons
            while not (obj.ReferenceEquals (current, finish)) do
                let consNew = freshConsNoTail (current.(::).0)
                setFreshConsTail cons consNew
                cons <- consNew
                current <- current.(::).1
            cons

        // we attempt to reuse as much of the list as we can
        let rec whileTrue<'T> (first:'T list) (f:'T->bool) (l:'T list) =
            match l with 
            | [] -> first
            | h::t -> 
                if f h then   
                    whileTrue first f t
                else
                    let cons = freshConsNoTail (first.(::).0)
                    let consNew = copy cons l (first.(::).1)
                    mixed consNew f t
                    cons

    let rec filter f l = 
        match l with 
        | [] -> []
        | h::t -> 
            if f h then
                OptimizedFilter.whileTrue l f t 
            else
                filter f t

