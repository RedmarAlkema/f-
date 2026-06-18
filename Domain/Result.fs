namespace DrizzleCarton.Domain

type ResultBuilder() =
    member _.Bind(result, binder) = Result.bind binder result
    member _.Return(value) = Ok value
    member _.ReturnFrom(result) = result
    member _.Zero() = Ok()
    member _.Combine(result, binder) =
        match result with
        | Ok () -> binder()
        | Error error -> Error error
    member _.Delay(binder) = binder
    member _.Run(binder) = binder()

[<AutoOpen>]
module ResultComputation =
    let result = ResultBuilder()

module Result =
    let ofOption error value =
        match value with
        | Some value -> Ok value
        | None -> Error error

    let traverse mapper values =
        let folder value state =
            result {
                let! mapped = mapper value
                let! mappedValues = state
                return mapped :: mappedValues
            }

        List.foldBack folder values (Ok [])
