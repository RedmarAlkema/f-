module DrizzleCarton.Web

open Giraffe
open Thoth.Json.Net
open DrizzleCarton.Domain
open DrizzleCarton.Model

let private validationResponse error =
    match error with
    | ValidationError.EntryNotFound _
    | ValidationError.ParentNotFound _
    | ValidationError.ParentOutsideUserRoot _ -> RequestErrors.NOT_FOUND (Support.errorMessage error)
    | _ -> RequestErrors.BAD_REQUEST (Support.errorMessage error)

let users : HttpHandler =
    fun next ctx ->
        let db = ctx.GetService<DrizzleCarton.Database> ()
        let response = UserRepository.all db |> List.map Dto.user
        json response next ctx

let user id : HttpHandler =
    fun next ctx ->
        let db = ctx.GetService<DrizzleCarton.Database> ()

        match UserRepository.fetch db id with
        | Ok user -> json (Dto.user user) next ctx
        | Error error -> validationResponse error next ctx

let renameUser id : HttpHandler =
    fun next ctx -> task {
        let db = ctx.GetService<DrizzleCarton.Database> ()

        match UserRepository.fetch db id with
        | Error error -> return! validationResponse error next ctx
        | Ok user ->
            let! encodedName = ctx.ReadBodyFromRequestAsync false
            match Decode.fromString Decode.string encodedName with
            | Error e -> return! RequestErrors.BAD_REQUEST (sprintf "%A" e) next ctx
            | Ok name ->
                match User.rename name user |> Result.bind (UserRepository.update db) with
                | Ok user -> return! json (Dto.user user) next ctx
                | Error error -> return! validationResponse error next ctx
    }

type CreateUser =
    { Name: string
      Quota: int }

let createUser : HttpHandler =
    fun next ctx -> task {
        let db = ctx.GetService<DrizzleCarton.Database> ()
        let! data = ctx.ReadBodyBufferedFromRequestAsync()

        match fromJson<CreateUser> data with
        | Error e -> return! RequestErrors.BAD_REQUEST e next ctx
        | Ok request ->
            match EntryRepository.addRoot db with
            | Error error -> return! validationResponse error next ctx
            | Ok root ->
                match UserRepository.add db request.Name request.Quota root.Id with
                | Ok user -> return! json (Dto.user user) next ctx
                | Error error -> return! validationResponse error next ctx
    }

let rec private buildEntryTree db entry : EntryTreeResponse =
    { Entry = Dto.entry entry
      Subentries =
        EntryRepository.fetchSubentries db entry.Id
        |> List.map (buildEntryTree db) }

let entries userId : HttpHandler =
    fun next ctx -> task {
        let db = ctx.GetService<DrizzleCarton.Database> ()

        match UserRepository.fetch db userId with
        | Error error -> return! validationResponse error next ctx
        | Ok user ->
            match EntryRepository.fetch db user.RootFolder with
            | Error error -> return! validationResponse error next ctx
            | Ok root -> return! json (buildEntryTree db root) next ctx
    }

type CreateFolder =
    { Name: string
      ParentId: int }

let createFolder userId : HttpHandler =
    fun next ctx -> task {
        let db = ctx.GetService<DrizzleCarton.Database> ()
        let! data = ctx.ReadBodyBufferedFromRequestAsync()

        match fromJson<CreateFolder> data with
        | Error e -> return! RequestErrors.BAD_REQUEST e next ctx
        | Ok request ->
            match SupportService.createFolder db userId request.ParentId request.Name with
            | Ok folder -> return! json (Dto.entry folder) next ctx
            | Error error -> return! validationResponse error next ctx
    }

let bytesStored userId : HttpHandler =
    fun next ctx ->
        let db = ctx.GetService<DrizzleCarton.Database> ()

        match SupportService.bytesStored db userId with
        | Ok response -> json response next ctx
        | Error error -> validationResponse error next ctx

let largestEntry userId : HttpHandler =
    fun next ctx ->
        let db = ctx.GetService<DrizzleCarton.Database> ()

        match SupportService.largestEntry db userId with
        | Ok response -> json response next ctx
        | Error error -> validationResponse error next ctx

let webApp : HttpHandler =
    choose
        [ GET >=> route "/user" >=> users
          POST >=> route "/user" >=> createUser

          GET >=> routef "/user/%i" user
          PUT >=> routef "/user/%i/username" renameUser

          GET >=> routef "/user/%i/file" entries

          POST >=> routef "/support/user/%i/folder" createFolder
          GET >=> routef "/support/user/%i/bytes" bytesStored
          GET >=> routef "/support/user/%i/largest" largestEntry ]
