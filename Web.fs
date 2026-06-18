module DrizzleCarton.Web

open Giraffe
open Thoth.Json.Net
open DrizzleCarton.Domain
open DrizzleCarton.Model
open DrizzleCarton.Repositories
open DrizzleCarton.Services

let private errorMessage error =
    match error with
    | ValidationError.UsersCouldNotBeLoaded -> "Users could not be loaded."
    | ValidationError.EntriesCouldNotBeLoaded -> "Entries could not be loaded."
    | ValidationError.UserNotFound id -> sprintf "User %i was not found." id
    | ValidationError.UsernameIsEmpty -> "Username cannot be empty."
    | ValidationError.UsernameContainsSpaces -> "Username cannot contain spaces."
    | ValidationError.UsernameContainsReservedWord -> "Username cannot contain drizzle or carton."
    | ValidationError.QuotaOutOfRange -> "Quota must be greater than 1MB and at most 1GB."
    | ValidationError.EntryNameIsEmpty -> "Entry name cannot be empty."
    | ValidationError.EntryNameContainsSlash -> "Entry name cannot contain slashes."
    | ValidationError.EntryNameContainsControlCharacter -> "Entry name cannot contain control characters."
    | ValidationError.EntryNameTooLong -> "Entry name cannot be longer than 64 characters."
    | ValidationError.UnknownEntryKind kind -> sprintf "Unknown entry kind: %s." kind
    | ValidationError.FolderMustHaveSizeZero -> "Folders must have size 0."
    | ValidationError.FileMustHavePositiveSize -> "Files must have a positive size."
    | ValidationError.QuotaExceeded -> "The file would exceed the user's quota."
    | ValidationError.RootFolderInvalid -> "Root folder must be a folder named files without a parent."
    | ValidationError.ParentNotFound id -> sprintf "Parent entry %i was not found." id
    | ValidationError.ParentMustBeFolder id -> sprintf "Parent entry %i must be a folder." id
    | ValidationError.ParentOutsideUserRoot id -> sprintf "Parent entry %i is outside the user's root folder." id
    | ValidationError.MaximumDepthExceeded -> "Entries can only be nested up to six levels deep."
    | ValidationError.EntryNotFound id -> sprintf "Entry %i was not found." id

let private validationResponse error =
    match error with
    | ValidationError.UsersCouldNotBeLoaded
    | ValidationError.EntriesCouldNotBeLoaded -> ServerErrors.INTERNAL_ERROR (errorMessage error)
    | ValidationError.UserNotFound _
    | ValidationError.EntryNotFound _
    | ValidationError.ParentNotFound _
    | ValidationError.ParentOutsideUserRoot _ -> RequestErrors.NOT_FOUND (errorMessage error)
    | _ -> RequestErrors.BAD_REQUEST (errorMessage error)

let users : HttpHandler =
    fun next ctx ->
        let db = ctx.GetService<DrizzleCarton.Database> ()

        match UserRepository.all db with
        | Ok users ->
            let response = users |> List.map Dto.user
            json response next ctx
        | Error error -> validationResponse error next ctx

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
            match UserService.createUser db request.Name request.Quota with
            | Ok user -> return! json (Dto.user user) next ctx
            | Error error -> return! validationResponse error next ctx
    }

let rec private buildEntryTree db (entry: Entry) : Result<EntryTreeResponse, ValidationError> =
    result {
        let! subentries = EntryRepository.fetchSubentries db entry.Id
        let! subtrees = subentries |> Result.traverse (buildEntryTree db)
        return
            { Entry = Dto.entry entry
              Subentries = subtrees }
    }

let entries userId : HttpHandler =
    fun next ctx -> task {
        let db = ctx.GetService<DrizzleCarton.Database> ()

        match UserRepository.fetch db userId with
        | Error error -> return! validationResponse error next ctx
        | Ok user ->
            match EntryRepository.fetch db user.RootFolder with
            | Error error -> return! validationResponse error next ctx
            | Ok root ->
                match buildEntryTree db root with
                | Ok tree -> return! json tree next ctx
                | Error error -> return! validationResponse error next ctx
    }

type CreateFolder =
    { Name: string
      ParentId: int }

type CreateFile =
    { Name: string
      ParentId: int
      Size: int }

let createFile userId : HttpHandler =
    fun next ctx -> task {
        let db = ctx.GetService<DrizzleCarton.Database> ()
        let! data = ctx.ReadBodyBufferedFromRequestAsync()

        match fromJson<CreateFile> data with
        | Error e -> return! RequestErrors.BAD_REQUEST e next ctx
        | Ok request ->
            match EntryService.createFile db userId request.ParentId request.Name request.Size with
            | Ok file -> return! json (Dto.entry file) next ctx
            | Error error -> return! validationResponse error next ctx
    }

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
          POST >=> routef "/user/%i/file" createFile

          POST >=> routef "/support/user/%i/folder" createFolder
          GET >=> routef "/support/user/%i/bytes" bytesStored
          GET >=> routef "/support/user/%i/largest" largestEntry ]
