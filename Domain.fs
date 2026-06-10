module DrizzleCarton.Domain

open System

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

[<RequireQualifiedAccess>]
type ValidationError =
    | UsersCouldNotBeLoaded
    | EntriesCouldNotBeLoaded
    | UserNotFound of int
    | UsernameIsEmpty
    | UsernameContainsSpaces
    | UsernameContainsReservedWord
    | QuotaOutOfRange
    | EntryNameIsEmpty
    | EntryNameContainsSlash
    | EntryNameTooLong
    | UnknownEntryKind of string
    | FolderMustHaveSizeZero
    | FileMustHavePositiveSize
    | RootFolderInvalid
    | ParentNotFound of int
    | ParentMustBeFolder of int
    | ParentOutsideUserRoot of int
    | MaximumDepthExceeded
    | EntryNotFound of int

type Username = private Username of string
type Quota = private Quota of int
type EntryName = private EntryName of string

[<RequireQualifiedAccess>]
type EntryKind =
    | Folder
    | File

type User =
    { Id: int
      Username: Username
      Quota: Quota
      RootFolder: int }

type Entry =
    { Id: int
      Name: EntryName
      Parent: int option
      Kind: EntryKind
      Size: int }

module Username =
    let value (Username username) = username

    let create (username: string) =
        if String.IsNullOrWhiteSpace username then
            Error ValidationError.UsernameIsEmpty
        elif username |> Seq.exists Char.IsWhiteSpace then
            Error ValidationError.UsernameContainsSpaces
        else
            let lower = username.ToLowerInvariant()
            if lower.Contains "drizzle" || lower.Contains "carton" then
                Error ValidationError.UsernameContainsReservedWord
            else
                Ok(Username username)

module Quota =
    let private minimum = 1024 * 1024
    let maximum = 1 <<< 30

    let value (Quota quota) = quota

    let create quota =
        if quota > minimum && quota <= maximum then
            Ok(Quota quota)
        else
            Error ValidationError.QuotaOutOfRange

module EntryName =
    let value (EntryName name) = name

    let create (name: string) =
        if String.IsNullOrWhiteSpace name then
            Error ValidationError.EntryNameIsEmpty
        elif name.Contains "/" || name.Contains "\\" then
            Error ValidationError.EntryNameContainsSlash
        elif name.Length > 64 then
            Error ValidationError.EntryNameTooLong
        else
            Ok(EntryName name)

module EntryKind =
    let fromDatabase kind =
        match kind with
        | "folder" -> Ok EntryKind.Folder
        | "file" -> Ok EntryKind.File
        | other -> Error(ValidationError.UnknownEntryKind other)

    let toDatabase kind =
        match kind with
        | EntryKind.Folder -> "folder"
        | EntryKind.File -> "file"

module User =
    let validate username quota =
        result {
            let! username = Username.create username
            let! quota = Quota.create quota
            return username, quota
        }

    let create id username quota rootFolder =
        result {
            let! username, quota = validate username quota
            return
                { Id = id
                  Username = username
                  Quota = quota
                  RootFolder = rootFolder }
        }

    let rename username user =
        Username.create username
        |> Result.map (fun username -> { user with Username = username })

module Entry =
    let create id name parent kind size =
        result {
            let! name = EntryName.create name
            let! kind = EntryKind.fromDatabase kind

            match kind with
            | EntryKind.Folder when size <> 0 ->
                return! Error ValidationError.FolderMustHaveSizeZero
            | EntryKind.File when size <= 0 ->
                return! Error ValidationError.FileMustHavePositiveSize
            | _ ->
                return
                    { Id = id
                      Name = name
                      Parent = parent
                      Kind = kind
                      Size = size }
        }

    let createRoot id =
        create id "files" None "folder" 0
        |> Result.bind (fun root ->
            if root.Parent.IsNone
               && root.Kind = EntryKind.Folder
               && EntryName.value root.Name = "files"
               && root.Size = 0 then
                Ok root
            else
                Error ValidationError.RootFolderInvalid)

    let toDatabase entry =
        ( entry.Id,
          EntryName.value entry.Name,
          entry.Parent,
          EntryKind.toDatabase entry.Kind,
          entry.Size )

module Support =
    let private childrenOf parentId entries =
        entries |> List.filter (fun entry -> entry.Parent = Some parentId)

    let rec private descendantsFrom parentId entries =
        childrenOf parentId entries
        |> List.collect (fun child -> child :: descendantsFrom child.Id entries)

    let entriesForUser user entries =
        match entries |> List.tryFind (fun entry -> entry.Id = user.RootFolder) with
        | Some root -> root :: descendantsFrom root.Id entries
        | None -> []

    let totalBytesStored user entries =
        entriesForUser user entries
        |> List.sumBy (fun entry -> if entry.Kind = EntryKind.File then entry.Size else 0)

    let largestEntry user entries =
        entriesForUser user entries
        |> function
            | [] -> Error(ValidationError.EntryNotFound user.RootFolder)
            | userEntries -> Ok(userEntries |> List.maxBy (fun entry -> entry.Size))

    let pathTo entryId entries =
        let byId = entries |> List.map (fun entry -> entry.Id, entry) |> Map.ofList

        let rec loop currentId path =
            match Map.tryFind currentId byId with
            | None -> Error(ValidationError.EntryNotFound currentId)
            | Some entry ->
                let path = EntryName.value entry.Name :: path
                match entry.Parent with
                | None -> Ok path
                | Some parentId -> loop parentId path

        loop entryId []

    let private depthOf entry entries =
        let byId = entries |> List.map (fun entry -> entry.Id, entry) |> Map.ofList

        let rec loop depth current =
            match current.Parent with
            | None -> Ok depth
            | Some parentId ->
                match Map.tryFind parentId byId with
                | None -> Error(ValidationError.ParentNotFound parentId)
                | Some parent -> loop (depth + 1) parent

        loop 0 entry

    let validateFolderCreation user entries parentId name =
        result {
            let userEntries = entriesForUser user entries

            let! parent =
                userEntries
                |> List.tryFind (fun entry -> entry.Id = parentId)
                |> Result.ofOption (ValidationError.ParentOutsideUserRoot parentId)

            if parent.Kind <> EntryKind.Folder then
                return! Error(ValidationError.ParentMustBeFolder parentId)

            let! parentDepth = depthOf parent userEntries
            if parentDepth >= 6 then
                return! Error ValidationError.MaximumDepthExceeded

            let! folderName = EntryName.create name

            return
                { Id = 0
                  Name = folderName
                  Parent = Some parentId
                  Kind = EntryKind.Folder
                  Size = 0 }
        }
