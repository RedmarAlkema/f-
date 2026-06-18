namespace DrizzleCarton.Domain

[<RequireQualifiedAccess>]
type EntryKind =
    | Folder
    | File

type Entry =
    { Id: int
      Name: EntryName
      Parent: int option
      Kind: EntryKind
      Size: int }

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

module Entry =
    let create id name (parent: int option) kind size =
        result {
            let! name = EntryName.create name
            let! kind = EntryKind.fromDatabase kind

            match kind with
            | EntryKind.Folder when size <> 0 ->
                return! Error ValidationError.FolderMustHaveSizeZero
            | EntryKind.File when size <= 0 ->
                return! Error ValidationError.FileMustHavePositiveSize
            | _ when parent.IsNone
                     && (kind <> EntryKind.Folder
                         || EntryName.value name <> "files"
                         || size <> 0) ->
                return! Error ValidationError.RootFolderInvalid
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

    let createChild id name (parentId: int) kind size =
        create id name (Some parentId) kind size

    let toDatabase entry =
        ( entry.Id,
          EntryName.value entry.Name,
          entry.Parent,
          EntryKind.toDatabase entry.Kind,
          entry.Size )
