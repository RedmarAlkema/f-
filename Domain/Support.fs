namespace DrizzleCarton.Domain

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

    let validateFileCreation user entries parentId name size =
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

            if int64 (totalBytesStored user entries) + int64 size > int64 (Quota.value user.Quota) then
                return! Error ValidationError.QuotaExceeded

            return! Entry.create 0 name (Some parentId) "file" size
        }
