module DrizzleCarton.Repositories

open DrizzleCarton
open DrizzleCarton.Domain

module UserRepository =
    let private toUser (id, username, quota, rootFolder) =
        User.create id username quota rootFolder

    let private toTuple (user: User) =
        user.Id, Username.value user.Username, Quota.value user.Quota, user.RootFolder

    let fetch (db: Database) id =
        Database.user id db
        |> Result.mapError (fun _ -> ValidationError.UserNotFound id)
        |> Result.bind toUser

    let all (db: Database) =
        Database.users db
        |> Result.mapError (fun _ -> ValidationError.UsersCouldNotBeLoaded)
        |> Result.bind (Result.traverse toUser)

    let addValidated db username quota rootFolder =
        Database.addUser db (Username.value username, Quota.value quota, rootFolder)
        |> Result.mapError (fun _ -> ValidationError.EntryNotFound rootFolder)
        |> Result.bind toUser

    let add db username quota rootFolder =
        result {
            let! username, quota = User.validate username quota
            return! addValidated db username quota rootFolder
        }

    let update db user =
        Database.updateUser db (toTuple user)
        |> Result.mapError (fun _ -> ValidationError.UserNotFound user.Id)
        |> Result.bind toUser

module EntryRepository =
    let private toEntry (id, name, parent, kind, size) =
        Entry.create id name parent kind size

    let fetch db id =
        Database.entry db id
        |> Result.mapError (fun _ -> ValidationError.EntryNotFound id)
        |> Result.bind toEntry

    let all db =
        Database.entries db
        |> Result.mapError (fun _ -> ValidationError.EntriesCouldNotBeLoaded)
        |> Result.bind (Result.traverse toEntry)

    let fetchSubentries db id =
        Database.subEntries db id
        |> Result.mapError (fun _ -> ValidationError.EntryNotFound id)
        |> Result.bind (Result.traverse toEntry)

    let addRoot db =
        Database.addEntry db ("files", None, "folder", 0)
        |> Result.mapError (fun _ -> ValidationError.RootFolderInvalid)
        |> Result.bind (fun tuple ->
            let id, _, _, _, _ = tuple
            Entry.createRoot id)

    let addFolder db parentId name =
        Database.addEntry db (name, Some parentId, "folder", 0)
        |> Result.mapError (fun _ -> ValidationError.ParentNotFound parentId)
        |> Result.bind toEntry

    let addFile db parentId name size =
        Database.addEntry db (name, Some parentId, "file", size)
        |> Result.mapError (fun _ -> ValidationError.ParentNotFound parentId)
        |> Result.bind toEntry
