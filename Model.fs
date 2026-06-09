module DrizzleCarton.Model

open Giraffe
open Thoth.Json.Net
open DrizzleCarton.Domain

/// Convert to JSON at the HTTP boundary.
let json<'T> (x: 'T) : HttpHandler =
    let encoded = Encode.Auto.toString (4, x)
    setHttpHeader "Content-Type" "application/json" >=> setBodyFromString encoded

let fromJson<'T> = Decode.Auto.fromString<'T>

type UserDto =
    { Id: int
      Username: string
      Quota: int
      RootFolder: int }

type EntryDto =
    { Id: int
      Name: string
      Parent: int option
      Kind: string
      Size: int }

type EntriesResponse =
    { Entry: EntryDto
      Subentries: EntryDto list }

type EntryTreeResponse =
    { Entry: EntryDto
      Subentries: EntryTreeResponse list }

type QuotaResponse =
    { UserId: int
      Username: string
      BytesStored: int
      Quota: int }

type LargestEntryResponse =
    { Entry: EntryDto
      Path: string list }

module Dto =
    let user (user: User) =
        { Id = user.Id
          Username = Username.value user.Username
          Quota = Quota.value user.Quota
          RootFolder = user.RootFolder }

    let entry (entry: Entry) =
        { Id = entry.Id
          Name = EntryName.value entry.Name
          Parent = entry.Parent
          Kind = EntryKind.toDatabase entry.Kind
          Size = entry.Size }

module UserRepository =
    let private toUser (id, username, quota, rootFolder) =
        User.create id username quota rootFolder

    let private toTuple (user: User) =
        user.Id, Username.value user.Username, Quota.value user.Quota, user.RootFolder

    let fetch (db: Database) id =
        Database.user id db
        |> Result.mapError (fun _ -> ValidationError.EntryNotFound id)
        |> Result.bind toUser

    let all (db: Database) =
        Database.users db
        |> Result.defaultValue []
        |> List.choose (toUser >> Result.toOption)

    let add db username quota rootFolder =
        result {
            let! username = Username.create username
            let! quota = Quota.create quota
            let! user =
                Database.addUser db (Username.value username, Quota.value quota, rootFolder)
                |> Result.mapError (fun _ -> ValidationError.EntryNotFound rootFolder)

            return! toUser user
        }

    let update db user =
        Database.updateUser db (toTuple user)
        |> Result.mapError (fun _ -> ValidationError.EntryNotFound user.Id)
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
        |> Result.defaultValue []
        |> List.choose (toEntry >> Result.toOption)

    let fetchSubentries db id =
        Database.subEntries db id
        |> Result.defaultValue []
        |> List.choose (toEntry >> Result.toOption)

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

module SupportService =
    let createFolder db userId parentId name =
        result {
            let! user = UserRepository.fetch db userId
            let entries = EntryRepository.all db
            let! (folder: Entry) = Support.validateFolderCreation user entries parentId name
            return! EntryRepository.addFolder db parentId (EntryName.value folder.Name)
        }

    let bytesStored db userId =
        result {
            let! user = UserRepository.fetch db userId
            let entries = EntryRepository.all db
            return
                { UserId = user.Id
                  Username = Username.value user.Username
                  BytesStored = Support.totalBytesStored user entries
                  Quota = Quota.value user.Quota }
        }

    let largestEntry db userId =
        result {
            let! user = UserRepository.fetch db userId
            let entries = EntryRepository.all db
            let! entry = Support.largestEntry user entries
            let! path = Support.pathTo entry.Id entries
            return
                { Entry = Dto.entry entry
                  Path = path }
        }
