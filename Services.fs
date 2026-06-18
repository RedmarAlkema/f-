module DrizzleCarton.Services

open DrizzleCarton.Domain
open DrizzleCarton.Model
open DrizzleCarton.Repositories

module UserService =
    let createUser db username quota =
        result {
            let! username, quota = User.validate username quota
            let! root = EntryRepository.addRoot db
            return! UserRepository.addValidated db username quota root.Id
        }

module EntryService =
    let createFile db userId parentId name size =
        result {
            let! user = UserRepository.fetch db userId
            let! entries = EntryRepository.all db
            let! file = Support.validateFileCreation user entries parentId name size
            return! EntryRepository.addFile db parentId (EntryName.value file.Name) file.Size
        }

module SupportService =
    let createFolder db userId parentId name =
        result {
            let! user = UserRepository.fetch db userId
            let! entries = EntryRepository.all db
            let! folder = Support.validateFolderCreation user entries parentId name
            return! EntryRepository.addFolder db parentId (EntryName.value folder.Name)
        }

    let bytesStored db userId =
        result {
            let! user = UserRepository.fetch db userId
            let! entries = EntryRepository.all db
            return
                { UserId = user.Id
                  Username = Username.value user.Username
                  BytesStored = Support.totalBytesStored user entries
                  Quota = Quota.value user.Quota }
        }

    let largestEntry db userId =
        result {
            let! user = UserRepository.fetch db userId
            let! entries = EntryRepository.all db
            let! entry = Support.largestEntry user entries
            let! path = Support.pathTo entry.Id entries
            return
                { Entry = Dto.entry entry
                  Path = path }
        }
