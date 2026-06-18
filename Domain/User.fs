namespace DrizzleCarton.Domain

type User =
    { Id: int
      Username: Username
      Quota: Quota
      RootFolder: int }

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
