type db = Caqti_lwt.connection

let get = Table.User.get
let all = Table.User.all
let update = Table.User.update
let delete = Table.User.delete
let promote = Table.User.promote
