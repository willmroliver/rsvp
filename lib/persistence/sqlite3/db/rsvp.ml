type db = Caqti_lwt.connection

let household = Household.Repo.get
let events = Event.Repo.all
let forms = Form.Repo.of_household
let responses ~db questions h = Response.Repo.of_household ~db questions h
let submit = Response.Repo.submit
