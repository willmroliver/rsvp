open Domain.Guest
open Common

module Repo = Crud (struct
  type key = id
  type 'k t = 'k guest

  let table = Household.guests
  let id = Household.guest_id
  let columns = Household.guest_columns
  let reader = Reader (Household.select_guests, Household.guest)
  let encode = Wire.Guest.encode
  let key i = Id i
  let key_to_int = id_to_int
  let key_of r = r.id
end)
