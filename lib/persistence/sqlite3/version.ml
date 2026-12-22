open Petrol
open Petrol.Sqlite3

let version = VersionedSchema.version [ 1; 0; 12 ]
let schema = VersionedSchema.init version ~name:"rsvp"
