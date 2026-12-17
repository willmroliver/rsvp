open Petrol
open Petrol.Sqlite3

let version = VersionedSchema.version [ 1; 0; 3 ]
let schema = VersionedSchema.init version ~name:"rsvp"
