module KickCalendar.StorageTests

open System
open System.IO
open System.Text
open System.Text.Json
open Microsoft.Data.Sqlite
open KickCalendar.Calendar
open KickCalendar.Storage

let private require condition message =
    if not condition then failwith message

let private withDatabase run =
    let directory = Path.Combine(Path.GetTempPath(), $"KickCalendar-storage-{Guid.NewGuid()}")
    Directory.CreateDirectory directory |> ignore
    try
        run directory (Path.Combine(directory, "calendar.dbase")) (Path.Combine(directory, "calendar.json"))
    finally
        Directory.GetFiles directory |> Array.iter File.Delete
        Directory.Delete directory

let private sample =
    { empty with
        BirthYear = Some 1990
        HorizonYear = Some 2080
        KeepOnTop = true
        Days = Map.ofList [DateOnly(2024, 2, 29), Mark.Complete; DateOnly(2026, 12, 21), Mark.Morning]
        Years = Set.ofList [1990; 2024]
        Goals = Map.ofList [2024, "Закончить проект «Календарик»\nСъездить в Казань"; 2026, "Новый план"]
        Milestones = Map.ofList [2024, "Проект выпущен. Учусь F#."; 2025, "Важная встреча"] }

let private legacyJson journal =
    let node = JsonSerializer.SerializeToNode(journal).AsObject()
    node.Remove "Milestones" |> ignore
    node.ToJsonString()

let cases =
    [ "SQLite stores all fields in one database file", fun () ->
          withDatabase (fun directory database _ ->
              save database sample
              require (load database = sample) "SQLite roundtrip changed data."
              let signature = File.ReadAllBytes database |> Array.take 16 |> Encoding.ASCII.GetString
              require (signature = "SQLite format 3\u0000") "File is not a SQLite database."
              require (Directory.GetFiles(directory).Length = 1) "Saving left extra data files.")

      "SQLite removes cleared records on replacement", fun () ->
          withDatabase (fun _ database _ ->
              save database sample
              let changed =
                  { sample with
                      BirthYear = None
                      HorizonYear = None
                      KeepOnTop = false
                      Days = Map.empty
                      Years = Set.empty
                      Goals = Map.empty
                      Milestones = Map.ofList [2025, "Одна запись"] }
              save database changed
              require (load database = changed) "Old rows survived a replacement.")

      "SQLite rolls back an interrupted save", fun () ->
          withDatabase (fun _ database _ ->
              save database sample
              let invalid =
                  { empty with Days = Map.ofList [DateOnly(2026, 1, 1), enum<Mark> 42] }
              let mutable rejected = false
              try save database invalid
              with :? SqliteException -> rejected <- true
              require rejected "An invalid save was accepted."
              require (load database = sample) "A failed save damaged the previous snapshot.")

      "Legacy JSON migration preserves all previous fields", fun () ->
          withDatabase (fun _ database legacy ->
              File.WriteAllText(legacy, legacyJson sample)
              let expected = { sample with Milestones = Map.empty }
              require (loadOrMigrate database legacy = expected) "Legacy migration changed data."
              require (load database = expected) "Migration was not persisted."
              require (not (File.Exists legacy)) "Verified legacy file was not retired."
              save database sample
              require (loadOrMigrate database legacy = sample) "Reopening overwrote the database.")

      "Migration recovers after an unfinished database creation", fun () ->
          withDatabase (fun _ database legacy ->
              File.WriteAllBytes(database, Array.empty<byte>)
              File.WriteAllText(legacy, legacyJson sample)
              require ((loadOrMigrate database legacy).Goals = sample.Goals) "Migration did not recover.")

      "Invalid legacy data remains available after migration failure", fun () ->
          withDatabase (fun _ database legacy ->
              File.WriteAllText(legacy, "invalid JSON")
              let mutable rejected = false
              try loadOrMigrate database legacy |> ignore
              with :? JsonException -> rejected <- true
              require rejected "Invalid JSON was accepted."
              require (File.ReadAllText legacy = "invalid JSON") "Failed migration changed the legacy file.")

      "Newer database formats are preserved", fun () ->
          withDatabase (fun _ database _ ->
              save database sample
              do
                  use connection = new SqliteConnection(SqliteConnectionStringBuilder(DataSource = database, Pooling = false).ConnectionString)
                  connection.Open()
                  use command = connection.CreateCommand()
                  command.CommandText <- "PRAGMA user_version = 2;"
                  command.ExecuteNonQuery() |> ignore
              let mutable rejected = false
              try save database empty
              with :? InvalidDataException -> rejected <- true
              require rejected "A newer schema was overwritten.") ]
