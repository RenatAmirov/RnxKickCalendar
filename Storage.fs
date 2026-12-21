module KickCalendar.Storage

open System
open System.Globalization
open System.IO
open System.Text.Json
open Microsoft.Data.Sqlite
open KickCalendar.Calendar

let private connect path =
    let settings = SqliteConnectionStringBuilder(DataSource = path, Pooling = false, DefaultTimeout = 3)
    let connection = new SqliteConnection(settings.ConnectionString)
    try
        connection.Open()
        connection
    with _ ->
        connection.Dispose()
        reraise ()

let private schemaVersion (command: SqliteCommand) =
    command.CommandText <- "PRAGMA user_version;"
    Convert.ToInt32(command.ExecuteScalar())

let private checkVersion version =
    if version <> 0 && version <> 1 then
        raise (InvalidDataException "Эта версия базы данных не поддерживается.")

let private query connection transaction sql read =
    use command = new SqliteCommand(sql, connection, transaction)
    use reader = command.ExecuteReader()
    let rows = ResizeArray<_>()
    while reader.Read() do rows.Add(read reader)
    List.ofSeq rows

let private readDatabase path =
    if not (File.Exists path) then None
    else
        use connection = connect path
        use transaction = connection.BeginTransaction(deferred = true)
        use command = connection.CreateCommand()
        command.Transaction <- transaction
        let version = schemaVersion command
        checkVersion version

        if version = 0 then None
        else
            let rows sql read = query connection transaction sql read
            let optionalInt (reader: SqliteDataReader) index =
                if reader.IsDBNull index then None else Some (reader.GetInt32 index)
            let optionalText (reader: SqliteDataReader) index =
                if reader.IsDBNull index then None else Some (reader.GetString index)

            let settings =
                rows "SELECT birth_year, horizon_year, keep_on_top FROM settings WHERE id = 1;"
                    (fun reader -> optionalInt reader 0, optionalInt reader 1, reader.GetBoolean 2)

            let birth, horizon, pinned =
                match settings with
                | [settings] -> settings
                | _ -> raise (InvalidDataException "В базе данных отсутствуют настройки календаря.")

            let days =
                rows "SELECT date, mark FROM days;"
                    (fun reader ->
                        DateOnly.ParseExact(reader.GetString 0, "yyyy-MM-dd", CultureInfo.InvariantCulture),
                        enum<Mark>(reader.GetInt32 1))
                |> Map.ofList
            let years = rows "SELECT year FROM years;" (fun reader -> reader.GetInt32 0) |> Set.ofList
            let notes =
                rows "SELECT year, goals, milestones FROM year_notes;"
                    (fun reader -> reader.GetInt32 0, optionalText reader 1, optionalText reader 2)
            let plans =
                notes
                |> List.choose (fun (year, goals, _) -> goals |> Option.map (fun text -> year, text))
                |> Map.ofList
            let facts =
                notes
                |> List.choose (fun (year, _, milestones) -> milestones |> Option.map (fun text -> year, text))
                |> Map.ofList

            Some
                { BirthYear = birth
                  HorizonYear = horizon
                  KeepOnTop = pinned
                  Days = days
                  Years = years
                  Goals = plans
                  Milestones = facts }

let load path = readDatabase path |> Option.defaultValue empty

let save path journal =
    use connection = connect path
    use transaction = connection.BeginTransaction()
    use command = connection.CreateCommand()
    command.Transaction <- transaction
    checkVersion (schemaVersion command)
    command.CommandText <- """
        CREATE TABLE IF NOT EXISTS settings (
            id INTEGER PRIMARY KEY CHECK (id = 1),
            birth_year INTEGER,
            horizon_year INTEGER,
            keep_on_top INTEGER NOT NULL CHECK (keep_on_top IN (0, 1))
        );
        CREATE TABLE IF NOT EXISTS days (
            date TEXT PRIMARY KEY NOT NULL,
            mark INTEGER NOT NULL CHECK (mark BETWEEN 0 AND 2)
        );
        CREATE TABLE IF NOT EXISTS years (
            year INTEGER PRIMARY KEY CHECK (year BETWEEN 1 AND 9999)
        );
        CREATE TABLE IF NOT EXISTS year_notes (
            year INTEGER PRIMARY KEY CHECK (year BETWEEN 1 AND 9999),
            goals TEXT,
            milestones TEXT
        );
        DELETE FROM settings;
        DELETE FROM days;
        DELETE FROM years;
        DELETE FROM year_notes;
        """
    command.ExecuteNonQuery() |> ignore

    command.CommandText <- "INSERT INTO settings (id, birth_year, horizon_year, keep_on_top) VALUES (1, $birth, $horizon, $pinned);"
    command.Parameters.AddWithValue("$birth", journal.BirthYear |> Option.map box |> Option.defaultValue (box DBNull.Value)) |> ignore
    command.Parameters.AddWithValue("$horizon", journal.HorizonYear |> Option.map box |> Option.defaultValue (box DBNull.Value)) |> ignore
    command.Parameters.AddWithValue("$pinned", journal.KeepOnTop) |> ignore
    command.ExecuteNonQuery() |> ignore

    command.Parameters.Clear()
    command.CommandText <- "INSERT INTO days (date, mark) VALUES ($date, $mark);"
    let dateParameter = command.Parameters.Add("$date", SqliteType.Text)
    let markParameter = command.Parameters.Add("$mark", SqliteType.Integer)
    for KeyValue(date, mark) in journal.Days do
        dateParameter.Value <- date.ToString("yyyy-MM-dd", CultureInfo.InvariantCulture)
        markParameter.Value <- int mark
        command.ExecuteNonQuery() |> ignore

    command.Parameters.Clear()
    command.CommandText <- "INSERT INTO years (year) VALUES ($year);"
    let yearParameter = command.Parameters.Add("$year", SqliteType.Integer)
    for year in journal.Years do
        yearParameter.Value <- year
        command.ExecuteNonQuery() |> ignore

    command.Parameters.Clear()
    command.CommandText <- "INSERT INTO year_notes (year, goals, milestones) VALUES ($year, $goals, $milestones);"
    let noteYear = command.Parameters.Add("$year", SqliteType.Integer)
    let plan = command.Parameters.Add("$goals", SqliteType.Text)
    let fact = command.Parameters.Add("$milestones", SqliteType.Text)
    let noteYears = Set.union (Map.keys journal.Goals |> Set.ofSeq) (Map.keys journal.Milestones |> Set.ofSeq)
    for year in noteYears do
        noteYear.Value <- year
        plan.Value <- Map.tryFind year journal.Goals |> Option.map box |> Option.defaultValue (box DBNull.Value)
        fact.Value <- Map.tryFind year journal.Milestones |> Option.map box |> Option.defaultValue (box DBNull.Value)
        command.ExecuteNonQuery() |> ignore

    command.Parameters.Clear()
    command.CommandText <- "PRAGMA user_version = 1;"
    command.ExecuteNonQuery() |> ignore
    transaction.Commit()

let private readLegacy path =
    if not (File.Exists path) then empty
    else
        let journal = JsonSerializer.Deserialize<Journal>(File.ReadAllText path)
        let invalidYear year = year < 1 || year > 9999
        if isNull (box journal) || isNull (box journal.Days) || isNull (box journal.Years)
           || isNull (box journal.Goals) || Option.exists invalidYear journal.BirthYear
           || Option.exists invalidYear journal.HorizonYear then
            raise (InvalidDataException "Не удалось прочитать прежний формат календаря.")

        if isNull (box journal.Milestones) then { journal with Milestones = Map.empty }
        else journal

let loadOrMigrate path legacyPath =
    match readDatabase path with
    | Some journal -> journal
    | None ->
        let journal = readLegacy legacyPath
        save path journal
        let restored = load path
        if restored <> journal then
            raise (InvalidDataException "Не удалось проверить перенос прежних записей в SQLite.")
        File.Delete legacyPath
        restored
