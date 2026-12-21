module KickCalendar.Tests

open System
open System.IO
open System.Reflection
open System.Windows
open System.Windows.Controls
open System.Windows.Input
open System.Windows.Markup
open KickCalendar.Calendar
open KickCalendar.Storage

// Keep keyboard input deterministic while exercising WPF mouse and click handlers.
type TestKeyboard(manager) =
    inherit KeyboardDevice(manager)
    member val ShiftDown = false with get, set
    override this.GetKeyStatesFromSystem(key) =
        if this.ShiftDown && (key = Key.LeftShift || key = Key.RightShift) then KeyStates.Down
        else KeyStates.None

let private require condition message =
    if not condition then failwith message

let private control<'T> (window: Window) name = window.FindName name :?> 'T
let private click (button: Button) = button.RaiseEvent(RoutedEventArgs(Button.ClickEvent))

let private dayCell window (date: DateOnly) =
    require ((control<TextBlock> window "YearHeading").Text = string date.Year) "Wrong calendar year."
    (control<Grid> window "DaysGrid").Children
    |> Seq.cast<UIElement>
    |> Seq.find (fun child -> Grid.GetRow(child) = date.Month && Grid.GetColumn(child) = date.Day)
    :?> Button

let private mouseClick (keyboard: TestKeyboard) shift releaseShiftEarly (button: Button) =
    keyboard.ShiftDown <- shift
    let down = MouseButtonEventArgs(Mouse.PrimaryDevice, Environment.TickCount, MouseButton.Left)
    down.RoutedEvent <- UIElement.PreviewMouseLeftButtonDownEvent
    button.RaiseEvent down

    if releaseShiftEarly then keyboard.ShiftDown <- false

    // WPF suppresses Button.Click when the preview mouse event has been handled.
    if not down.Handled then click button
    keyboard.ShiftDown <- false

let private expectRange (first: DateOnly) (last: DateOnly) journal =
    for day in first.DayNumber .. last.DayNumber do
        let date = DateOnly.FromDayNumber day
        require (mark date journal = Mark.Complete) $"Missing mark on {date}."

[<STAThread; EntryPoint>]
let main _ =
    let today = DateOnly.FromDateTime DateTime.Today
    let year = today.Year - 1
    let assembly = typeof<Journal>.Assembly
    let bind =
        assembly.GetType("KickCalendar.Program").GetMethod(
            "bindWindow", BindingFlags.Static ||| BindingFlags.NonPublic)

    let manager = InputManager.Current
    let keyboardField =
        typeof<InputManager>.GetField("_primaryKeyboardDevice", BindingFlags.Instance ||| BindingFlags.NonPublic)
    let originalKeyboard = keyboardField.GetValue manager
    let keyboard = TestKeyboard(manager)
    keyboardField.SetValue(manager, keyboard)

    let withCalendar scenario =
        let path = Path.Combine(Path.GetTempPath(), $"KickCalendar-test-{Guid.NewGuid()}.dbase")
        use markup = assembly.GetManifestResourceStream "Window.xaml"
        let window = XamlReader.Load markup :?> Window
        let journal = { empty with BirthYear = Some (year - 1) }
        try
            save path journal
            bind.Invoke(null, [| box window; box path; box journal |]) |> ignore
            click (control<Button> window "PrevYear")
            scenario window (fun () -> load path)
        finally
            keyboard.ShiftDown <- false
            window.Close()
            File.Delete path
            File.Delete (path + ".tmp")

    let tests =
        [ "Shift released before mouse-up", fun () ->
              withCalendar (fun window read ->
                  let first = DateOnly(year, 1, 2)
                  let last = DateOnly(year, 1, 6)
                  dayCell window first |> mouseClick keyboard false false
                  dayCell window last |> mouseClick keyboard true true
                  expectRange first last (read ()))

          "Shift held through mouse-up and repeated range", fun () ->
              withCalendar (fun window read ->
                  let first = DateOnly(year, 1, 30)
                  let last = DateOnly(year, 2, 2)
                  dayCell window first |> mouseClick keyboard false false
                  dayCell window last |> mouseClick keyboard true false
                  let journal = read ()
                  expectRange first last journal
                  require (journal.Days.Count = 4) "Range changed unrelated days."
                  dayCell window last |> mouseClick keyboard true false
                  require (read () = journal) "Repeated range toggled existing marks.")

          "Reverse range across months", fun () ->
              withCalendar (fun window read ->
                  let first = DateOnly(year, 2, 27)
                  let last = DateOnly(year, 3, 2)
                  dayCell window last |> mouseClick keyboard false false
                  dayCell window first |> mouseClick keyboard true true
                  expectRange first last (read ()))

          "Range anchor survives year navigation", fun () ->
              withCalendar (fun window read ->
                  let first = DateOnly(year, 12, 30)
                  let last = DateOnly(today.Year, 1, 1)
                  dayCell window first |> mouseClick keyboard false false
                  click (control<Button> window "NextYear")
                  dayCell window last |> mouseClick keyboard true false
                  expectRange first last (read ()))

          "Ordinary clicks and keyboard activation", fun () ->
              withCalendar (fun window read ->
                  let date = DateOnly(year, 1, 2)
                  dayCell window date |> mouseClick keyboard false false
                  require (mark date (read ()) = Mark.Complete) "Single click did not mark the day."
                  dayCell window date |> mouseClick keyboard false false
                  require (mark date (read ()) = Mark.Complete) "Repeated mouse click cleared the day."
                  click (dayCell window date)
                  keyboard.ShiftDown <- true
                  click (dayCell window (date.AddDays 2))
                  keyboard.ShiftDown <- false
                  expectRange date (date.AddDays 2) (read ())
                  click (control<Button> window "ThisYear")
                  dayCell window today |> mouseClick keyboard false false
                  require (mark today (read ()) = Mark.Morning) "Today's first click did not mark morning."
                  click (control<Button> window "MarkToday")
                  require (mark today (read ()) = Mark.Complete) "Evening action did not complete today."
                  dayCell window today |> mouseClick keyboard false false
                  require (mark today (read ()) = Mark.Complete) "Repeated click cleared today's cross.")

          "Past year clicks select its calendar and preserve the strike-through", fun () ->
              withCalendar (fun window read ->
                  let plans = control<TextBox> window "Goals"
                  let facts = control<TextBox> window "Milestones"
                  plans.Text <- "План выбранного года"
                  facts.Text <- "Факты выбранного года"
                  let years = control<WrapPanel> window "PastYears"
                  let previousYear = years.Children[years.Children.Count - 1] :?> Button
                  let olderYear = years.Children[0] :?> Button
                  click previousYear
                  require (Set.contains year (read ()).Years) "First year click did not mark it as lived."
                  click olderYear
                  require ((control<TextBlock> window "YearHeading").Text = string (year - 1)) "Year click did not select its calendar."
                  require (plans.Text = "" && facts.Text = "") "Year click did not switch its notes."
                  click previousYear
                  require ((control<TextBlock> window "YearHeading").Text = string year) "Previously marked year was not selected."
                  require (plans.Text = "План выбранного года" && facts.Text = "Факты выбранного года") "Selecting a year lost its plan and facts."
                  let saved = read ()
                  click previousYear
                  require (read () = saved) "Repeated year click changed saved marks."
                  require ((previousYear.Content :?> TextBlock).TextDecorations.Count > 0) "Selected year lost its strike-through.")

          "Right click preserves the day mark and clears the range anchor", fun () ->
              withCalendar (fun window read ->
                  let first = DateOnly(year, 1, 2)
                  let last = DateOnly(year, 1, 6)
                  dayCell window first |> mouseClick keyboard false false
                  let saved = read ()
                  let right = MouseButtonEventArgs(Mouse.PrimaryDevice, Environment.TickCount, MouseButton.Right)
                  right.RoutedEvent <- UIElement.MouseRightButtonUpEvent
                  (dayCell window first).RaiseEvent right
                  require (read () = saved) "Right click changed saved marks."
                  dayCell window last |> mouseClick keyboard true true
                  require (mark first (read ()) = Mark.Complete) "Right click removed the day's cross."
                  require ((read ()).Days.Count = 2) "Right click did not clear the range anchor.")

          "Year plans, milestones and hover tooltips stay in sync", fun () ->
              withCalendar (fun window read ->
                  let plans = control<TextBox> window "Goals"
                  let facts = control<TextBox> window "Milestones"
                  plans.Text <- "Закончить проект"
                  facts.Text <- "Проект выпущен"
                  require ((control<TextBlock> window "MilestonesPlaceholder").Visibility = Visibility.Collapsed) "Milestone placeholder covers entered text."
                  let years = control<WrapPanel> window "PastYears"
                  let pastYear = years.Children[years.Children.Count - 1] :?> Button
                  let enter = MouseEventArgs(Mouse.PrimaryDevice, Environment.TickCount)
                  enter.RoutedEvent <- Mouse.MouseEnterEvent
                  pastYear.RaiseEvent enter
                  let tooltip = pastYear.ToolTip :?> TextBlock
                  require (tooltip.Text = "План: Закончить проект, Факт: Проект выпущен") "Tooltip did not use this year's current plan and facts."
                  click (control<Button> window "NextYear")
                  require (plans.Text = "" && facts.Text = "") "Year notes were copied to another year."
                  plans.Text <- "План текущего года"
                  facts.Text <- "События текущего года"
                  click (control<Button> window "PrevYear")
                  require (plans.Text = "Закончить проект" && facts.Text = "Проект выпущен") "Switching years lost unsaved notes."
                  click (control<Button> window "Pin")
                  let saved = read ()
                  require (goals year saved = "Закончить проект") "Plan did not reach SQLite."
                  require (milestones year saved = "Проект выпущен") "Milestones did not reach SQLite."
                  require (milestones today.Year saved = "События текущего года") "Other year's milestones were lost."
                  facts.Text <- ""
                  pastYear.RaiseEvent(MouseEventArgs(Mouse.PrimaryDevice, Environment.TickCount, RoutedEvent = Mouse.MouseEnterEvent))
                  require ((pastYear.ToolTip :?> TextBlock).Text = "План: Закончить проект, Факт: ") "Clearing facts left a stale tooltip.") ]
        @ StorageTests.cases

    let mutable failures = 0
    try
        for name, run in tests do
            try
                run ()
                printfn "PASS %s" name
            with error ->
                failures <- failures + 1
                printfn "FAIL %s. %s" name error.Message
    finally
        keyboardField.SetValue(manager, originalKeyboard)

    if failures = 0 then 0 else 1
