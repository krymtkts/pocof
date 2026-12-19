namespace Pocof

open System
open System.Collections
open System.Diagnostics
open System.Management.Automation
open System.Reflection
open System.Threading
open System.Threading.Tasks

open Data
open Handle
open Keys

[<RequireQualifiedAccess>]
module Pocof =
    type Entry = Data.Entry
    type KeyPattern = Data.KeyPattern
    type Action = Data.Action
    type Matcher = Data.Matcher
    type Operator = Data.Operator
    type Layout = Data.Layout
    type InternalConfig = Data.InternalConfig

    type Buff = Screen.Buff
    type IConsoleInterface = Screen.IConsoleInterface

    let convertKeymaps = Keys.convertKeymaps
    let initConfig = Data.initConfig

    [<Literal>]
    let defaultWordDelimiters = Handle.wordDelimiters

    let initRawUI psRawUI console : unit -> Screen.IRawUI =
        fun () -> new Screen.RawUI(psRawUI, console)

    let initConsoleInterface () : Screen.IConsoleInterface = new Screen.ConsoleInterface()

    [<RequireQualifiedAccess>]
    [<NoComparison>]
    [<NoEquality>]
    [<Struct>]
    type RenderEvent =
        | Render of (InternalState * Entry pseq Lazy * Result<string seq, string> Lazy)
        | Quit

    [<NoComparison>]
    [<NoEquality>]
    type LoopFixedArguments =
        {
            Keymaps: Map<KeyPattern, Action>
            Input: Entry pseq
            PublishEvent: RenderEvent -> unit
            GetKey: unit -> KeyBatch
            GetConsoleWidth: unit -> int
            GetLengthInBufferCells: string -> int
            WordDelimiters: string
            PromptLength: int
            Properties: Generic.IReadOnlyCollection<string>
            PropertiesMap: Generic.IReadOnlyDictionary<string, string>
        }

    let calculateWindowBeginningCursor (getLengthInBufferCells: string -> int) (state: QueryState) =
        Logger.LogFile
            [
                $"Cursor '{state.Cursor}' WindowBeginningCursor '{state.WindowBeginningCursor}' WindowWidth '{state.WindowWidth}'"
            ]

        match state.WindowBeginningCursor > state.Cursor with
        | true -> state.Cursor
        | _ ->
            let cursor = state.Cursor
            let windowWidth = state.WindowWidth
            let initialBegin = state.WindowBeginningCursor

            let getLengthFrom beginIndex =
                getLengthInBufferCells <| state.Query.Substring(beginIndex, cursor - beginIndex)

            let wx =
                if getLengthFrom initialBegin <= windowWidth then
                    initialBegin
                else
                    // Find minimal beginIndex in [initialBegin..cursor] such that the substring fits.
                    // This replaces the linear search (O(n)) with binary search (O(log n)).
                    let mutable low = initialBegin
                    let mutable high = cursor
                    let mutable best = cursor

                    while low <= high do
                        let mid = low + (high - low) / 2

                        if getLengthFrom mid <= windowWidth then
                            best <- mid
                            high <- mid - 1
                        else
                            low <- mid + 1

                    best

            Logger.LogFile
                [
                    $"WindowBeginningCursor '{wx}' Cursor '{state.Cursor}' WindowBeginningCursor '{state.WindowBeginningCursor}' WindowWidth '{state.WindowWidth}'"
                ]

            wx

    let private adjustQueryWindow (getLengthInBufferCells: string -> int) (state: InternalState) =
        { state with
            InternalState.QueryState.WindowBeginningCursor =
                calculateWindowBeginningCursor getLengthInBufferCells state.QueryState
        }

    let query (args: LoopFixedArguments) (results: Entry pseq Lazy) (state: InternalState) (context: QueryContext) =
        match state.Refresh with
        | Refresh.NotRequired -> results, state
        | _ ->
            let results = lazy (args.Input |> Query.run context args.PropertiesMap)
            let state = state |> adjustQueryWindow args.GetLengthInBufferCells
            let props = lazy Query.props args.Properties state
            RenderEvent.Render(state, results, props) |> args.PublishEvent
            results, state

    [<TailCall>]
    let rec private loop
        (args: LoopFixedArguments)
        (results: Entry pseq Lazy)
        (state: InternalState)
        (context: QueryContext)
        =

        let results, state = query args results state context

        args.GetKey()
        |> Keys.get args.Keymaps
        |> function
            | Action.Cancel ->
                args.PublishEvent RenderEvent.Quit
                seq []
            | Action.Finish ->
                args.PublishEvent RenderEvent.Quit
                unwrap results.Value
            | action ->
                // NOTE: update the console width before invokeAction because users can modify the console width during blocking by args.GetKey.
                let struct (state, context) =
                    action
                    |> invokeAction
                        args.WordDelimiters
                        args.Properties
                        (state
                         |> InternalState.updateConsoleWidth args.PromptLength (args.GetConsoleWidth()))
                        context

                loop args results state context

    let interact
        (conf: InternalConfig)
        (state: InternalState)
        (buff: Screen.Buff)
        (publish: RenderEvent -> unit)
        (input: Entry seq)
        =

        let struct (state, context) = Query.prepare state
        let input = input |> PSeq.ofSeq

        let args =
            {
                Keymaps = conf.Keymaps
                Input = input
                PublishEvent = publish
                GetKey = buff.GetKey
                GetConsoleWidth = buff.GetConsoleWidth
                GetLengthInBufferCells = buff.GetLengthInBufferCells
                WordDelimiters = conf.WordDelimiters
                PromptLength = conf.PromptLength
                Properties = conf.Properties
                PropertiesMap = conf.PropertiesMap
            }

        loop args (lazy input) state context

    let interactOnce (conf: InternalConfig) (state: InternalState) (input: Entry seq) =
        let context = Query.prepare state |> snd'
        input |> PSeq.ofSeq |> Query.run context conf.PropertiesMap |> unwrap

    [<RequireQualifiedAccess>]
    [<NoComparison>]
    [<NoEquality>]
    [<Struct>]
    type RenderMessage =
        | None
        | Received of RenderEvent

    [<Sealed>]
    type RenderHandler() =
        let renderStack: RenderEvent Concurrent.ConcurrentStack =
            Concurrent.ConcurrentStack()

        let event = new AutoResetEvent(false)

        // NOTE: be careful it does not cover the case of 0 length.
        let getLatestEvent (events: RenderEvent array) =
            if Array.exists (fun (e: RenderEvent) -> e.IsQuit) events then
                RenderEvent.Quit
            else
                events[0]
            |> RenderMessage.Received

        member __.Publish e =
            renderStack.Push e
            event.Set() |> ignore

        member __.Receive(block: bool) =
            if block then
                event.WaitOne() |> ignore

            match renderStack.Count with
            // NOTE: case of 0 is required for .NET Framework forward compatibility.
            // NOTE: .NET does not raise an error, but it does not match the documentation.
            | 0 -> RenderMessage.None
            | c ->
                Logger.LogFile [ $"received {c} items." ]
                let items = Array.zeroCreate<RenderEvent> c
                renderStack.TryPopRange items |> ignore
                getLatestEvent items

        interface IDisposable with
            member __.Dispose() = event.Dispose()

    let internal processRenderMessage (buff: Screen.Buff) message =
        match message with
        | RenderMessage.None ->
            Logger.LogFile [ "render received RenderMessage.None." ]
            // NOTE: for backward compatibility. fallback to continue rendering loop.
            true
        | RenderMessage.Received RenderEvent.Quit -> false
        | RenderMessage.Received(RenderEvent.Render(state, entries, props)) ->
            entries.Value |> buff.WriteScreen state props.Value
            true

    [<TailCall>]
    let rec render (buff: Screen.Buff) (handler: RenderHandler) =
        if handler.Receive(block = true) |> processRenderMessage buff then
            render buff handler

    let stopUpstreamCommandsException (exp: Type) (cmdlet: Cmdlet) : Exception | null =
        let stopUpstreamCommandsException: obj | null =
            Activator.CreateInstance(
                exp,
                BindingFlags.Default
                ||| BindingFlags.CreateInstance
                ||| BindingFlags.Instance
                ||| BindingFlags.Public,
                null,
                [| cmdlet :> obj |],
                null
            )

        match stopUpstreamCommandsException with
        | :? Exception as exp -> exp
        | _ -> null

    [<RequireQualifiedAccess>]
    [<NoComparison>]
    [<NoEquality>]
    [<Struct>]
    type RenderProcess =
        | Noop
        | Rendered of (InternalState * Entry pseq Lazy * Result<string seq, string> Lazy)
        | StopUpstreamCommands

    let renderOnce (buff: Screen.Buff) (handler: RenderHandler) =
        match handler.Receive(block = false) with
        | RenderMessage.None -> RenderProcess.Noop
        | RenderMessage.Received RenderEvent.Quit -> RenderProcess.StopUpstreamCommands
        | RenderMessage.Received(RenderEvent.Render(state, entries, props)) ->
            entries.Value |> buff.WriteScreen state props.Value
            RenderProcess.Rendered(state, entries, props)

    [<Sealed>]
    type Periodic(handler: RenderHandler, buff: Screen.Buff, cancelAction: unit -> unit, promptLength: int) =
        let stopwatch = Stopwatch()
        let idlingStopwatch = Stopwatch()

        let mutable latest: (InternalState * Entry pseq Lazy * Result<string seq, string> Lazy) voption =
            ValueNone

        let renderAgain (state: InternalState, result: Entry pseq Lazy, props: Result<string seq, string> Lazy) =
            let state =
                state
                // NOTE: adjust the console width before writing the screen.
                |> InternalState.updateConsoleWidth promptLength (buff.GetConsoleWidth())
                |> adjustQueryWindow buff.GetLengthInBufferCells

            result.Value |> buff.WriteScreen state props.Value

        [<return: Struct>]
        let (|Cancelled|_|) =
            function
            | RenderProcess.Noop ->
                if idlingStopwatch.ElapsedMilliseconds >= 1000 then
                    idlingStopwatch.Reset()
                    latest |> ValueOption.iter renderAgain
                    idlingStopwatch.Start()
                    ValueNone
                else
                    ValueNone
            | RenderProcess.Rendered e ->
                latest <- ValueSome e
                stopwatch.Restart()
                idlingStopwatch.Restart()
                ValueNone
            | RenderProcess.StopUpstreamCommands ->
                stopwatch.Stop()
                idlingStopwatch.Stop()
                ValueSome()

        do
            stopwatch.Start()
            idlingStopwatch.Start()

        member __.Stop() =
            stopwatch.Stop()
            idlingStopwatch.Stop()
            latest |> ValueOption.iter renderAgain

        member __.Render() =
            if stopwatch.ElapsedMilliseconds >= 10 then
                renderOnce buff handler
                |> function
                    | Cancelled _ -> cancelAction ()
                    | _ -> ()

    [<Interface>]
    type IInputStore =
        abstract member Add: PSObject -> unit
        abstract member GetEntries: unit -> Entry seq
        abstract member Count: unit -> int

    [<AbstractClass>]
    type AbstractInputStore() =
        member val Store: Entry SpscAppendOnlyBuffer = SpscAppendOnlyBuffer()

        abstract member AddEntry: Entry -> unit

        interface IInputStore with
            member __.Add input =
                match input.BaseObject with
                | :? IDictionary as dct ->
                    for d in Seq.cast<DictionaryEntry> dct do
                        d |> Entry.Dict |> __.AddEntry
                | _ -> input |> Entry.Obj |> __.AddEntry

            member __.GetEntries() = __.Store
            member __.Count() = __.Store.Count

    [<Sealed>]
    type NormalInputStore() =
        inherit AbstractInputStore()

        override __.AddEntry entry = entry |> base.Store.Add

    [<Sealed>]
    type UniqueInputStore() =
        inherit AbstractInputStore()

        let keys: Concurrent.ConcurrentDictionary<Entry, unit> =
            Concurrent.ConcurrentDictionary()

        override __.AddEntry entry =
            if keys.TryAdd(entry, ()) then
                entry |> __.Store.Add

    let getInputStore (unique: bool) =
        match unique with
        | true -> UniqueInputStore() :> IInputStore
        | _ -> NormalInputStore() :> IInputStore

    let buildProperties (exists: string -> bool) (add: string * string seq -> Unit) (input: PSObject) =
        let typeName: string | null = input.BaseObject.GetType().FullName

        match typeName with
        | null -> ()
        | typeName when typeName |> exists |> not ->
            let props =
                match input.BaseObject with
                | :? IDictionary as dct ->
                    match dct |> Seq.cast<DictionaryEntry> |> Seq.tryHead with
                    | None -> Seq.empty
                    | Some s -> s |> _.GetType().GetProperties() |> Seq.map _.Name
                | _ -> input.Properties |> Seq.map _.Name

            add (typeName, props)
        | _ -> ()

    [<Sealed>]
    type PropertyStore() =
        let typeNameDictionary: Concurrent.ConcurrentDictionary<string, unit> =
            Concurrent.ConcurrentDictionary()

        let properties: string SpscAppendOnlyBuffer = SpscAppendOnlyBuffer()

        let propertiesMap: Concurrent.ConcurrentDictionary<string, string> =
            Concurrent.ConcurrentDictionary StringComparer.OrdinalIgnoreCase

        member __.ContainsKey = typeNameDictionary.ContainsKey

        member __.Add(name, props) =
            if typeNameDictionary.TryAdd(name, ()) then
                for prop in props do
                    if propertiesMap.TryAdd(prop, prop) then
                        prop |> properties.Add

        member __.GetProperties() = properties
        member __.GetPropertyMap() = propertiesMap

    [<RequireQualifiedAccess>]
    [<NoComparison>]
    [<NoEquality>]
    [<Struct>]
    type Termination =
        | Normal
        | Force

    let init
        (psRawUI: Host.PSHostRawUserInterface)
        (console: Screen.IConsoleInterface)
        invoke
        cancelAction
        (entries: unit -> Entry seq)
        (p: IncomingParameters)
        =
        let conf, state = initConfig p

        match conf.NotInteractive with
        | true ->
            let render () = ()
            let waitResult _ = interactOnce conf state (entries ())
            render, waitResult
        | _ ->
            let buff = Screen.init (initRawUI psRawUI console) invoke conf.Layout conf.Prompt
            let handler = new RenderHandler()

            let mainTask =
                Task.Run(fun () -> interact conf state buff handler.Publish <| entries ())

            let periodic = Periodic(handler, buff, cancelAction, conf.PromptLength)
            let renderPeriodic () = periodic.Render()

            let waitResult (term: Termination) =
                try
                    periodic.Stop()

                    match term with
                    | Termination.Force -> ()
                    | _ -> render buff handler

                    mainTask.Result
                finally
                    handler :> IDisposable |> _.Dispose()
                    buff :> IDisposable |> _.Dispose()

            renderPeriodic, waitResult
