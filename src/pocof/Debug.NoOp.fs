namespace Pocof

open System.Diagnostics
open System.Runtime.InteropServices

[<AutoOpen>]
module internal Debug =
    [<AbstractClass; Sealed>]
    type Logger =
        [<Conditional("DEBUG")>]
        static member LogFile
            (
                _res: string list,
                [<Optional; DefaultParameterValue("")>] _caller: string,
                [<Optional; DefaultParameterValue("")>] _path: string,
                [<Optional; DefaultParameterValue(0)>] _line: int
            ) =
            ()
