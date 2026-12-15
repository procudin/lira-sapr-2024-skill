namespace Lira.IO

open System
open System.Buffers.Binary
open System.IO
open System.Text
open System.Text.RegularExpressions
open Lira
open Lira.IO.Files

/// Выбор сортамента служит одновременно белым списком допустимых имён файлов.
module Profiles =
    let private familyInfo =
        function
        | "square" -> 1018, "Tubing", "gnkv_2012.profiles.srt"
        | "rectangular" -> 1018, "Tubing", "gnpr_2012.profiles.srt"
        | "pipe" -> 1014, "Pipe", "truba2.profiles.srt"
        | _ -> reject "Выберите семейство square, rectangular или pipe."

    let catalog () =
        match Environment.GetEnvironmentVariable "LIRA24_CATALOG" with
        | null
        | "" ->
            Environment.GetFolderPath(Environment.SpecialFolder.CommonDocuments)
            </> "LIRA SAPR"
            </> "DataBase"
        | folder -> full folder

    let names folder family =
        let _, _, file = familyInfo family
        let path = folder </> file
        let info = FileInfo path
        require (info.Exists && info.Length >= 56L && info.Length <= 16000000L) $"Нужна локальная таблица {path}."
        let data = File.ReadAllBytes path
        let magic = "LiraWin steel Sortament ver. 1.6"

        require
            (data.Length >= 56 && Encoding.ASCII.GetString(data, 0, magic.Length) = magic)
            "Неизвестный формат сортамента."

        let read at = BinaryPrimitives.ReadUInt32LittleEndian(data.AsSpan(at, 4)) |> int64
        let count, width, first, after = read 34, read 38, read 44, read 52

        require
            (count > 0L
             && count <= 100000L
             && width > 0L
             && width <= 256L
             && first >= 56L
             && after <= data.LongLength
             && first + count * width = after)
            "Не совпали границы списка профилей."
        // В названиях этих трёх семейств допустимы только ASCII-символы подмножества CP1251.
        let items =
            Array.init (int count) (fun i ->
                let start = int first + i * int width
                let stop = Array.IndexOf(data, 0uy, start, int width)
                Encoding.ASCII.GetString(data, start, (if stop < 0 then int width else stop - start)).Trim())

        let valid = Regex(@"\A[0-9 x,.]+\z")

        require
            ((Array.distinct items).Length = items.Length
             && Array.forall (fun (item: string) -> valid.IsMatch item) items)
            "Нестандартные или повторяющиеся имена профилей."

        items

    let list folder family (prefix: string) =
        let _, _, file = familyInfo family

        let items =
            names folder family
            |> Array.filter (fun v -> v.StartsWith(prefix, StringComparison.Ordinal))

        Obj [ "status", Str "ok"; "file", Str file; "count", Int items.Length; "names", J.strings items ]

    let private literal (v: float<'u>) =
        let text = (float v).ToString("g6", inv)
        Regex.Replace(text, @"e([+-])([0-9]{2})\z", "e${1}0$2")

    /// Единицы готовой строки таблицы 9 заданы форматом ЛИРЫ, в том числе для плиты.
    let section folder plate (SectionId n) (profile: Json) =
        let defaultColor = if n % 2 = 1 then "#176d88" else "#ae5933"
        let color = J.fallback "color" (Str defaultColor) profile |> J.asString

        require
            (Regex.IsMatch(color, @"\A#[a-f0-9]{6}\z"))
            "Нужен цвет в формате #rrggbb, строчные латинские буквы и цифры."

        let row kind body empty = Arr [| Int n; Int kind; Str color; empty; Str body; empty; empty; empty; empty |]

        if J.has "profile" profile then
            J.fields [ "profile"; "shape" ] [ "color" ] profile
            require (not plate) "Стальной профиль предназначен для стержней."
            let family, shape = J.str "profile" profile, J.str "shape" profile
            let kind, section, file = familyInfo family

            require
                (Array.contains shape (names folder family))
                $"Профиль «{shape}» не найден. Получите точное имя через lira profiles -Family {family}."

            let line =
                $" Section = {section}  MatId = STL  File  = |{file}|  Shape = |{shape}|   NEL:0 Iter:0 Uli:0 DS1:1 "

            row kind line (Str "")
        else
            let dims = if plate then [ "thickness" ] else [ "width"; "height" ]
            J.fields ([ "E_MPa"; "nu"; "density" ] @ dims) [ "color" ] profile
            let number name lo hi = J.numIn name lo hi profile[name]
            let young = number "E_MPa" 0.001 1e10 * 1.<MPa>
            let stiffness: float<tf / m^2> = young * 1000.<kN / m^2 / MPa> / Units.gravity

            let e, rho, nu =
                literal stiffness, literal (number "density" 0. 1000. * 1.<tf / m^3>), literal (number "nu" 0. 0.499)

            let dimension name = number name 1e-5 100. * 1.<m> * 100.<cm / m> |> literal

            if plate then
                let h = dimension "thickness"

                let line =
                    $"Ro:{rho} E:{e} V:{nu} H:{h} E2:0 V2:0 G2:0 fL:0 WLKE:1 WLKG:1 PLKE:1 PLKG:1 "
                    + "Orto_b1:0 Orto_b2:0 Orto_E1:0 Orto_E2:0 Orto_Eb:0 Orto_h:0 Orto_h1:0 Orto_h2:0 HD:0 ORTO:0 "
                    + "NGrndPar:0 NEL:0 Priz9:1 m_TipFE:0 TypeAr:0 IsRigParamChanges:0 IsNormPlateSect:0 "
                    + "Sdvig:0, IsIter:0, Uli:0 NZ:10 UseSixDOF:0 PLATE_END"

                row 36 line Null
            else
                let b, h = dimension "width", dimension "height"

                let line =
                    $"Ro:{rho} E:{e} B:{b} H:{h} NGrndPar:-1 GF:0 nFlags:0 "
                    + $"Length:0 B_:0 H_:0 NEL:0 UseRbNel:0 BAR_END Mu:{nu} EF:-1 EIy:-1 EIz:-1 "
                    + "GIk:-1 GFz:-1 GFy:-1 IsRigParamChanges:0 IsSavedAsKoef:0 IsNormSect:0 IsIter:0 Uli:0 STD_END"

                row 0 line Null
