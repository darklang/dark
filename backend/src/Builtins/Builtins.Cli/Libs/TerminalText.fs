/// Measuring and clipping rows that may carry SGR styling. `TextWidth` does the
/// plain text underneath.
///
/// Native because each of these walks a row a character at a time, and a Dark loop pays a builtin
/// call per character. Layout above the level of one row stays in Dark, measuring whole spans.
///
/// Each walk is a module-level tail-recursive function over its index and state. The compiler turns
/// a self tail call into a jump, so it runs as the same loop a `mutable` version would, with no
/// closure. Clipped rows are still built in a StringBuilder, one cluster at a time.
module Builtins.Cli.Libs.TerminalText

open System.Text

/// The byte that terminates a CSI sequence.
let inline private isCsiFinal (c : char) = c >= '@' && c <= '~'

/// A printable ASCII character followed by another ASCII character cannot be part of a longer
/// grapheme cluster, so it is exactly one column and needs no cluster extracted. The only
/// multi-character ASCII cluster is CRLF, and both of its halves are control characters, which
/// callers catch first. `TextWidth.ofCluster` already fast-paths the *width* of an ASCII cluster;
/// this skips building the cluster at all, which `GetNextTextElement` does one allocation per
/// character.
let inline private isPlainAscii (text : string) (i : int) =
  let c = text[i]
  c >= ' ' && c <= '~' && (i + 1 >= text.Length || text[i + 1] < '\u0080')


/// The index just past the CSI final byte at or after `j`, or the end of the text if there is none.
let rec private csiEnd (text : string) (j : int) : int =
  if j >= text.Length then text.Length
  elif isCsiFinal text[j] then j + 1
  else csiEnd text (j + 1)

/// Skip one escape or control character at `i`. Like `skipEscape` but without deciding whether the
/// sequence is SGR: `styledWidth` and `stripSgr` discard it, so the per-character IsDigit scan is
/// wasted there. Returns the same index.
let private skipEscapeOnly (text : string) (i : int) : int =
  if i + 1 < text.Length && text[i + 1] = '[' then csiEnd text (i + 2) else i + 1


/// `csiEnd`, also saying whether the sequence is SGR: only digits, `;` and `:` before a final `m`.
let rec private sgrCsiEnd
  (text : string)
  (j : int)
  (validParams : bool)
  : struct (int * bool) =
  if j >= text.Length then
    struct (text.Length, false)
  else
    let c = text[j]
    if isCsiFinal c then
      struct (j + 1, validParams && c = 'm')
    else
      sgrCsiEnd
        text
        (j + 1)
        (validParams && (System.Char.IsDigit c || c = ';' || c = ':'))

/// Skip one escape or control character at `i`, returning the next index and whether the skipped
/// span is an SGR sequence worth preserving.
///
/// Everything else is dropped: a non-SGR CSI whole, a non-CSI escape just its ESC byte, so ordinary
/// text after it stays visible. A caller that keeps the SGR reads it as `text[i .. next - 1]`.
let private skipEscape (text : string) (i : int) : struct (int * bool) =
  if i + 1 < text.Length && text[i + 1] = '[' then
    sgrCsiEnd text (i + 2) true
  else
    struct (i + 1, false)


let rec private widthFrom (text : string) (i : int) (total : int) : int =
  if i >= text.Length then
    total
  elif text[i] = '\u001b' then
    widthFrom text (skipEscapeOnly text i) total
  elif System.Char.IsControl text[i] then
    widthFrom text (i + 1) total
  elif isPlainAscii text i then
    widthFrom text (i + 1) (total + 1)
  else
    let cluster = System.Globalization.StringInfo.GetNextTextElement(text, i)
    widthFrom text (i + cluster.Length) (total + TextWidth.ofCluster cluster)

/// Terminal columns occupied by a row that may carry SGR styling.
///
/// `TextWidth.ofString` only means anything on control-free text; this skips the escapes for you.
let styledWidth (text : string) : int = widthFrom text 0 0


/// `ESC[0m` or `ESC[m`, the SGR sequence at `text[i .. next - 1]`.
let inline private isReset (text : string) (i : int) (next : int) : bool =
  next - i = 3 || (next - i = 4 && text[i + 2] = '0')

/// The row was cut, so the reset that closed its styling may be in the part dropped. Close it here,
/// or the style runs on into whatever is drawn next.
let private closeStyle (out : StringBuilder) (styled : bool) : unit =
  if styled then out.Append("\u001b[0m") |> ignore<StringBuilder>

/// `styled` is whether an SGR other than a reset has been kept since the last reset.
let rec private appendClipped
  (text : string)
  (out : StringBuilder)
  (i : int)
  (remaining : int)
  (styled : bool)
  : unit =
  if i < text.Length then
    if remaining <= 0 then
      closeStyle out styled
    elif text[i] = '\u001b' then
      let struct (next, sgr) = skipEscape text i
      if sgr then out.Append(text, i, next - i) |> ignore<StringBuilder>
      let styled = if sgr then not (isReset text i next) else styled
      appendClipped text out next remaining styled
    elif System.Char.IsControl text[i] then
      appendClipped text out (i + 1) remaining styled
    else
      let cluster = System.Globalization.StringInfo.GetNextTextElement(text, i)
      let width = TextWidth.ofCluster cluster
      // A cluster that doesn't fit ends the row: a double-width one is never split in half.
      if width <= remaining then
        out.Append(cluster) |> ignore<StringBuilder>
        appendClipped text out (i + cluster.Length) (remaining - width) styled
      else
        closeStyle out styled

/// Clip a row to `maxWidth` columns, keeping SGR and dropping everything else.
///
/// SGR costs no columns. Other escapes and control characters go, so dynamic content can't move the
/// cursor, and a double-width cluster is never split in half. A cut row that still has styling open
/// ends with a reset.
let clipToWidth (text : string) (maxWidth : int) : string =
  if maxWidth <= 0 then
    ""
  else
    let out = StringBuilder()
    appendClipped text out 0 maxWidth false
    out.ToString()


/// Flag clusters whose width varies across terminals, including emoji, variation
/// selectors and joined sequences. Skip common text and box drawing to avoid
/// unnecessary cursor moves.
let private uncertainWidth (cluster : string) : bool =
  if cluster.Length = 1 then
    let c = int cluster[0]
    (c >= 0x2600 && c <= 0x27BF) || c = 0xFE0F
  else
    let mutable runes = cluster.EnumerateRunes()
    let mutable uncertain = false
    let mutable count = 0
    while runes.MoveNext() do
      let value = runes.Current.Value
      count <- count + 1
      if
        TextWidth.isPictograph value
        || (value >= 0x2600 && value <= 0x27BF)
        || value = 0xFE0F
        || value = 0x200D
        || (value >= 0x1F1E6 && value <= 0x1F1FF)
      then
        uncertain <- true
    // A single supplementary character can be ordinary text, such as CJK.
    uncertain || (count > 1 && cluster.Length > 2)

/// Clip like `appendClipped`, realigning the cursor after clusters of uncertain
/// width. `column` counts columns from the start of the row.
let rec private appendClippedAnchored
  (text : string)
  (out : StringBuilder)
  (i : int)
  (remaining : int)
  (column : int)
  (styled : bool)
  : unit =
  if i < text.Length then
    if remaining <= 0 then
      closeStyle out styled
    elif text[i] = '\u001b' then
      let struct (next, sgr) = skipEscape text i
      if sgr then out.Append(text, i, next - i) |> ignore<StringBuilder>
      let styled = if sgr then not (isReset text i next) else styled
      appendClippedAnchored text out next remaining column styled
    elif System.Char.IsControl text[i] then
      appendClippedAnchored text out (i + 1) remaining column styled
    elif isPlainAscii text i then
      out.Append(text[i]) |> ignore<StringBuilder>
      appendClippedAnchored text out (i + 1) (remaining - 1) (column + 1) styled
    else
      let cluster = System.Globalization.StringInfo.GetNextTextElement(text, i)
      let width = TextWidth.ofCluster cluster
      if width <= remaining then
        out.Append(cluster) |> ignore<StringBuilder>
        let column = column + width
        // Align the next character with the layout's column.
        if remaining - width > 0 && uncertainWidth cluster then
          out.Append("\u001b[").Append(column + 1).Append('G')
          |> ignore<StringBuilder>
        appendClippedAnchored
          text
          out
          (i + cluster.Length)
          (remaining - width)
          column
          styled
      else
        closeStyle out styled

/// Clip a row starting at column zero. Insert cursor moves to keep later text
/// aligned when the terminal draws an emoji at a different width. Preserve SGR
/// styling and filter other escapes as `clipToWidth` does.
let clipToWidthAnchored (text : string) (maxWidth : int) : string =
  if maxWidth <= 0 then
    ""
  else
    let out = StringBuilder()
    appendClippedAnchored text out 0 maxWidth 0 false
    out.ToString()
