module LibExecution.DarkDateTime

open Prelude

/// Microseconds since 1970-01-01T00:00:00Z, proleptic Gregorian, UTC.
/// Calendar maths, formatting and parsing for Dark code live in `Stdlib.DateTime`;
/// these few are for F# callers (JSON, debug strings) and follow the same rules.
type T = int64

let private microsPerDay = 86400000000L

let private floorDiv (a : int64) (b : int64) : int64 =
  let q = a / b
  if a < 0L && q * b <> a then q - 1L else q

let fromDateTime (dt : System.DateTime) : T =
  floorDiv (dt.Ticks - System.DateTime.UnixEpoch.Ticks) 10L

let fromUnixMilliseconds (ms : int64) : T = ms * 1000L

let private daysFromCivil (year : int64) (month : int64) (day : int64) : int64 =
  let y = if month <= 2L then year - 1L else year
  let era = floorDiv y 400L
  let yearOfEra = y - era * 400L
  let m = if month > 2L then month - 3L else month + 9L
  let dayOfYear = (153L * m + 2L) / 5L + day - 1L
  let dayOfEra = yearOfEra * 365L + yearOfEra / 4L - yearOfEra / 100L + dayOfYear
  era * 146097L + dayOfEra - 719468L

let private civilFromDays (days : int64) : int64 * int64 * int64 =
  let shifted = days + 719468L
  let era = floorDiv shifted 146097L
  let dayOfEra = shifted - era * 146097L
  let yearOfEra =
    (dayOfEra - dayOfEra / 1460L + dayOfEra / 36524L - dayOfEra / 146096L) / 365L
  let dayOfYear = dayOfEra - (365L * yearOfEra + yearOfEra / 4L - yearOfEra / 100L)
  let mp = (5L * dayOfYear + 2L) / 153L
  let day = dayOfYear - (153L * mp + 2L) / 5L + 1L
  let month = if mp < 10L then mp + 3L else mp - 9L
  let year = yearOfEra + era * 400L + (if month <= 2L then 1L else 0L)
  (year, month, day)

/// ISO 8601, as `Stdlib.DateTime`'s `display`: `2019-07-28T22:42:36Z`, with `.fff` or
/// `.ffffff` when there is a fraction, and a sign on years before 0 or after 9999.
let toIsoString (d : T) : string =
  let days = floorDiv d microsPerDay
  let within = d - days * microsPerDay
  let year, month, day = civilFromDays days
  let yearText =
    if year < 0L then "-" + (-year).ToString "D4"
    elif year > 9999L then $"+{year}"
    else year.ToString "D4"
  let fraction = within % 1000000L
  let fractionText =
    if fraction = 0L then ""
    elif fraction % 1000L = 0L then "." + (fraction / 1000L).ToString "D3"
    else "." + fraction.ToString "D6"
  let hour, minute, second =
    within / 3600000000L, within / 60000000L % 60L, within / 1000000L % 60L
  // .ToString, not printf-style formats, which NativeAOT cannot build
  let two (n : int64) = n.ToString "D2"
  $"{yearText}-{two month}-{two day}T{two hour}:{two minute}:{two second}{fractionText}Z"

let private isoPattern =
  System.Text.RegularExpressions.Regex
    "^([+-][0-9]{4,6}|[0-9]{4})-([0-9]{2})-([0-9]{2})(?:T([0-9]{2}):([0-9]{2}):([0-9]{2})(?:\\.([0-9]{6}|[0-9]{3}))?(Z|[+-][0-9]{2}:[0-9]{2}))?$"

/// What `Stdlib.DateTime.parse` reads, or None.
let parseIso (s : string) : Option<T> =
  let m = isoPattern.Match s
  if not m.Success then
    None
  else
    let n (i : int) = if m.Groups[i].Success then int64 m.Groups[i].Value else 0L
    let year, month, day = n 1, n 2, n 3
    let hour, minute, second = n 4, n 5, n 6
    let fraction =
      let f = m.Groups[7].Value
      if f.Length = 3 then int64 f * 1000L else n 7
    let offsetMinutes =
      let zone = m.Groups[8].Value
      if zone.Length = 6 then
        let minutes = int64 zone[1..2] * 60L + int64 zone[4..5]
        if zone[0] = '-' then -minutes else minutes
      else
        0L
    let daysInMonth =
      if month < 1L || month > 12L then
        0L
      elif month = 2L then
        if (year % 4L = 0L && year % 100L <> 0L) || year % 400L = 0L then
          29L
        else
          28L
      elif month = 4L || month = 6L || month = 9L || month = 11L then
        30L
      else
        31L
    let validTime =
      hour <= 23L
      && minute <= 59L
      && second <= 59L
      && abs offsetMinutes / 60L <= 23L
      && abs offsetMinutes % 60L <= 59L
    if day < 1L || day > daysInMonth || not validTime then
      None
    else
      let within =
        ((hour * 60L + minute - offsetMinutes) * 60L + second) * 1000000L + fraction
      try
        Some(
          Checked.(+)
            (Checked.(*) (daysFromCivil year month day) microsPerDay)
            within
        )
      with :? System.OverflowException ->
        None
