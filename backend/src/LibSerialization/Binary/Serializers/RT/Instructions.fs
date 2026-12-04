module rec LibSerialization.Binary.Serializers.RT.Instructions

open System
open System.IO
open Prelude

open LibExecution.RuntimeTypes

open LibSerialization.Binary.Serializers.Common
open LibSerialization.Binary.Serializers.RT.Common


module LetPattern =
  let rec write (w : BinaryWriter) (pat : LetPattern) =
    System.Runtime.CompilerServices.RuntimeHelpers.EnsureSufficientExecutionStack()
    match pat with
    | LPVariable(extractTo, name) ->
      w.Write 0uy
      w.Write(extractTo : int)
      String.write w name
    | LPTuple(first, second, theRest) ->
      w.Write 1uy
      write w first
      write w second
      List.write w write theRest
    | LPUnit -> w.Write 2uy
    | LPWildcard -> w.Write 3uy

  /// <param version> is the blob's format. Before v11 a variable had no name.
  let rec read (version : uint32) (r : BinaryReader) : LetPattern =
    System.Runtime.CompilerServices.RuntimeHelpers.EnsureSufficientExecutionStack()
    match r.ReadByte() with
    | 0uy ->
      let extractTo = r.ReadInt32()
      let name = if version < 11u then "[variable]" else String.read r
      LPVariable(extractTo, name)
    | 1uy ->
      let first = read version r
      let second = read version r
      let theRest = List.read r (read version)
      LPTuple(first, second, theRest)
    | 2uy -> LPUnit
    | 3uy -> LPWildcard
    | b -> raiseFormatError $"Invalid LetPattern tag: {b}"


module MatchPattern =
  let rec write (w : BinaryWriter) (pat : MatchPattern) =
    System.Runtime.CompilerServices.RuntimeHelpers.EnsureSufficientExecutionStack()
    match pat with
    | MPUnit -> w.Write 0uy
    | MPBool value ->
      w.Write 1uy
      w.Write value
    | MPInt8 value ->
      w.Write 2uy
      w.Write value
    | MPUInt8 value ->
      w.Write 3uy
      w.Write value
    | MPInt16 value ->
      w.Write 4uy
      w.Write value
    | MPUInt16 value ->
      w.Write 5uy
      w.Write value
    | MPInt32 value ->
      w.Write 6uy
      w.Write value
    | MPUInt32 value ->
      w.Write 7uy
      w.Write value
    | MPInt64 value ->
      w.Write 8uy
      w.Write value
    | MPUInt64 value ->
      w.Write 9uy
      w.Write value
    | MPInt128 value ->
      w.Write 10uy
      String.write w (value.ToString())
    | MPUInt128 value ->
      w.Write 11uy
      String.write w (value.ToString())
    | MPFloat64 value ->
      w.Write 12uy
      Float.write w value
    | MPFloat32 value ->
      w.Write 23uy
      Float32.write w value
    | MPDecimal value ->
      w.Write 24uy
      Decimal.write w value
    | MPChar value ->
      w.Write 13uy
      String.write w value
    | MPString value ->
      w.Write 14uy
      String.write w value
    | MPList patterns ->
      w.Write 15uy
      List.write w write patterns
    | MPListCons(head, tail) ->
      w.Write 16uy
      write w head
      write w tail
    | MPTuple(first, second, theRest) ->
      w.Write 17uy
      write w first
      write w second
      List.write w write theRest
    | MPEnum(caseName, fields) ->
      w.Write 18uy
      String.write w caseName
      List.write w write fields
    | MPVariable reg ->
      w.Write 19uy
      w.Write reg
    | MPOr patterns ->
      w.Write 20uy
      NEList.write write w patterns
    | MPBigInt value ->
      w.Write 21uy
      String.write w (value.ToString())
    | MPAs(pattern, reg) ->
      w.Write 22uy
      write w pattern
      w.Write reg
    | MPRecord fields ->
      w.Write 25uy
      List.write
        w
        (fun w (name, pattern) ->
          String.write w name
          write w pattern)
        fields

  let rec read (r : BinaryReader) : MatchPattern =
    System.Runtime.CompilerServices.RuntimeHelpers.EnsureSufficientExecutionStack()
    match r.ReadByte() with
    | 0uy -> MPUnit
    | 1uy -> MPBool(r.ReadBoolean())
    | 2uy -> MPInt8(r.ReadSByte())
    | 3uy -> MPUInt8(r.ReadByte())
    | 4uy -> MPInt16(r.ReadInt16())
    | 5uy -> MPUInt16(r.ReadUInt16())
    | 6uy -> MPInt32(r.ReadInt32())
    | 7uy -> MPUInt32(r.ReadUInt32())
    | 8uy -> MPInt64(r.ReadInt64())
    | 9uy -> MPUInt64(r.ReadUInt64())
    | 10uy -> MPInt128(System.Int128.Parse(String.read r))
    | 11uy -> MPUInt128(System.UInt128.Parse(String.read r))
    | 12uy -> MPFloat64(Float.read r)
    | 23uy -> MPFloat32(Float32.read r)
    | 24uy -> MPDecimal(Decimal.read r)
    | 13uy -> MPChar(String.read r)
    | 14uy -> MPString(String.read r)
    | 15uy ->
      let patterns = List.read r read
      MPList(patterns)
    | 16uy ->
      let head = read r
      let tail = read r
      MPListCons(head, tail)
    | 17uy ->
      let first = read r
      let second = read r
      let theRest = List.read r read
      MPTuple(first, second, theRest)
    | 18uy ->
      let caseName = String.read r
      let fields = List.read r read
      MPEnum(caseName, fields)
    | 19uy ->
      let reg = r.ReadInt32()
      MPVariable(reg)
    | 20uy ->
      let patterns = NEList.read read r
      MPOr(patterns)
    | 21uy -> MPBigInt(System.Numerics.BigInteger.Parse(String.read r))
    | 22uy ->
      let pattern = read r
      let reg = r.ReadInt32()
      MPAs(pattern, reg)
    | 25uy ->
      let fields =
        List.read r (fun r ->
          let name = String.read r
          let pattern = read r
          (name, pattern))
      MPRecord fields
    | b -> raiseFormatError $"Invalid MatchPattern tag: {b}"


module LambdaImpl =
  let write (w : BinaryWriter) (l : LambdaImpl) =
    System.Runtime.CompilerServices.RuntimeHelpers.EnsureSufficientExecutionStack()
    w.Write(l.exprId : uint64)
    NEList.write
      LetPattern.write
      w
      (NEList.ofListUnsafe "LambdaImpl.patterns" [] l.patterns)
    List.write
      w
      (fun w (copyFrom, copyTo) ->
        w.Write(copyFrom : int)
        w.Write(copyTo : int))
      l.registersToCloseOver
    Option.write w (fun w (reg : int) -> w.Write reg) l.selfRegister
    Instructions.write w l.instructions


  let read (version : uint32) (r : BinaryReader) : LambdaImpl =
    System.Runtime.CompilerServices.RuntimeHelpers.EnsureSufficientExecutionStack()
    let exprId = r.ReadUInt64()
    let patterns = NEList.read (LetPattern.read version) r |> NEList.toList
    let registersToCloseOver =
      List.read r (fun r ->
        let copyFrom = r.ReadInt32()
        let copyTo = r.ReadInt32()
        (copyFrom, copyTo))
    let selfRegister = Option.read r (fun r -> r.ReadInt32())

    let instructions = Instructions.read version r
    { exprId = exprId
      patterns = patterns
      registersToCloseOver = registersToCloseOver
      selfRegister = selfRegister
      instructions = instructions }


module StringSegment =
  let write (w : BinaryWriter) (seg : StringSegment) =
    match seg with
    | Text text ->
      w.Write 0uy
      String.write w text
    | Interpolated reg ->
      w.Write 1uy
      w.Write(reg : int)

  let read (r : BinaryReader) : StringSegment =
    match r.ReadByte() with
    | 0uy -> Text(String.read r)
    | 1uy -> Interpolated(r.ReadInt32())
    | b -> raiseFormatError $"Invalid StringSegment tag: {b}"


module Instruction =
  let write (w : BinaryWriter) (i : Instruction) =
    match i with
    | LoadVal(loadTo, dval) ->
      w.Write 0uy
      w.Write(loadTo : int)
      Dval.write w dval
    | CopyVal(copyTo, copyFrom) ->
      w.Write 1uy
      w.Write(copyTo : int)
      w.Write(copyFrom : int)
    | Or(createTo, operand, skipRhs) ->
      w.Write 2uy
      w.Write(createTo : int)
      w.Write(operand : int)
      Option.write w (fun w (skip : int) -> w.Write skip) skipRhs
    | And(createTo, operand, skipRhs) ->
      w.Write 3uy
      w.Write(createTo : int)
      w.Write(operand : int)
      Option.write w (fun w (skip : int) -> w.Write skip) skipRhs
    | CreateString(createTo, segments) ->
      w.Write 4uy
      w.Write(createTo : int)
      List.write w StringSegment.write segments
    | CheckLetPatternAndExtractVars(valueReg, pat) ->
      w.Write 5uy
      w.Write(valueReg : int)
      LetPattern.write w pat
    | JumpByIfFalse(instrsToJump, conditionReg) ->
      w.Write 6uy
      w.Write(instrsToJump : int)
      w.Write(conditionReg : int)
    | Unwrap(target, source, returns) ->
      w.Write 23uy
      w.Write(target : int)
      w.Write(source : int)
      Option.write w FQTypeName.write returns
    | JumpBy instrsToJump ->
      w.Write 7uy
      w.Write(instrsToJump : int)
    | CheckMatchPatternAndExtractVars(valueReg, pat, failJump) ->
      w.Write 8uy
      w.Write(valueReg : int)
      MatchPattern.write w pat
      w.Write(failJump : int)
    | MatchUnmatched(valueReg) ->
      w.Write 9uy
      w.Write(valueReg : int)
    | CreateTuple(createTo, first, second, theRest) ->
      w.Write 10uy
      w.Write(createTo : int)
      w.Write(first : int)
      w.Write(second : int)
      List.write w (fun w reg -> w.Write(reg : int)) theRest
    | CreateList(createTo, itemsToAdd) ->
      w.Write 11uy
      w.Write(createTo : int)
      List.write w (fun w reg -> w.Write(reg : int)) itemsToAdd
    | CreateDict(createTo, entries) ->
      w.Write 12uy
      w.Write(createTo : int)
      List.write
        w
        (fun w (keyReg, valueReg) ->
          w.Write(keyReg : int)
          w.Write(valueReg : int))
        entries
    | CreateSet(createTo, items) ->
      w.Write 26uy
      w.Write(createTo : int)
      List.write w (fun w reg -> w.Write(reg : int)) items
    | CreateRecord(createTo, typeName, typeArgs, fields) ->
      w.Write 13uy
      w.Write(createTo : int)
      FQTypeName.write w typeName
      List.write w TypeReference.write typeArgs
      List.write
        w
        (fun w (field, reg) ->
          String.write w field
          w.Write(reg : int))
        fields
    | CloneRecordWithUpdates(createTo, originalRecordReg, updates) ->
      w.Write 14uy
      w.Write(createTo : int)
      w.Write(originalRecordReg : int)
      List.write
        w
        (fun w (field, reg) ->
          String.write w field
          w.Write(reg : int))
        updates
    | GetRecordField(targetReg, recordReg, fieldName) ->
      w.Write 15uy
      w.Write(targetReg : int)
      w.Write(recordReg : int)
      String.write w fieldName
    | CreateEnum(createTo, typeName, typeArgs, caseName, fields) ->
      w.Write 16uy
      w.Write(createTo : int)
      FQTypeName.write w typeName
      List.write w TypeReference.write typeArgs
      String.write w caseName
      List.write w (fun w reg -> w.Write(reg : int)) fields
    | LoadValue(createTo, valueName) ->
      w.Write 17uy
      w.Write(createTo : int)
      FQValueName.write w valueName
    | CreateLambda(createTo, lambda) ->
      w.Write 18uy
      w.Write(createTo : int)
      LambdaImpl.write w lambda
    | Apply(createTo, thingToApply, typeArgs, args) ->
      w.Write 19uy
      w.Write(createTo : int)
      w.Write(thingToApply : int)
      List.write w TypeReference.write typeArgs
      NEList.write (fun w reg -> w.Write(reg : int)) w args
    | RaiseNRE(names, error) ->
      w.Write 20uy
      List.write w String.write names
      NameResolutionError.write w error
    | VarNotFound(targetRegIfDB, name) ->
      w.Write 21uy
      w.Write(targetRegIfDB : int)
      String.write w name
    // Tag 22 was this instruction before it carried the statement's id; it is still read.
    | CheckIfFirstExprIsUnit(exprId, reg) ->
      w.Write 25uy
      w.Write(exprId : uint64)
      w.Write(reg : int)
    | TraceExpr(exprId, reg) ->
      w.Write 24uy
      w.Write(exprId : uint64)
      w.Write(reg : int)

  let read (version : uint32) (r : BinaryReader) : Instruction =
    match r.ReadByte() with
    | 0uy ->
      let loadTo = r.ReadInt32()
      let dval = Dval.read r
      LoadVal(loadTo, dval)
    | 1uy ->
      let copyTo = r.ReadInt32()
      let copyFrom = r.ReadInt32()
      CopyVal(copyTo, copyFrom)
    | 2uy ->
      let createTo = r.ReadInt32()
      let operand = r.ReadInt32()
      let skipRhs = Option.read r (fun r -> r.ReadInt32())
      Or(createTo, operand, skipRhs)
    | 3uy ->
      let createTo = r.ReadInt32()
      let operand = r.ReadInt32()
      let skipRhs = Option.read r (fun r -> r.ReadInt32())
      And(createTo, operand, skipRhs)
    | 4uy ->
      let createTo = r.ReadInt32()
      let segments = List.read r StringSegment.read
      CreateString(createTo, segments)
    | 5uy ->
      let valueReg = r.ReadInt32()
      let pat = LetPattern.read version r
      CheckLetPatternAndExtractVars(valueReg, pat)
    | 6uy ->
      let instrsToJump = r.ReadInt32()
      let conditionReg = r.ReadInt32()
      JumpByIfFalse(instrsToJump, conditionReg)
    | 7uy ->
      let instrsToJump = r.ReadInt32()
      JumpBy(instrsToJump)
    | 8uy ->
      let valueReg = r.ReadInt32()
      let pat = MatchPattern.read r
      let failJump = r.ReadInt32()
      CheckMatchPatternAndExtractVars(valueReg, pat, failJump)
    | 9uy ->
      let valueReg = r.ReadInt32()
      MatchUnmatched(valueReg)
    | 10uy ->
      let createTo = r.ReadInt32()
      let first = r.ReadInt32()
      let second = r.ReadInt32()
      let theRest = List.read r (fun r -> r.ReadInt32())
      CreateTuple(createTo, first, second, theRest)
    | 11uy ->
      let createTo = r.ReadInt32()
      let itemsToAdd = List.read r (fun r -> r.ReadInt32())
      CreateList(createTo, itemsToAdd)
    | 12uy ->
      let createTo = r.ReadInt32()
      let entries =
        List.read r (fun r ->
          let keyReg = r.ReadInt32()
          let valueReg = r.ReadInt32()
          (keyReg, valueReg))
      CreateDict(createTo, entries)
    | 13uy ->
      let createTo = r.ReadInt32()
      let typeName = FQTypeName.read r
      let typeArgs = List.read r TypeReference.read
      let fields =
        List.read r (fun r ->
          let field = String.read r
          let reg = r.ReadInt32()
          (field, reg))
      CreateRecord(createTo, typeName, typeArgs, fields)
    | 14uy ->
      let createTo = r.ReadInt32()
      let originalRecordReg = r.ReadInt32()
      let updates =
        List.read r (fun r ->
          let field = String.read r
          let reg = r.ReadInt32()
          (field, reg))
      CloneRecordWithUpdates(createTo, originalRecordReg, updates)
    | 15uy ->
      let targetReg = r.ReadInt32()
      let recordReg = r.ReadInt32()
      let fieldName = String.read r
      GetRecordField(targetReg, recordReg, fieldName)
    | 16uy ->
      let createTo = r.ReadInt32()
      let typeName = FQTypeName.read r
      let typeArgs = List.read r TypeReference.read
      let caseName = String.read r
      let fields = List.read r (fun r -> r.ReadInt32())
      CreateEnum(createTo, typeName, typeArgs, caseName, fields)
    | 17uy ->
      let createTo = r.ReadInt32()
      let valueName = FQValueName.read r
      LoadValue(createTo, valueName)
    | 18uy ->
      let createTo = r.ReadInt32()
      let lambda = LambdaImpl.read version r
      CreateLambda(createTo, lambda)
    | 19uy ->
      let createTo = r.ReadInt32()
      let thingToApply = r.ReadInt32()
      let typeArgs = List.read r TypeReference.read
      let args = NEList.read (fun r -> r.ReadInt32()) r
      Apply(createTo, thingToApply, typeArgs, args)
    | 20uy ->
      let names = List.read r String.read
      let error = NameResolutionError.read r
      RaiseNRE(names, error)
    | 21uy ->
      let targetRegIfDB = r.ReadInt32()
      let name = String.read r
      VarNotFound(targetRegIfDB, name)
    | 22uy ->
      let reg = r.ReadInt32()
      CheckIfFirstExprIsUnit(0UL, reg)
    | 25uy ->
      let exprId = r.ReadUInt64()
      let reg = r.ReadInt32()
      CheckIfFirstExprIsUnit(exprId, reg)
    | 23uy ->
      let target = r.ReadInt32()
      let source = r.ReadInt32()
      Unwrap(target, source, Option.read r FQTypeName.read)
    | 24uy ->
      let exprId = r.ReadUInt64()
      let reg = r.ReadInt32()
      TraceExpr(exprId, reg)
    | 26uy ->
      let createTo = r.ReadInt32()
      let items = List.read r (fun r -> r.ReadInt32())
      CreateSet(createTo, items)
    | b -> raiseFormatError $"Invalid Instruction tag: {b}"


let write (w : BinaryWriter) (instrs : Instructions) =
  Varint.write w instrs.registerCount
  List.write w Instruction.write instrs.instructions
  w.Write instrs.resultIn

/// <param version> is the blob's format (`makeDeserializerV`).
let read (version : uint32) (r : BinaryReader) : Instructions =
  let registerCount = Varint.read r
  let instructions = List.read r (Instruction.read version)
  let resultIn = r.ReadInt32()
  { registerCount = registerCount; instructions = instructions; resultIn = resultIn }
