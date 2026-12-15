/// Typed kernel operations through the checked host boundary.
/// Dark code builds on top of these instead of shelling out to bash.
/// Linux (x86_64, aarch64, armv7) and macOS only. Will not work on Windows.
module Builtins.Cli.Libs.Posix

open Prelude
open LibExecution.RuntimeTypes
open LibExecution.Effects

module VT = LibExecution.ValueType
module Dval = LibExecution.Dval
module Builtin = LibExecution.Builtin
module Bytes = LibExecution.Bytes
open Builtin.Shortcuts


// The syscall transport lives behind the checked host boundary: LibExecution.HostPosix.
module HostPosix = LibExecution.HostPosix
module HostTypes = LibExecution.HostTypes
module Host = LibExecution.Host
module Interpreter = LibExecution.Interpreter

/// Run one posix lookup whose failure is simply absence: `Option<String>`.
let private posixOption
  (vm : VMState)
  (op : HostTypes.PosixOp)
  (text : Host.Response -> Option<string>)
  : Dval =
  Interpreter.requestHost vm (Host.Operation.Posix op) (fun outcome ->
    match outcome with
    | Ok response ->
      match text response with
      | Some v -> (Dval.optionSome KTString (DString v))
      | None -> (Dval.optionNone KTString)
    | Error _ -> (Dval.optionNone KTString))

let private unitOk (_ : Host.Response) : Dval = DUnit

/// One kernel operation. Errno is data; rendering and retries belong in Dark.
let private syscallResult
  (kt : KnownType)
  (vm : VMState)
  (op : HostTypes.PosixOp)
  (ok : Host.Response -> Dval)
  : Dval =
  Interpreter.requestHost vm (Host.Operation.Posix op) (fun outcome ->
    match outcome with
    | Ok response -> (Dval.resultOk kt KTInt64 (ok response))
    | Error e -> (Dval.resultError kt KTInt64 (Dval.dint64 (int64 e.errno))))

let private fileEffects = set [ Effect.FileRead; Effect.FileWrite ]

let private fileReadEffect = set [ Effect.FileRead ]
let private fileWriteEffect = set [ Effect.FileWrite ]

/// Raw descriptors, pids and spawns: the operation names a number, not a
/// resource, so it is granted whole or not at all. Host facts (uname, pid,
/// uid, cpu count) are effect-free, and an answer that is a path (cwd, home,
/// a file's owner) is a read of that path, checked at the boundary.
let private nativeEffects = set [ Effect.Native ]

/// One kernel call, `Builtin.syscallX`. The Posix fn that calls it declares the signature, and
/// that fn's frame checks the arguments and the result, so the provider only says how many
/// arguments it takes, what it does, and its effects.
let provider
  (name : string)
  (arity : int)
  (effects : Set<Effect>)
  (body : ExecutionState -> VMState -> Dval[] -> Dval)
  : BuiltInFn =
  { name = fn name 0
    typeParams = []
    parameters =
      List.init arity (fun i -> Param.make $"arg{i}" (TVariable $"a{i}") "")
    returnType = TVariable "result"
    description =
      "A kernel call; the fn in Stdlib.Cli.Posix that calls it declares it"
    fn = (fun struct (state, vm, _, values) -> body state vm values)
    previewable = Impure
    callEffects = effects
    deprecated = NotDeprecated }

let private bytes (r : Host.Response) = Bytes.newEphemeral (Host.expectBytes r)

/// The answer to an argument the kernel's `int` cannot hold, as the kernel would give it: EBADF
/// for a descriptor, EINVAL for anything else. No call reaches the host.
let kernelRejects (kt : KnownType) (args : Dval[]) : Dval =
  let badFd =
    args
    |> Array.exists (function
      | DBigInt(KernelFd _) -> false
      | DBigInt _ -> true
      | _ -> false)
  Dval.resultError kt KTInt64 (Dval.dint64 (if badFd then 9L else 22L))

let fns () : List<BuiltInFn> =
  [ { name = fn "runtimeTargetOS" 0
      typeParams = []
      parameters = [ Param.make "syscallUnit" TUnit "" ]
      returnType = TString
      description = "The execution target OS, not the compiler build host"
      fn =
        (function
        | _, _, _, [| DUnit |] ->
          let os =
            if System.OperatingSystem.IsBrowser() then "browser"
            elif System.OperatingSystem.IsMacOS() then "darwin"
            elif System.OperatingSystem.IsWindows() then "windows"
            else "linux"
          (DString os)
        | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = Set.empty
      deprecated = NotDeprecated }

    { name = fn "runtimeTargetArchitecture" 0
      typeParams = []
      parameters = [ Param.make "syscallUnit" TUnit "" ]
      returnType = TString
      description = "The execution target architecture"
      fn =
        (function
        | _, _, _, [| DUnit |] ->
          let arch =
            System.Runtime.InteropServices.RuntimeInformation.ProcessArchitecture
          (DString(arch.ToString().ToLowerInvariant()))
        | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = Set.empty
      deprecated = NotDeprecated }

    provider "syscallStatAt" 1 fileReadEffect (fun _ vm values ->
      match values with
      | [| DString path |] ->
        syscallResult KTBytes vm (HostTypes.PosixOp.StatBuffer path) bytes
      | _ -> incorrectArgs ())

    provider "syscallGetdents" 2 Set.empty (fun _ vm values ->
      match values with
      | [| DBigInt(KernelFd fd); DInt64(KernelInt count) |] ->
        let op = HostTypes.PosixOp.DirectoryBytes(fd, count)
        syscallResult KTBytes vm op bytes
      | [| DBigInt _; DInt64 _ |] -> kernelRejects KTBytes values
      | _ -> incorrectArgs ())

    provider "syscallGetcwd" 1 Set.empty (fun _ vm values ->
      match values with
      | [| DInt64(KernelInt count) |] ->
        syscallResult KTBytes vm (HostTypes.PosixOp.GetcwdBytes count) bytes
      | [| DInt64 _ |] -> kernelRejects KTBytes values
      | _ -> incorrectArgs ())

    provider "syscallChdir" 1 fileReadEffect (fun _ vm values ->
      match values with
      | [| DString path |] ->
        syscallResult KTUnit vm (HostTypes.PosixOp.Chdir path) unitOk
      | _ -> incorrectArgs ())

    provider "syscallMkdir" 2 fileWriteEffect (fun _ vm values ->
      match values with
      | [| DString path; DInt64(KernelInt mode) |] ->
        syscallResult KTUnit vm (HostTypes.PosixOp.Mkdir(path, mode)) unitOk
      | [| DString _; DInt64 _ |] -> kernelRejects KTUnit values
      | _ -> incorrectArgs ())

    provider "syscallUnlinkAt" 2 fileWriteEffect (fun _ vm values ->
      match values with
      | [| DString path; DInt64(KernelInt flags) |] ->
        syscallResult KTUnit vm (HostTypes.PosixOp.UnlinkAt(path, flags)) unitOk
      | [| DString _; DInt64 _ |] -> kernelRejects KTUnit values
      | _ -> incorrectArgs ())

    provider "syscallRename" 2 fileWriteEffect (fun _ vm values ->
      match values with
      | [| DString oldpath; DString newpath |] ->
        let op = HostTypes.PosixOp.Rename(oldpath, newpath)
        syscallResult KTUnit vm op unitOk
      | _ -> incorrectArgs ())

    provider "syscallChmod" 2 fileWriteEffect (fun _ vm values ->
      match values with
      | [| DString path; DInt64(KernelInt mode) |] ->
        syscallResult KTUnit vm (HostTypes.PosixOp.Chmod(path, mode)) unitOk
      | [| DString _; DInt64 _ |] -> kernelRejects KTUnit values
      | _ -> incorrectArgs ())

    provider "syscallSymlink" 2 fileWriteEffect (fun _ vm values ->
      match values with
      | [| DString target; DString linkpath |] ->
        // The target is data stored in the link, not a path opened by this
        // operation; the boundary checks a write at linkpath. Any later
        // access to the link is rejected if it leaves the authorized tree.
        let op = HostTypes.PosixOp.Symlink(target, linkpath)
        syscallResult KTUnit vm op unitOk
      | _ -> incorrectArgs ())

    provider "syscallReadlinkAt" 2 fileReadEffect (fun _ vm values ->
      match values with
      | [| DString path; DInt64(KernelInt count) |] ->
        syscallResult
          KTBytes
          vm
          (HostTypes.PosixOp.ReadlinkBytes(path, count))
          bytes
      | [| DString _; DInt64 _ |] -> kernelRejects KTBytes values
      | _ -> incorrectArgs ())

    provider "syscallKill" 2 nativeEffects (fun _ vm values ->
      match values with
      | [| DInt64(KernelInt pid); DInt64(KernelInt signal) |] ->
        syscallResult KTUnit vm (HostTypes.PosixOp.Kill(pid, signal)) unitOk
      | [| DInt64 _; DInt64 _ |] -> kernelRejects KTUnit values
      | _ -> incorrectArgs ())

    provider "syscallRead" 2 Set.empty (fun _ vm values ->
      match values with
      | [| DBigInt(KernelFd fd); DInt64(KernelInt count) |] ->
        syscallResult KTBytes vm (HostTypes.PosixOp.FdRead(fd, count)) bytes
      | [| DBigInt _; DInt64 _ |] -> kernelRejects KTBytes values
      | _ -> incorrectArgs ())

    provider "syscallLseek" 3 Set.empty (fun _ vm values ->
      match values with
      | [| DBigInt(KernelFd fd); DInt64 offset; DInt64(KernelInt whence) |] ->
        let op = HostTypes.PosixOp.FdSeek(fd, offset, whence)
        syscallResult KTInt64 vm op (fun response ->
          Dval.dint64 (int64 (Host.expectOffset response)))
      | [| DBigInt _; DInt64 _; DInt64 _ |] -> kernelRejects KTInt64 values
      | _ -> incorrectArgs ())

    provider "syscallWrite" 2 Set.empty (fun state vm values ->
      match values with
      | [| DBigInt(KernelFd fd); DBytes ref |] ->
        Bytes.withBytes state ref (fun bytes ->
          let op = HostTypes.PosixOp.FdWrite(fd, bytes)
          syscallResult KTInt64 vm op (fun response ->
            Dval.dint64 (int64 (Host.expectWritten response))))
      | [| DBigInt _; DBytes _ |] -> kernelRejects KTInt64 values
      | _ -> incorrectArgs ())

    provider "syscallClose" 1 Set.empty (fun _ vm values ->
      match values with
      | [| DBigInt(KernelFd fd) |] ->
        syscallResult KTUnit vm (HostTypes.PosixOp.FdClose fd) unitOk
      | [| DBigInt _ |] -> kernelRejects KTUnit values
      | _ -> incorrectArgs ())

    provider "syscallOpen" 3 fileEffects (fun _ vm values ->
      match values with
      | [| DString path; DInt64(KernelInt flags); DInt64(KernelInt mode) |] ->
        syscallResult
          KTBigInt
          vm
          (HostTypes.PosixOp.Open(path, flags, mode))
          (fun r -> Dval.bigInt (Host.expectDescriptor r))
      | [| DString _; DInt64 _; DInt64 _ |] -> kernelRejects KTBigInt values
      | _ -> incorrectArgs ())

    provider "syscallGetpid" 1 Set.empty (fun _ _ values ->
      match values with
      | [| DUnit |] -> Dval.dint64 (int64 (HostPosix.getpid ()))
      | _ -> incorrectArgs ())

    provider "syscallGetuid" 1 Set.empty (fun _ _ values ->
      match values with
      | [| DUnit |] -> Dval.dint64 (int64 (HostPosix.getuid ()))
      | _ -> incorrectArgs ())

    { name = fn "runtimeAuthorizeReadPath" 0
      typeParams = []
      parameters = [ Param.make "syscallHome" TString "Candidate home directory" ]
      returnType = TypeReference.option TString
      description = "Authorizes a home directory candidate selected in Darklang"
      fn =
        (function
        | _, vm, _, [| DString home |] ->
          posixOption vm (HostTypes.PosixOp.HomeDir home) Host.expectOptionalText
        | _ -> incorrectArgs ())
      previewable = Impure
      callEffects = set [ Effect.FileRead ]
      deprecated = NotDeprecated }

    provider "syscallFlock" 2 Set.empty (fun _ vm values ->
      match values with
      | [| DBigInt(KernelFd fd); DInt64(KernelInt operation) |] ->
        syscallResult KTUnit vm (HostTypes.PosixOp.Flock(fd, operation)) unitOk
      | [| DBigInt _; DInt64 _ |] -> kernelRejects KTUnit values
      | _ -> incorrectArgs ()) ]


let builtins () : Builtins = Builtin.make [] (fns ())
