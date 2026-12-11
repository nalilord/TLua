program TLuaTests;

{$APPTYPE CONSOLE}
{$IFDEF FPC}
  {$MODE DELPHIUNICODE}
  {$H+}
{$ENDIF}

uses
  {$IF DEFINED(FPC) AND DEFINED(UNIX)}cthreads,{$ENDIF}
  Classes,
  SyncObjs,
  SysUtils,
  Math,
  Variants,
  LuaTestCompat,
  Lua,
  LuaAPI;

const
  CallbackFailurePrefix = 'Delphi callback probe, 100%: ';
  CallbackFailureTailLength = 4096;

type
  ETestFailure = class(Exception);

  TTestProc = procedure of object;

  TCallbackCloseContext = record
    OtherState: TLua;
    Status: Integer;
    RegisteredSum: Double;
  end;

  TReferenceWorker = class(TThread)
  public
    StartGate: TEvent;
  protected
    procedure Execute; override;
  end;

  TAssignmentWorker = class(TThread)
  public
    Source, Dest: TLuaValue;
    Ready, StartGate: TEvent;
    Busy: Boolean;
    procedure Execute; override;
  end;

  TSharedLuaWorker = class(TThread)
  public
    LuaState: TLua;
    LuaStack: TLuaStack;
    Coroutine: TLuaThread;
    StartGate: TEvent;
    Iterations: Integer;
    DestroyState: Boolean;
  protected
    procedure Execute; override;
  end;

  TErrorHandler = class(TInterfacedObject, ILuaErrorHandler)
  public
    LoadCount: Integer;
    ExecutionCount: Integer;
    UnregisterOnError: TLua;
    LastName: string;
    LastMessage: string;
    LastCode: Integer;
    LastLuaMessage: string;
    procedure OnScriptLoadError(Name, Message: WideString; Code: Integer; LuaMessage: WideString); stdcall;
    procedure OnScriptExecutionError(Name, Message: WideString; Code: Integer; LuaMessage: WideString); stdcall;
  end;

type
  TLuaRegressionSuite = class
  private
    FAssertionCount: Integer;
    FBaseSpeakCount: Integer;
    FConstructed: Boolean;
    FLibraryToFree: TLuaLibrary;
    FProxyMethodCount: Integer;
    FProxyReleaseCount: Integer;
    FStoredName: string;
    procedure AssertTrue(ACondition: Boolean; const AMessage: string);
    procedure AssertEqual(const AExpected, AActual, AMessage: string); overload;
    procedure AssertEqual(AExpected, AActual: Int64; const AMessage: string); overload;
    procedure AssertEqual(AExpected, AActual: Double; const AMessage: string); overload;
    procedure AssertEqual(AExpected, AActual: Boolean; const AMessage: string); overload;
    procedure RunTest(const AName: string; ATest: TTestProc);
    procedure SumFunction(Sender: TLua; Args: TLuaArgs; Results: TLuaResults);
    procedure ReturnNil(Sender: TLua; Args: TLuaArgs; Results: TLuaResults);
    procedure RaiseInCallback(Sender: TLua; Args: TLuaArgs; Results: TLuaResults);
    procedure SharedStateDelta(Sender: TLua; Args: TLuaArgs; Results: TLuaResults);
    procedure LibraryJoin(Sender: TLua; Args: TLuaArgs; Results: TLuaResults);
    procedure LibraryJoinReplacement(Sender: TLua; Args: TLuaArgs; Results: TLuaResults);
    procedure FreeRunningLibrary(Sender: TLua; Args: TLuaArgs; Results: TLuaResults);
    procedure InvokeAttachFromArgs(Sender: TLua; Args: TLuaArgs; Results: TLuaResults);
    procedure ProxyLifetimePing(Sender: TLua; Clazz: TLuaClass; Method: TLuaClassMethod; Args: TLuaArgs; Results: TLuaResults);
    procedure ProxyLifetimeRelease(Sender: TLua; Clazz: TLuaClass; var UserClass: TObject);
    procedure BaseSpeak(Sender: TLua; Clazz: TLuaClass; Method: TLuaClassMethod; Args: TLuaArgs; Results: TLuaResults);
    procedure RaiseInConstruction(Sender: TLua; Blueprint: TLuaClassBlueprint; Args: TLuaArgs; var UserClass: TObject; var Allow: Boolean);
    procedure GreeterConstruct(Sender: TLua; Blueprint: TLuaClassBlueprint; Args: TLuaArgs; var UserClass: TObject; var Allow: Boolean);
    procedure GreeterDescribe(Sender: TLua; Clazz: TLuaClass; Method: TLuaClassMethod; Args: TLuaArgs; Results: TLuaResults);
    procedure GreeterNameGet(Sender: TLua; Clazz: TLuaClass; Prop: TLuaClassProperty; Value: TLuaValue);
    procedure GreeterNameSet(Sender: TLua; Clazz: TLuaClass; Prop: TLuaClassProperty; Value: TLuaValue);
    procedure TestGlobalsAndExecuteDirect;
    procedure TestRegisteredFunction;
    procedure TestNilResults;
    procedure TestDelphiCallbackException;
    procedure TestCallbackFinalizerLifetime;
    procedure TestIntroduceFunction;
    procedure TestTables;
    procedure TestLibraries;
    procedure TestThreads;
    procedure TestSharedStateAccess;
    procedure TestValueAssignment;
    procedure TestExternalViews;
    procedure TestConcurrentAssignment;
    procedure RejectNativeShutdown(Sender: TLua; Clazz: TLuaClass; Method: TLuaClassMethod; Args: TLuaArgs; Results: TLuaResults);
    procedure TestIndependentReferences;
    procedure TestMultibyteScriptText;
    procedure TestErrorHandling;
    procedure TestErrorHandlerUnregister;
    procedure TestLoadSource;
    procedure TestInheritance;
    procedure TestCallbackArgTableInvoke;
    procedure TestMemoryUsage;
    procedure TestCopyTable;
    procedure TestClassBlueprintBinding;
    procedure TestClassDestroyLifetime;
  public
    procedure Run;
  end;

function RejectClosingActiveState(L: TLuaState): Integer; cdecl;
var
  LuaState: TLua;
begin
  LuaState:=TLua(lua_touserdata(L, lua_upvalueindex(1)));
  try
    LuaState.Free;
    Result:=0;
  except
    on ELuaThreadError do
    begin
      lua_pushboolean(L, True);
      Result:=1;
    end;
  end;
end;

function CloseOtherStateDuringFinalizer(L: TLuaState): Integer; cdecl;
var
  Context: ^TCallbackCloseContext;
begin
  Context:=lua_touserdata(L, lua_upvalueindex(1));
  FreeAndNil(Context^.OtherState);

  lua_getglobal(L, 'deferred_gc');
  Context^.Status:=lua_pcall(L, 0, 0, 0);
  if Context^.Status = LUA_OK then
  begin
    lua_getglobal(L, 'shutdown_sum');
    lua_pushnumber(L, 1.25);
    lua_pushnumber(L, 2.5);
    Context^.Status:=lua_pcall(L, 2, 1, 0);
    if Context^.Status = LUA_OK then
      Context^.RegisteredSum:=lua_tonumber(L, -1);
  end;
  Result:=0;
end;

procedure TReferenceWorker.Execute;
var
  LuaState: TLua;
  Value: TLuaValue;
  I, RefId: Integer;
begin
  LuaState:=TLua.Create;
  try
    Value:=LuaState.NewValue(793);
    if StartGate.WaitFor(10000) <> wrSignaled then
      raise ETestFailure.Create('The reference workers did not start.');

    for I:=1 to 2000 do
    begin
      RefId:=Value.CopyToRef;
      LuaState.PushRef(RefId);
      if LuaState.Stack.ToInteger(-1) <> 793 then
        raise ETestFailure.Create('PushRef lost a live reference.');
      LuaState.Stack.Pop;

      LuaState.PushAndUnref(RefId);
      if LuaState.Stack.ToInteger(-1) <> 793 then
        raise ETestFailure.Create('PushAndUnref lost a live reference.');
      LuaState.Stack.Pop;

      LuaState.PushRef(RefId);
      if NOT LuaState.Stack.IsNil(-1) then
        raise ETestFailure.Create('A consumed reference remained usable.');
      LuaState.Stack.Pop;
    end;
  finally
    LuaState.Free;
  end;
end;

procedure TAssignmentWorker.Execute;
var
  Guard: IInterface;
  I: Integer;
begin
  Guard:=Dest.Lua.AcquireLock;
  try
    Ready.SetEvent;
    if StartGate.WaitFor(10000) <> wrSignaled then
      raise ETestFailure.Create('Concurrent assignments did not start.');
    try
      Dest.Assign(Source);
    except
      on ELuaThreadError do Busy:=True;
    end;
  finally
    Guard:=nil;
  end;
  for I:=1 to 100 do
    Dest.Assign(Source);
end;

procedure TSharedLuaWorker.Execute;
var
  I: Integer;
  Access, Nested: IInterface;
begin
  if DestroyState then
  begin
    FreeAndNil(LuaState);
    Exit;
  end;

  if StartGate.WaitFor(10000) <> wrSignaled then
    raise ETestFailure.Create('The Lua workers did not start.');

  for I:=1 to Iterations do
  begin
    if NOT LuaState.ExecuteDirect('hits = hits + shared_delta()') then
      raise ETestFailure.Create('A worker could not execute a script on the shared state.');

    if NOT TLuaClassBlueprint.IsRegistered(LuaState, 'math') OR TLuaClassBlueprint.IsRegistered(LuaState, 'hits') then
      raise ETestFailure.Create('Concurrent global lookups read the wrong stack slot.');

    Access:=LuaState.AcquireLock;
    try
      Nested:=LuaState.AcquireLock;
      Access:=nil;
      try
        LuaStack.PushInteger(I);
        try
          if NOT Coroutine.Execute('coroutine_hits = coroutine_hits + 1') then
            raise ETestFailure.Create('A worker could not execute the shared coroutine.');
          if LuaStack.ToInteger(-1) <> I then
            raise ETestFailure.Create('Another caller changed the stack during a locked transaction.');
        finally
          LuaStack.Pop;
        end;
      finally
        Nested:=nil;
      end;
    finally
      Access:=nil;
    end;
  end;
end;

procedure TErrorHandler.OnScriptLoadError(Name, Message: WideString; Code: Integer; LuaMessage: WideString);
begin
  Inc(LoadCount);
  LastName:=Name;
  LastMessage:=Message;
  LastCode:=Code;
  LastLuaMessage:=LuaMessage;
end;

procedure TErrorHandler.OnScriptExecutionError(Name, Message: WideString; Code: Integer; LuaMessage: WideString);
begin
  Inc(ExecutionCount);
  if Assigned(UnregisterOnError) then
    UnregisterOnError.UnregisterErrorHandler(Self);
  LastName:=Name;
  LastMessage:=Message;
  LastCode:=Code;
  LastLuaMessage:=LuaMessage;
end;

procedure TLuaRegressionSuite.AssertTrue(ACondition: Boolean; const AMessage: string);
begin
  Inc(FAssertionCount);
  if NOT ACondition then
    raise ETestFailure.Create(AMessage);
end;

procedure TLuaRegressionSuite.AssertEqual(const AExpected, AActual, AMessage: string);
begin
  AssertTrue(AExpected = AActual, Format('%s Expected "%s" but got "%s".', [AMessage, AExpected, AActual]));
end;

procedure TLuaRegressionSuite.AssertEqual(AExpected, AActual: Int64; const AMessage: string);
begin
  AssertTrue(
    AExpected = AActual,
    Format('%s Expected %d but got %d.', [AMessage, AExpected, AActual])
  );
end;

procedure TLuaRegressionSuite.AssertEqual(AExpected, AActual: Double; const AMessage: string);
begin
  AssertTrue(
    SameValue(AExpected, AActual, 1E-9),
    Format('%s Expected %.12f but got %.12f.', [AMessage, AExpected, AActual])
  );
end;

procedure TLuaRegressionSuite.AssertEqual(AExpected, AActual: Boolean; const AMessage: string);
begin
  AssertTrue(
    AExpected = AActual,
    Format('%s Expected %s but got %s.', [AMessage, BoolToStr(AExpected, True), BoolToStr(AActual, True)])
  );
end;

procedure TLuaRegressionSuite.RunTest(const AName: string; ATest: TTestProc);
begin
  Write(Format('[RUN ] %s ... ', [AName]));
  ATest;
  Writeln('ok');
end;

procedure TLuaRegressionSuite.SumFunction(Sender: TLua; Args: TLuaArgs; Results: TLuaResults);
begin
  AssertTrue(Args.Check([ltNumber, ltNumber]), 'sum should receive two numbers.');
  Results.PushFloat(Args[0].AsFloat + Args[1].AsFloat);
end;

procedure TLuaRegressionSuite.ReturnNil(Sender: TLua; Args: TLuaArgs; Results: TLuaResults);
begin
  Results.PushNil;
  Results.PushValue(nil);
  Results.PushValue(Args[0]);
end;

procedure TLuaRegressionSuite.RaiseInCallback(Sender: TLua; Args: TLuaArgs; Results: TLuaResults);
begin
  Results.PushInt(17);
  raise Exception.Create(CallbackFailurePrefix + StringOfChar('x', CallbackFailureTailLength));
end;

procedure TLuaRegressionSuite.SharedStateDelta(Sender: TLua; Args: TLuaArgs; Results: TLuaResults);
begin
  Results.PushInt(1);
end;

procedure TLuaRegressionSuite.LibraryJoin(Sender: TLua; Args: TLuaArgs; Results: TLuaResults);
begin
  AssertTrue(Args.Check([ltString, ltString]), 'cfg.join should receive two strings.');
  Results.PushStr(Args[0].AsStr + ':' + Args[1].AsStr);
end;

procedure TLuaRegressionSuite.LibraryJoinReplacement(Sender: TLua; Args: TLuaArgs; Results: TLuaResults);
begin
  AssertTrue(Args.Check([ltString, ltString]), 'cfg.join replacement should receive two strings.');
  Results.PushStr(UpperCase(Args[0].AsStr) + '|' + UpperCase(Args[1].AsStr));
end;

procedure TLuaRegressionSuite.FreeRunningLibrary(Sender: TLua; Args: TLuaArgs; Results: TLuaResults);
begin
  FreeAndNil(FLibraryToFree);
  Results.PushInt(17);
end;

procedure TLuaRegressionSuite.InvokeAttachFromArgs(Sender: TLua; Args: TLuaArgs; Results: TLuaResults);
var
  Invoker: TLuaClassMethodInvoker;
begin
  Invoker:=nil;
  AssertTrue(Args.Check([ltClass, ltClass, ltTable]), 'invoke_attach should receive class, class, table.');
  AssertTrue(Args[0].AsClass.TryInvoke('onAttach', Invoker), 'onAttach should resolve from callback target class.');
  try
    Invoker.Args.PushClass(Args[1].AsClass);
    Invoker.Args.PushStr('runtime_state');
    Invoker.Args.PushValue(Args[2]);
    Results.PushBool(Invoker.Execute);
  finally
    Invoker.Free;
  end;
end;

procedure TLuaRegressionSuite.ProxyLifetimePing(Sender: TLua; Clazz: TLuaClass; Method: TLuaClassMethod; Args: TLuaArgs; Results: TLuaResults);
begin
  Inc(FProxyMethodCount);
  Results.PushStr('pong');
end;

procedure TLuaRegressionSuite.ProxyLifetimeRelease(Sender: TLua; Clazz: TLuaClass; var UserClass: TObject);
begin
  Inc(FProxyReleaseCount);
end;

procedure TLuaRegressionSuite.BaseSpeak(Sender: TLua; Clazz: TLuaClass; Method: TLuaClassMethod; Args: TLuaArgs; Results: TLuaResults);
begin
  Inc(FBaseSpeakCount);
  Results.PushStr('base');
end;

procedure TLuaRegressionSuite.RaiseInConstruction(Sender: TLua; Blueprint: TLuaClassBlueprint; Args: TLuaArgs; var UserClass: TObject; var Allow: Boolean);
begin
  raise Exception.Create('Delphi constructor probe');
end;

procedure TLuaRegressionSuite.GreeterConstruct(Sender: TLua; Blueprint: TLuaClassBlueprint; Args: TLuaArgs; var UserClass: TObject; var Allow: Boolean);
begin
  FConstructed:=True;
end;

procedure TLuaRegressionSuite.GreeterDescribe(Sender: TLua; Clazz: TLuaClass; Method: TLuaClassMethod; Args: TLuaArgs; Results: TLuaResults);
begin
  Results.PushStr('Hello, ' + FStoredName);
end;

procedure TLuaRegressionSuite.GreeterNameGet(Sender: TLua; Clazz: TLuaClass; Prop: TLuaClassProperty; Value: TLuaValue);
begin
  Value.AsStr:=FStoredName;
end;

procedure TLuaRegressionSuite.GreeterNameSet(Sender: TLua; Clazz: TLuaClass; Prop: TLuaClassProperty; Value: TLuaValue);
begin
  FStoredName:=Value.AsStr;
end;

procedure TLuaRegressionSuite.TestGlobalsAndExecuteDirect;
var
  LuaState: TLua;
begin
  LuaState:=TLua.Create;
  try
    AssertTrue(LuaState.ExecuteText('assert(table.concat("") == "")'), 'The Lua runtime should accept strings with their built-in length in table.concat.');

    LuaState.Globals['answer']:=41;
    AssertEqual(41, VarAsType(LuaState.Globals['answer'], varInt64), 'Initial global round-trip failed.');

    AssertTrue(
      LuaState.ExecuteDirect('answer = answer + 1'),
      'ExecuteDirect should succeed for a valid script.'
    );

    AssertEqual(42, VarAsType(LuaState.Globals['answer'], varInt64), 'Lua should update Delphi-managed globals.');
  finally
    LuaState.Free;
  end;
end;

procedure TLuaRegressionSuite.TestRegisteredFunction;
var
  LuaState: TLua;
begin
  LuaState:=TLua.Create;
  try
    LuaState.RegisterMethod('sum', SumFunction);

    AssertTrue(
      LuaState.ExecuteDirect('sum_result = sum(2.5, 3.25)'),
      'Lua callback execution should succeed.'
    );

    AssertEqual(
      5.75,
      VarAsType(LuaState.Globals['sum_result'], varDouble),
      'Registered Delphi function returned an unexpected result.'
    );
  finally
    LuaState.Free;
  end;
end;

procedure TLuaRegressionSuite.TestNilResults;
var
  LuaState: TLua;
begin
  LuaState:=TLua.Create;
  try
    LuaState.RegisterMethod('return_nil', ReturnNil);
    LuaState.Stack.PushPointer(nil);
    LuaState.Stack.SetGlobal('null_pointer');

    AssertTrue(
      LuaState.ExecuteDirect(
        'local r = table.pack(return_nil(null_pointer)); ' +
        'assert(r.n == 3); ' +
        'assert(r[1] == nil and not r[1]); ' +
        'assert(r[2] == nil and not r[2]); ' +
        'assert(type(r[3]) == "userdata" and r[3] == null_pointer and r[3])'
      ),
      'Callback nil results should be falsey and remain distinct from a null pointer.'
    );
  finally
    LuaState.Free;
  end;
end;

procedure TLuaRegressionSuite.TestDelphiCallbackException;
var
  LuaState: TLua;
  Lib: TLuaLibrary;
  Blueprint: TLuaClassBlueprint;
  StackTop: Integer;
  Expected: String;
begin
  LuaState:=TLua.Create;
  try
    Expected:=CallbackFailurePrefix + StringOfChar('x', CallbackFailureTailLength);
    LuaState.RegisterMethod('raise_in_callback', RaiseInCallback);
    Lib:=LuaState.NewLibrary('audit');
    Lib.AddFunction('fail', RaiseInCallback);
    Lib.Register;

    StackTop:=LuaState.Stack.Top;
    LuaState.ScriptText:=
      'local r = table.pack(pcall(audit.fail)); ' +
      'assert(r.n == 2 and r[1] == false); ' +
      'assert(r[2] == "Delphi callback probe, 100%: " .. string.rep("x", 4096))';
    AssertTrue(LuaState.Execute, 'Lua pcall should catch a Delphi library callback exception.');
    AssertEqual(StackTop, LuaState.Stack.Top, 'A caught callback error must leave the caller stack balanced.');

    LuaState.ScriptText:='raise_in_callback(); script_continued = true';
    AssertTrue(NOT LuaState.Execute, 'An uncaught callback exception should stop the script.');
    AssertEqual(LUA_ERRRUN, LuaState.LastErrorCode, 'A callback exception should be a Lua runtime error.');
    AssertEqual(Expected, LuaState.LastErrorLuaMessage, 'The Delphi exception message should reach the Lua caller.');
    AssertEqual(StackTop, LuaState.Stack.Top, 'An uncaught callback error must leave the caller stack balanced.');

    LuaState.ScriptText:='assert(script_continued == nil); assert(pcall(function() return 42 end))';
    AssertTrue(LuaState.Execute, 'The same Lua state should remain usable after the callback error.');
    AssertEqual(StackTop, LuaState.Stack.Top, 'The recovery script should leave the caller stack balanced.');

    AssertTrue(NOT LuaState.ExecuteText('audit.fail()'), 'A callback on a temporary coroutine should raise a Lua error.');
    AssertEqual(Expected, LuaState.LastErrorLuaMessage, 'A temporary coroutine should preserve the callback error.');
    AssertTrue(LuaState.ExecuteText('assert(6 * 7 == 42)'), 'The state should remain usable after a coroutine callback error.');

    FProxyReleaseCount:=0;
    Blueprint:=LuaState.NewClass('FailingClass');
    Blueprint.OnConstruction:=RaiseInConstruction;
    Blueprint.OnRelease:=ProxyLifetimeRelease;
    Blueprint.Register;
    AssertTrue(
      LuaState.ExecuteText('local ok, msg = pcall(FailingClass.new, FailingClass); assert(not ok and msg == "Delphi constructor probe")'),
      'Lua pcall should catch a Delphi construction exception.'
    );
  finally
    LuaState.Free;
  end;
  AssertEqual(0, FProxyReleaseCount, 'A failed construction must leave no proxy to release.');
end;

procedure TLuaRegressionSuite.TestCallbackFinalizerLifetime;
var
  LuaState: TLua;
  Context: TCallbackCloseContext;
begin
  LuaState:=nil;
  Context.OtherState:=nil;
  Context.Status:=LUA_ERRRUN;
  Context.RegisteredSum:=0;
  try
    LuaState:=TLua.Create;
    Context.OtherState:=TLua.Create;
    LuaState.NewClass('ShutdownClass').Register;
    LuaState.RegisterMethod('shutdown_sum', SumFunction);
    Context.OtherState.NewClass('OtherClass').Register;

    lua_pushlightuserdata(LuaState.State, @Context);
    lua_pushcclosure(LuaState.State, CloseOtherStateDuringFinalizer, 1);
    lua_setglobal(LuaState.State, 'close_other_state');

    AssertTrue(
      LuaState.ExecuteDirect(
        'deferred_gc = debug.getregistry().ShutdownClass.__gc; ' +
        'assert(type(deferred_gc) == "function"); ' +
        'finalized = setmetatable({}, {__gc = close_other_state})'
      ),
      'Failed to register the Lua shutdown finalizer.'
    );

    FreeAndNil(LuaState);
    AssertEqual(LUA_OK, Context.Status, 'A callback must remain callable while its Lua state is closing.');
    AssertEqual(3.75, Context.RegisteredSum, 'A registered callback must run during Lua shutdown.');
  finally
    LuaState.Free;
    Context.OtherState.Free;
  end;
end;

procedure TLuaRegressionSuite.TestIntroduceFunction;
var
  LuaState: TLua;
  Func: TLuaFunction;
begin
  LuaState:=TLua.Create;
  try
    AssertTrue(
      LuaState.ExecuteDirect('function greet(name) return true, "Hello, " .. name end'),
      'Test function declaration failed.'
    );

    AssertTrue(LuaState.IntroduceFunction('greet'), 'First IntroduceFunction call should succeed.');
    AssertTrue(NOT LuaState.IntroduceFunction('greet'), 'Second IntroduceFunction call should report the cached function.');

    Func:=LuaState.Functions['greet'];
    AssertTrue(Assigned(Func), 'Introduced function should be accessible through TLua.Functions.');

    Func.Args.Clear;
    Func.Args.PushStr('Delphi');
    AssertTrue(Func.Execute, 'TLuaFunction.Execute should succeed.');
    AssertTrue(Func.Results.Check([ltBoolean, ltString], True), 'Unexpected function result signature.');
    AssertEqual(True, Func.Results[0].AsBool, 'Unexpected first function result.');
    AssertEqual('Hello, Delphi', Func.Results[1].AsStr, 'Unexpected second function result.');
  finally
    LuaState.Free;
  end;
end;

procedure TLuaRegressionSuite.TestTables;
var
  LuaState: TLua;
  Table: TLuaTable;
begin
  LuaState:=TLua.Create;
  try
    Table:=LuaState.NewTable('settings');
    try
      Table.Add('name', 'TLua');
      Table.Add('enabled', True);
      Table.Add('retries', 3);
    finally
      Table.Free;
    end;

    Table:=LuaState.Tables['settings'];
    try
      AssertTrue(Assigned(Table), 'Expected to retrieve the table from globals.');
      AssertEqual('TLua', Table.AsStr['name'], 'Unexpected string value in table.');
      AssertEqual(True, Table.AsBool['enabled'], 'Unexpected boolean value in table.');
      AssertEqual(3, Table.AsInt['retries'], 'Unexpected integer value in table.');
    finally
      Table.Free;
    end;
  finally
    LuaState.Free;
  end;
end;

procedure TLuaRegressionSuite.TestLibraries;
var
  LuaState: TLua;
  Lib: TLuaLibrary;
begin
  LuaState:=TLua.Create;
  try
    Lib:=LuaState.NewLibrary('cfg');
    Lib.AddConstant('MODE', 'test');
    Lib.AddConstant('MODE', 'prod');
    Lib.AddConstant('RETRIES', 2);
    Lib.AddFunction('join', LibraryJoin);
    Lib.AddFunction('free', FreeRunningLibrary);
    Lib.Register;
    AssertTrue(LuaState.ExecuteDirect('cached_join = cfg.join'), 'Lua should be able to cache the original callback.');
    Lib.AddFunction('join', LibraryJoinReplacement);
    Lib.Register;

    AssertTrue(
      LuaState.ExecuteDirect(
        'library_mode = cfg.MODE ' +
        'library_retries = cfg.RETRIES ' +
        'library_join = cfg.join("left", "right")'
      ),
      'Library-backed script should execute successfully.'
    );

    AssertEqual('prod', VarToStr(LuaState.Globals['library_mode']), 'Unexpected library constant value.');
    AssertEqual(2, VarAsType(LuaState.Globals['library_retries'], varInt64), 'Unexpected numeric library constant.');
    AssertEqual('LEFT|RIGHT', VarToStr(LuaState.Globals['library_join']), 'Unexpected library function result.');

    AssertTrue(
      LuaState.ExecuteDirect('assert(cached_join("left", "right") == "left:right")'),
      'An existing Lua function reference should still call its original callback.'
    );

    FLibraryToFree:=Lib;
    AssertTrue(LuaState.ExecuteDirect('assert(cfg.free() == 17)'), 'Retiring a running callback should let it finish.');
    AssertTrue(
      LuaState.ExecuteDirect('assert(cached_join() == nil and cfg.join() == nil and cfg.MODE == nil)'),
      'Callbacks from a destroyed library should return no values.'
    );
  finally
    LuaState.Free;
  end;
end;

procedure TLuaRegressionSuite.TestThreads;
var
  LuaState: TLua;
  Thread: TLuaThread;
begin
  LuaState:=TLua.Create;
  try
    Thread:=LuaState.NewThread;
    try
      AssertTrue(
        Thread.Execute('thread_answer = 6 * 7'),
        'Thread execution should succeed.'
      );

      AssertEqual(42, VarAsType(LuaState.Globals['thread_answer'], varInt64), 'Thread did not update the shared Lua state.');
      AssertEqual(0, Thread.Stack.Top, 'Thread stack should be clear after successful execution.');

      AssertTrue(
        Thread.Execute('return 1, 2, 3'),
        'Thread should handle return values without leaking stack entries.'
      );

      AssertEqual(0, Thread.Stack.Top, 'Thread stack should be clear after returned values are discarded.');

      AssertTrue(
        NOT Thread.Execute('error("thread-fail")'),
        'Thread runtime error should be reported as failure.'
      );

      AssertTrue(Thread.LastErrorCode <> LUA_OK, 'Thread error code should be populated after failure.');
      AssertTrue(Pos('<thread>', Thread.LastErrorName) > 0, 'Thread error name should include the thread context.');
      AssertEqual('Runtime error', Thread.LastErrorCategory, 'Thread error category should be captured.');
      AssertTrue(Pos('thread-fail', Thread.LastErrorMessage) > 0, 'Thread error message should include the Lua failure text.');
      AssertTrue(Pos('thread-fail', Thread.LastErrorLuaMessage) > 0, 'Thread should expose the Lua error text explicitly.');
      AssertEqual(0, Thread.Stack.Top, 'Thread stack should be clear after failed execution.');
      AssertEqual('Runtime error', LuaState.LastErrorMessage, 'TLua should expose the thread error category.');
      AssertTrue(Pos('thread-fail', LuaState.LastErrorLuaMessage) > 0, 'TLua should retain the thread Lua error text.');
    finally
      Thread.Free;
    end;
  finally
    LuaState.Free;
  end;
end;

procedure TLuaRegressionSuite.TestErrorHandling;
var
  LuaState: TLua;
  Handler: TErrorHandler;
begin
  LuaState:=TLua.Create;
  Handler:=TErrorHandler.Create;
  try
    LuaState.ScriptName:='ErrorSuite';
    LuaState.RegisterErrorHandler(Handler);

    LuaState.ScriptText:='function broken(';
    AssertTrue(NOT LuaState.Execute, 'Invalid source should fail during load.');
    AssertEqual(1, Handler.LoadCount, 'Load error handler should be called once.');
    AssertEqual('ErrorSuite', LuaState.LastErrorName, 'Last error name should reflect the script context.');
    AssertEqual('Syntax error during precompilation', LuaState.LastErrorMessage, 'Unexpected load error category.');
    AssertTrue(LuaState.LastErrorCode <> LUA_OK, 'Load error code should be set.');
    AssertTrue(LuaState.LastErrorLuaMessage <> '', 'Load error should preserve the Lua message.');

    AssertTrue(NOT LuaState.ExecuteText('error("direct-fail")'), 'ExecuteText runtime error should fail.');
    AssertEqual(1, Handler.ExecutionCount, 'ExecuteDirect should notify the execution error handler.');
    AssertEqual('ErrorSuite', LuaState.LastErrorName, 'ExecuteDirect should reuse the script name when present.');
    AssertEqual('Runtime error', LuaState.LastErrorMessage, 'Unexpected direct execution error category.');
    AssertTrue(Pos('direct-fail', LuaState.LastErrorLuaMessage) > 0, 'Direct execution Lua error text was not preserved.');

    LuaState.ScriptText:='error("execute-fail")';
    AssertTrue(NOT LuaState.Execute, 'Runtime source should fail during execution.');
    AssertEqual(2, Handler.ExecutionCount, 'Script execution errors should be tracked separately from load errors.');
    AssertTrue(Pos('execute-fail', Handler.LastLuaMessage) > 0, 'Error handler should receive the Lua execution message.');
  finally
    LuaState.UnregisterErrorHandler(Handler);
    LuaState.Free;
  end;
end;

procedure TLuaRegressionSuite.TestSharedStateAccess;
const
  WorkerCount = 8;
  IterationsPerWorker = 200;
var
  LuaState: TLua;
  Coroutine: TLuaThread;
  LuaStack, CoroutineStack: TLuaStack;
  Workers: Array[1..WorkerCount] of TSharedLuaWorker;
  Worker: TSharedLuaWorker;
  StartGate: TEvent;
  I: Integer;
begin
  FillChar(Workers, SizeOf(Workers), 0);
  LuaState:=nil;
  Coroutine:=nil;
  StartGate:=TEvent.Create(nil, True, False, '');
  try
    LuaState:=TLua.Create;
    LuaStack:=LuaState.Stack;
    Coroutine:=LuaState.NewThread;
    CoroutineStack:=Coroutine.Stack;
    LuaState.RegisterMethod('shared_delta', SharedStateDelta);
    LuaState.RegisterMethod('fail_before_workers', RaiseInCallback);
    AssertTrue(LuaState.ExecuteDirect('hits = 0; coroutine_hits = 0'), 'The shared state should initialize.');
    AssertTrue(NOT LuaState.ExecuteDirect('fail_before_workers()'), 'A failed callback must release the state lock.');

    for I:=Low(Workers) to High(Workers) do
    begin
      Workers[I]:=TSharedLuaWorker.Create(True);
      Workers[I].LuaState:=LuaState;
      Workers[I].LuaStack:=LuaStack;
      Workers[I].Coroutine:=Coroutine;
      Workers[I].StartGate:=StartGate;
      Workers[I].Iterations:=IterationsPerWorker;
      Workers[I].Start;
    end;
    StartGate.SetEvent;

    for Worker in Workers do
      Worker.WaitFor;
    for Worker in Workers do
      if Assigned(Worker.FatalException) then
        raise ETestFailure.Create(Exception(Worker.FatalException).Message);

    AssertEqual(WorkerCount * IterationsPerWorker, VarAsType(LuaState.Globals['hits'], varInt64), 'Shared script calls should serialize.');
    AssertEqual(WorkerCount * IterationsPerWorker, VarAsType(LuaState.Globals['coroutine_hits'], varInt64), 'Coroutines must share the root state lock.');
    AssertEqual(0, LuaStack.Top, 'Locked stack transactions should leave the stack balanced.');

    lua_pushlightuserdata(LuaState.State, LuaState);
    lua_pushcclosure(LuaState.State, RejectClosingActiveState, 1);
    lua_setglobal(LuaState.State, 'reject_close');
    AssertTrue(LuaState.ExecuteDirect('assert(reject_close())'), 'An executing Lua state should reject reentrant shutdown.');

    Worker:=TSharedLuaWorker.Create(True);
    try
      Worker.LuaState:=LuaState;
      Worker.DestroyState:=True;
      Worker.Start;
      Worker.WaitFor;
      LuaState:=Worker.LuaState;
      if Assigned(Worker.FatalException) then
        raise ETestFailure.Create(Exception(Worker.FatalException).Message);
    finally
      Worker.Free;
    end;

    try
      Coroutine.Execute('return 42');
      AssertTrue(False, 'A coroutine must be unusable after closing its owner.');
    except
      on ELuaThreadError do ;
    end;

    try
      CoroutineStack.Top;
      AssertTrue(False, 'A cached coroutine stack must be unusable after closing its owner.');
    except
      on ELuaThreadError do ;
    end;
  finally
    StartGate.SetEvent;
    for Worker in Workers do
      Worker.Free;
    Coroutine.Free;
    LuaState.Free;
    StartGate.Free;
  end;
end;

procedure TLuaRegressionSuite.TestValueAssignment;
var
  Source, Dest: TLua;
  SourceValue, DestValue, TableValue, FuncValue, ThreadValue: TLuaValue;
  Fetch: TLuaFunction;
begin
  Source:=TLua.Create;
  try
    Dest:=TLua.Create;
    try
      SourceValue:=Source.NewValue('before');
      DestValue:=Dest.NewValue(0);
      DestValue.Assign(SourceValue);
      SourceValue.AsStr:='after';
      AssertTrue(DestValue.Lua = Dest, 'Assignment must keep the original destination runtime.');
      AssertEqual('before', DestValue.AsStr, 'Scalar assignments must be independent.');
      SourceValue.AsPtr:=nil;
      DestValue.Assign(SourceValue);
      AssertTrue(DestValue.IsPtr AND (DestValue.AsPtr = nil), 'A null light userdata must retain its type across runtimes.');
      SourceValue.SetNil;
      DestValue.Assign(SourceValue);
      AssertTrue(DestValue.Typ = ltNil, 'Lua nil must survive assignment.');
      SourceValue.SetClear;
      DestValue.Assign(SourceValue);
      AssertTrue(DestValue.Typ = ltNone, 'An unset value must survive assignment.');

      AssertTrue(Source.ExecuteText('function fetch() return {answer=42}, function() return 7 end, coroutine.create(function() end) end'),
        'The source values should initialize.');
      AssertTrue(Source.IntroduceFunction('fetch'), 'The source function should be available.');
      Fetch:=Source.Functions['fetch'];
      AssertTrue(Fetch.Execute, 'The source function should return all three complex values.');
      TableValue:=Source.NewValue(0);
      FuncValue:=Source.NewValue(0);
      ThreadValue:=Source.NewValue(0);
      TableValue.Assign(Fetch.Results[0]);
      FuncValue.Assign(Fetch.Results[1]);
      ThreadValue.Assign(Fetch.Results[2]);
      TableValue.Assign(TableValue);
      AssertTrue(TableValue.AsTable <> Fetch.Results[0].AsTable, 'Assigned tables need independent Delphi wrappers.');
      AssertTrue(FuncValue.AsFunc <> Fetch.Results[1].AsFunc, 'Assigned functions need independent Delphi wrappers.');
      AssertTrue(ThreadValue.Compare(Fetch.Results[2], coEqual), 'Assignment should retain Lua coroutine identity.');
      Fetch.Results[0].SetClear;
      Fetch.Results[1].SetClear;
      Fetch.Results[2].SetClear;
      AssertEqual(42, TableValue.AsTable.AsInt['answer'], 'Clearing the source must leave the assigned table usable.');
      AssertTrue(FuncValue.AsFunc.Execute, 'Clearing the source must leave the assigned function callable.');
      AssertEqual(7, FuncValue.AsFunc.Results[0].AsInt, 'Assigned function returned an unexpected value.');
      ThreadValue.SetGlobal('assigned_thread');
      AssertTrue(Source.ExecuteText('assert(type(assigned_thread) == "thread")'), 'The assigned coroutine must remain live.');

      DestValue.AsInt:=31;
      try
        DestValue.Assign(TableValue);
        AssertTrue(False, 'An unrelated runtime must reject a table assignment.');
      except
        on ELuaException do ;
      end;
      AssertEqual(31, DestValue.AsInt, 'Rejecting a transfer must preserve the destination.');
      AssertEqual(0, Source.Stack.Top, 'Assignment must balance the source stack.');
      AssertEqual(0, Dest.Stack.Top, 'Assignment must balance the destination stack.');
    finally
      Dest.Free;
    end;
  finally
    Source.Free;
  end;
end;

procedure TLuaRegressionSuite.TestConcurrentAssignment;
var
  States: Array[0..1] of TLua;
  Values: Array[0..1] of TLuaValue;
  Workers: Array[0..1] of TAssignmentWorker;
  Ready: Array[0..1] of TEvent;
  StartGate: TEvent;
  I: Integer;
begin
  FillChar(States, SizeOf(States), 0);
  FillChar(Workers, SizeOf(Workers), 0);
  FillChar(Ready, SizeOf(Ready), 0);
  StartGate:=TEvent.Create(nil, True, False, '');
  try
    for I:=0 to 1 do
    begin
      States[I]:=TLua.Create;
      Values[I]:=States[I].NewValue(I);
      Ready[I]:=TEvent.Create(nil, True, False, '');
    end;
    for I:=0 to 1 do
    begin
      Workers[I]:=TAssignmentWorker.Create(True);
      Workers[I].Source:=Values[1-I];
      Workers[I].Dest:=Values[I];
      Workers[I].Ready:=Ready[I];
      Workers[I].StartGate:=StartGate;
      Workers[I].Start;
    end;

    for I:=0 to 1 do
      AssertTrue(Ready[I].WaitFor(10000) = wrSignaled, 'Each worker must hold its destination lock before transferring.');
    StartGate.SetEvent;
    for I:=0 to 1 do
    begin
      Workers[I].WaitFor;
      if Assigned(Workers[I].FatalException) then
        raise ETestFailure.Create(Exception(Workers[I].FatalException).Message);
      AssertTrue(Values[I].Lua = States[I], 'Concurrent assignment must preserve state ownership.');
    end;
    AssertTrue(Workers[0].Busy OR Workers[1].Busy, 'A transfer must break the wait cycle between nested scopes.');
    for I:=0 to 1 do
      AssertTrue((Values[I].AsInt = 0) OR (Values[I].AsInt = 1), 'Concurrent assignments must copy an intact source value.');
  finally
    StartGate.SetEvent;
    for I:=0 to 1 do
      Workers[I].Free;
    for I:=0 to 1 do
    begin
      Ready[I].Free;
      States[I].Free;
    end;
    StartGate.Free;
  end;
end;

procedure TLuaRegressionSuite.TestExternalViews;
var
  Raw, Co: TLuaState;
  Root, AliasView, CoroutineView, Other: TLua;
  Table: TLuaTable;
  Value, Copied: TLuaValue;
  Outer, Nested: IInterface;
  RefId: Integer;
begin
  Raw:=luaL_newstate;
  Root:=nil;
  AliasView:=nil;
  CoroutineView:=nil;
  Other:=nil;
  try
    luaL_openlibs(Raw);
    Co:=lua_newthread(Raw); // Keep the coroutine rooted on the external stack.
    Root:=TLua.Volatile(Raw);
    AliasView:=TLua.Acquire(Raw);
    CoroutineView:=TLua.Volatile(Co);
    Other:=TLua.Create;
    Outer:=Root.AcquireLock;
    try
      Nested:=AliasView.AcquireLock;
      AssertTrue(Outer = Nested, 'Views of an externally owned state must enter the same lock.');
      Nested:=CoroutineView.AcquireLock;
      AssertTrue(Outer = Nested, 'External coroutines must share the runtime lock.');
    finally
      Nested:=nil;
      Outer:=nil;
    end;

    Table:=CoroutineView.NewTable;
    Table.Add('answer', 42);
    CoroutineView.Stack.PushInteger(17);
    Root.Stack.PushInteger(19);
    Root.Tables['alias_table']:=Table;
    AssertEqual(19, Root.Stack.ToInteger(-1), 'SetTables must preserve the destination stack.');
    AssertEqual(17, CoroutineView.Stack.ToInteger(-1), 'SetTables must preserve the source stack.');
    AssertTrue(Root.ExecuteText('assert(alias_table.answer == 42)'), 'SetTables must transfer the actual table.');
    Value:=CoroutineView.NewValue(0);
    Value.AsTable:=Table;
    Copied:=Root.NewValue(0);
    Copied.Assign(Value);
    AssertTrue(Copied.Compare(Value, coEqual), 'Coroutine assignments must preserve table identity.');
    RefId:=Value.CopyToRef;
    FreeAndNil(CoroutineView);
    Root.PushAndUnref(RefId);
    AssertTrue(Root.Stack.IsTable(-1), 'A reference must survive closing the external view that created it.');
    Root.Stack.Pop;
    try
      Other.Tables['foreign']:=Copied.AsTable;
      AssertTrue(False, 'SetTables must reject an unrelated table.');
    except
      on ELuaException do ;
    end;
    AssertEqual(0, Other.Stack.Top, 'Rejecting a foreign table must preserve the destination stack.');
    AssertEqual(19, Root.Stack.ToInteger(-1), 'Rejecting a foreign table must preserve the source stack.');
    AssertEqual(17, lua_tointeger(Co, -1), 'Closing a borrowed view must balance its coroutine stack.');
  finally
    Other.Free;
    CoroutineView.Free;
    AliasView.Free;
    Root.Free;
    lua_close(Raw);
  end;
end;

procedure TLuaRegressionSuite.RejectNativeShutdown(Sender: TLua; Clazz: TLuaClass; Method: TLuaClassMethod; Args: TLuaArgs; Results: TLuaResults);
begin
  try
    Sender.Free;
  except
    on ELuaThreadError do Results.PushBool(True);
  end;
end;

procedure TLuaRegressionSuite.TestIndependentReferences;
const
  WorkerCount = 8;
var
  Workers: Array[1..WorkerCount] of TReferenceWorker;
  Worker: TReferenceWorker;
  StartGate: TEvent;
  I: Integer;
begin
  FillChar(Workers, SizeOf(Workers), 0);
  StartGate:=TEvent.Create(nil, True, False, '');
  try
    for I:=Low(Workers) to High(Workers) do
    begin
      Workers[I]:=TReferenceWorker.Create(True);
      Workers[I].StartGate:=StartGate;
      Workers[I].Start;
    end;
    StartGate.SetEvent;

    for Worker in Workers do
      Worker.WaitFor;

    for Worker in Workers do
    begin
      if Assigned(Worker.FatalException) then
        raise ETestFailure.Create(Exception(Worker.FatalException).Message);
    end;
  finally
    StartGate.SetEvent;
    for Worker in Workers do
      Worker.Free;
    StartGate.Free;
  end;
end;

procedure TLuaRegressionSuite.TestErrorHandlerUnregister;
var
  LuaState: TLua;
  First, Second: TErrorHandler;
  KeepFirst, KeepSecond: ILuaErrorHandler;
begin
  LuaState:=TLua.Create;
  try
    First:=TErrorHandler.Create;
    KeepFirst:=First;
    First.UnregisterOnError:=LuaState;
    Second:=TErrorHandler.Create;
    KeepSecond:=Second;
    LuaState.RegisterErrorHandler(KeepFirst);
    LuaState.RegisterErrorHandler(KeepSecond);

    AssertTrue(NOT LuaState.ExecuteDirect('error("first")'), 'Lua should report the first script error.');
    AssertEqual(1, First.ExecutionCount, 'The first handler should have removed itself.');
    AssertEqual(1, Second.ExecutionCount, 'The second handler should still receive the first error.');

    AssertTrue(NOT LuaState.ExecuteDirect('error("second")'), 'Lua should report the second script error.');
    AssertEqual(1, First.ExecutionCount, 'An unregistered handler should receive no further errors.');
    AssertEqual(2, Second.ExecutionCount, 'The second handler should receive both errors.');
  finally
    LuaState.Free;
  end;
end;

procedure TLuaRegressionSuite.TestMultibyteScriptText;
var
  LuaState: TLua;
  PreviousCodePage: Word;
begin
  LuaState:=nil;
  PreviousCodePage:=DefaultSystemCodePage;
  SetMultiByteConversionCodePage(65001);
  try
    LuaState:=TLua.Create;
    LuaState.ScriptText:=
      'local text = "test' + #$6D4B + #$8BD5 + '"' + sLineBreak +
      'multibyte_string_value = "abc"';
    AssertTrue(LuaState.Execute, 'Script text with multibyte string characters should execute successfully.');
    AssertEqual('abc', VarToStr(LuaState.Globals['multibyte_string_value']), 'Multibyte string script was truncated.');

    LuaState.ScriptText:=
      '-- ' + #$6D4B + #$8BD5 + sLineBreak +
      'multibyte_comment_value = "def"';
    AssertTrue(LuaState.Execute, 'Script text with multibyte comment characters should execute successfully.');
    AssertEqual('def', VarToStr(LuaState.Globals['multibyte_comment_value']), 'Multibyte comment script was truncated.');
  finally
    LuaState.Free;
    SetMultiByteConversionCodePage(PreviousCodePage);
  end;
end;

procedure TLuaRegressionSuite.TestLoadSource;
var
  LuaState: TLua;
  TempFile: string;
  MissingFile: string;
begin
  LuaState:=TLua.Create;
  TempFile:=TempFilePath('tlua-loadsource-test.lua');
  MissingFile:=TempFilePath('tlua-loadsource-missing.lua');

  try
    WriteAllText(TempFile, 'loaded_value = 314');

    AssertTrue(LuaState.LoadFromFile(TempFile), 'LoadFromFile should accept an existing script file.');
    AssertEqual('tlua-loadsource-test.lua', LuaState.ScriptName, 'LoadSource should derive ScriptName from the file name.');
    AssertEqual('', LuaState.LastErrorMessage, 'Successful LoadSource should leave no last error message.');
    AssertTrue(Pos('loaded_value = 314', LuaState.ScriptText) > 0, 'ScriptText should mirror the loaded file contents.');
    AssertTrue(LuaState.Execute, 'Loaded script should execute successfully.');
    AssertEqual(314, VarAsType(LuaState.Globals['loaded_value'], varInt64), 'Loaded script did not execute as expected.');

    if FileExistsCompat(MissingFile) then
      DeleteFileCompat(MissingFile);

    AssertTrue(NOT LuaState.LoadFromFile(MissingFile), 'LoadFromFile should fail for a missing file.');
    AssertEqual(LUA_ERRFILE, LuaState.LastErrorCode, 'Missing file should map to LUA_ERRFILE.');
    AssertEqual('Script file not found', LuaState.LastErrorMessage, 'Unexpected missing-file error message.');
    AssertTrue(Pos('tlua-loadsource-missing.lua', LuaState.LastErrorName) > 0, 'Missing file name should be preserved.');
  finally
    if FileExistsCompat(TempFile) then
      DeleteFileCompat(TempFile);
    LuaState.Free;
  end;
end;

procedure TLuaRegressionSuite.TestInheritance;
var
  LuaState: TLua;
  Blueprint: TLuaClassBlueprint;
  ChildBlueprint: TLuaClassBlueprint;
  ChildInstance: TLuaClass;
  Invoker: TLuaClassMethodInvoker;
  MethodType: TLuaCallType;
begin
  LuaState:=TLua.Create;
  try
    FBaseSpeakCount:=0;
    Blueprint:=LuaState.NewClass('BaseGreeter');
    Blueprint.AddMethod('speak', BaseSpeak);
    Blueprint.Register;
    ChildBlueprint:=Blueprint.Inherit('ChildGreeter');
    ChildBlueprint.Register;

    AssertTrue(
      LuaState.ExecuteDirect(
        'function ChildGreeter:speak() ' +
        '  local explicit = inherited(self, "speak") ' +
        '  local implicit = self:inherited("speak") ' +
        '  return explicit .. "|" .. implicit ' +
        'end ' +
        'local c = ChildGreeter:new() ' +
        'inherit_message = c:speak()'
      ),
      'Inheritance helper script should execute successfully. ' +
      LuaState.LastErrorMessage + ' / ' + LuaState.LastErrorLuaMessage
    );

    AssertEqual('base|base', VarToStr(LuaState.Globals['inherit_message']), 'Inherited helper calls should return the parent result.');
    AssertEqual(2, FBaseSpeakCount, 'Both inherited helper forms should invoke the parent method.');

    ChildInstance:=ChildBlueprint.Construct;
    try
      AssertTrue(Assigned(ChildInstance), 'Native code should be able to construct the Lua child blueprint.');
      AssertTrue(ChildInstance.HasMethod('speak'), 'HasMethod should report Lua-defined child methods.');
      AssertTrue(ChildInstance.HasLuaMethod('speak'), 'HasLuaMethod should report Lua-defined child methods.');
      AssertTrue(NOT ChildInstance.HasNativeMethod('speak'), 'HasNativeMethod should stay false for Lua-defined child methods.');
      AssertTrue(ChildInstance.TryGetMethodType('speak', MethodType), 'TryGetMethodType should resolve Lua-defined child methods.');
      AssertTrue(MethodType = mtLua, 'Lua-defined child methods should report mtLua.');
      AssertTrue(NOT ChildInstance.TryGetMethodType('missing', MethodType), 'TryGetMethodType should fail for unknown methods.');
      AssertTrue(ChildInstance.Methods['speak'] = nil, 'Methods[] should remain native-only for compatibility.');
      AssertTrue(ChildInstance.TryInvoke('speak', Invoker), 'TryInvoke should resolve Lua-defined child methods.');
      try
        AssertTrue(Invoker.Execute, 'Lua-defined child method invoker should execute successfully.');
        AssertTrue(Invoker.Results.Count > 0, 'Lua-defined child method should return a result.');
        AssertEqual('base|base', Invoker.Results[0].AsStr, 'Native invocation of Lua-defined child method returned the wrong result.');
      finally
        Invoker.Free;
      end;
    finally
      ChildInstance.Free;
    end;
  finally
    LuaState.Free;
  end;
end;

procedure TLuaRegressionSuite.TestCallbackArgTableInvoke;
var
  LuaState: TLua;
  BaseBlueprint: TLuaClassBlueprint;
  EntityBlueprint: TLuaClassBlueprint;
  ExecuteOk: Boolean;
begin
  LuaState:=TLua.Create;
  try
    BaseBlueprint:=LuaState.NewClass('BaseComponent');
    BaseBlueprint.Register;

    EntityBlueprint:=LuaState.NewClass('EntityProxy');
    EntityBlueprint.Register;

    LuaState.RegisterMethod('invoke_attach', InvokeAttachFromArgs);

    ExecuteOk:=LuaState.ExecuteDirect(
      'RuntimeState = class(BaseComponent) ' +
      'function RuntimeState:onAttach(entity, name, props) ' +
      '  callback_attached_name = name ' +
      '  callback_attached_label = props.label ' +
      'end ' +
      'local instance = RuntimeState:new() ' +
      'local entity = EntityProxy:new() ' +
      'callback_ok = invoke_attach(instance, entity, { label = "player_hp" })'
    );

    AssertTrue(
      ExecuteOk,
      Format(
        'Callback arg-table invoke should execute successfully. code=%d name="%s" message="%s" lua="%s"',
        [
          LuaState.LastErrorCode,
          LuaState.LastErrorName,
          LuaState.LastErrorMessage,
          LuaState.LastErrorLuaMessage
        ]
      )
    );

    AssertEqual(
      True,
      VarAsType(LuaState.Globals['callback_ok'], varBoolean),
      'Callback arg-table invoke should report success.'
    );
    AssertEqual(
      'runtime_state',
      VarToStr(LuaState.Globals['callback_attached_name']),
      'Forwarded string argument should reach onAttach.'
    );
    AssertEqual(
      'player_hp',
      VarToStr(LuaState.Globals['callback_attached_label']),
      'Forwarded callback table should reach onAttach.'
    );
  finally
    LuaState.Free;
  end;
end;

procedure TLuaRegressionSuite.TestMemoryUsage;
var
  LuaState: TLua;
  BeforeUsage: NativeInt;
  AfterUsage: NativeInt;
begin
  LuaState:=TLua.Create;
  try
    BeforeUsage:=LuaState.MemoryUsage;
    AssertTrue(BeforeUsage > 0, 'Lua allocator should report memory usage after state initialization.');

    AssertTrue(
      LuaState.ExecuteDirect('memory_blob = string.rep("x", 200000)'),
      'Memory usage setup script should succeed.'
    );

    AfterUsage:=LuaState.MemoryUsage;
    AssertTrue(AfterUsage > BeforeUsage, 'MemoryUsage should increase after retaining a large Lua string.');
  finally
    LuaState.Free;
  end;
end;

procedure TLuaRegressionSuite.TestCopyTable;
var
  LuaState: TLua;
  SourceTable: Integer;
  DestTable: Integer;
  MetaTable: Integer;
begin
  LuaState:=TLua.Create;
  try
    AssertTrue(
      LuaState.ExecuteDirect(
        'source = { value = 5, nested = { child = "base" } } ' +
        'source.shared = source.nested ' +
        'source.loop = source ' +
        'source.__index = { lookup = "meta" } ' +
        'source.__index.self = source.__index ' +
        'dest = {} ' +
        'meta = {}'
      ),
      'CopyTable setup script should execute successfully.'
    );

    SourceTable:=LuaState.Stack.GetGlobal('source');
    DestTable:=LuaState.Stack.GetGlobal('dest');
    MetaTable:=LuaState.Stack.GetGlobal('meta');
    try
      LuaState.Stack.CopyTable(SourceTable, DestTable, MetaTable);
    finally
      LuaState.Stack.Pop(3);
    end;

    AssertTrue(
      LuaState.ExecuteDirect(
        'dest.nested.child = "copy" ' +
        'meta.__index.lookup = "meta-copy" ' +
        'copied_nested = dest.nested.child ' +
        'source_nested = source.nested.child ' +
        'copied_alias = dest.shared == dest.nested ' +
        'copied_loop = dest.loop == dest ' +
        'copied_meta = meta.__index.lookup ' +
        'source_meta = source.__index.lookup ' +
        'copied_meta_loop = meta.__index.self == meta.__index'
      ),
      'CopyTable verification script should execute successfully.'
    );

    AssertEqual('copy', VarToStr(LuaState.Globals['copied_nested']), 'Destination nested table should be writable.');
    AssertEqual('base', VarToStr(LuaState.Globals['source_nested']), 'CopyTable should deep-copy nested tables.');
    AssertEqual(True, VarAsType(LuaState.Globals['copied_alias'], varBoolean), 'CopyTable should preserve repeated table references.');
    AssertEqual(True, VarAsType(LuaState.Globals['copied_loop'], varBoolean), 'CopyTable should preserve self-referential tables.');
    AssertEqual('meta-copy', VarToStr(LuaState.Globals['copied_meta']), 'Meta table nested values should be writable after copy.');
    AssertEqual('meta', VarToStr(LuaState.Globals['source_meta']), 'CopyTable should deep-copy nested meta tables.');
    AssertEqual(True, VarAsType(LuaState.Globals['copied_meta_loop'], varBoolean), 'CopyTable should preserve cycles inside copied meta tables.');
  finally
    LuaState.Free;
  end;
end;

procedure TLuaRegressionSuite.TestClassBlueprintBinding;
var
  LuaState: TLua;
  Blueprint: TLuaClassBlueprint;
begin
  FConstructed:=False;
  FStoredName:='World';

  LuaState:=TLua.Create;
  try
    Blueprint:=LuaState.NewClass('Greeter');
    Blueprint.AddProperty('name', GreeterNameGet, GreeterNameSet);
    Blueprint.AddMethod('describe', GreeterDescribe);
    Blueprint.OnConstruction:=GreeterConstruct;
    Blueprint.Register;

    AssertTrue(
      LuaState.ExecuteDirect(
        'local g = Greeter:new() ' +
        'g.name = "Lua" ' +
        'greeter_name = g.name ' +
        'greeter_message = g:describe()'
      ),
      'Blueprint-backed script should execute successfully.'
    );

    AssertEqual(True, FConstructed, 'Construction callback was not triggered.');
    AssertEqual('Lua', FStoredName, 'Property setter did not persist the assigned value.');
    AssertEqual('Lua', VarToStr(LuaState.Globals['greeter_name']), 'Property getter returned an unexpected value.');
    AssertEqual('Hello, Lua', VarToStr(LuaState.Globals['greeter_message']), 'Method callback returned an unexpected value.');
  finally
    LuaState.Free;
  end;
end;

procedure TLuaRegressionSuite.TestClassDestroyLifetime;
const
  ProxyCount = 24;
var
  I: Integer;
  LuaState: TLua;
  Blueprint: TLuaClassBlueprint;
  Invoker: TLuaClassMethodInvoker;
  Proxies: array[0..ProxyCount - 1] of TLuaClass;
begin
  FProxyMethodCount:=0;
  FProxyReleaseCount:=0;
  LuaState:=TLua.Create;
  try
    Blueprint:=LuaState.NewClass('LifetimeProxy');
    Blueprint.AddMethod('ping', ProxyLifetimePing);
    Blueprint.AddMethod('check_shutdown', RejectNativeShutdown);
    Blueprint.OnRelease:=ProxyLifetimeRelease;
    Blueprint.Register;

    for I:=0 to High(Proxies) do
    begin
      Proxies[I]:=Blueprint.Construct(Pointer(I + 1));
      if I = 0 then
      begin
        Invoker:=Proxies[I].Invoke('check_shutdown');
        try
          AssertTrue(Invoker.Execute, 'A direct native method must remain callable after rejecting shutdown.');
          AssertTrue(Invoker.Results[0].AsBool, 'Direct native callbacks must reject reentrant shutdown.');
        finally
          Invoker.Free;
        end;
      end;
      AssertTrue(Assigned(Proxies[I]), 'Construct should create native lifetime proxies.');
      AssertTrue(Proxies[I].TryInvoke('ping', Invoker), 'Lifetime proxy method should resolve before destroy.');
      try
        AssertTrue(Invoker.Execute, 'Lifetime proxy method should execute before destroy.');
        AssertEqual('pong', Invoker.Results[0].AsStr, 'Lifetime proxy method returned the wrong value.');
      finally
        Invoker.Free;
      end;
    end;

    for I:=0 to High(Proxies) do
    begin
      Proxies[I].Free;
      Proxies[I]:=nil;
    end;

    AssertEqual(ProxyCount, FProxyMethodCount, 'Every lifetime proxy should have executed its method before destroy.');
    AssertEqual(ProxyCount, FProxyReleaseCount, 'Host-owned lifetime proxy destroy should release each proxy once.');
  finally
    LuaState.Free;
  end;

  FProxyMethodCount:=0;
  FProxyReleaseCount:=0;
  LuaState:=TLua.Create;
  try
    Blueprint:=LuaState.NewClass('LateLifetimeProxy');
    Blueprint.AddMethod('ping', ProxyLifetimePing);
    Blueprint.OnRelease:=ProxyLifetimeRelease;
    Blueprint.Register;

    for I:=0 to High(Proxies) do
    begin
      Proxies[I]:=Blueprint.Construct(Pointer(I + 1));
      AssertTrue(Assigned(Proxies[I]), 'Construct should create late lifetime proxies.');
      AssertTrue(Proxies[I].TryInvoke('ping', Invoker), 'Late lifetime proxy method should resolve before shutdown.');
      try
        AssertTrue(Invoker.Execute, 'Late lifetime proxy method should execute before shutdown.');
      finally
        Invoker.Free;
      end;
    end;

    LuaState.Free;
    LuaState:=nil;

    for I:=0 to High(Proxies) do
    begin
      Proxies[I].Free;
      Proxies[I]:=nil;
    end;

    AssertEqual(ProxyCount, FProxyMethodCount, 'Late lifetime proxies should execute before TLua shutdown.');
    AssertEqual(ProxyCount, FProxyReleaseCount, 'Late lifetime proxies should release exactly once during shutdown.');
  finally
    LuaState.Free;
  end;
end;

procedure TLuaRegressionSuite.Run;
begin
  RunTest('Globals and ExecuteDirect', TestGlobalsAndExecuteDirect);
  RunTest('RegisterMethod', TestRegisteredFunction);
  RunTest('Nil results', TestNilResults);
  RunTest('Delphi callback exceptions', TestDelphiCallbackException);
  RunTest('Callback finalizer lifetime', TestCallbackFinalizerLifetime);
  RunTest('IntroduceFunction', TestIntroduceFunction);
  RunTest('Tables', TestTables);
  RunTest('Libraries', TestLibraries);
  RunTest('Threads', TestThreads);
  RunTest('Shared state access and coroutine shutdown', TestSharedStateAccess);
  RunTest('Value assignment', TestValueAssignment);
  RunTest('Concurrent assignment', TestConcurrentAssignment);
  RunTest('External runtime and coroutine views', TestExternalViews);
  RunTest('Independent reference tracking', TestIndependentReferences);
  RunTest('Multibyte script text', TestMultibyteScriptText);
  RunTest('Error handling', TestErrorHandling);
  RunTest('Error handler unregisters itself', TestErrorHandlerUnregister);
  RunTest('LoadSource', TestLoadSource);
  RunTest('Inheritance', TestInheritance);
  RunTest('Callback arg-table invoke', TestCallbackArgTableInvoke);
  RunTest('Memory usage', TestMemoryUsage);
  RunTest('CopyTable', TestCopyTable);
  RunTest('Class blueprints', TestClassBlueprintBinding);
  RunTest('Class destroy lifetime', TestClassDestroyLifetime);

  Writeln(Format('[PASS] %d assertions', [FAssertionCount]));
end;

var
  Suite: TLuaRegressionSuite;
begin
  ExitCode:=1;
  Suite:=TLuaRegressionSuite.Create;
  try
    Suite.Run;
    ExitCode:=0;
  finally
    Suite.Free;
  end;
end.
