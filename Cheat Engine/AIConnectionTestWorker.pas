unit AIConnectionTestWorker;

{$mode objfpc}{$H+}

// Task 5F3a: standalone asynchronous connection-test worker.
//
// A native TThread that runs one connection test off the UI thread: it deep-clones
// the caller's provider at construction (so the caller may mutate or free it the
// instant Create returns), owns its own TAIClient, and on Execute sends a single
// fixed prompt through the client's protocol dispatcher. Success/ResultText are
// captured for the caller to read AFTER WaitFor.
//
// This unit touches no UI, calls no Synchronize/Queue, and invokes no callback —
// wiring the result back onto the UI thread is a later slice's job. FreeOnTerminate
// is False: the caller owns the thread and must WaitFor then Free it.
//
// The API key rides only inside the owned provider/client; ResultText carries the
// client's already-redacted error on failure, never the raw key.

interface

uses
  Classes, SysUtils, AIConfig, AIClient;

type
  { TAIConnectionTestThread }
  TAIConnectionTestThread = class(TThread)
  private
    FProvider: TAIProvider;   // owned deep clone of the caller's provider
    FClient: TAIClient;       // owned; isolated history per worker
    FModel: UTF8String;
    FSuccess: boolean;
    FResultText: UTF8String;
  protected
    procedure Execute; override;
  public
    // Creates suspended (call Start to run). Deep-clones SourceProvider immediately;
    // a nil source or a failed clone raises here and leaves nothing allocated.
    constructor Create(SourceProvider: TAIProvider; const Model: UTF8String);
    destructor Destroy; override;
    // True once Execute has returned. Public read-only wrapper over the ancestor's
    // Finished so callers can poll completion without WaitFor blocking.
    function IsFinished: boolean;
    // Valid only after the thread has finished (WaitFor / OnTerminate).
    property Success: boolean read FSuccess;
    property ResultText: UTF8String read FResultText;
    {$IFDEF AICLIENT_TEST}
    // Read-only: the worker owns and frees this client. Exposed only so tests can
    // inject a fake Transport before Start.
    property TestClient: TAIClient read FClient;
    {$ENDIF}
  end;

implementation

const FixedPrompt = 'Reply with OK.';

constructor TAIConnectionTestThread.Create(SourceProvider: TAIProvider;
  const Model: UTF8String);
begin
  // Initialize the TThread ancestor FIRST (suspended). If any validation/allocation
  // below raises, FPC auto-invokes Destroy on a fully-initialized ancestor, so
  // inherited TThread.Destroy is safe. FreeOnTerminate stays False: caller owns us.
  inherited Create(True{CreateSuspended});
  FreeOnTerminate := False;
  FSuccess := False;
  FResultText := '';
  FModel := Model;
  if SourceProvider = nil then
    raise Exception.Create('SourceProvider must not be nil');
  FProvider := SourceProvider.Clone;   // deep copy; may raise -> Destroy frees the rest
  FClient := TAIClient.Create;
end;

function TAIConnectionTestThread.IsFinished: boolean;
begin
  Result := Finished;   // ancestor's public flag; set once Execute returns
end;

destructor TAIConnectionTestThread.Destroy;
begin
  // Tolerates partial construction (either field may be nil) and the normal path
  // where the caller has already WaitFor'd/terminated us before Free.
  FClient.Free;
  FProvider.Free;
  inherited Destroy;
end;

procedure TAIConnectionTestThread.Execute;
var reply, err: UTF8String;
begin
  try
    if FClient.Send(FProvider, FModel, FixedPrompt, reply, err) then
    begin
      FSuccess := True;
      FResultText := reply;
    end
    else
    begin
      FSuccess := False;
      FResultText := err;   // client already redacted the key
      if Trim(FResultText) = '' then FResultText := 'Connection test failed';
    end;
  except
    on E: Exception do
    begin
      FSuccess := False;
      FResultText := 'Connection test failed';   // never surface a raw exception message
    end;
  end;
end;

end.
