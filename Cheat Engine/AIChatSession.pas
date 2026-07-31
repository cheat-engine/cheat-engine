unit AIChatSession;

{$mode objfpc}{$H+}

// AI chat session: resolves a provider+model snapshot at construction and owns a
// client for the conversation. The provider is Cloned so later edits to the source
// settings cannot change an in-flight session. Send delegates to the owned client.

interface

uses
  SysUtils, AIConfig, AIClient;

type
  { TAIChatSession — one resolved conversation over a snapshot provider. }
  TAIChatSession = class
  private
    FProvider: TAIProvider;
    FClient: TAIClient;
    FModel: UTF8String;
    function GetHistory: TAIHistory;
  public
    constructor Create(SourceSettings: TAISettings; const RequestedModel: UTF8String);
    destructor Destroy; override;
    function Send(const Prompt: UTF8String; out Reply, ErrorText: UTF8String): boolean;
    property Model: UTF8String read FModel;
    property History: TAIHistory read GetHistory;
    {$IFDEF AICLIENT_TEST}
    property TestClient: TAIClient read FClient;
    {$ENDIF}
  end;

implementation

// Exact, case-sensitive membership check (TStringList.IndexOf is case-insensitive).
function ModelListedExact(Provider: TAIProvider; const AModel: UTF8String): boolean;
var i: integer;
begin
  Result := False;
  for i := 0 to Provider.Models.Count - 1 do
    if Provider.Models[i] = string(AModel) then Exit(True);
end;

constructor TAIChatSession.Create(SourceSettings: TAISettings; const RequestedModel: UTF8String);
var
  index: integer;
  sourceProvider: TAIProvider;
  resolved: UTF8String;
begin
  inherited Create;
  FProvider := nil;
  FClient := nil;
  FModel := '';

  // Validation exceptions are generic and key-free (source APIKey must never leak).
  if SourceSettings = nil then
    raise Exception.Create('Unable to create AI chat session');
  if Trim(SourceSettings.ActiveProviderID) = '' then
    raise Exception.Create('Unable to create AI chat session');
  index := SourceSettings.IndexOfID(SourceSettings.ActiveProviderID);
  if index < 0 then
    raise Exception.Create('Unable to create AI chat session');
  sourceProvider := SourceSettings.Providers[index];

  if Trim(RequestedModel) <> '' then
    resolved := RequestedModel
  else
    resolved := sourceProvider.DefaultModel;
  if (Trim(resolved) = '') or (not ModelListedExact(sourceProvider, resolved)) then
    raise Exception.Create('Unable to create AI chat session');

  try
    FProvider := sourceProvider.Clone;   // snapshot: later source edits cannot alter us
    FModel := resolved;
    FClient := TAIClient.Create;
  except
    FreeAndNil(FClient);
    FreeAndNil(FProvider);
    FModel := '';
    // Generic message: no provider/key detail escapes on partial failure.
    raise Exception.Create('Unable to create AI chat session');
  end;
end;

destructor TAIChatSession.Destroy;
begin
  FClient.Free;
  FProvider.Free;
  inherited Destroy;
end;

function TAIChatSession.Send(const Prompt: UTF8String; out Reply, ErrorText: UTF8String): boolean;
begin
  Result := FClient.Send(FProvider, FModel, Prompt, Reply, ErrorText);
end;

function TAIChatSession.GetHistory: TAIHistory;
begin
  if FClient = nil then
    Result := nil
  else
    Result := FClient.History;
end;

end.
