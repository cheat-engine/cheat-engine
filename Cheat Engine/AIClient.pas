unit AIClient;

{$mode objfpc}{$H+}

// Transactional AI chat client (slice 4C1): OpenAI protocol only.
// Owns a minimal conversation history and turns one prompt into one exchange.
//
// Transaction contract: history is mutated ONLY on a fully successful round-trip
// (transport 2xx AND a parseable reply). On any validation, transport, or parse
// failure the history is left byte-for-byte unchanged and Reply/ErrorText stay
// consistent (Reply empty, ErrorText set). The user turn and assistant turn are
// appended together, exactly once, and never before success.
//
// The transport is injected ONLY under -dAICLIENT_TEST (a fake in unit tests). In a
// non-test build both SendOpenAI and SendAnthropic are wired to the real WinHTTP
// transport (PostJSON). This layer never copies the API key into ErrorText — the key
// rides only in the outbound Authorization header.

interface

uses
  Classes, SysUtils, AIConfig;

type
  TAIRole = (arUser, arAssistant);

  { TAIHistory — owned, ordered list of role+UTF8 content turns. }
  TAIHistory = class
  private
    FRoles: array of TAIRole;
    FContents: array of UTF8String;
  public
    // Commits a user+assistant turn as one unit: a fully-built replacement of both
    // internal arrays is assembled locally and only assigned to the fields once all
    // copy/allocation work has succeeded, so Count never shows a partial single turn.
    procedure AppendExchange(const AUserContent, AAssistantContent: UTF8String);
    procedure Clear;
    function Count: integer;
    function Role(Index: integer): TAIRole;
    function Content(Index: integer): UTF8String;
  end;

  // Transport seam. Mirrors AIHttpClient.PostJSON's shape but stays platform-free
  // so this unit needs no Windows dependency. Injected only in test builds.
  TAITransportFunc = function(const AURL: UTF8String; AHeaders: TStrings;
    const ABody: UTF8String; ATimeoutMS: LongWord;
    out AStatus: LongWord; out AResponse, AErrorText: UTF8String): Boolean;

  { TAIClient }
  TAIClient = class
  private
    FHistory: TAIHistory;
    {$IFDEF AICLIENT_TEST}
    FTransport: TAITransportFunc;
    {$ENDIF}
  public
    constructor Create;
    destructor Destroy; override;
    // Sends APrompt to AProvider using AModel. Returns True and sets AReply only on
    // a full success; then (and only then) appends the user+assistant turns.
    function SendOpenAI(AProvider: TAIProvider; const AModel, APrompt: UTF8String;
      out AReply, AErrorText: UTF8String): Boolean;
    // Same transactional/redaction/status contract as SendOpenAI, retargeted to
    // the Anthropic Messages API (/v1/messages, x-api-key + anthropic-version).
    function SendAnthropic(AProvider: TAIProvider; const AModel, APrompt: UTF8String;
      out AReply, AErrorText: UTF8String): Boolean;
    // Protocol dispatcher: routes to the matching Send* by AProvider.Protocol.
    // Nil provider fails here without dereference; each Send* owns its own
    // validation/history/transport/redaction.
    function Send(AProvider: TAIProvider; const AModel, APrompt: UTF8String;
      out AReply, AErrorText: UTF8String): Boolean;
    property History: TAIHistory read FHistory;
    {$IFDEF AICLIENT_TEST}
    property Transport: TAITransportFunc read FTransport write FTransport;
    {$ENDIF}
  end;

implementation

uses
  AIOpenAIAdapter, AIAnthropicAdapter, AIHttpClient;

{ TAIHistory }

procedure TAIHistory.AppendExchange(const AUserContent, AAssistantContent: UTF8String);
var
  newRoles: array of TAIRole;
  newContents: array of UTF8String;
  n, i: integer;
begin
  n := Length(FRoles);
  // Build complete replacement arrays locally; copy old + both new entries first.
  SetLength(newRoles, n + 2);
  SetLength(newContents, n + 2);
  for i := 0 to n - 1 do
  begin
    newRoles[i] := FRoles[i];
    newContents[i] := FContents[i];
  end;
  newRoles[n] := arUser;         newContents[n] := AUserContent;
  newRoles[n + 1] := arAssistant; newContents[n + 1] := AAssistantContent;
  // All allocation/copy work done; make the pair visible in one step.
  FRoles := newRoles;
  FContents := newContents;
end;

procedure TAIHistory.Clear;
begin
  SetLength(FRoles, 0);
  SetLength(FContents, 0);
end;

function TAIHistory.Count: integer;
begin
  Result := Length(FRoles);
end;

function TAIHistory.Role(Index: integer): TAIRole;
begin
  Result := FRoles[Index];   // dynamic-array bounds check raises on misuse
end;

function TAIHistory.Content(Index: integer): UTF8String;
begin
  Result := FContents[Index];
end;

{ TAIClient }

constructor TAIClient.Create;
begin
  inherited Create;
  FHistory := TAIHistory.Create;
end;

destructor TAIClient.Destroy;
begin
  FHistory.Free;
  inherited Destroy;
end;

// Exact, case-sensitive membership: the selected model must appear verbatim in the
// provider's list (TStringList.IndexOf is case-insensitive, so it can't be used).
function ModelListed(Models: TStrings; const AModel: UTF8String): boolean;
var i: integer;
begin
  Result := False;
  for i := 0 to Models.Count - 1 do
    if Models[i] = string(AModel) then Exit(True);
end;

function TAIClient.SendOpenAI(AProvider: TAIProvider; const AModel, APrompt: UTF8String;
  out AReply, AErrorText: UTF8String): Boolean;
var
  vErr: string;   // matches AIConfig.Validate's out param type exactly
  endpoint, body, resp, reply, apiKey: UTF8String;
  headers: TStrings;
  status: LongWord;
  transportOK: boolean;
begin
  Result := False;
  AReply := '';
  AErrorText := '';

  // --- Validation (no history touch, no allocation yet) -------------------
  if AProvider = nil then
  begin AErrorText := 'No provider selected'; Exit; end;

  // Provider is known: from here on, scrub the exact nonblank key from any error
  // text on the way out, regardless of which failure path produced it.
  apiKey := AProvider.APIKey;
  try

  if AProvider.Protocol <> apOpenAI then
  begin AErrorText := 'Provider protocol is not OpenAI'; Exit; end;
  if not AProvider.Validate(vErr) then     // AIConfig errors never contain the API key
  begin AErrorText := vErr; Exit; end;
  if not ModelListed(AProvider.Models, AModel) then
  begin AErrorText := 'Selected model is not in the provider''s model list'; Exit; end;
  if Trim(APrompt) = '' then
  begin AErrorText := 'Prompt must not be blank'; Exit; end;

  // Endpoint: strip trailing slashes off a LOCAL copy (never mutate the provider).
  endpoint := Trim(AProvider.BaseURL);
  while (endpoint <> '') and (endpoint[Length(endpoint)] = '/') do
    SetLength(endpoint, Length(endpoint) - 1);
  endpoint := endpoint + '/chat/completions';

  // Body for ONLY the current prompt in this slice.
  if not BuildOpenAIRequest(AModel, APrompt, body, AErrorText) then
    Exit;                                  // BuildOpenAIRequest set AErrorText

  headers := TStringList.Create;
  try
    try
      headers.Add('Authorization: Bearer ' + AProvider.APIKey);
      headers.Add('Content-Type: application/json');

      {$IFDEF AICLIENT_TEST}
      if not Assigned(FTransport) then
      begin AErrorText := 'No transport injected'; Exit; end;
      status := 0; resp := '';
      transportOK := FTransport(endpoint, headers, body, LongWord(AProvider.TimeoutMS),
        status, resp, AErrorText);
      {$ELSE}
      status := 0; resp := '';
      transportOK := PostJSON(endpoint, headers, body, LongWord(AProvider.TimeoutMS),
        status, resp, AErrorText);
      {$ENDIF}

      if not transportOK then
        Exit;                              // history unchanged; AErrorText from transport

      // Status gate: a returning transport can still carry a non-2xx HTTP status
      // with a body that happens to parse. Reject before parsing/commit; report
      // only the numeric status (never the body — it may echo the key).
      if (status < 200) or (status > 299) then
      begin AErrorText := 'AI request failed with HTTP status ' + IntToStr(status); Exit; end;

      // Parse first; only a good reply is allowed to mutate history.
      if not ParseOpenAIResponse(resp, reply, AErrorText) then
        Exit;                              // history unchanged; AErrorText from parser

      // Full success: commit the exchange, exactly once.
      FHistory.AppendExchange(APrompt, reply);
      AReply := reply;
      Result := True;
    except
      on E: Exception do
      begin
        AReply := '';
        AErrorText := 'Send failed: ' + E.Message;
        Result := False;
      end;
    end;
  finally
    headers.Free;
  end;

  finally
    // One finalization point: never let the exact nonblank key survive in the error.
    if (not Result) and (apiKey <> '') then
      AErrorText := StringReplace(AErrorText, apiKey, '[redacted]', [rfReplaceAll]);
  end;
end;

// Anthropic sibling of SendOpenAI. Identical transactional/status/redaction
// invariants; only the protocol gate, endpoint suffix, headers, and adapter
// pair differ. The key rides ONLY in the x-api-key header (no Authorization).
function TAIClient.SendAnthropic(AProvider: TAIProvider; const AModel, APrompt: UTF8String;
  out AReply, AErrorText: UTF8String): Boolean;
var
  vErr: string;   // matches AIConfig.Validate's out param type exactly
  endpoint, body, resp, reply, apiKey: UTF8String;
  headers: TStrings;
  status: LongWord;
  transportOK: boolean;
begin
  Result := False;
  AReply := '';
  AErrorText := '';

  // --- Validation (no history touch, no allocation yet) -------------------
  if AProvider = nil then
  begin AErrorText := 'No provider selected'; Exit; end;

  // Provider is known: from here on, scrub the exact nonblank key from any error
  // text on the way out, regardless of which failure path produced it.
  apiKey := AProvider.APIKey;
  try

  if AProvider.Protocol <> apAnthropic then
  begin AErrorText := 'Provider protocol is not Anthropic'; Exit; end;
  if not AProvider.Validate(vErr) then     // AIConfig errors never contain the API key
  begin AErrorText := vErr; Exit; end;
  if not ModelListed(AProvider.Models, AModel) then
  begin AErrorText := 'Selected model is not in the provider''s model list'; Exit; end;
  if Trim(APrompt) = '' then
  begin AErrorText := 'Prompt must not be blank'; Exit; end;

  // Endpoint: strip trailing slashes off a LOCAL copy (never mutate the provider).
  endpoint := Trim(AProvider.BaseURL);
  while (endpoint <> '') and (endpoint[Length(endpoint)] = '/') do
    SetLength(endpoint, Length(endpoint) - 1);
  endpoint := endpoint + '/v1/messages';

  // Body for ONLY the current prompt in this slice.
  if not BuildAnthropicRequest(AModel, APrompt, body, AErrorText) then
    Exit;                                  // BuildAnthropicRequest set AErrorText

  headers := TStringList.Create;
  try
    try
      // Anthropic auth: x-api-key + version, and explicitly NO Authorization.
      headers.Add('x-api-key: ' + AProvider.APIKey);
      headers.Add('anthropic-version: 2023-06-01');
      headers.Add('Content-Type: application/json');

      {$IFDEF AICLIENT_TEST}
      if not Assigned(FTransport) then
      begin AErrorText := 'No transport injected'; Exit; end;
      status := 0; resp := '';
      transportOK := FTransport(endpoint, headers, body, LongWord(AProvider.TimeoutMS),
        status, resp, AErrorText);
      {$ELSE}
      status := 0; resp := '';
      transportOK := PostJSON(endpoint, headers, body, LongWord(AProvider.TimeoutMS),
        status, resp, AErrorText);
      {$ENDIF}

      if not transportOK then
        Exit;                              // history unchanged; AErrorText from transport

      // Status gate: reject non-2xx before parsing/commit; report only the numeric
      // status (never the body — it may echo the key).
      if (status < 200) or (status > 299) then
      begin AErrorText := 'AI request failed with HTTP status ' + IntToStr(status); Exit; end;

      // Parse first; only a good reply is allowed to mutate history.
      if not ParseAnthropicResponse(resp, reply, AErrorText) then
        Exit;                              // history unchanged; AErrorText from parser

      // Full success: commit the exchange, exactly once.
      FHistory.AppendExchange(APrompt, reply);
      AReply := reply;
      Result := True;
    except
      on E: Exception do
      begin
        AReply := '';
        AErrorText := 'Send failed: ' + E.Message;
        Result := False;
      end;
    end;
  finally
    headers.Free;
  end;

  finally
    // One finalization point: never let the exact nonblank key survive in the error.
    if (not Result) and (apiKey <> '') then
      AErrorText := StringReplace(AErrorText, apiKey, '[redacted]', [rfReplaceAll]);
  end;
end;

function TAIClient.Send(AProvider: TAIProvider; const AModel, APrompt: UTF8String;
  out AReply, AErrorText: UTF8String): Boolean;
begin
  if AProvider = nil then
  begin
    AReply := '';
    AErrorText := 'Provider is nil';
    Exit(False);
  end;
  case AProvider.Protocol of
    apOpenAI:    Result := SendOpenAI(AProvider, AModel, APrompt, AReply, AErrorText);
    apAnthropic: Result := SendAnthropic(AProvider, AModel, APrompt, AReply, AErrorText);
  else
    AReply := '';
    AErrorText := 'Unsupported provider protocol';
    Result := False;
  end;
end;

end.
