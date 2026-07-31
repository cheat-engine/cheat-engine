unit AIConfig;

{$mode objfpc}{$H+}

// AI provider configuration model for the Cheat Engine AI chat feature.
// Pure data + validation; no I/O, no platform code. Persistence lives in AIConfigStore.

interface

uses
  Classes, SysUtils;

type
  TAIProtocol = (apOpenAI, apAnthropic);

  { TAIProvider — one configured endpoint (name, protocol, url, key, models). }
  TAIProvider = class
  private
    FModels: TStringList;
    FID: string;
    {$ifdef AICONFIG_TEST}
    FTestCloneAllocation: boolean;
    {$endif}
  public
    Name: string;
    Protocol: TAIProtocol;
    BaseURL: string;
    APIKey: string;
    DefaultModel: string;
    TimeoutMS: integer;
    constructor Create;
    destructor Destroy; override;
    function Clone: TAIProvider;
    procedure Normalize;                       // strip trailing slashes on BaseURL
    function Validate(out Error: string): boolean;
    // Stable GUID identity, generated at creation and preserved by Clone/persistence.
    // Referenced by TAISettings.ActiveProviderID so the display Name can change freely.
    property ID: string read FID write FID;
    property Models: TStringList read FModels;  // owned; do not free externally
  end;

  { TAISettings — the set of providers plus the active selection. Owns its providers. }
  TAISettings = class
  private
    FProviders: TFPList;
    {$ifdef AICONFIG_TEST}
    FTestCloneAllocation: boolean;
    {$endif}
    function GetProvider(Index: integer): TAIProvider;
  public
    ActiveProviderID: string;   // references TAIProvider.ID, not the mutable Name
    constructor Create;
    destructor Destroy; override;
    function AddProvider(P: TAIProvider): TAIProvider;  // takes ownership, returns P
    procedure DeleteProvider(Index: integer);  // frees the owned provider; bad index = no-op
    procedure Clear;
    function IndexOfName(const AName: string): integer;
    function IndexOfID(const AID: string): integer;
    function Clone: TAISettings;
    function Validate(out Error: string): boolean;
    function Count: integer;
    property Providers[Index: integer]: TAIProvider read GetProvider;
  end;

function ProtocolToStr(P: TAIProtocol): string;
function StrToProtocol(const S: string; out P: TAIProtocol): boolean;
{$ifdef AICONFIG_TEST}
procedure AIConfigTestSetCloneFailureCountdown(ACountdown: integer);
function AIConfigTestLiveCloneAllocations: integer;
{$endif}

implementation

const
  DefaultTimeoutMS = 30000;
  MinTimeoutMS = 5000;      // 5 seconds
  MaxTimeoutMS = 300000;    // 300 seconds

{$ifdef AICONFIG_TEST}
var
  TestCloneFailureCountdown: integer = 0;
  TestLiveCloneAllocations: integer = 0;

procedure AIConfigTestSetCloneFailureCountdown(ACountdown: integer);
begin
  TestCloneFailureCountdown := ACountdown;
end;

function AIConfigTestLiveCloneAllocations: integer;
begin
  Result := TestLiveCloneAllocations;
end;

procedure AIConfigTestMarkCloneAllocation(AObject: TObject);
begin
  Inc(TestLiveCloneAllocations);
  if AObject is TAIProvider then
    TAIProvider(AObject).FTestCloneAllocation := True
  else if AObject is TAISettings then
    TAISettings(AObject).FTestCloneAllocation := True;
end;

procedure AIConfigTestCloneFault;
begin
  if TestCloneFailureCountdown <= 0 then Exit;
  Dec(TestCloneFailureCountdown);
  if TestCloneFailureCountdown = 0 then
    raise Exception.Create('AICONFIG_TEST clone fault');
end;
{$endif}

function NewGuidString: string;
var g: TGUID;
begin
  CreateGUID(g);
  Result := GUIDToString(g);   // e.g. '{XXXXXXXX-....}'
end;

function ProtocolToStr(P: TAIProtocol): string;
begin
  case P of
    apOpenAI:    Result := 'openai';
    apAnthropic: Result := 'anthropic';
  else
    Result := 'openai';
  end;
end;

function StrToProtocol(const S: string; out P: TAIProtocol): boolean;
var v: string;
begin
  v := LowerCase(Trim(S));
  Result := True;
  if v = 'openai' then P := apOpenAI
  else if v = 'anthropic' then P := apAnthropic
  else Result := False;
end;

// Split a URL into lowercase scheme and the remainder after "://".
// Returns false if there is no "://".
function SplitScheme(const URL: string; out Scheme, Rest: string): boolean;
var i: integer;
begin
  i := Pos('://', URL);
  Result := i > 0;
  if Result then
  begin
    Scheme := LowerCase(Copy(URL, 1, i - 1));
    Rest := Copy(URL, i + 3, MaxInt);
  end;
end;

// Extract the host from the post-scheme remainder.
// Parses the AUTHORITY only: everything up to the first '/', '?' or '#'. Userinfo
// (a '@' inside the authority) is stripped; a '@' in the path can never affect the
// host. Handles bracketed IPv6 literals like [::1]:8080. Sets Malformed=True for an
// unterminated bracketed authority.
function HostOf(const Rest: string; out Malformed: boolean): string;
var authority, s: string; i, atPos: integer;
begin
  Malformed := False;
  Result := '';
  // 1) authority ends at the first path/query/fragment delimiter.
  i := 1;
  while (i <= Length(Rest)) and (Rest[i] <> '/') and (Rest[i] <> '?') and (Rest[i] <> '#') do
    Inc(i);
  authority := Copy(Rest, 1, i - 1);

  // 2) userinfo is only meaningful WITHIN the authority.
  atPos := Pos('@', authority);
  if atPos > 0 then Delete(authority, 1, atPos);

  // 3) host[:port] — IPv6 literals are bracketed.
  s := authority;
  if (s <> '') and (s[1] = '[') then
  begin
    i := Pos(']', s);
    if i = 0 then begin Malformed := True; Exit; end;  // unterminated bracket
    Result := Copy(s, 1, i);              // keep brackets: "[::1]"
    Exit;
  end;
  // cut at first ':' (port separator)
  i := 1;
  while (i <= Length(s)) and (s[i] <> ':') do Inc(i);
  Result := Copy(s, 1, i - 1);
end;

// Loopback per RFC: the entire 127.0.0.0/8 block is IPv4 loopback, plus the IPv6
// ::1 literal and the "localhost" name. No DNS resolution is performed.
function IsLoopbackIPv4(const Host: string): boolean;
var parts: TStringArray; a: integer;
begin
  Result := False;
  parts := Host.Split(['.']);
  if Length(parts) <> 4 then Exit;
  if not TryStrToInt(parts[0], a) then Exit;
  if a <> 127 then Exit;
  // remaining octets must be valid 0..255 numbers (reject 127.x.y with junk)
  if not (TryStrToInt(parts[1], a) and (a >= 0) and (a <= 255)) then Exit;
  if not (TryStrToInt(parts[2], a) and (a >= 0) and (a <= 255)) then Exit;
  if not (TryStrToInt(parts[3], a) and (a >= 0) and (a <= 255)) then Exit;
  Result := True;
end;

function IsLocalHost(const Host: string): boolean;
var h: string;
begin
  h := LowerCase(Host);
  Result := (h = 'localhost') or (h = '[::1]') or (h = '::1') or IsLoopbackIPv4(h);
end;

{ TAIProvider }

constructor TAIProvider.Create;
begin
  inherited Create;
  FModels := TStringList.Create;
  FID := NewGuidString;
  Protocol := apOpenAI;
  TimeoutMS := DefaultTimeoutMS;
end;

destructor TAIProvider.Destroy;
begin
  FModels.Free;
  {$ifdef AICONFIG_TEST}
  if FTestCloneAllocation then
    Dec(TestLiveCloneAllocations);
  {$endif}
  inherited Destroy;
end;

function TAIProvider.Clone: TAIProvider;
begin
  Result := TAIProvider.Create;
  {$ifdef AICONFIG_TEST}
  AIConfigTestMarkCloneAllocation(Result);
  {$endif}
  try
    {$ifdef AICONFIG_TEST}
    AIConfigTestCloneFault;
    {$endif}
    Result.FID := FID;                 // preserve stable identity
    Result.Name := Name;
    Result.Protocol := Protocol;
    Result.BaseURL := BaseURL;
    Result.APIKey := APIKey;
    Result.DefaultModel := DefaultModel;
    Result.TimeoutMS := TimeoutMS;
    Result.FModels.Assign(FModels);   // deep copy into the clone's own list
  except
    FreeAndNil(Result);
    raise;
  end;
end;

procedure TAIProvider.Normalize;
begin
  BaseURL := Trim(BaseURL);
  while (BaseURL <> '') and (BaseURL[Length(BaseURL)] = '/') do
    SetLength(BaseURL, Length(BaseURL) - 1);
end;

function TAIProvider.Validate(out Error: string): boolean;
var scheme, rest, host: string; i, j: integer; localAllowed, found, malformed: boolean;
    g: TGUID;
begin
  Result := False;
  Error := '';

  if Trim(ID) = '' then
  begin Error := 'Provider ID is required'; Exit; end;
  if not TryStringToGUID(ID, g) then
  begin Error := 'Provider ID is not a valid GUID'; Exit; end;

  if Trim(Name) = '' then
  begin Error := 'Provider name is required'; Exit; end;

  if Trim(BaseURL) = '' then
  begin Error := 'Base URL is required'; Exit; end;

  if not SplitScheme(Trim(BaseURL), scheme, rest) then
  begin Error := 'Base URL must include a scheme (https:// or http://)'; Exit; end;

  host := HostOf(rest, malformed);
  if malformed then
  begin Error := 'Base URL has a malformed authority'; Exit; end;
  if host = '' then
  begin Error := 'Base URL is missing a host'; Exit; end;

  localAllowed := IsLocalHost(host);
  if scheme = 'https' then
    // always fine
  else if scheme = 'http' then
  begin
    if not localAllowed then
    begin Error := 'HTTP is only allowed for localhost; use HTTPS for remote endpoints'; Exit; end;
  end
  else
  begin Error := 'Base URL scheme must be https or http'; Exit; end;

  // API key required for remote endpoints; local endpoints may omit it.
  if (not localAllowed) and (Trim(APIKey) = '') then
  begin Error := 'API key is required for remote endpoints'; Exit; end;

  if FModels.Count = 0 then
  begin Error := 'At least one model is required'; Exit; end;

  // Every model must be non-blank after Trim, and exact (case-sensitive) duplicates
  // are rejected. Models differing only by case are distinct.
  for i := 0 to FModels.Count - 1 do
  begin
    if Trim(FModels[i]) = '' then
    begin Error := 'Model names cannot be blank'; Exit; end;
    for j := i + 1 to FModels.Count - 1 do
      if FModels[i] = FModels[j] then     // exact, case-sensitive
      begin Error := 'Duplicate model: '+FModels[i]; Exit; end;
  end;

  if Trim(DefaultModel) = '' then
  begin Error := 'Default model is required'; Exit; end;

  // Default must match a list entry exactly (case-sensitive); the entry is
  // guaranteed non-blank by the loop above.
  found := False;
  for i := 0 to FModels.Count - 1 do
    if FModels[i] = DefaultModel then begin found := True; Break; end;
  if not found then
  begin Error := 'Default model "'+DefaultModel+'" is not in the model list'; Exit; end;

  if (TimeoutMS < MinTimeoutMS) or (TimeoutMS > MaxTimeoutMS) then
  begin Error := 'Timeout must be between 5 and 300 seconds'; Exit; end;

  Result := True;
end;

{ TAISettings }

constructor TAISettings.Create;
begin
  inherited Create;
  FProviders := TFPList.Create;
end;

destructor TAISettings.Destroy;
begin
  Clear;
  FProviders.Free;
  {$ifdef AICONFIG_TEST}
  if FTestCloneAllocation then
    Dec(TestLiveCloneAllocations);
  {$endif}
  inherited Destroy;
end;

procedure TAISettings.Clear;
var i: integer;
begin
  for i := 0 to FProviders.Count - 1 do
    TAIProvider(FProviders[i]).Free;
  FProviders.Clear;
end;

function TAISettings.GetProvider(Index: integer): TAIProvider;
begin
  Result := TAIProvider(FProviders[Index]);
end;

function TAISettings.Count: integer;
begin
  Result := FProviders.Count;
end;

function TAISettings.AddProvider(P: TAIProvider): TAIProvider;
begin
  FProviders.Add(P);
  Result := P;
end;

procedure TAISettings.DeleteProvider(Index: integer);
var p: TAIProvider;
begin
  if (Index < 0) or (Index >= FProviders.Count) then Exit;   // bad index = no-op
  p := TAIProvider(FProviders[Index]);
  FProviders.Delete(Index);   // drop the pointer first, then free exactly that one
  p.Free;
  // ActiveProviderID is caller/form policy; deliberately left untouched here.
end;

function TAISettings.IndexOfName(const AName: string): integer;
var i: integer;
begin
  Result := -1;
  for i := 0 to FProviders.Count - 1 do
    if SameText(TAIProvider(FProviders[i]).Name, AName) then
      Exit(i);
end;

function TAISettings.IndexOfID(const AID: string): integer;
var i: integer;
begin
  Result := -1;
  if AID = '' then Exit;
  for i := 0 to FProviders.Count - 1 do
    if TAIProvider(FProviders[i]).ID = AID then   // exact GUID match
      Exit(i);
end;

function TAISettings.Clone: TAISettings;
var i: integer;
begin
  Result := TAISettings.Create;
  {$ifdef AICONFIG_TEST}
  AIConfigTestMarkCloneAllocation(Result);
  {$endif}
  try
    {$ifdef AICONFIG_TEST}
    AIConfigTestCloneFault;
    {$endif}
    Result.ActiveProviderID := ActiveProviderID;
    for i := 0 to FProviders.Count - 1 do
    begin
      Result.AddProvider(TAIProvider(FProviders[i]).Clone);
      {$ifdef AICONFIG_TEST}
      AIConfigTestCloneFault;
      {$endif}
    end;
  except
    FreeAndNil(Result);
    raise;
  end;
end;

function TAISettings.Validate(out Error: string): boolean;
var i, j: integer;
begin
  Result := False;
  Error := '';
  if FProviders.Count = 0 then
  begin Error := 'At least one provider is required'; Exit; end;

  for i := 0 to FProviders.Count - 1 do
  begin
    if not TAIProvider(FProviders[i]).Validate(Error) then
    begin
      Error := 'Provider "'+TAIProvider(FProviders[i]).Name+'": '+Error;
      Exit;
    end;
    for j := i + 1 to FProviders.Count - 1 do
    begin
      if SameText(TAIProvider(FProviders[i]).Name, TAIProvider(FProviders[j]).Name) then
      begin Error := 'Duplicate provider name: '+TAIProvider(FProviders[i]).Name; Exit; end;
      if TAIProvider(FProviders[i]).ID = TAIProvider(FProviders[j]).ID then
      begin Error := 'Duplicate provider ID: '+TAIProvider(FProviders[i]).ID; Exit; end;
    end;
  end;

  if (Trim(ActiveProviderID) <> '') and (IndexOfID(ActiveProviderID) < 0) then
  begin Error := 'Active provider ID "'+ActiveProviderID+'" does not exist'; Exit; end;

  Result := True;
end;

end.
