unit AIConfigStore;

{$mode objfpc}{$H+}

// Persistence for TAISettings.
// Layout on disk: 8-byte ASCII magic 'CEAICFG1' followed by DPAPI ciphertext.
// The plaintext is a UTF-8 INI document. Secrets are never written in the clear.
//
// Windows: encrypts with the current-user DPAPI master key (CryptProtectData /
//   CryptUnprotectData), UI forbidden. Public app-specific entropy namespaces the
//   blob but is not a key or an auth boundary. No hard-coded encryption key.
// Non-Windows: DPAPI is unavailable; Save/Load return an explicit unsupported error
//   and never fall back to writing plaintext.

interface

uses
  Classes, SysUtils, IniFiles, AIConfig;

const
  AICONFIG_MAGIC = 'CEAICFG1';
  // Untrusted-file guards: a corrupt/hostile config can claim absurd sizes.
  MAX_PROVIDERS = 100;
  MAX_MODELS_PER_PROVIDER = 1000;
  MAX_CONFIG_FILE_SIZE = 8 * 1024 * 1024;   // 8 MiB; refuse before allocating

// Save/Load against an explicit filename (the caller decides the path).
// Return False and set Error on any failure; on Load failure Settings is set to nil.
function AIConfigStore_Save(Settings: TAISettings; const FileName: string; out Error: string): boolean;
function AIConfigStore_Load(out Settings: TAISettings; const FileName: string; out Error: string): boolean;

// Convenience: the eventual real config path.
function AIConfigStore_DefaultFileName: string;

{$if defined(windows) and defined(AICONFIG_TEST)}
// Test-only: encrypt an arbitrary UTF-8 INI plaintext into a valid magic+cipher
// blob, so tests can exercise the load-time trust boundary with crafted content.
// Returns '' and sets Error on failure. Not for production use.
function AIConfigStore_TestEncrypt(const PlainText: rawbytestring; out Error: string): rawbytestring;

type
  // Test-only seam: override the rename primitive used by Save so a test can force
  // promote/rollback failures deterministically. Pass nil to restore real RenameFile.
  TRenameFunc = function(const src, dst: string): boolean;
procedure AIConfigStore_TestSetRenameHook(hook: TRenameFunc);
{$endif}

implementation

{$ifdef windows}
uses
  Windows;
{$endif}

const
  SUnsupported = 'Encrypted AI config storage requires Windows (DPAPI); no plaintext fallback is provided';

// --- INI (de)serialization ---------------------------------------------------

function SerializeToText(Settings: TAISettings): rawbytestring;
var ini: TMemIniFile; sl: TStringList; ms: TMemoryStream;
    i, m: integer; sec: string; p: TAIProvider;
begin
  Result := '';
  ini := TMemIniFile.Create('');
  sl := TStringList.Create;
  ms := TMemoryStream.Create;
  try
    ini.WriteString('settings', 'active', Settings.ActiveProviderID);
    ini.WriteInteger('settings', 'count', Settings.Count);
    for i := 0 to Settings.Count - 1 do
    begin
      p := Settings.Providers[i];
      sec := 'provider' + IntToStr(i);
      ini.WriteString(sec, 'id', p.ID);
      ini.WriteString(sec, 'name', p.Name);
      ini.WriteString(sec, 'protocol', ProtocolToStr(p.Protocol));
      ini.WriteString(sec, 'baseurl', p.BaseURL);
      ini.WriteString(sec, 'apikey', p.APIKey);
      ini.WriteString(sec, 'defaultmodel', p.DefaultModel);
      ini.WriteInteger(sec, 'timeout', p.TimeoutMS);
      ini.WriteInteger(sec, 'modelcount', p.Models.Count);
      for m := 0 to p.Models.Count - 1 do
        ini.WriteString(sec, 'model' + IntToStr(m), p.Models[m]);
    end;
    ini.GetStrings(sl);
    sl.SaveToStream(ms, TEncoding.UTF8);   // lossless UTF-8, no codepage guessing
    SetLength(Result, ms.Size);
    if ms.Size > 0 then
      Move(ms.Memory^, Result[1], ms.Size);
  finally
    ms.Free;
    sl.Free;
    ini.Free;
  end;
end;

// Parse INI text into a fresh TAISettings. Returns nil (and Error) on malformed input.
function DeserializeFromText(const Text: rawbytestring; out Error: string): TAISettings;
var ini: TMemIniFile; sl: TStringList; ms: TMemoryStream;
    i, m, cnt, mc: integer; sec, idStr: string;
    p: TAIProvider; proto: TAIProtocol; s: TAISettings;
begin
  Result := nil;
  Error := '';
  s := nil;
  ini := TMemIniFile.Create('');
  sl := TStringList.Create;
  ms := TMemoryStream.Create;
  try
    try
      if Length(Text) > 0 then
        ms.WriteBuffer(Text[1], Length(Text));
      ms.Position := 0;
      sl.LoadFromStream(ms, TEncoding.UTF8);   // lossless UTF-8 decode
      ini.SetStrings(sl);

      if not ini.SectionExists('settings') then
      begin Error := 'Missing [settings] section'; Exit; end;

      cnt := ini.ReadInteger('settings', 'count', -1);
      if cnt < 0 then
      begin Error := 'Invalid provider count'; Exit; end;
      if cnt > MAX_PROVIDERS then
      begin Error := 'Provider count exceeds maximum ('+IntToStr(MAX_PROVIDERS)+')'; Exit; end;

      s := TAISettings.Create;
      s.ActiveProviderID := ini.ReadString('settings', 'active', '');
      for i := 0 to cnt - 1 do
      begin
        sec := 'provider' + IntToStr(i);
        if not ini.SectionExists(sec) then
        begin Error := 'Missing section '+sec; Exit; end;
        p := TAIProvider.Create;
        s.AddProvider(p);   // owned by s now; freed if we bail
        // The stored ID is authoritative and mandatory: a blank or non-GUID ID is
        // a corrupt/hostile file. Never silently mint a replacement — that would
        // let a hand-made file with no ID (or a tampered one) load as valid and
        // orphan any ActiveProviderID reference. Full GUID-shape check happens in
        // Validate; here we just require the key to be present and non-blank.
        idStr := Trim(ini.ReadString(sec, 'id', ''));
        if idStr = '' then
        begin Error := 'Missing provider id in '+sec; Exit; end;
        p.ID := idStr;
        p.Name := ini.ReadString(sec, 'name', '');
        if not StrToProtocol(ini.ReadString(sec, 'protocol', 'openai'), proto) then
        begin Error := 'Unknown protocol in '+sec; Exit; end;
        p.Protocol := proto;
        p.BaseURL := ini.ReadString(sec, 'baseurl', '');
        p.APIKey := ini.ReadString(sec, 'apikey', '');
        p.DefaultModel := ini.ReadString(sec, 'defaultmodel', '');
        p.TimeoutMS := ini.ReadInteger(sec, 'timeout', 0);
        mc := ini.ReadInteger(sec, 'modelcount', 0);
        if mc < 0 then
        begin Error := 'Negative model count in '+sec; Exit; end;
        if mc > MAX_MODELS_PER_PROVIDER then
        begin Error := 'Model count exceeds maximum in '+sec; Exit; end;
        for m := 0 to mc - 1 do
        begin
          if not ini.ValueExists(sec, 'model' + IntToStr(m)) then
          begin Error := 'Missing model key model'+IntToStr(m)+' in '+sec; Exit; end;
          p.Models.Add(ini.ReadString(sec, 'model' + IntToStr(m), ''));
        end;
      end;

      // Never trust the file: the fully assembled settings must be valid before
      // we hand ownership to the caller.
      if not s.Validate(Error) then
      begin Error := 'Invalid config content: ' + Error; Exit; end;

      Result := s;
      s := nil;   // ownership transferred to caller
    except
      on E: Exception do
        Error := 'Parse error: ' + E.Message;
    end;
  finally
    s.Free;       // freed only if we did not transfer ownership
    ms.Free;
    sl.Free;
    ini.Free;
  end;
end;

// --- Encryption --------------------------------------------------------------

{$ifdef windows}
type
  DATA_BLOB = record
    cbData: DWORD;
    pbData: PBYTE;
  end;
  PDATA_BLOB = ^DATA_BLOB;

const
  CRYPTPROTECT_UI_FORBIDDEN = $1;

function CryptProtectData(pDataIn: PDATA_BLOB; szDataDescr: LPCWSTR;
  pOptionalEntropy: PDATA_BLOB; pvReserved: Pointer; pPromptStruct: Pointer;
  dwFlags: DWORD; pDataOut: PDATA_BLOB): BOOL; stdcall; external 'crypt32.dll' name 'CryptProtectData';
function CryptUnprotectData(pDataIn: PDATA_BLOB; ppszDataDescr: Pointer;
  pOptionalEntropy: PDATA_BLOB; pvReserved: Pointer; pPromptStruct: Pointer;
  dwFlags: DWORD; pDataOut: PDATA_BLOB): BOOL; stdcall; external 'crypt32.dll' name 'CryptUnprotectData';

// App-specific entropy passed to DPAPI. This is NOT a key and NOT an authorization
// boundary: the bytes are public (they live in this binary), so it does not stop a
// determined same-user process from decrypting the blob. It only namespaces our
// ciphertext so an unrelated app must supply the same entropy to unprotect it —
// the real confidentiality boundary is the current-user DPAPI master key.
const
  AIENTROPY: array[0..15] of byte =
    ($43, $45, $2D, $41, $49, $2D, $43, $46, $47, $2D, $76, $31, $9A, $3F, $71, $C8);

procedure InitBlob(out b: DATA_BLOB; const data: rawbytestring);
begin
  b.cbData := Length(data);
  if b.cbData > 0 then
    b.pbData := PBYTE(@data[1])
  else
    b.pbData := nil;
end;

function ProtectBytes(const plain: rawbytestring; out cipher: rawbytestring; out Error: string): boolean;
var inB, entB, outB: DATA_BLOB;
begin
  Result := False;
  cipher := '';
  InitBlob(inB, plain);
  entB.cbData := SizeOf(AIENTROPY);
  entB.pbData := @AIENTROPY[0];
  outB := Default(DATA_BLOB);   // typed zero-init the flow analyzer credits (FillChar's untyped param it does not)
  if not CryptProtectData(@inB, nil, @entB, nil, nil, CRYPTPROTECT_UI_FORBIDDEN, @outB) then
  begin
    Error := 'CryptProtectData failed (error ' + IntToStr(GetLastError) + ')';
    Exit;
  end;
  try
    SetLength(cipher, outB.cbData);
    if outB.cbData > 0 then
      Move(outB.pbData^, cipher[1], outB.cbData);
    Result := True;
  finally
    LocalFree(HLOCAL(outB.pbData));
  end;
end;

function UnprotectBytes(const cipher: rawbytestring; out plain: rawbytestring; out Error: string): boolean;
var inB, entB, outB: DATA_BLOB;
begin
  Result := False;
  plain := '';
  InitBlob(inB, cipher);
  entB.cbData := SizeOf(AIENTROPY);
  entB.pbData := @AIENTROPY[0];
  outB := Default(DATA_BLOB);   // typed zero-init the flow analyzer credits (FillChar's untyped param it does not)
  if not CryptUnprotectData(@inB, nil, @entB, nil, nil, CRYPTPROTECT_UI_FORBIDDEN, @outB) then
  begin
    Error := 'CryptUnprotectData failed (error ' + IntToStr(GetLastError) + '); data corrupt or from another user';
    Exit;
  end;
  try
    SetLength(plain, outB.cbData);
    if outB.cbData > 0 then
      Move(outB.pbData^, plain[1], outB.cbData);
    Result := True;
  finally
    LocalFree(HLOCAL(outB.pbData));
  end;
end;
{$endif}

// --- Rename indirection ------------------------------------------------------
// Save routes every rename through DoRename so a test seam can force failures.
// In production (no AICONFIG_TEST) this is a direct call to RenameFile. The seam
// only exists where the interface declares it: Windows + AICONFIG_TEST.

{$if defined(windows) and defined(AICONFIG_TEST)}
var
  gRenameHook: TRenameFunc = nil;   // TRenameFunc declared in interface

procedure AIConfigStore_TestSetRenameHook(hook: TRenameFunc);
begin
  gRenameHook := hook;
end;
{$endif}

function DoRename(const src, dst: string): boolean;
begin
  {$if defined(windows) and defined(AICONFIG_TEST)}
  if Assigned(gRenameHook) then Exit(gRenameHook(src, dst));
  {$endif}
  Result := RenameFile(src, dst);
end;

// --- Raw file helpers --------------------------------------------------------

procedure WriteAllBytes(const fn: string; const data: rawbytestring);
var fs: TFileStream;
begin
  fs := TFileStream.Create(fn, fmCreate);
  try
    if Length(data) > 0 then
      fs.WriteBuffer(data[1], Length(data));
  finally fs.Free; end;
end;

function ReadAllBytes(const fn: string): rawbytestring;
var fs: TFileStream;
begin
  Result := '';
  fs := TFileStream.Create(fn, fmOpenRead or fmShareDenyWrite);
  try
    // Refuse absurd sizes BEFORE allocating: a hostile file can claim gigabytes.
    if fs.Size > MAX_CONFIG_FILE_SIZE then
      raise Exception.CreateFmt(
        'Config file too large (%d bytes exceeds maximum size %d)',
        [fs.Size, Int64(MAX_CONFIG_FILE_SIZE)]);
    SetLength(Result, fs.Size);
    if fs.Size > 0 then
      fs.ReadBuffer(Result[1], fs.Size);
  finally fs.Free; end;
end;

// --- Public API --------------------------------------------------------------

function AIConfigStore_Save(Settings: TAISettings; const FileName: string; out Error: string): boolean;
{$ifdef windows}
var plain, cipher, blob: rawbytestring; tmp, bak: string; hadOld, madeBak: boolean;
    work: TAISettings; i: integer;
begin
  Result := False;
  Error := '';
  tmp := FileName + '.tmp';
  bak := FileName + '.bak';
  hadOld := FileExists(FileName);
  madeBak := False;
  // One outer guard around EVERY stage — validate, clone, serialize, encrypt AND
  // file I/O. Any of them can raise (OOM on a huge clone, DPAPI, disk full); none
  // may escape this function. Failure => False + explicit Error, never a partial.
  try
    if Settings = nil then begin Error := 'Settings is nil'; Exit; end;

    // Validate + normalize on a clone so a bad object is never written and the
    // caller's object is never mutated by a save.
    if not Settings.Validate(Error) then
    begin Error := 'Refusing to save invalid settings: ' + Error; Exit; end;

    work := Settings.Clone;
    try
      for i := 0 to work.Count - 1 do
        work.Providers[i].Normalize;
      plain := SerializeToText(work);
    finally
      work.Free;
    end;

    if not ProtectBytes(plain, cipher, Error) then Exit;
    blob := AICONFIG_MAGIC + cipher;

    WriteAllBytes(tmp, blob);                   // 1) write new content to tmp

    if hadOld then
    begin
      if FileExists(bak) then SysUtils.DeleteFile(bak);
      if not DoRename(FileName, bak) then        // 2) move current aside
      begin Error := 'Could not back up existing config'; Exit; end;
      madeBak := True;
    end;

    if not DoRename(tmp, FileName) then          // 3) promote tmp to final
    begin
      // Promotion failed. Try to put the original back.
      if madeBak then
      begin
        if DoRename(bak, FileName) then          //   rollback succeeded
          Error := 'Could not replace config file; original restored'
        else
          // Rollback ALSO failed: the live file is gone but the original is intact
          // in .bak. Report the recovery path explicitly so it is never lost.
          Error := 'Could not replace config file and could not restore original; '
                 + 'previous config preserved in "' + bak + '"';
      end
      else
        Error := 'Could not replace config file';
      Exit;
    end;

    if madeBak then SysUtils.DeleteFile(bak);             // 4) commit
    Result := True;
  except
    on E: Exception do
      Error := 'Save failed: ' + E.Message;    // access denied, bad path, disk full…
  end;

  if not Result then
  begin
    // Best-effort cleanup; must not raise or clobber the diagnostic Error.
    try
      if FileExists(tmp) then SysUtils.DeleteFile(tmp);
      // If we made a bak, never promoted tmp, and the final slot is empty, restore
      // it so a plain write failure still leaves the original in place.
      if madeBak and (not FileExists(FileName)) and FileExists(bak) then
        DoRename(bak, FileName);
    except
      // swallow: rollback/cleanup errors must not mask the primary failure
    end;
  end;
end;
{$else}
begin
  Result := False;
  Error := SUnsupported;
  // no file is written: no plaintext fallback
end;
{$endif}

function AIConfigStore_Load(out Settings: TAISettings; const FileName: string; out Error: string): boolean;
{$ifdef windows}
var blob, cipher, plain: rawbytestring;
begin
  Settings := nil;
  Result := False;
  Error := '';

  // One outer guard around the ENTIRE load path. Copy/UnprotectBytes and the
  // Deserialize assignment can all raise; none may escape. Any failure => False
  // + explicit Error, Settings nil — never a partial object.
  try
    if not FileExists(FileName) then
    begin Error := 'Config file not found'; Exit; end;

    try
      blob := ReadAllBytes(FileName);   // may raise: directory, sharing, huge, denied
    except
      on E: Exception do
      begin Error := 'Could not read config file: ' + E.Message; Exit; end;
    end;

    if (Length(blob) < Length(AICONFIG_MAGIC) + 1) or
       (Copy(blob, 1, Length(AICONFIG_MAGIC)) <> AICONFIG_MAGIC) then
    begin Error := 'Not a valid AI config file (bad magic or truncated)'; Exit; end;

    cipher := Copy(blob, Length(AICONFIG_MAGIC) + 1, MaxInt);
    if not UnprotectBytes(cipher, plain, Error) then Exit;

    // DeserializeFromText already contains its own try/except and validates the
    // result; it returns nil (never a partial object) on any failure.
    Settings := DeserializeFromText(plain, Error);
    if Settings = nil then Exit;   // Error already set
    Result := True;
  except
    on E: Exception do
    begin
      FreeAndNil(Settings);      // drop any partial object before returning nil
      Result := False;
      if Error = '' then Error := 'Load failed: ' + E.Message;
    end;
  end;
end;
{$else}
begin
  Settings := nil;
  Result := False;
  Error := SUnsupported;
end;
{$endif}

{$if defined(windows) and defined(AICONFIG_TEST)}
function AIConfigStore_TestEncrypt(const PlainText: rawbytestring; out Error: string): rawbytestring;
var cipher: rawbytestring;
begin
  Result := '';
  Error := '';
  if not ProtectBytes(PlainText, cipher, Error) then Exit;
  Result := AICONFIG_MAGIC + cipher;
end;
{$endif}

function AIConfigStore_DefaultFileName: string;
begin
  // ponytail: hard-wires the bare filename; real caller passes CheatEngineDir + this.
  // add when: wiring into MainUnit, prepend CheatEngineDir there.
  Result := 'ce-ai.config';
end;

end.
