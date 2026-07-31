program testaihttpclient;

{$mode objfpc}{$H+}

// Test-first console runner for AIHttpClient.pas.
// Assert-based: any failed Check sets ExitCode=1.
//
// Pure tests (URL parsing, redaction, timeout clamp, response cap) run everywhere and
// need -dAIHTTP_TEST to reach the internal helpers.
//
// Integration tests are OPT-IN: pass a mock base URL as the first argument, e.g.
//   testaihttpclient.exe http://127.0.0.1:8799
// They exercise PostJSON against tests/mockserver.py. Without the arg they are skipped.

uses
  SysUtils, Classes, AIHttpClient;

var
  Failures: integer = 0;

procedure Check(cond: boolean; const msg: string);
begin
  if cond then
    writeln('  PASS: ', msg)
  else
  begin
    writeln('  FAIL: ', msg);
    Inc(Failures);
  end;
end;

{$IFDEF AIHTTP_TEST}
procedure ExpectParse(const URL: UTF8String; wantOK: boolean;
  const wantHost: UTF8String; wantPort: Word; const wantPath: UTF8String; wantSecure: boolean);
var p: TParsedURL; err: UTF8String; ok: boolean;
begin
  ok := AIHttp_ParseURL(URL, p, err);
  if ok <> wantOK then
  begin Check(False, 'parse ok mismatch for "'+URL+'" (err='+err+')'); Exit; end;
  if not wantOK then
  begin Check(True, 'rejected "'+URL+'" ('+err+')'); Exit; end;
  Check((p.Host = wantHost) and (p.Port = wantPort) and (p.Path = wantPath) and (p.Secure = wantSecure),
    Format('parsed "%s" -> host=%s port=%d path=%s secure=%s', [URL, p.Host, p.Port, p.Path, BoolToStr(p.Secure, True)]));
end;

procedure TestParseValid;
begin
  writeln('TestParseValid');
  ExpectParse('https://api.openai.com/v1/chat', True, 'api.openai.com', 443, '/v1/chat', True);
  ExpectParse('https://api.openai.com', True, 'api.openai.com', 443, '/', True);           // default path
  ExpectParse('https://h/v1?a=b&c=d', True, 'h', 443, '/v1?a=b&c=d', True);                 // query in path
  ExpectParse('https://host:8443/x', True, 'host', 8443, '/x', True);
  ExpectParse('http://localhost:11434/v1', True, 'localhost', 11434, '/v1', False);         // loopback http
  ExpectParse('http://127.0.0.1/x', True, '127.0.0.1', 80, '/x', False);
  ExpectParse('http://127.0.0.2:1234/v1', True, '127.0.0.2', 1234, '/v1', False);           // 127/8 loopback
  ExpectParse('http://[::1]:8080/v1', True, '::1', 8080, '/v1', False);                     // IPv6 loopback, brackets stripped
  ExpectParse('https://[2606:4700:4700::1111]/dns', True, '2606:4700:4700::1111', 443, '/dns', True);
end;

procedure TestParseReject;
begin
  writeln('TestParseReject');
  ExpectParse('http://api.openai.com/v1', False, '', 0, '', False);          // remote http
  ExpectParse('http://128.0.0.1/v1', False, '', 0, '', False);               // 128.x not loopback
  ExpectParse('http://remote.example/path@localhost', False, '', 0, '', False); // path@localhost bypass -> host is remote
  ExpectParse('http://user:pass@localhost/v1', False, '', 0, '', False);     // userinfo rejected outright
  ExpectParse('http://user@localhost/v1', False, '', 0, '', False);          // userinfo (no password) rejected
  ExpectParse('http://[::1/v1', False, '', 0, '', False);                    // unterminated IPv6 bracket
  ExpectParse('https://host:99999/x', False, '', 0, '', False);             // port out of range
  ExpectParse('https://host:abc/x', False, '', 0, '', False);               // non-numeric port
  ExpectParse('https://host:/x', False, '', 0, '', False);                  // empty port
  ExpectParse('api.openai.com/v1', False, '', 0, '', False);                 // no scheme
  ExpectParse('ftp://example.com/x', False, '', 0, '', False);               // wrong scheme
  ExpectParse('https:///path', False, '', 0, '', False);                     // empty host
  ExpectParse('', False, '', 0, '', False);                                  // empty
  ExpectParse('https://', False, '', 0, '', False);                          // scheme only
end;

procedure TestValidTimeout;
begin
  writeln('TestValidTimeout');
  Check(not AIHttp_ValidTimeout(0), '0 is out of range');
  Check(not AIHttp_ValidTimeout(AIHTTP_MIN_TIMEOUT - 1), 'just below min rejected');
  Check(AIHttp_ValidTimeout(AIHTTP_MIN_TIMEOUT), 'exact min accepted');
  Check(AIHttp_ValidTimeout(30000), 'mid-range accepted');
  Check(AIHttp_ValidTimeout(AIHTTP_MAX_TIMEOUT), 'exact max accepted');
  Check(not AIHttp_ValidTimeout(AIHTTP_MAX_TIMEOUT + 1), 'just above max rejected');
  Check(not AIHttp_ValidTimeout(1000000), 'huge rejected');
end;

procedure TestCapExceeded;
begin
  writeln('TestCapExceeded');
  Check(not AIHttp_CapExceeded(0, AIHTTP_MAX_RESPONSE), 'exactly 8 MiB is allowed');
  Check(AIHttp_CapExceeded(0, AIHTTP_MAX_RESPONSE + 1), 'one over 8 MiB rejected');
  Check(not AIHttp_CapExceeded(AIHTTP_MAX_RESPONSE - 10, 10), 'fills exactly to cap allowed');
  Check(AIHttp_CapExceeded(AIHTTP_MAX_RESPONSE - 10, 11), 'chunk that would overflow cap rejected');
  Check(AIHttp_CapExceeded(High(SizeInt) - 5, 100), 'integer overflow guarded');
end;

procedure TestValidHeaderLine;
var crlf: UTF8String;
begin
  writeln('TestValidHeaderLine');
  // Well-formed lines accepted.
  Check(AIHttp_ValidHeaderLine('Authorization: Bearer sk-abc'), 'valid Authorization accepted');
  Check(AIHttp_ValidHeaderLine('X-API-Key: k'), 'valid X-API-Key accepted');
  Check(AIHttp_ValidHeaderLine('Content-Type:application/json'), 'no space after colon accepted');

  // CR/LF injection in a NON-sensitive entry: a crafted value smuggling a second line.
  Check(not AIHttp_ValidHeaderLine('X-Trace: a'#13#10'Authorization: Bearer injected'),
    'CRLF-injected Authorization via non-sensitive header rejected');
  Check(not AIHttp_ValidHeaderLine('X-Trace: a'#10'x-api-key: injected'),
    'bare-LF-injected x-api-key rejected');
  Check(not AIHttp_ValidHeaderLine('X-Trace: a'#13'more'), 'bare CR rejected');

  // CR/LF injection inside a SENSITIVE entry's own value.
  Check(not AIHttp_ValidHeaderLine('Authorization: Bearer sk'#13#10'X-Evil: 1'),
    'CRLF inside Authorization value rejected');

  // Embedded NUL: WinHTTP (DWORD(-1)) treats the wide header as NUL-terminated, so the
  // suffix after #0 is silently dropped from the request while the redactor still sees the
  // full Pascal string -> the byte WinHTTP actually sends can differ from what redaction
  // covers. Reject #0 in value and name, sensitive and non-sensitive alike.
  Check(not AIHttp_ValidHeaderLine('X-Trace: a'#0'trailing'), 'NUL in non-sensitive value rejected');
  Check(not AIHttp_ValidHeaderLine('Authorization: Bearer sk'#0'-secret'),
    'NUL in Authorization value rejected');
  Check(not AIHttp_ValidHeaderLine('X-API-Key: k'#0'ey'), 'NUL in x-api-key value rejected');
  Check(not AIHttp_ValidHeaderLine('X-Bad'#0'Name: v'), 'NUL in field-name rejected');

  // Malformed / empty field-names.
  Check(not AIHttp_ValidHeaderLine(': novalue'), 'empty field-name rejected');
  Check(not AIHttp_ValidHeaderLine('no-colon-here'), 'missing colon rejected');
  Check(not AIHttp_ValidHeaderLine('bad name: v'), 'space in field-name rejected');
  Check(not AIHttp_ValidHeaderLine('bad(name): v'), 'non-tchar in field-name rejected');

  crlf := 'A: b'#13#10;   // trailing CRLF also rejected
  Check(not AIHttp_ValidHeaderLine(crlf), 'trailing CRLF rejected');
end;

procedure TestRedaction;
var h: TStringList; redacted: UTF8String;
begin
  writeln('TestRedaction');
  h := TStringList.Create;
  try
    h.Add('Authorization: Bearer sk-supersecret-abc');
    h.Add('X-API-KEY: my-secret-key-123');            // upper-case header name
    h.Add('Content-Type: application/json');           // not sensitive
    h.Add('authorization:');                           // blank value -> must NOT redact empty string

    redacted := AIHttp_Redact(
      'HTTP 401. body: {"key":"my-secret-key-123","auth":"Bearer sk-supersecret-abc","ct":"application/json"}', h);

    Check(Pos('sk-supersecret-abc', redacted) = 0, 'Authorization token removed');
    Check(Pos('my-secret-key-123', redacted) = 0, 'x-api-key value removed (case-insensitive header)');
    Check(Pos('***REDACTED***', redacted) > 0, 'redaction marker present');
    Check(Pos('application/json', redacted) > 0, 'non-sensitive content preserved');
    Check(redacted <> '***REDACTED***', 'blank-value sensitive header did not nuke whole text');
  finally
    h.Free;
  end;
end;
{$ENDIF}

procedure TestNonWindowsUnsupported;
{$IFNDEF WINDOWS}
var status: DWORD; body, err: UTF8String; ok: boolean; h: TStringList;
{$ENDIF}
begin
  writeln('TestNonWindowsUnsupported');
  {$IFDEF WINDOWS}
  Check(True, 'skipped on Windows (native transport present)');
  {$ELSE}
  h := TStringList.Create;
  try
    ok := PostJSON('https://api.openai.com/v1', h, '{}', 30000, status, body, err);
    Check(not ok, 'non-Windows PostJSON returns false');
    Check(err <> '', 'non-Windows PostJSON reports explicit unsupported error');
    Check(status = 0, 'non-Windows leaves StatusCode 0 (no network fallback)');
    Check(body = '', 'non-Windows leaves ResponseBody empty');
  finally h.Free; end;
  {$ENDIF}
end;

{$IFDEF WINDOWS}
// Public contract: an out-of-range TimeoutMS is rejected before any socket is opened.
// The range check runs after URL parse but before WinHttpOpen, so this makes no network
// call even though the URL is well-formed.
procedure TestTimeoutRejectedNoNetwork;
var h: TStringList; ok: boolean; status: DWORD; body, err: UTF8String;
begin
  writeln('TestTimeoutRejectedNoNetwork');
  h := TStringList.Create;
  try
    ok := PostJSON('http://127.0.0.1:1/x', h, '{}', 0, status, body, err);
    Check(not ok, 'timeout 0 rejected');
    Check(status = 0, 'timeout 0: no status (no request sent)');
    Check(Pos('out of range', err) > 0, 'timeout 0: reports out-of-range error');

    ok := PostJSON('http://127.0.0.1:1/x', h, '{}', 300001, status, body, err);
    Check(not ok, 'timeout 300001 rejected');
    Check(Pos('out of range', err) > 0, 'timeout 300001: reports out-of-range error');
  finally h.Free; end;
end;

// Public contract: PostJSON rejects unsafe requests BEFORE any socket is opened —
// remote HTTP, URL userinfo, and CR/LF header injection. Uses port 1 with a short-but-
// valid timeout; the rejection happens at parse/validate time so nothing is sent.
procedure TestPostJSONRejectsNoNetwork;
var h: TStringList; ok: boolean; status: DWORD; body, err: UTF8String;
begin
  writeln('TestPostJSONRejectsNoNetwork');

  // remote HTTP (non-loopback) rejected at parse.
  h := TStringList.Create;
  try
    ok := PostJSON('http://api.openai.com/v1', h, '{}', 30000, status, body, err);
    Check(not ok, 'remote http rejected');
    Check(status = 0, 'remote http: no status (nothing sent)');
    Check(body = '', 'remote http: no body');
  finally h.Free; end;

  // userinfo in authority rejected at parse.
  h := TStringList.Create;
  try
    ok := PostJSON('https://user:pass@api.example/v1', h, '{}', 30000, status, body, err);
    Check(not ok, 'userinfo URL rejected');
    Check(status = 0, 'userinfo: no status (nothing sent)');
  finally h.Free; end;

  // CR/LF header injection rejected before any WinHTTP call. Loopback+valid timeout,
  // so only the header validator can be what stops it.
  h := TStringList.Create;
  try
    h.Add('X-Trace: a'#13#10'Authorization: Bearer injected');
    ok := PostJSON('http://127.0.0.1:1/x', h, '{}', 30000, status, body, err);
    Check(not ok, 'CRLF-injected header rejected');
    Check(status = 0, 'CRLF header: no status (nothing sent)');
    Check(Pos('injected', err) = 0, 'CRLF header: injected value not echoed in error');
    Check(Pos('invalid header', err) > 0, 'CRLF header: reports invalid-header error');
  finally h.Free; end;

  // NUL header injection rejected before any WinHTTP call. A sensitive header carrying an
  // embedded #0 must fail closed: no request, no status, and the secret suffix (which
  // WinHTTP would have truncated away past the redactor's view) never echoed in the error.
  h := TStringList.Create;
  try
    h.Add('Authorization: Bearer sk'#0'-nul-secret-abc');
    ok := PostJSON('http://127.0.0.1:1/x', h, '{}', 30000, status, body, err);
    Check(not ok, 'NUL-injected header rejected');
    Check(status = 0, 'NUL header: no status (nothing sent)');
    Check(body = '', 'NUL header: no body');
    Check(Pos('nul-secret-abc', err) = 0, 'NUL header: secret suffix not echoed in error');
    Check(Pos('invalid header', err) > 0, 'NUL header: reports invalid-header error');
  finally h.Free; end;
end;
{$ENDIF}

// ---- Optional integration tests (require the Python mock; opt-in via first arg) ----

procedure Post(const BaseURL, PathAndQuery: UTF8String; Headers: TStrings;
  const Body: UTF8String; TimeoutMS: DWORD;
  out ok: boolean; out status: DWORD; out respBody, err: UTF8String);
begin
  ok := PostJSON(BaseURL + PathAndQuery, Headers, Body, TimeoutMS, status, respBody, err);
end;

procedure IntegrationTests(const BaseURL: UTF8String);
var h: TStringList; ok: boolean; status: DWORD; respBody, err: UTF8String; snowman: UTF8String;
begin
  writeln('IntegrationTests against ', BaseURL);

  // Byte-exact needle: U+2603 SNOWMAN = E2 98 83 in UTF-8. Built from raw bytes so the
  // compiler's source codepage cannot transcode it before the comparison.
  SetLength(snowman, 3);
  snowman[1] := #$E2; snowman[2] := #$98; snowman[3] := #$83;

  // 1) 200 with a Unicode body + exact request-body echo.
  h := TStringList.Create;
  try
    h.Add('Content-Type: application/json');
    // Include a multibyte char in the request so we verify exact UTF-8 request bytes.
    Post(BaseURL, '/ok', h, '{"q":"hi ' + snowman + '"}', 30000, ok, status, respBody, err);
    Check(ok, '200: PostJSON returns true (err='+err+')');
    Check(status = 200, '200: status code is 200');
    Check(Length(respBody) > 0, '200: response body received');
    // verify UTF-8 bytes survived intact (response round-trip)
    Check(Pos(snowman, respBody) > 0, '200: snowman U+2603 preserved in UTF-8 body');
    // /ok echoes the request bytes -> proves the client sent our exact UTF-8 request
    Check(Pos('"echo":"{"q":"hi ' + snowman + '"}"', respBody) > 0,
      '200: server received exact UTF-8 request bytes (echoed back)');
  finally h.Free; end;

  // 2) 401 echoing the secret -> must be redacted and return false.
  h := TStringList.Create;
  try
    h.Add('Authorization: Bearer sk-int-secret-987');
    h.Add('X-API-Key: int-key-xyz-654');
    Post(BaseURL, '/echo401', h, '{}', 30000, ok, status, respBody, err);
    Check(not ok, '401: returns false');
    Check(status = 401, '401: status surfaced');
    Check(Pos('sk-int-secret-987', err) = 0, '401: Authorization secret redacted from ErrorText');
    Check(Pos('int-key-xyz-654', err) = 0, '401: x-api-key secret redacted from ErrorText');
    // Contract: on any non-2xx, ResponseBody is cleared entirely (excerpt lives only in
    // ErrorText). This guarantees no secret can survive in the body under any redaction.
    Check(respBody = '', '401: ResponseBody cleared on non-2xx');
    Check(Length(err) <= AIHTTP_MAX_ERRTEXT, '401: ErrorText within 2048 B cap');
  finally h.Free; end;

  // 2b) 401 whose body repeats the secret far past the ErrorText cap: secret must be
  // gone AND the final ErrorText must still be <= 2048 bytes (cap applied AFTER redaction).
  h := TStringList.Create;
  try
    h.Add('Authorization: Bearer sk-repeat-secret-XYZ');
    Post(BaseURL, '/big401', h, '{}', 30000, ok, status, respBody, err);
    Check(not ok, 'big401: returns false');
    Check(status = 401, 'big401: status surfaced');
    Check(Pos('sk-repeat-secret-XYZ', err) = 0, 'big401: secret redacted from ErrorText despite repetition');
    Check(Length(err) <= AIHTTP_MAX_ERRTEXT, 'big401: ErrorText hard-capped <= 2048 B after redaction');
    Check(respBody = '', 'big401: ResponseBody cleared');
  finally h.Free; end;

  // 3) 302 must NOT be followed.
  h := TStringList.Create;
  try
    Post(BaseURL, '/redirect', h, '{}', 30000, ok, status, respBody, err);
    Check(not ok, '302: returns false (no redirect follow)');
    Check((status >= 300) and (status < 400), '302: 3xx status surfaced, not followed');
  finally h.Free; end;

  // 4) >8 MiB response must be capped -> false.
  h := TStringList.Create;
  try
    Post(BaseURL, '/big', h, '{}', 60000, ok, status, respBody, err);
    Check(not ok, '>8MiB: returns false (capped)');
    Check(Length(respBody) <= AIHTTP_MAX_RESPONSE, '>8MiB: response body never exceeds cap');
  finally h.Free; end;

  // 5) timeout.
  h := TStringList.Create;
  try
    Post(BaseURL, '/slow', h, '{}', 5000, ok, status, respBody, err);
    Check(not ok, 'timeout: returns false');
    Check(err <> '', 'timeout: reports an error');
  finally h.Free; end;
end;

begin
  writeln('=== AIHttpClient tests ===');
  {$IFDEF AIHTTP_TEST}
  TestParseValid;
  TestParseReject;
  TestValidTimeout;
  TestCapExceeded;
  TestValidHeaderLine;
  TestRedaction;
  {$IFDEF WINDOWS}
  TestTimeoutRejectedNoNetwork;
  TestPostJSONRejectsNoNetwork;
  {$ENDIF}
  {$ELSE}
  writeln('  (internal helper tests skipped: build without -dAIHTTP_TEST)');
  {$ENDIF}
  TestNonWindowsUnsupported;

  if ParamCount >= 1 then
    IntegrationTests(UTF8String(ParamStr(1)))
  else
    writeln('  (integration tests skipped: no mock base URL argument)');

  writeln;
  if Failures = 0 then
    writeln('ALL PASSED')
  else
  begin
    writeln(Failures, ' FAILURE(S)');
    ExitCode := 1;
  end;
end.
