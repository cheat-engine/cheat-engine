unit AIOpenAIAdapter;

{$mode objfpc}{$H+}

// OpenAI-compatible chat/completions JSON builder + parser (slice 4A).
// Pure: no I/O, no transport. Uses fpjson for all escaping/parsing.

interface

function BuildOpenAIRequest(const Model, UserPrompt: UTF8String;
  out Body, ErrorText: UTF8String): Boolean;

// Reads choices[0].message.content. Returns False (with ErrorText) on any
// malformed/empty/missing/wrong-type/error-shape response.
function ParseOpenAIResponse(const ResponseBody: UTF8String;
  out Reply, ErrorText: UTF8String): Boolean;

implementation

uses
  SysUtils, fpjson;

const
  SystemPrompt = 'Provide advice only; do not claim you executed changes.';
  MaxBodyBytes = 8 * 1024 * 1024;   // 8 MiB request body cap

function BuildOpenAIRequest(const Model, UserPrompt: UTF8String;
  out Body, ErrorText: UTF8String): Boolean;
var
  root, sys, usr: TJSONObject;
  msgs: TJSONArray;
begin
  Result := False;
  Body := '';
  ErrorText := '';
  if Trim(Model) = '' then
  begin
    ErrorText := 'Model must not be blank';
    Exit;
  end;
  if Trim(UserPrompt) = '' then
  begin
    ErrorText := 'Prompt must not be blank';
    Exit;
  end;
  root := TJSONObject.Create;
  try
    try
      // A raising Add would leave a just-created child un-parented, so it can't
      // be reclaimed by root.Free. Hold each child in a local, transfer it, and
      // null the local only once the owning Add has returned; the inner finally
      // frees whatever is still owned by us.
      msgs := nil;
      sys := nil;
      usr := nil;
      try
        root.Add('model', Model);

        sys := TJSONObject.Create;
        sys.Add('role', 'system');
        sys.Add('content', SystemPrompt);

        usr := TJSONObject.Create;
        usr.Add('role', 'user');
        usr.Add('content', UserPrompt);

        msgs := TJSONArray.Create;
        msgs.Add(sys);
        sys := nil;          // ownership transferred to msgs
        msgs.Add(usr);
        usr := nil;          // ownership transferred to msgs
        root.Add('messages', msgs);
        msgs := nil;         // ownership transferred to root

        Body := root.AsJSON;
        if Length(Body) > MaxBodyBytes then
        begin
          Body := '';
          ErrorText := 'Request body exceeds 8 MiB cap';
          Exit;
        end;
        Result := True;
      finally
        // Free any child whose owning Add did not complete; nil once transferred.
        sys.Free;
        usr.Free;
        msgs.Free;
      end;
    except
      on E: Exception do
      begin
        Body := '';
        ErrorText := 'Failed to build request: ' + E.Message;
        Result := False;
      end;
    end;
  finally
    root.Free;
  end;
end;

function ParseOpenAIResponse(const ResponseBody: UTF8String;
  out Reply, ErrorText: UTF8String): Boolean;
var
  root: TJSONData;
  choices: TJSONArray;
  msg, choice0: TJSONObject;
  contentNode, errNode: TJSONData;
begin
  Result := False;
  Reply := '';
  ErrorText := '';
  if Trim(ResponseBody) = '' then
  begin
    ErrorText := 'Empty response body';
    Exit;
  end;
  try
    root := GetJSON(ResponseBody);
  except
    on E: Exception do
    begin
      ErrorText := 'Malformed JSON: ' + E.Message;
      Exit;
    end;
  end;

  try
   try
    // Surface an API error shape as a failure with its message.
    errNode := root.FindPath('error');
    if errNode <> nil then
    begin
      ErrorText := 'API error';
      if (errNode.JSONType = jtObject) and
         (TJSONObject(errNode).Find('message', jtString) <> nil) then
        ErrorText := 'API error: ' + TJSONObject(errNode).Get('message', '');
      Exit;
    end;

    if (root.JSONType <> jtObject) or
       (TJSONObject(root).Find('choices') = nil) or
       (TJSONObject(root).Find('choices').JSONType <> jtArray) then
    begin
      ErrorText := 'Response missing choices array';
      Exit;
    end;
    choices := TJSONObject(root).Arrays['choices'];
    if choices.Count = 0 then
    begin
      ErrorText := 'Response has no choices';
      Exit;
    end;
    if choices.Items[0].JSONType <> jtObject then
    begin
      ErrorText := 'Malformed choice';
      Exit;
    end;
    choice0 := TJSONObject(choices.Items[0]);
    if (choice0.Find('message') = nil) or
       (choice0.Find('message').JSONType <> jtObject) then
    begin
      ErrorText := 'Choice missing message';
      Exit;
    end;
    msg := choice0.Objects['message'];
    contentNode := msg.Find('content');
    if (contentNode = nil) or (contentNode.JSONType <> jtString) then
    begin
      ErrorText := 'Message content missing or not a string';
      Exit;
    end;
    Reply := contentNode.AsString;
    if Reply = '' then
    begin
      ErrorText := 'Message content is empty';
      Exit;
    end;
    Result := True;
  except
    on E: Exception do
    begin
      Reply := '';
      ErrorText := 'Failed to parse response: ' + E.Message;
      Result := False;
    end;
   end;
  finally
    root.Free;
  end;
end;

end.
