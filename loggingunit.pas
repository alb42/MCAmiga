unit LoggingUnit;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils;

procedure LogOut(const Msg: string);

var
  LogEnabled: Boolean = False;

implementation

var
  LogFilename: string;

procedure LogOut(const Msg: string);
var
  F: TextFile;
  Line: string;
begin
  if not LogEnabled then
    Exit;

  if LogFilename = '' then
    LogFilename := 'PROGDIR:MCAmiga_' + FormatDateTime('YYYYMMDD_hhnnss', Now) + '.log';

  Line := FormatDateTime('hh:nn:ss.zzz', Now) + '  ' + Msg;
  try
    AssignFile(F, LogFilename);
    if FileExists(LogFilename) then
      Append(F)
    else
      Rewrite(F);
    try
      WriteLn(F, Line);
      Flush(F);
    finally
      CloseFile(F);
    end;
  except
    // ignore write exceptions
  end;
end;

end.

