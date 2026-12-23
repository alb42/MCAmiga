unit EventUnit;

{$mode objfpc}{$H+}

interface

uses
  AppWindowUnit,
  Classes, SysUtils, Video, Keyboard, Mouse, Intuition, Math;

{ TPaintedClass }
type
  TPaintedClass = class
  public
    constructor Create; virtual;
    destructor Destroy; override;
    //
    procedure Paint; virtual;
    procedure Resize; virtual;
  end;

type
  TOnKeyPress = procedure(Key: TKeyEvent);
  TOnMouseEvent = procedure(Me: TMouseEvent);
  TOnResize = procedure(NewWidth, NewHeight: Integer);

const
  ResizeKey = $FFFF0000;

function GetNextKeyEvent: TKeyEvent;
function GetNextMouseEvent(var MouseEvent: TMouseEvent): Boolean;


procedure RunApp;
procedure Terminate;

var
  OnKeyPress: TOnKeyPress = nil;
  OnMouseEvent: TOnMouseEvent = nil;
  OnResize: TOnResize = nil;
  OnIdle: TProcedure = nil;
  ActiveOverlay: TPaintedClass = nil;
implementation
uses
  FileListUnit;

var
  Terminated: Boolean = False;


function GetNextMouseEvent(var MouseEvent: TMouseEvent): Boolean;
begin
  Result := PollMouseEvent(MouseEvent);
  if Result then
  begin
    GetMouseEvent(MouseEvent);
    // Checvk if the upper right edge clicked to change screen
    if FullScreen and (MouseEvent.Action = MouseActionDown) and (MouseEvent.buttons = MouseLeftButton) then
    begin
      if InRange(MouseEvent.X, ScreenWidth -3, ScreenWidth - 1) and (MouseEvent.Y = 0) then
      begin
        ScreenToBack(VideoWindow^.WScreen);
        Exit(False);
      end;
    end;
  end;
end;

function GetNextKeyEvent: TKeyEvent;
var
  nw, nh: Integer;
begin
  Result := 0;
  nw := 0;
  nh := 0;
  if PollKeyEvent <> 0 then
  begin
    Result := GetKeyEvent;
    Exit;
  end;
  // check for Resize Messages
  if HasResizeWindow(nw, nh) then
  begin
    repeat
      Sleep(20);
    until not HasResizeWindow(nw, nh);
    try
      if Assigned(OnResize) then
        OnResize(Nw, Nh);
      Result := ResizeKey;
      Exit;
    except
    end;
  end;
  // check for close window message
  if HasCloseWindow then
  begin
    Result := $011B; // return as ESC
    Exit;
  end;
end;

procedure ProcessMessages;
var
  ev: TKeyEvent;
  me: TMouseEvent;
  HasMore: Boolean;
  Count: Integer;
begin
  WaitForSystemEvent(1000);
  Count := 0;
  try
    repeat
      HasMore := False;
      Inc(Count);

      ev := GetNextKeyEvent;
      if ev <> 0 then
      begin
        HasMore := True;
        if Assigned(OnKeyPress) then
          OnKeyPress(ev);
      end;

      if Terminated then
        Exit;

      me.Action := 0;
      if GetNextMouseEvent(me) then
      begin
        HasMore := True;
        if Assigned(OnMouseEvent) then
          OnMouseEvent(me);
      end;

      if Terminated then
        Exit;

    until (not HasMore) or (Count >= 10);

    CheckForAppMsgs;
  except
    on e: Exception do
      writeln('Exception: ', e.message);
  end;
end;


procedure RunApp;
var
  LastCall: LongWord;
  CurCall: LongWord;
begin
  {$WARNINGS OFF}
  LastCall := GetTickCount;
  {$WARNINGS ON}
  Terminated := False;
  repeat
    ProcessMessages;
    if Terminated then
      Exit;
    //Sleep(25);
    {$WARNINGS OFF}
    CurCall := GetTickCount;
    {$WARNINGS ON}
    if Assigned(OnIdle) and (CurCall - LastCall >= 1000) then
    begin
      try
        OnIdle;
      except
        on e: Exception do
        begin
          writeln('Exception: ', e.message);
        end;
      end;
      LastCall := CurCall;
    end;
  until Terminated;
end;

procedure Terminate;
begin
  Terminated := True;
end;

{ TPaintedClass }

constructor TPaintedClass.Create;
begin

end;

destructor TPaintedClass.Destroy;
begin
  inherited Destroy;
end;

procedure TPaintedClass.Paint;
begin

end;

procedure TPaintedClass.Resize;
begin
  Paint;
end;

end.

