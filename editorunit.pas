unit editorunit;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Video, Keyboard, Mouse, Math, iffparse,
  EventUnit, Syntaxunit;

procedure FileEditor(AFileName: string);

implementation

uses
  FileListUnit, DialogUnit, toolsunit, colorunit;

const
  EditMenuNames: array[1..10] of string = (
    'Help', 'Save', 'Mark', 'Goto', 'Copy', 'Move', 'Search', 'Delete', '', 'Quit'
  );

  HelpEditText = ' ------------- File Editor Help -------------  '#13#10 +
                 ' F1 - Help         Ctrl+F - Toggle Menu'#13#10 +
                 ' F2 - Save File    Ctrl+c - Copy To Clipboard'#13#10 +
                 ' F3 - Mark Block   Ctrl+v - Paste from Clipboard'#13#10 +
                 ' F5 - Copy Block   Ctrl+s - Highlighter on/off'#13#10 +
                 ' F6 - Move Block   ESC/F10 - Quit Editor'#13#10 +
                 ' F8 - Delete Block '#13#10 +
                 ' F4 - Goto Line    '#13#10 +
                 ' F7 - Search       Shift+F7 - Search Next'#13#10;

type
  { TFileEditor }

  TFileEditor = class(TPaintedClass)
  private
    Terminated: Boolean;
    Modified: Boolean;
    ShowMenu: Boolean;
    FileName: string;
    Lines: TStringList;
    CursorX, CursorY: Integer;
    StartLine, XOffset: Integer;
    LastSearch: string;
    Highlighter: THighlighter;
    WithHighlighter: Boolean;
    HasSelection: Boolean;
    IsMarking: Boolean;
    SelStart, SelEnd: TPoint; // X = 0-based (Column), Y = 0-based (Line)
    FLeftDown: Boolean;
    function PollNextKey: TKeyEvent;
    procedure GotMouseEvent(Me: TMouseEvent);
    procedure DrawMenu;
    procedure EnsureCursorVisible;
    procedure SaveFile;
    function CheckQuit: Boolean;
    procedure GoToLineNumber;
    procedure SearchText;
    procedure FindText(const SearchStr: string; StartX, StartY: Integer);
    procedure InsertChar(c: Char);
    procedure DoBackspace;
    procedure DoDelete;
    procedure DoEnter;
    procedure GetNormalizedSelection(out P1, P2: TPoint);
    function GetSelectedText: TStringList;
    procedure InsertBlock(Block: TStringList);
    procedure DeleteBlock(DoPaint: Boolean);
    procedure CopyBlock(DoMove: Boolean);
  public
    constructor Create; override;
    destructor Destroy; override;
    procedure Paint; override;
    procedure Execute(AFileName: string);
  end;

procedure FileEditor(AFileName: string);
var
  Ed: TFileEditor;
begin
  Ed := TFileEditor.Create;
  try
    try
      Ed.Execute(AFileName);
    except
      on E: Exception do
        ShowMessage('Error in editor: '#10 + E.Message);
    end;
  finally
    Ed.Free;
  end;
end;

const
  ID_FTXT = 1179932756;
  ID_CHRS = 1128813139;

// get text from Clipboard
function GetTextFromClip(ClipUnit: Byte): AnsiString;
var
  Iff: PIffHandle;
  Error: LongInt;
  Cn: PContextNode;
  Buf: PChar;
  Len: Integer;
  Cu: LongInt;
begin
  GetTextFromClip := '';
  Cu := ClipUnit;
  Iff := AllocIff;
  if Assigned(Iff) then
  begin
    Iff^.iff_Stream := NativeUInt(OpenClipboard(Cu));
    if Iff^.iff_Stream<>0 then
    begin
      InitIffAsClip(iff);
      if OpenIff(Iff, IFFF_READ) = 0 then
      begin
        if StopChunk(iff, ID_FTXT, ID_CHRS) = 0 then
        begin
          while True do
          begin
            Error := ParseIff(iff, IFFPARSE_SCAN);
            if (Error <> 0) and (Error <> IFFERR_EOC) then
              Break;
            Cn := CurrentChunk(Iff);
            if not Assigned(Cn) then
            begin
              Continue;
            end;
            Len := Cn^.cn_Size;
            if (Cn^.cn_Type = ID_FTXT) and (Cn^.cn_ID = ID_CHRS) and (Len > 0) then
            begin
              GetMem(Buf, Len + 1);
              FillChar(Buf^, Len + 1, #0);
              ReadChunkBytes(Iff, Buf, Len);
              GetTextFromClip := GetTextFromClip + AnsiString(Buf);
              FreeMem(Buf);
            end;
          end;
        end;
        CloseIff(Iff);
      end;
      CloseClipboard(PClipBoardHandle(iff^.iff_Stream));
    end;
    FreeIFF(Iff);
  end;
end;

function PutTextToClip(ClipUnit: Byte; Text: AnsiString): Boolean;
var
  Iff: PIffHandle;
  TText: AnsiString;
  Len: Integer;
begin
  PutTextToClip := False;
  Iff := AllocIff;
  if Assigned(Iff) then
  begin
    Iff^.iff_Stream := NativeUInt(OpenClipboard(ClipUnit));
    if Iff^.iff_Stream <> 0 then
    begin
      InitIffAsClip(iff);
      if OpenIff(Iff, IFFF_WRITE) = 0 then
      begin
        if PushChunk(iff, ID_FTXT, ID_FORM, IFFSIZE_UNKNOWN) = 0 then
        begin
          if PushChunk(iff, 0, ID_CHRS, IFFSIZE_UNKNOWN) = 0 then
          begin
            Len := Length(Text);
            TText := Text + #0;
            PutTextToClip := WriteChunkBytes(iff, @(TText[1]), Len) = len;
            PopChunk(iff);
          end;
          PopChunk(iff);
        end;
        CloseIff(iff);
      end;
      CloseClipboard(PClipBoardHandle(iff^.iff_Stream));
    end;
    FreeIFF(Iff);
  end;
end;

{ TFileEditor }

constructor TFileEditor.Create;
begin
  inherited;
  Lines := TStringList.Create;
  Lines.LineBreak := #10; // Amiga-Standard LF on Saving
  ShowMenu := DefShowMenu;
  CursorX := 0;
  CursorY := 0;
  StartLine := 0;
  XOffset := 0;
  Modified := False;
end;

destructor TFileEditor.Destroy;
begin
  Lines.Free;
  inherited Destroy;
end;

procedure TFileEditor.EnsureCursorVisible;
var
  VisibleRows: Integer;
begin
  CursorY := EnsureRange(CursorY, 0, Max(0, Lines.Count - 1));
  CursorX := EnsureRange(CursorX, 0, Length(Lines[CursorY]));

  if IsMarking then
    SelEnd := Point(CursorX, CursorY);

  if ShowMenu then
    VisibleRows := ScreenHeight - 2
  else
    VisibleRows := ScreenHeight - 1;

  // Vert Scrolling
  if CursorY < StartLine then
    StartLine := CursorY;
  if CursorY >= StartLine + VisibleRows then
    StartLine := CursorY - VisibleRows + 1;
  StartLine := Max(0, StartLine);

  // Horiz Scrolling
  if CursorX < XOffset then
    XOffset := CursorX;
  if CursorX >= XOffset + ScreenWidth then
    XOffset := CursorX - ScreenWidth + 1;
  XOffset := Max(0, XOffset);
end;

procedure TFileEditor.DrawMenu;
var
  Len, x, y, i: LongInt;
  s: string;
begin
  Len := Max(1, ScreenWidth div 10);
  BGPen := Cyan;
  FGPen := Black;
  for i := 0 to ScreenWidth - 1 do
    SetChar(i, ScreenHeight - 1, ' ');

  for i := 1 to 10 do
  begin
    x := (i - 1) * Len;
    y := ScreenHeight - 1;
    s := Format('%2d', [i]);
    FGPen := White;
    BGPen := Black;
    SetText(x, y, s);
    x := x + 2;
    s := Copy(EditMenuNames[i], 1, Len - 2);
    BGPen := Cyan;
    FGPen := Black;
    SetText(x, y, s);
  end;
end;

procedure TFileEditor.Paint;
var
  i, j, EndScreen, LineIdx, SelFromX, SelToX: Integer;
  s, HeaderLeft, HeaderRight: string;
  P1, P2: TPoint;
begin
  EnsureCursorVisible;
  if HasSelection then
    GetNormalizedSelection(P1, P2);

  // Header line
  BGPen := Cyan;
  FGPen := Black;
  for i := 0 to ScreenWidth - 1 do
    SetChar(i, 0, ' ');

  HeaderLeft := ExtractFileName(FileName);
  if Modified then
    HeaderLeft := HeaderLeft + ' *';
  SetTextA(0, 0, HeaderLeft);

  HeaderRight := Format('Ln %d/%d  Col %d', [CursorY + 1, Lines.Count, CursorX + 1]);
  SetText(ScreenWidth - Length(HeaderRight), 0, HeaderRight);

  if ShowMenu then
    EndScreen := ScreenHeight - 3
  else
    EndScreen := ScreenHeight - 2;

  // text area
  for i := 0 to EndScreen do
  begin
    BGPen := GetColor(BackgroundColor);
    FGPen := GetColor(TextColor);
    LineIdx := StartLine + i;
    if LineIdx < Lines.Count then
    begin
      s := Lines[LineIdx];
      if WithHighlighter and (Highlighter <> hiNone) then
      begin
        DrawHighlightedLine(i + 1, XOffset, s, Highlighter);
        for j := Max(0, Min(Length(s) - XOffset, ScreenWidth)) to ScreenWidth - 1 do
          SetChar(j, i + 1, ' ');
      end
      else
      begin
        s := Copy(s, XOffset + 1, ScreenWidth);
        SetTextA(0, i + 1, s);
        for j := Length(s) to ScreenWidth - 1 do
          SetChar(j, i + 1, ' ');
      end;
    end
    else
    begin
      for j := 0 to ScreenWidth - 1 do
        SetChar(j, i + 1, ' ');
    end;

    if HasSelection and InRange(LineIdx, P1.Y, P2.Y) then
    begin
      if LineIdx = P1.Y then
        SelFromX := Max(P1.X, XOffset)
      else
        SelFromX := XOffset;

      if LineIdx = P2.Y then
        SelToX := Min(P2.X, XOffset + ScreenWidth)
      else
        SelToX := Min(Length(Lines[LineIdx]), XOffset + ScreenWidth);

      if SelToX > SelFromX then
      begin
        FGPen := White;
        BGPen := Cyan;
        SetTextA(SelFromX - XOffset, i + 1, Copy(Lines[LineIdx], SelFromX + 1, SelToX - SelFromX));
      end;
    end;
  end;

  // menu if any
  if ShowMenu then
    DrawMenu;

  // Show Cursor
  SetCursorPos(CursorX - XOffset, (CursorY - StartLine) + 1);
  UpdateScreen(False);
end;

procedure TFileEditor.SaveFile;
begin
  try
    Lines.SaveToFile(FileName);
    Modified := False;
  except
    on E: Exception do
      ShowMessage('Error saving file: '#10 + E.Message);
  end;
  Paint;
end;

function TFileEditor.CheckQuit: Boolean;
begin
  if not Modified then
    Exit(True);

  case AskQuestionAbort('File "' + ExtractFileName(FileName) + '" was modified.'#13#10'Save changes before exit?') of
    mrOK: begin
      SaveFile;
      Result := not Modified;
    end;
    mrCancel: Result := True;
    else
      Result := False;
  end;
  if not Result then
    Paint;
end;

procedure TFileEditor.GoToLineNumber;
var
  NewLine: Integer;
begin
  NewLine := CursorY + 1;
  if AskForNumber('Goto line (1 to ' + IntToStr(Lines.Count) + ')', NewLine) then
  begin
    CursorY := EnsureRange(NewLine - 1, 0, Max(0, Lines.Count - 1));
    CursorX := 0;
  end;
  Paint;
end;

procedure TFileEditor.SearchText;
var
  SearchStr: string;
begin
  SearchStr := LastSearch;
  if AskForName('Search for text:', SearchStr, False) and (SearchStr <> '') then
  begin
    LastSearch := SearchStr;
    FindText(LastSearch, CursorX, CursorY);
  end
  else
    Paint;
end;

procedure TFileEditor.FindText(const SearchStr: string; StartX, StartY: Integer);
var
  y, p: Integer;
  Sub: string;
begin
  if SearchStr = '' then
    Exit;

  for y := StartY to Lines.Count - 1 do
  begin
    if y = StartY then
    begin
      Sub := Copy(Lines[y], StartX + 1, Length(Lines[y]));
      p := Pos(LowerCase(SearchStr), LowerCase(Sub));
      if p > 0 then
        p := p + StartX;
    end
    else
      p := Pos(LowerCase(SearchStr), LowerCase(Lines[y]));

    if p > 0 then
    begin
      CursorY := y;
      CursorX := p - 1;
      Paint;
      Exit;
    end;
  end;
  ShowMessage('Text "' + SearchStr + '" not found.');
  Paint;
end;

procedure TFileEditor.InsertChar(c: Char);
var
  s: string;
begin
  ConvertCharBack(c);
  s := Lines[CursorY];
  Insert(c, s, CursorX + 1);
  Lines[CursorY] := s;
  Inc(CursorX);
  Modified := True;
  Paint;
end;

procedure TFileEditor.DoBackspace;
var
  s, PrevLine: string;
begin
  if CursorX > 0 then
  begin
    s := Lines[CursorY];
    Delete(s, CursorX, 1);
    Lines[CursorY] := s;
    Dec(CursorX);
    Modified := True;
    Paint;
  end
  else if CursorY > 0 then
  begin
    // join current line to last line
    PrevLine := Lines[CursorY - 1];
    CursorX := Length(PrevLine);
    Lines[CursorY - 1] := PrevLine + Lines[CursorY];
    Lines.Delete(CursorY);
    Dec(CursorY);
    Modified := True;
    Paint;
  end;
end;

procedure TFileEditor.DoDelete;
var
  s: string;
begin
  s := Lines[CursorY];
  if CursorX < Length(s) then
  begin
    Delete(s, CursorX + 1, 1);
    Lines[CursorY] := s;
    Modified := True;
    Paint;
  end
  else if CursorY < Lines.Count - 1 then
  begin
    // join line to next line
    Lines[CursorY] := s + Lines[CursorY + 1];
    Lines.Delete(CursorY + 1);
    Modified := True;
    Paint;
  end;
end;

procedure TFileEditor.DoEnter;
var
  s, LeftPart, RightPart: string;
begin
  s := Lines[CursorY];
  LeftPart := Copy(s, 1, CursorX);
  RightPart := Copy(s, CursorX + 1, Length(s));
  Lines[CursorY] := LeftPart;
  Lines.Insert(CursorY + 1, RightPart);
  Inc(CursorY);
  CursorX := 0;
  Modified := True;
  Paint;
end;

procedure TFileEditor.GetNormalizedSelection(out P1, P2: TPoint);
begin
  if (SelStart.Y < SelEnd.Y) or ((SelStart.Y = SelEnd.Y) and (SelStart.X <= SelEnd.X)) then
  begin
    P1 := SelStart;
    P2 := SelEnd;
  end
  else
  begin
    P1 := SelEnd;
    P2 := SelStart;
  end;
end;

function TFileEditor.GetSelectedText: TStringList;
var
  P1, P2: TPoint;
  y: Integer;
begin
  Result := TStringList.Create;
  Result.LineBreak := #10;
  if not HasSelection then
    Exit;

  GetNormalizedSelection(P1, P2);
  if P1.Y = P2.Y then
  begin
    Result.Add(Copy(Lines[P1.Y], P1.X + 1, P2.X - P1.X));
  end
  else
  begin
    // first line from P1.X
    Result.Add(Copy(Lines[P1.Y], P1.X + 1, Length(Lines[P1.Y])));
    // all lines in between
    for y := P1.Y + 1 to P2.Y - 1 do
      Result.Add(Lines[y]);
    // last line until P2.X
    Result.Add(Copy(Lines[P2.Y], 1, P2.X));
  end;
end;

procedure TFileEditor.InsertBlock(Block: TStringList);
var
  LeftPart, RightPart: string;
  i: Integer;
begin
  if Block.Count = 0 then
    Exit;

  LeftPart := Copy(Lines[CursorY], 1, CursorX);
  RightPart := Copy(Lines[CursorY], CursorX + 1, Length(Lines[CursorY]));

  if Block.Count = 1 then
  begin
    Lines[CursorY] := LeftPart + Block[0] + RightPart;
    Inc(CursorX, Length(Block[0]));
  end
  else
  begin
    Lines[CursorY] := LeftPart + Block[0];
    for i := 1 to Block.Count - 2 do
      Lines.Insert(CursorY + i, Block[i]);
    Lines.Insert(CursorY + Block.Count - 1, Block[Block.Count - 1] + RightPart);

    Inc(CursorY, Block.Count - 1);
    CursorX := Length(Block[Block.Count - 1]);
  end;
  Modified := True;
end;

procedure TFileEditor.DeleteBlock(DoPaint: Boolean);
var
  P1, P2: TPoint;
  LeftPart, RightPart: string;
  y: Integer;
begin
  if not HasSelection then
    Exit;

  GetNormalizedSelection(P1, P2);
  LeftPart := Copy(Lines[P1.Y], 1, P1.X);
  RightPart := Copy(Lines[P2.Y], P2.X + 1, Length(Lines[P2.Y]));

  Lines[P1.Y] := LeftPart + RightPart;
  for y := P2.Y downto P1.Y + 1 do
    Lines.Delete(y);

  CursorX := P1.X;
  CursorY := P1.Y;
  HasSelection := False;
  IsMarking := False;
  Modified := True;
  if DoPaint then
    Paint;
end;

procedure TFileEditor.CopyBlock(DoMove: Boolean);
var
  Block: TStringList;
  P1, P2: TPoint;
  TargetX, TargetY: Integer;
begin
  if not HasSelection then
    Exit;

  GetNormalizedSelection(P1, P2);
  // moving inside the same block not allowed
  if DoMove and InRange(CursorY, P1.Y, P2.Y) then
  begin
    if (CursorY > P1.Y) and (CursorY < P2.Y) then Exit;
    if (CursorY = P1.Y) and (CursorY = P2.Y) and InRange(CursorX, P1.X, P2.X) then Exit;
    if (CursorY = P1.Y) and (P1.Y < P2.Y) and (CursorX >= P1.X) then Exit;
    if (CursorY = P2.Y) and (P1.Y < P2.Y) and (CursorX <= P2.X) then Exit;
  end;

  Block := GetSelectedText;
  try
    if DoMove then
    begin
      // if target is behind the cursor... we need to caluclate the new position
      if (CursorY > P2.Y) or ((CursorY = P2.Y) and (CursorX >= P2.X)) then
      begin
        if CursorY = P2.Y then
        begin
          if P1.Y = P2.Y then
            Dec(CursorX, P2.X - P1.X)
          else
            CursorX := P1.X + (CursorX - P2.X);
        end;
        Dec(CursorY, P2.Y - P1.Y);
      end;
      // DeleteBlock will alter Cursor Position so we save and restore it
      TargetX := CursorX;
      TargetY := CursorY;
      DeleteBlock(False);
      CursorX := TargetX;
      CursorY := TargetY;
    end;
    // the actual insert
    InsertBlock(Block);
    HasSelection := False;
    IsMarking := False;
  finally
    Block.Free;
  end;
  Paint;
end;

function TFileEditor.PollNextKey: TKeyEvent;
var
  Me: TMouseEvent;
begin
  Result := GetNextKeyEvent;
  if GetNextMouseEvent(Me) then
    GotMouseEvent(Me);
end;

procedure TFileEditor.GotMouseEvent(Me: TMouseEvent);
var
  Len, ClickedY: LongInt;
  ClickedX: Integer;
begin
  if (Me.Action = MouseActionDown) and (Me.buttons = MouseLeftButton) then
  begin
    if (Me.y = ScreenHeight - 1) and ShowMenu then
    begin
      Len := Max(1, ScreenWidth div 10);
      case Me.x div Len of
        0: begin ShowMessage(HelpEditText); Paint; end; // F1
        1: SaveFile;                                    // F2
        2: begin                                        // F3 (Mark)
             if not IsMarking then
             begin
               HasSelection := True;
               IsMarking := True;
               SelStart := Point(CursorX, CursorY);
               SelEnd := SelStart;
             end
             else
               IsMarking := False;
             Paint;
           end;
        3: GoToLineNumber;                              // F4
        4: CopyBlock(False);                            // F5
        5: CopyBlock(True);                             // F6
        6: SearchText;                                  // F7
        7: DeleteBlock(True);                           // F8
        9: if CheckQuit then Terminated := True;        // F10
      end;
    end
    else if Me.y > 0 then
    begin
      // Klick direkt in den Textbereich setzt den Cursor
      ClickedY := StartLine + (Me.y - 1);
      if InRange(ClickedY, 0, Lines.Count - 1) then
      begin
        FLeftDown := True;
        CursorY := ClickedY;
        CursorX := EnsureRange(XOffset + Me.x, 0, Length(Lines[CursorY]));
        Paint;
      end;
    end;
  end;
  if (((Me.Action = MouseActionMove) and (Me.buttons = MouseLeftButton)) or
      ((Me.Action = MouseActionUp) and (Me.buttons = 0))) and FLeftDown then
  begin
    ClickedY := EnsureRange(StartLine + (Me.y - 1), 0, Lines.Count - 1);
    ClickedX := EnsureRange(XOffset + Me.x, 0, Length(Lines[ClickedY]));
    if (ClickedX <> CursorX) or (ClickedY <> CursorY) then
    begin
      HasSelection := True;
      SelStart := Point(CursorX, CursorY);
      SelEnd := Point(ClickedX, ClickedY);
      Paint;
    end;
    if Me.Action = MouseActionUp then
      FLeftDown := False;
  end;
end;

procedure TFileEditor.Execute(AFileName: string);
var
  Key: TKeyEvent;
  st: Byte;
  c: Char;
  Block: TStringList;
  s: String;
begin
  FileName := AFileName;
  Lines.Clear;
  HasSelection := False;
  IsMarking := False;
  Modified := False;
  StartLine := 0;
  XOffset := 0;
  CursorX := 0;
  CursorY := 0;
  FLeftDown := False;
  if FileExists(FileName) then
    Lines.LoadFromFile(FileName);
  if Lines.Count = 0 then
    Lines.Add(''); // Add an empty line makes error checking easier

  if IsLowColorMode then
    Highlighter := hiNone
  else
    Highlighter := DetectHighlighter(AFileName);
  WithHighlighter := Highlighter <> hiNone;

  ActiveOverlay := Self;
  SetCursorType(crUnderline);
  try
    Paint;
    Terminated := False;
    repeat
      Key := PollNextKey;
      if Terminated then
        Break;

      if Key > 0 then
      begin
        st := GetKeyEventShiftState(Key);
        case (TranslateKeyEvent(Key) and $FFFF) of
          $2106: begin // Ctrl + F -> switch menu
            ShowMenu := not ShowMenu;
            ClearScreen;
            Paint;
          end;
          kbdUp: begin
            Dec(CursorY);
            Paint;
          end;
          kbdDown: begin
            Inc(CursorY);
            Paint;
          end;
          kbdLeft: begin
            if CursorX > 0 then
              Dec(CursorX)
            else if CursorY > 0 then
            begin
            Dec(CursorY);
            CursorX := Length(Lines[CursorY]);
            end;
            Paint;
          end;
          kbdRight: begin
            if CursorX < Length(Lines[CursorY]) then
              Inc(CursorX)
            else if CursorY < Lines.Count - 1 then
            begin
              Inc(CursorY);
              CursorX := 0;
            end;
            Paint;
          end;
          kbdHome: begin
            CursorX := 0;
            Paint;
          end;
          kbdEnd: begin
            CursorX := Length(Lines[CursorY]);
            Paint;
          end;
          kbdPgUp: begin
            Dec(CursorY, ScreenHeight - 3);
            Paint;
          end;
          kbdPgDn: begin
            Inc(CursorY, ScreenHeight - 3);
            Paint;
          end;
          $1C0D, $000D: DoEnter;
          $0E08, $0008: DoBackspace;
          kbdDelete: DoDelete;
          kbdF1: begin
            ShowMessage(HelpEditText);
            Paint;
          end;
          kbdF2: SaveFile;
          kbdF3: begin // Start end mark
            if not IsMarking then
            begin
              HasSelection := True;
              IsMarking := True;
              SelStart := Point(CursorX, CursorY);
              SelEnd := SelStart;
            end
            else
              IsMarking := False;
            Paint;
          end;
          kbdF5: CopyBlock(False); // Copy
          kbdF6: CopyBlock(True);  // Move
          kbdF8: DeleteBlock(True);// Delete

          kbdF4: GoToLineNumber;
          kbdF7: begin
            if (st and kbShift <> 0) and (LastSearch <> '') then
              FindText(LastSearch, CursorX + 1, CursorY)
            else
              SearchText;
          end;
          kbdF10, $011B: begin
            if CheckQuit then
              Break;
          end;
          $2E03: begin  // Ctrl + c Copy to System Clipboard
            if HasSelection then
            begin
              Block := GetSelectedText;
              try
                s := Block.Text;
                if Length(s) > 0 then
                  s := Copy(S, 1, Length(S) - Length(Block.LineBreak));
                PutTextToClip(0, s);
              finally
                Block.Free;
              end;
            end;
          end;
          $2f16: begin // Ctrl + V Paste from system clipboard
            Block := TStringList.Create;
            try
              Block.Text := GetTextFromClip(0);
              InsertBlock(Block);
              Paint;
            finally
              Block.Free
            end;
          end;
          $1F13: begin // Ctrl + S -> Highlighter on/off
            if Highlighter <> hiNone then
            begin
              WithHighlighter := not WithHighlighter;
              Paint;
            end;
          end
          else
          begin
            c := Chr(TranslateKeyEvent(Key) and $FF);
            if c in [#9,#32..#126, #128..#255] then
              InsertChar(c)
            {$ifndef RELEASE}
            else
              if (Key and $FFFF) <> 0 then writeln('Key: $' + HexStr(TranslateKeyEvent(Key), 4));
          {$endif}
          end;
        end;
      end;
      Sleep(25);
    until False;
  finally
    SetCursorType(crHidden);
    ActiveOverlay := nil;
  end;
end;

end.

