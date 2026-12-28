unit FileSystemLinuxUnit;

{$mode ObjFPC}{$H+}
{$COPERATORS ON}

interface

uses
  Classes, SysUtils;

procedure MustReadFile(const Filename: AnsiString; var Result: AnsiString);
// A Linux file starts with /.
function IsLinuxFile(const Filename: AnsiString): Boolean;
function FileExists(const FileName: AnsiString): Boolean;
function DirExists(const DirName: AnsiString): Boolean;
function MustCreateDir(const Path: AnsiString): Boolean;
function DeleteFile(const FileName: AnsiString): Boolean;
function RemoveDir(const DirName: AnsiString): Boolean;
function DeleteDirectoryTree(const Path: AnsiString): Boolean;

implementation

procedure MustReadFile(const Filename: AnsiString; var Result: AnsiString);
var
  Stream: TFileStream;
  InputFileSize: Int64;

begin
  Stream := TFileStream.Create(Filename, fmOpenRead);
  InputFileSize := Stream.Size;
  SetLength(Result, InputFileSize);
  Stream.Position := 0;

  Stream.Read(Result[1], InputFileSize);

  Stream.Free;
end;

function IsLinuxFile(const Filename: AnsiString): Boolean;
begin
  if Length(Filename) = 0 then
    Exit(False);

  Result := Filename[1] in ['/', '.', '~'];

end;

function FileExists(const FileName: AnsiString): Boolean;
begin
  Result := SysUtils.FileExists(FileName);
end;

function DirExists(const DirName: AnsiString): Boolean;
begin
  Result := SysUtils.DirectoryExists(DirName, True);

end;

function MustCreateDir(const Path: AnsiString): Boolean;
var
  Parts: TStringArray;
  Current: AnsiString;
  i: Integer;

begin
  if DirectoryExists(Path) then
    Exit(True);
  Parts := Path.Split(['/']);
  Current := Parts[0];
  for i := 1 to High(Parts) do
  begin
    if not DirectoryExists(Current) then
      if not CreateDir(Current) then
      begin
        SetLength(Parts, 0);
        Exit(False);
      end;

    Current += '/' + Parts[i];

  end;
  if not DirectoryExists(Current) then
    if not CreateDir(Current) then
    begin
      SetLength(Parts, 0);
      Exit(False);
    end;

  SetLength(Parts, 0);
end;

function DeleteFile(const FileName: AnsiString): Boolean;
begin
  Result := SysUtils.DeleteFile(FileName);
end;

function RemoveDir(const DirName: AnsiString): Boolean;
begin
  Result := SysUtils.RemoveDir(DirName);
end;

function DeleteDirectoryTree(const Path: AnsiString): Boolean;
var
  SR: TSearchRec;
  Entry: AnsiString;
begin
  Result := True;
  if not DirectoryExists(Path) then
    Exit;

  if FindFirst(IncludeTrailingPathDelimiter(Path) + '*', faAnyFile, SR) = 0 then
  begin
    repeat
      if (SR.Name <> '.') and (SR.Name <> '..') then
      begin
        Entry := IncludeTrailingPathDelimiter(Path) + SR.Name;
        if (SR.Attr and faDirectory) <> 0 then
        begin
          if not DeleteDirectoryTree(Entry) then
            Result := False;
        end
        else if not SysUtils.DeleteFile(Entry) then
          Result := False;
      end;
    until FindNext(SR) <> 0;
    FindClose(SR);
  end;

  if not SysUtils.RemoveDir(Path) then
    Result := False;
end;

end.

