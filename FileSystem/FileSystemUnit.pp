unit FileSystemUnit;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils;


function FileExists(const Filename: AnsiString): Boolean;
function DirExists(const Dirname: AnsiString): Boolean;
function MustReadFile(const Filename: AnsiString): AnsiString;
procedure MustReadFile(const Filename: AnsiString; var Result: AnsiString);
procedure MustCreateDir(const Path: AnsiString);
function DeleteFile(const FileName: AnsiString): Boolean;
function RemoveDir(const DirName: AnsiString): Boolean;
function DeleteDirectoryTree(const Path: AnsiString): Boolean;

implementation
uses
  FileSystemLinuxUnit;

function FileExists(const Filename: AnsiString): Boolean;
begin
  if FileSystemLinuxUnit.IsLinuxFile(Filename) then
    Exit(FileSystemLinuxUnit.FileExists(Filename));

  WriteLn('Invalid File type');
  Halt(1);

end;

function DirExists(const Dirname: AnsiString): Boolean;
begin
  if FileSystemLinuxUnit.IsLinuxFile(Dirname) then
    Exit(FileSystemLinuxUnit.DirExists(Dirname));

  WriteLn('Invalid File type');
  Halt(1);

end;

function MustReadFile(const Filename: AnsiString): AnsiString;
begin
  Result := '';
  MustReadFile(Filename, Result);

end;

procedure MustReadFile(const Filename: AnsiString; var Result: AnsiString);
begin
  if FileSystemLinuxUnit.IsLinuxFile(Filename) then
  begin
    FileSystemLinuxUnit.MustReadFile(Filename, Result);
    Exit;
  end;

  WriteLn('Invalid File type');
  Halt(1);

end;

procedure MustCreateDir(const Path: AnsiString);
begin
  if FileSystemLinuxUnit.IsLinuxFile(Path) then
  begin
      FileSystemLinuxUnit.MustCreateDir(Path);
      Exit;
  end;
  WriteLn('Invalid File type');
  Halt(1);

end;

function DeleteFile(const FileName: AnsiString): Boolean;
begin
  if FileSystemLinuxUnit.IsLinuxFile(FileName) then
    Exit(FileSystemLinuxUnit.DeleteFile(FileName));
  WriteLn('Invalid File type');
  Halt(1);
end;

function RemoveDir(const DirName: AnsiString): Boolean;
begin
  if FileSystemLinuxUnit.IsLinuxFile(DirName) then
    Exit(FileSystemLinuxUnit.RemoveDir(DirName));
  WriteLn('Invalid File type');
  Halt(1);
end;

function DeleteDirectoryTree(const Path: AnsiString): Boolean;
begin
  if FileSystemLinuxUnit.IsLinuxFile(Path) then
    Exit(FileSystemLinuxUnit.DeleteDirectoryTree(Path));
  WriteLn('Invalid File type');
  Halt(1);
end;

end.

