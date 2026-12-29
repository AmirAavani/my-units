unit DelimitedReaderUnit;

{$MODE OBJFPC}{$H+}

interface

uses
  Classes, SysUtils, BufStream, FastListUnit,
  PatternUnit, ProtoHelperUnit, ProtoStreamUnit;

type
  { TShardReader }
  TShardReader = class(TObject)
  private
    FShardIndex: integer;
    FShardPath: string;
    FFiles: TStringList;
    FCurrentFileIndex: integer;

    FFileStream: TFileStream;
    FBufferedStream: TReadBufStream;
    FBufferSize: integer;
    FFileFormat: (ffPlain, ffLegacyMagic, ffCompressed);

    FCompBuf: pbyte;
    FCompCap: integer;
    FDecompBuf: pbyte;
    FDecompCap: integer;

    FWrapperStream: TMemoryStream;
    FMsgStream: TMemoryStream;
    FProtoReader: TProtoStreamReader;

    function OpenNextFile: boolean;
    procedure CloseCurrentFile;
    function ReadVarint(out Value: uint64): boolean;
    procedure EnsureBuffer(var Buf: pbyte; var Cap: integer; Needed: integer);
    function DecompressFrame(SrcPtr: pointer; SrcSize: integer;
      out DecompSize: integer): boolean;
  public
    constructor Create(AShardIndex: integer; const AShardPath: string;
      ABufferSize: integer);
    destructor Destroy; override;

    { Raw reads }
    function ReadRawMessage(out AKey: rawbytestring;
      out ARawValue: rawbytestring): boolean;
    function ReadRawMessage(out ARawValue: rawbytestring): boolean;

    { Object reads }
    function ReadMessage(AMessage: TBaseMessage): boolean;
    function ReadMessage(out AKey: rawbytestring; AMessage: TBaseMessage): boolean;
  end;

  TShardReaders = specialize TFastObjectList<TShardReader>;

  { TDelimitedByteReader }
  TDelimitedByteReader = class(TObject)
  private
    FPattern: TPattern;
    FBufferSize: integer;
    FShards: TShardReaders;

    function GetShardReader(Index: integer): TShardReader;
  public
    property Pattern: TPattern read FPattern;

    constructor Create(aPattern: TPattern; ABufferSize: integer = 65536);
    destructor Destroy; override;

    property Shards: TShardReaders read FShards;
    property ShardReader[Index: integer]: TShardReader read GetShardReader;

    function ReadRawMessageFromShard(ShardIndex: integer; out AKey: rawbytestring;
      out ARawValue: rawbytestring): boolean;
    function ReadRawMessageFromShard(ShardIndex: integer;
      out ARawValue: rawbytestring): boolean;
  end;

  { TDelimitedReader }
  generic TDelimitedReader<TMessage: TBaseMessage> = class(TObject)
  private
    FByteReader: TDelimitedByteReader;
    function GetPattern: TPattern;
    function GetShards: TShardReaders;
    function GetShardReader(Index: integer): TShardReader;
  public
    property Pattern: TPattern read GetPattern;

    constructor Create(aPattern: TPattern; ABufferSize: integer = 65536);
    destructor Destroy; override;

    function ReadMessageFromShard(ShardIndex: integer; var AMessage: TMessage): boolean;
    function ReadMessageFromShard(ShardIndex: integer; out AKey: rawbytestring;
      var AMessage: TMessage): boolean;

    property Shards: TShardReaders read GetShards;
    property ShardReader[Index: integer]: TShardReader read GetShardReader;
  end;

{$IFDEF DARWIN}
function LZ4_decompress_safe(src: pointer; dst: pointer; compressedSize: integer;
  dstCapacity: integer): integer; cdecl; external 'lz4';
{$ELSE}
function LZ4_decompress_safe(src: pointer; dst: pointer; compressedSize: integer;
  dstCapacity: integer): integer; cdecl; external 'lz4';
{$ENDIF}

implementation

function PartStampFromName(const AName: string): string;
var
  Rest: string;
  P: integer;
begin
  Result := '';
  if Copy(AName, 1, 5) = 'part-' then
  begin
    Rest := Copy(AName, 6, MaxInt);
    P := Pos('-', Rest);
    if P > 1 then
      Result := Copy(Rest, 1, P - 1);
  end;
end;

{ TShardReader }

constructor TShardReader.Create(AShardIndex: integer; const AShardPath: string;
  ABufferSize: integer);
var
  SR: TSearchRec;
  SearchPath: string;
  Stamps: TStringList;
  MaxStamp: string;
  i, MaxIdx, Excluded: integer;
begin
  inherited Create;
  FShardIndex := AShardIndex;
  FShardPath := IncludeTrailingPathDelimiter(AShardPath);
  FBufferSize := ABufferSize;
  FFileFormat := ffPlain;
  FCompBuf := nil;
  FCompCap := 0;
  FDecompBuf := nil;
  FDecompCap := 0;
  FFiles := TStringList.Create;
  FCurrentFileIndex := 0;

  Stamps := TStringList.Create;
  try
    SearchPath := FShardPath + 'part-*.pb';
    if FindFirst(SearchPath, faAnyFile - faDirectory, SR) = 0 then
    begin
      repeat
        FFiles.Add(FShardPath + SR.Name);
        Stamps.Add(PartStampFromName(SR.Name));
      until FindNext(SR) <> 0;
      FindClose(SR);
    end;

    if FFiles.Count > 0 then
    begin
      MaxIdx := -1;
      MaxStamp := '';
      for i := 0 to Stamps.Count - 1 do
        if (MaxIdx < 0) or (Stamps[i] > MaxStamp) then
        begin
          MaxStamp := Stamps[i];
          MaxIdx := i;
        end;
      Excluded := 0;
      for i := 0 to Stamps.Count - 1 do
        if Stamps[i] <> MaxStamp then
          Inc(Excluded);
      if Excluded > 0 then
      begin
        WriteLn(Format(
          '%s Warning: %s holds %d part file(s) from other generations; reading timestamp %s only',
          [FormatDateTime('yyyy-mm-dd hh:nn:ss', Now), FShardPath, Excluded,
           MaxStamp]));
        Flush(Output);
      end;
      i := FFiles.Count - 1;
      while i >= 0 do
      begin
        if Stamps[i] <> MaxStamp then
          FFiles.Delete(i);
        Dec(i);
      end;
    end;
  finally
    Stamps.Free;
  end;

  FFiles.Sort;
  FWrapperStream := TMemoryStream.Create;
  FMsgStream := TMemoryStream.Create;
  FProtoReader := TProtoStreamReader.Create(FMsgStream, False);
end;

destructor TShardReader.Destroy;
begin
  CloseCurrentFile;
  if FCompBuf <> nil then
    ReallocMem(FCompBuf, 0);
  if FDecompBuf <> nil then
    ReallocMem(FDecompBuf, 0);
  FFiles.Free;
  FProtoReader.Free;
  FWrapperStream.Free;
  FMsgStream.Free;

  inherited Destroy;
end;

procedure TShardReader.EnsureBuffer(var Buf: pbyte; var Cap: integer; Needed: integer);
begin
  if Needed <= Cap then
    Exit;
  if Cap = 0 then
    Cap := 65536;
  while Cap < Needed do
    Cap := Cap * 2;
  ReallocMem(Buf, Cap);
end;

function TShardReader.DecompressFrame(SrcPtr: pointer; SrcSize: integer;
  out DecompSize: integer): boolean;
var
  TargetCap: integer;
  Decoded: integer;
begin
  Result := False;
  DecompSize := 0;
  if SrcSize <= 0 then
    Exit(True);

  TargetCap := SrcSize * 4;
  if TargetCap < 65536 then
    TargetCap := 65536;

  repeat
    EnsureBuffer(FDecompBuf, FDecompCap, TargetCap);
    Decoded := LZ4_decompress_safe(SrcPtr, FDecompBuf, SrcSize, FDecompCap);
    if Decoded >= 0 then
    begin
      DecompSize := Decoded;
      Exit(True);
    end;
    TargetCap := FDecompCap * 2;
  until TargetCap > (1 shl 30);

  raise EStreamException.Create('LZ4 decompression failed or exceeded max buffer size');
end;

function TShardReader.OpenNextFile: boolean;
var
  Magic: array[0..3] of ansichar;
  BytesRead: integer;
begin
  CloseCurrentFile;
  FFileFormat := ffPlain;

  if FCurrentFileIndex >= FFiles.Count then
    Exit(False);

  FFileStream := TFileStream.Create(FFiles[FCurrentFileIndex],
    fmOpenRead or fmShareDenyWrite);

  BytesRead := FFileStream.Read(Magic[0], SizeOf(Magic));
  if (BytesRead = SizeOf(Magic)) and (Magic[0] = 'L') and (Magic[1] = 'Z') and
    (Magic[2] = '4') and ((Magic[3] = #0) or (Magic[3] = 'C')) then
  begin
    if Magic[3] = 'C' then
      FFileFormat := ffCompressed
    else
      FFileFormat := ffLegacyMagic;
  end
  else
  begin
    FFileStream.Position := 0;
    FFileFormat := ffPlain;
  end;

  FBufferedStream := TReadBufStream.Create(FFileStream, FBufferSize);
  FBufferedStream.SourceOwner := False;

  Inc(FCurrentFileIndex);
  Result := True;
end;

procedure TShardReader.CloseCurrentFile;
begin
  if Assigned(FBufferedStream) then
    FreeAndNil(FBufferedStream);

  if Assigned(FFileStream) then
    FreeAndNil(FFileStream);

  FFileFormat := ffPlain;
end;

function TShardReader.ReadVarint(out Value: uint64): boolean;
var
  B: byte;
  Shift: integer;
begin
  Value := 0;
  Shift := 0;
  Result := False;

  while True do
  begin
    if not Assigned(FBufferedStream) then
    begin
      if not OpenNextFile then
        Exit(False);
    end;

    if FBufferedStream.Read(B, 1) = 0 then
    begin
      if Shift = 0 then
        Exit(False)
      else
        raise EStreamException.Create(
          'Unexpected EOF while reading varint length prefix');
    end;

    Value := Value or (uint64(B and $7F) shl Shift);
    if (B and $80) = 0 then
      Break;

    Inc(Shift, 7);
    if Shift >= 64 then
      raise EStreamException.Create('Malformed varint: exceeds 64 bits');
  end;

  Result := True;
end;

function TShardReader.ReadRawMessage(out AKey: rawbytestring;
  out ARawValue: rawbytestring): boolean;
var
  WrapperSize, FieldLen: uint64;
  RawPayloadSize, CompPayloadSize: uint64;
  TagInfo: uint64;
  B, FB: byte;
  Shift, FS: integer;
  Val, FLen: uint64;
  DecompSize: integer;
begin
  AKey := '';
  ARawValue := '';
  Result := False;

  while True do
  begin
    if not Assigned(FBufferedStream) then
    begin
      if not OpenNextFile then
        Exit(False);
    end;

    if FFileFormat = ffCompressed then
    begin
      if ReadVarint(RawPayloadSize) then
        Break
      else
        CloseCurrentFile;
    end
    else
      if ReadVarint(WrapperSize) then
        Break
      else
        CloseCurrentFile;
  end;

  FWrapperStream.Clear;
  if FFileFormat = ffCompressed then
  begin
    if not ReadVarint(CompPayloadSize) then
      raise EStreamException.Create(
        'Unexpected EOF while reading compressed payload size');
    if CompPayloadSize > 0 then
    begin
      EnsureBuffer(FCompBuf, FCompCap, integer(CompPayloadSize));
      if FBufferedStream.Read(FCompBuf^, integer(CompPayloadSize)) <
        integer(CompPayloadSize) then
        raise EStreamException.Create(
          'Unexpected EOF while reading compressed payload');
      if not DecompressFrame(FCompBuf, integer(CompPayloadSize), DecompSize) then
        raise EStreamException.Create('LZ4 decompression failed');
      if DecompSize <> integer(RawPayloadSize) then
        raise EStreamException.Create('Decompressed size mismatch');
      FWrapperStream.SetSize(DecompSize);
      Move(FDecompBuf^, FWrapperStream.Memory^, DecompSize);
    end;
    FWrapperStream.Position := 0;
  end
  else
  begin
    if WrapperSize > 0 then
    begin
      FWrapperStream.SetSize(WrapperSize);
      if FBufferedStream.Read(FWrapperStream.Memory^, WrapperSize) < WrapperSize then
        raise EStreamException.Create(
          Format('Unexpected EOF while reading wrapper payload: %d', [WrapperSize]));
    end;
    FWrapperStream.Position := 0;
  end;

  while FWrapperStream.Position < FWrapperStream.Size do
  begin
    Val := 0;
    Shift := 0;
    while FWrapperStream.Read(B, 1) = 1 do
    begin
      Val := Val or (uint64(B and $7F) shl Shift);
      if (B and $80) = 0 then Break;
      Inc(Shift, 7);
    end;
    TagInfo := Val;

    case TagInfo of
      $0A:
      begin
        FLen := 0;
        FS := 0;
        while FWrapperStream.Read(FB, 1) = 1 do
        begin
          FLen := FLen or (uint64(FB and $7F) shl FS);
          if (FB and $80) = 0 then Break;
          Inc(FS, 7);
        end;
        FieldLen := FLen;
        SetLength(AKey, FieldLen);
        if FieldLen > 0 then
          FWrapperStream.ReadBuffer(AKey[1], FieldLen);
      end;

      $12:
      begin
        FLen := 0;
        FS := 0;
        while FWrapperStream.Read(FB, 1) = 1 do
        begin
          FLen := FLen or (uint64(FB and $7F) shl FS);
          if (FB and $80) = 0 then Break;
          Inc(FS, 7);
        end;
        FieldLen := FLen;
        SetLength(ARawValue, FieldLen);
        if FieldLen > 0 then
          FWrapperStream.ReadBuffer(ARawValue[1], FieldLen);
        Result := True;
      end;
      else
        raise EStreamException.Create('Unexpected tag in wrapper');
    end;
  end;
end;

function TShardReader.ReadRawMessage(out ARawValue: rawbytestring): boolean;
var
  K: rawbytestring;
begin
  Result := ReadRawMessage(K, ARawValue);
end;

function TShardReader.ReadMessage(AMessage: TBaseMessage): boolean;
var
  K, V: rawbytestring;
begin
  if ReadRawMessage(K, V) then
  begin
    FMsgStream.Clear;
    FMsgStream.SetSize(Length(V));
    if Length(V) > 0 then
      Move(V[1], FMsgStream.Memory^, Length(V));
    FMsgStream.Position := 0;
    Result := AMessage.DecodeFromProto(FProtoReader, FMsgStream.Size);
  end
  else
    Result := False;
end;

function TShardReader.ReadMessage(out AKey: rawbytestring;
  AMessage: TBaseMessage): boolean;
var
  V: rawbytestring;
begin
  if ReadRawMessage(AKey, V) then
  begin
    FMsgStream.Clear;
    FMsgStream.SetSize(Length(V));
    if Length(V) > 0 then
      Move(V[1], FMsgStream.Memory^, Length(V));
    FMsgStream.Position := 0;
    Result := AMessage.DecodeFromProto(FProtoReader, FMsgStream.Size);
  end
  else
    Result := False;
end;

{ TDelimitedByteReader }

constructor TDelimitedByteReader.Create(aPattern: TPattern; ABufferSize: integer);
var
  i: integer;
begin
  inherited Create;
  FPattern := aPattern;
  FBufferSize := ABufferSize;
  FShards := TShardReaders.Create(True);
  FShards.Capacity := FPattern.NumShards;

  for i := 0 to FPattern.NumShards - 1 do
    FShards.Add(TShardReader.Create(i, FPattern.GetShardPath(i), FBufferSize));
end;

destructor TDelimitedByteReader.Destroy;
begin
  FPattern.Free;
  FShards.Free;
  inherited Destroy;
end;

function TDelimitedByteReader.GetShardReader(Index: integer): TShardReader;
begin
  Result := FShards[Index];
end;

function TDelimitedByteReader.ReadRawMessageFromShard(ShardIndex: integer;
  out AKey: rawbytestring; out ARawValue: rawbytestring): boolean;
begin
  Result := FShards[ShardIndex].ReadRawMessage(AKey, ARawValue);
end;

function TDelimitedByteReader.ReadRawMessageFromShard(ShardIndex: integer;
  out ARawValue: rawbytestring): boolean;
var
  K: rawbytestring;
begin
  Result := FShards[ShardIndex].ReadRawMessage(K, ARawValue);
end;

{ TDelimitedReader }

constructor TDelimitedReader.Create(aPattern: TPattern; ABufferSize: integer);
begin
  inherited Create;
  FByteReader := TDelimitedByteReader.Create(aPattern, ABufferSize);
end;

destructor TDelimitedReader.Destroy;
begin
  FByteReader.Free;
  inherited Destroy;
end;

function TDelimitedReader.ReadMessageFromShard(ShardIndex: integer;
  var AMessage: TMessage): boolean;
begin
  Result := FByteReader.ShardReader[ShardIndex].ReadMessage(AMessage);
end;

function TDelimitedReader.ReadMessageFromShard(ShardIndex: integer;
  out AKey: rawbytestring; var AMessage: TMessage): boolean;
begin
  Result := FByteReader.ShardReader[ShardIndex].ReadMessage(AKey, AMessage);
end;

function TDelimitedReader.GetShards: TShardReaders;
begin
  Result := FByteReader.Shards;
end;

function TDelimitedReader.GetPattern: TPattern;
begin
  Result := Self.FByteReader.FPattern;
end;

function TDelimitedReader.GetShardReader(Index: integer): TShardReader;
begin
  Result := FByteReader.ShardReader[Index];
end;

end.
