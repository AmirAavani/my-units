unit DelimitedReaderUnit;

{$MODE OBJFPC}{$H+}

interface

uses
  Classes, SysUtils, BufStream, FastListUnit,
  PatternUnit, ProtoHelperUnit, ProtoStreamUnit;

type

  { TDelimitedReader }
  generic TDelimitedReader<TMessage: TBaseMessage> = class(TObject)
  public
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
      FFileCompressed: boolean;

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

      function ReadMessage(var AMessage: TMessage): boolean;
      function ReadMessage(out AKey: rawbytestring; var AMessage: TMessage): boolean;
    end;

    TShardReaders = specialize TFastObjectList<TShardReader>;

  private
    FPattern: TPattern;
    FBufferSize: integer;
    FShards: TShardReaders;

    function GetShardReader(Index: integer): TShardReader;
  public
    property Shards: TShardReaders read FShards;

    constructor Create(aPattern: TPattern; ABufferSize: integer = 65536);
    destructor Destroy; override;

    property ShardReader[Index: integer]: TShardReader read GetShardReader;

    function ReadMessageFromShard(ShardIndex: integer; var AMessage: TMessage): boolean;
    function ReadMessageFromShard(ShardIndex: integer; out AKey: rawbytestring;
      var AMessage: TMessage): boolean;
  end;

{$IFDEF DARWIN}
function LZ4_decompress_safe(src: pointer; dst: pointer; compressedSize: integer;
  dstCapacity: integer): integer; cdecl; external 'lz4';
{$ELSE}
function LZ4_decompress_safe(src: pointer; dst: pointer; compressedSize: integer;
  dstCapacity: integer): integer; cdecl; external 'lz4';
{$ENDIF}

implementation

{ TDelimitedReader.TShardReader }

constructor TDelimitedReader.TShardReader.Create(AShardIndex: integer;
  const AShardPath: string; ABufferSize: integer);
var
  SR: TSearchRec;
  SearchPath: string;
begin
  inherited Create;
  FShardIndex := AShardIndex;
  FShardPath := IncludeTrailingPathDelimiter(AShardPath);
  FBufferSize := ABufferSize;
  FFileCompressed := False;
  FCompBuf := nil;
  FCompCap := 0;
  FDecompBuf := nil;
  FDecompCap := 0;
  FFiles := TStringList.Create;
  FCurrentFileIndex := 0;

  SearchPath := FShardPath + 'part-*.pb';
  if FindFirst(SearchPath, faAnyFile - faDirectory, SR) = 0 then
  begin
    repeat
      FFiles.Add(FShardPath + SR.Name);
    until FindNext(SR) <> 0;
    FindClose(SR);
  end;

  FFiles.Sort;
  FWrapperStream := TMemoryStream.Create;
  FMsgStream := TMemoryStream.Create;
  FProtoReader := TProtoStreamReader.Create(FMsgStream, False);
end;

destructor TDelimitedReader.TShardReader.Destroy;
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

procedure TDelimitedReader.TShardReader.EnsureBuffer(var Buf: pbyte;
  var Cap: integer; Needed: integer);
begin
  if Needed <= Cap then
    Exit;
  if Cap = 0 then
    Cap := 65536;
  while Cap < Needed do
    Cap := Cap * 2;
  ReallocMem(Buf, Cap);
end;

function TDelimitedReader.TShardReader.DecompressFrame(SrcPtr: pointer;
  SrcSize: integer; out DecompSize: integer): boolean;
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

function TDelimitedReader.TShardReader.OpenNextFile: boolean;
var
  Magic: array[0..3] of ansichar;
  BytesRead: integer;
begin
  CloseCurrentFile;
  FFileCompressed := False;

  if FCurrentFileIndex >= FFiles.Count then
    Exit(False);

  FFileStream := TFileStream.Create(FFiles[FCurrentFileIndex],
    fmOpenRead or fmShareDenyWrite);

  BytesRead := FFileStream.Read(Magic[0], SizeOf(Magic));
  if (BytesRead = SizeOf(Magic)) and (Magic[0] = 'L') and (Magic[1] = 'Z') and
    (Magic[2] = '4') and (Magic[3] = #0) then
  begin
    FFileCompressed := True;
  end
  else
  begin
    FFileStream.Position := 0;
  end;

  FBufferedStream := TReadBufStream.Create(FFileStream, FBufferSize);
  FBufferedStream.SourceOwner := False;

  Inc(FCurrentFileIndex);
  Result := True;
end;

procedure TDelimitedReader.TShardReader.CloseCurrentFile;
begin
  if Assigned(FBufferedStream) then
    FreeAndNil(FBufferedStream);

  if Assigned(FFileStream) then
    FreeAndNil(FFileStream);

  FFileCompressed := False;
end;

function TDelimitedReader.TShardReader.ReadMessage(var AMessage: TMessage): boolean;
var
  FrameSize: uint64;
  PayloadLen: integer;
  DecompSize: integer;
  PayloadPtr: pointer;
begin
  Result := False;

  while True do
  begin
    if not Assigned(FBufferedStream) then
    begin
      if not OpenNextFile then
        Exit(False);
    end;

    if ReadVarint(FrameSize) then
      Break
    else
      CloseCurrentFile;
  end;

  PayloadLen := integer(FrameSize);
  FMsgStream.Clear;

  if PayloadLen > 0 then
  begin
    EnsureBuffer(FCompBuf, FCompCap, PayloadLen);
    if FBufferedStream.Read(FCompBuf^, PayloadLen) < PayloadLen then
      raise EStreamException.Create('Unexpected EOF while reading message payload');

    if FFileCompressed then
    begin
      DecompressFrame(FCompBuf, PayloadLen, DecompSize);
      PayloadPtr := FDecompBuf;
      FMsgStream.SetSize(DecompSize);
      if DecompSize > 0 then
        Move(PayloadPtr^, FMsgStream.Memory^, DecompSize);
    end
    else
    begin
      FMsgStream.SetSize(PayloadLen);
      Move(FCompBuf^, FMsgStream.Memory^, PayloadLen);
    end;
  end;

  FMsgStream.Position := 0;
  Result := AMessage.DecodeFromProto(FProtoReader, FMsgStream.Size);
end;

function TDelimitedReader.TShardReader.ReadVarint(out Value: uint64): boolean;
var
  B: byte;
  Shift: integer;
begin
  Value := 0;
  Shift := 0;
  Result := False;

  while True do
  begin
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

function TDelimitedReader.TShardReader.ReadMessage(out AKey: rawbytestring;
  var AMessage: TMessage): boolean;

  function ReadVarintFromStream(Stream: TStream; out Value: uint64): boolean;
  var
    B: byte;
    Shift: integer;
  begin
    Value := 0;
    Shift := 0;
    Result := False;

    while Stream.Read(B, 1) = 1 do
    begin
      Value := Value or (uint64(B and $7F) shl Shift);
      if (B and $80) = 0 then Exit(True);

      Inc(Shift, 7);
      if Shift >= 64 then
        raise EStreamException.Create('Malformed varint: exceeds 64 bits');
    end;
  end;

var
  WrapperSize, FieldLen: uint64;
  TagInfo: uint64;
  WireType: integer;
begin
  AKey := '';
  Result := False;

  if Assigned(FBufferedStream) then
  begin
    if FBufferedStream.Position >= FBufferedStream.Size then
      CloseCurrentFile;
  end;

  while True do
  begin
    if not Assigned(FBufferedStream) then
    begin
      if not OpenNextFile then
        Exit(False);
    end;

    if ReadVarint(WrapperSize) then
      Break
    else
      CloseCurrentFile;
  end;

  FWrapperStream.Clear;
  if WrapperSize > 0 then
  begin
    FWrapperStream.SetSize(WrapperSize);
    if FBufferedStream.Read(FWrapperStream.Memory^, WrapperSize) < WrapperSize then
      raise EStreamException.Create(
        Format('Unexpected EOF while reading wrapper payload: %d', [WrapperSize]));
  end;
  FWrapperStream.Position := 0;

  while FWrapperStream.Position < FWrapperStream.Size do
  begin
    if not ReadVarintFromStream(FWrapperStream, TagInfo) then
      Break;

    WireType := TagInfo and 7;

    case TagInfo of
      $0A:
      begin
        ReadVarintFromStream(FWrapperStream, FieldLen);
        SetLength(AKey, FieldLen);
        if FieldLen > 0 then
          FWrapperStream.ReadBuffer(AKey[1], FieldLen);
      end;

      $12:
      begin
        ReadVarintFromStream(FWrapperStream, FieldLen);
        FMsgStream.Clear;
        FMsgStream.SetSize(FieldLen);
        if FieldLen > 0 then
          FWrapperStream.ReadBuffer(FMsgStream.Memory^, FieldLen);
        FMsgStream.Position := 0;

        AMessage.DecodeFromProto(FProtoReader, FieldLen);
      end;
      else
        WriteLn(Format('TagInfo: %d', [TagInfo]));
        Halt(1);
    end;
  end;

  if Assigned(FBufferedStream) then
  begin
    if FBufferedStream.Position >= FBufferedStream.Size then
      CloseCurrentFile;
  end;

  Result := True;
end;

{ TDelimitedReader }

constructor TDelimitedReader.Create(aPattern: TPattern; ABufferSize: integer);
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

destructor TDelimitedReader.Destroy;
begin
  FPattern.Free;
  FShards.Free;

  inherited Destroy;
end;

function TDelimitedReader.GetShardReader(Index: integer): TShardReader;
begin
  Result := FShards[Index];
end;

function TDelimitedReader.ReadMessageFromShard(ShardIndex: integer;
  var AMessage: TMessage): boolean;
begin
  Result := FShards[ShardIndex].ReadMessage(AMessage);
end;

function TDelimitedReader.ReadMessageFromShard(ShardIndex: integer;
  out AKey: rawbytestring; var AMessage: TMessage): boolean;
begin
  Result := FShards[ShardIndex].ReadMessage(AKey, AMessage);
end;

end.
