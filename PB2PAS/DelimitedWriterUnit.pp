unit DelimitedWriterUnit;

{$MODE OBJFPC}{$H+}

interface

uses
  Classes, SysUtils, BufStream, PatternUnit, ProtoStreamUnit,
  ProtoHelperUnit, Generics.Collections, FileSystemUnit, ctypes, SyncUnit;

const
  OneGB = 1000000000;

type
  TIntList = specialize TList<integer>;
  TDelimitedByteWriter = class;

  TOptions = class(TObject)
  private
    FMaxPartSize: int64;
    FBufferSize: uint32;
    FEnableCompression: boolean;
  public
    class function Default: TOptions; static;
    function SetBufferSize(BSize: uint32): TOptions;
    function SetMaxPartSize(PSize: int64): TOptions;
    function SetEnableCompression: TOptions;
    function ReSetEnableCompression: TOptions;
    property MaxPartSize: int64 read FMaxPartSize;
    property BufferSize: uint32 read FBufferSize;
    property EnableCompression: boolean read FEnableCompression;
  end;

  { TPartWriter }
  TPartWriter = class(TObject)
  private
    FShardPath: string;
    FTimestampStr: string;
    FWriterID: integer;
    FSequence: integer;
    FOptions: TOptions;

    FFileStream: TFileStream;
    FBufferedStream: TWriteBufStream;
    FTempStream: TProtoStreamWriter;
    FProtoWriter: TProtoStreamWriter;
    FBytesWritten: int64;

    FRawBuf: pbyte;
    FRawCap: integer;
    FCompBuf: pbyte;
    FCompCap: integer;

    procedure OpenNextPart;
    procedure CloseCurrentPart;
    function GeneratePartPath: string;
    procedure EnsureBuffer(var Buf: pbyte; var Cap: integer; Needed: integer);
    procedure CollectNodesToBuffer(RootNode: PLinkedListNode; TotalSize: integer);
    function WriteVarintToBuf(Value: uint64; var Buf: array of byte;
      StartIdx: integer): integer;
  public
    constructor Create(const AShardPath, ATimestampStr: string;
      AWriterID: integer; Options: TOptions);
    destructor Destroy; override;

    function WriteMessage(AMessage: TBaseMessage): boolean;
    function WriteMessage(const AKey: rawbytestring; AMessage: TBaseMessage): boolean;
    
    { Raw writes }
    function WriteRawMessage(const AKey: rawbytestring; ARawValue: rawbytestring): boolean;

    property BytesWritten: int64 read FBytesWritten;
  end;

  { TPartWriters }
  TPartWriters = class(specialize TObjectList<TPartWriter>)
  public
    function WriteMessage(const AKey: rawbytestring; AMessage: TBaseMessage): boolean;
    function WriteRawMessage(const AKey: rawbytestring; ARawValue: rawbytestring): boolean;
  end;

  { TShardWriter }
  TShardWriter = class(TObject)
  private
    FShardIndex: integer;
    FShardPath: string;
    FTimestampStr: string;
    FPartZeroWriter: TPartWriter;
    FLock: TMutex;
  public
    constructor Create(AShardIndex: integer; const AShardPath, ATimestampStr: string;
      Options: TOptions);
    destructor Destroy; override;

    procedure WriteMessage(AMessage: TBaseMessage);
    function WriteMessage(const AKey: rawbytestring; AMessage: TBaseMessage): boolean;
    function WriteRawMessage(const AKey: rawbytestring; ARawValue: rawbytestring): boolean;
  end;

  { TDelimitedByteWriter }
  TShardWriters = specialize TObjectList<TShardWriter>;
  TDelimitedByteWriter = class(TObject)
  private
    FPattern: TPattern;
    FOptions: TOptions;
    FShards: TShardWriters;
  public
    constructor Create(aPattern: TPattern; Options: TOptions = nil;
      const AStamp: string = '');
    constructor Create(const aPattern: string; Options: TOptions = nil;
      const AStamp: string = '');
    destructor Destroy; override;

    function GetShardWriters: specialize TObjectList<TShardWriter>;
    function NewPartWriters: TPartWriters;

    procedure WriteMessage(ShardIndex: integer; AMessage: TBaseMessage);
    function WriteMessage(const AKey: rawbytestring; AMessage: TBaseMessage): boolean;
    function WriteRawMessage(ShardIndex: integer; const AKey: rawbytestring; 
      ARawValue: rawbytestring): boolean;
  end;

  { TDelimitedWriter }
  generic TDelimitedWriter<TMessage: TBaseMessage> = class(TObject)
  private
    FByteWriter: TDelimitedByteWriter;
  public
    constructor Create(aPattern: TPattern; Options: TOptions = nil);
    constructor Create(const aPattern: string; Options: TOptions = nil);
    destructor Destroy; override;

    procedure WriteMessage(ShardIndex: integer; AMessage: TMessage);
    function WriteMessage(const AKey: rawbytestring; AMessage: TMessage): boolean;

    function NewPartWriters: TPartWriters;
    function GetShardWriter(Index: integer): TShardWriter;
  end;

function HashKey(const Key: rawbytestring): cardinal;

type
  size_t = csize_t;

{$IFDEF DARWIN}
function LZ4_compress_default(src: pointer; dest: pointer; srcSize: size_t;
  destCapacity: size_t): integer; cdecl; external 'lz4';

function LZ4_compressBound(size: size_t): size_t; cdecl; external 'lz4';
{$ELSE}
function LZ4_compress_default(src: pointer; dest: pointer; srcSize: size_t;
  destCapacity: size_t): integer; cdecl; external 'lz4';

function LZ4_compressBound(size: size_t): size_t; cdecl; external 'lz4';
{$ENDIF}

implementation

{ TDelimitedByteWriter.TOptions }

class function TOptions.Default: TOptions;
begin
  Result := TOptions.Create;
  Result.FMaxPartSize := OneGB;
  Result.FBufferSize := 65536;
  Result.FEnableCompression := False;
end;

function TOptions.SetBufferSize(BSize: uint32): TOptions;
begin
  Self.FBufferSize := BSize;
  Result := Self;
end;

function TOptions.SetMaxPartSize(PSize: int64): TOptions;
begin
  Self.FMaxPartSize := PSize;
  Result := Self;
end;

function TOptions.SetEnableCompression: TOptions;
begin
  Self.FEnableCompression := True;
  Result := Self;
end;

function TOptions.ReSetEnableCompression: TOptions;
begin
  Self.FEnableCompression := False;
  Result := Self;
end;

{ TPartWriter }

constructor TPartWriter.Create(const AShardPath, ATimestampStr: string;
  AWriterID: integer; Options: TOptions);
begin
  inherited Create;
  FShardPath := IncludeTrailingPathDelimiter(AShardPath);
  FTimestampStr := ATimestampStr;
  FWriterID := AWriterID;
  FSequence := 0;
  FOptions := Options;
  FBytesWritten := 0;

  FRawBuf := nil;
  FRawCap := 0;
  FCompBuf := nil;
  FCompCap := 0;

  if not DirectoryExists(FShardPath) then
    ForceDirectories(FShardPath);

  FTempStream := TProtoStreamWriter.Create(TMemoryStream.Create, True);
  FProtoWriter := TProtoStreamWriter.Create(nil, False);

  OpenNextPart;
end;

destructor TPartWriter.Destroy;
begin
  FreeAndNil(FTempStream);
  FreeAndNil(FProtoWriter);
  CloseCurrentPart;

  if FRawBuf <> nil then
    ReallocMem(FRawBuf, 0);
  if FCompBuf <> nil then
    ReallocMem(FCompBuf, 0);

  inherited Destroy;
end;

function TPartWriter.GeneratePartPath: string;
begin
  Inc(FSequence);
  Result := Format('%spart-%s-%.5d-%.5d.pb', [FShardPath, FTimestampStr,
    FWriterID, FSequence]);
end;

procedure TPartWriter.OpenNextPart;
const
  CompressedMagic: array[0..3] of ansichar = ('L', 'Z', '4', 'C');
begin
  CloseCurrentPart;
  FBytesWritten := 0;

  FFileStream := TFileStream.Create(GeneratePartPath, fmCreate);
  FBufferedStream := TWriteBufStream.Create(FFileStream, FOptions.BufferSize);
  FBufferedStream.SourceOwner := True;

  if Assigned(FOptions) and FOptions.EnableCompression then
  begin
    FBufferedStream.WriteBuffer(CompressedMagic, SizeOf(CompressedMagic));
    Inc(FBytesWritten, SizeOf(CompressedMagic));
  end;

  if Assigned(FProtoWriter) then
    FProtoWriter.FStream := FBufferedStream;
end;

procedure TPartWriter.CloseCurrentPart;
begin
  if Assigned(FBufferedStream) then
    FreeAndNil(FBufferedStream)
  else if Assigned(FFileStream) then
    FreeAndNil(FFileStream);
end;

procedure TPartWriter.EnsureBuffer(var Buf: pbyte; var Cap: integer; Needed: integer);
begin
  if Needed <= Cap then
    Exit;
  if Cap = 0 then
    Cap := 65536;
  while Cap < Needed do
    Cap := Cap * 2;
  ReallocMem(Buf, Cap);
end;

procedure TPartWriter.CollectNodesToBuffer(RootNode: PLinkedListNode;
  TotalSize: integer);
var
  Node: PLinkedListNode;
  Dst: pbyte;
begin
  EnsureBuffer(FRawBuf, FRawCap, TotalSize);
  Dst := FRawBuf;
  Node := RootNode;
  while Node <> nil do
  begin
    if Node^.Size > 0 then
    begin
      Move(Node^.Data[0], Dst^, Node^.Size);
      Inc(Dst, Node^.Size);
    end;
    Node := Node^.Next;
  end;
end;

function TPartWriter.WriteVarintToBuf(Value: uint64; var Buf: array of byte;
  StartIdx: integer): integer;
var
  idx: integer;
begin
  idx := StartIdx;
  while Value >= $80 do
  begin
    Buf[idx] := byte((Value and $7F) or $80);
    Value := Value shr 7;
    Inc(idx);
  end;
  Buf[idx] := byte(Value);
  Result := (idx - StartIdx) + 1;
end;

function TPartWriter.WriteMessage(AMessage: TBaseMessage): boolean;
var
  VarintBuf: array[0..9] of byte;
  VarintLen: integer;
  RawSize: integer;
  CompSize: integer;
  MaxCompSize: integer;
  WriteLen: integer;
  WritePtr: pointer;
begin
  Result := True;
  if AMessage = nil then Exit(False);

  if (FBufferedStream = nil) or (FBytesWritten >= FOptions.MaxPartSize) then
    OpenNextPart;

  FTempStream.Clear;
  AMessage.EncodeToProto(FTempStream);
  RawSize := FTempStream.Size;

  CollectNodesToBuffer(FTempStream.Root, RawSize);

  if FOptions.EnableCompression and (RawSize > 0) then
  begin
    MaxCompSize := LZ4_compressBound(RawSize);
    EnsureBuffer(FCompBuf, FCompCap, MaxCompSize);
    CompSize := LZ4_compress_default(FRawBuf, FCompBuf, RawSize, MaxCompSize);
    if CompSize <= 0 then
      raise EStreamException.Create('LZ4 compression failed for message payload');
    WritePtr := FCompBuf;
    WriteLen := CompSize;
  end
  else
  begin
    WritePtr := FRawBuf;
    WriteLen := RawSize;
  end;

  VarintLen := WriteVarintToBuf(uint64(WriteLen), VarintBuf, 0);
  FBufferedStream.WriteBuffer(VarintBuf, VarintLen);
  if WriteLen > 0 then
    FBufferedStream.WriteBuffer(WritePtr^, WriteLen);

  Inc(FBytesWritten, VarintLen + WriteLen);
end;

function TPartWriter.WriteMessage(const AKey: rawbytestring;
  AMessage: TBaseMessage): boolean;
var
  TotalPayloadSize: uint64;
  HeaderBuf: array[0..15] of byte;
  HeaderBuf2: array[0..15] of byte;
  HeaderLen: integer;
  Len1, Len2, CompSize, MaxCompSize: integer;
  MemSrc: TMemoryStream;
begin
  Result := True;
  if AMessage = nil then Exit(False);

  if (FBufferedStream = nil) or (FBytesWritten >= FOptions.MaxPartSize) then
    OpenNextPart;

  FTempStream.Clear;

  SaveString(FTempStream, AKey, 1);
  SaveMessage(FTempStream, AMessage, 2);

  TotalPayloadSize := FTempStream.Size;

  if FOptions.EnableCompression and (TotalPayloadSize > 0) then
  begin
    FTempStream.WriteToStream;
    MemSrc := TMemoryStream(FTempStream.FStream);
    MemSrc.Position := 0;
    EnsureBuffer(FRawBuf, FRawCap, integer(TotalPayloadSize));
    Move(MemSrc.Memory^, FRawBuf^, integer(TotalPayloadSize));
    MaxCompSize := LZ4_compressBound(integer(TotalPayloadSize));
    EnsureBuffer(FCompBuf, FCompCap, MaxCompSize);
    CompSize := LZ4_compress_default(FRawBuf, FCompBuf,
      integer(TotalPayloadSize), MaxCompSize);
    if CompSize <= 0 then
      raise EStreamException.Create('LZ4 compression failed for keyed message');
    Len1 := WriteVarintToBuf(TotalPayloadSize, HeaderBuf, 0);
    Len2 := WriteVarintToBuf(uint64(CompSize), HeaderBuf2, 0);
    FBufferedStream.WriteBuffer(HeaderBuf, Len1);
    FBufferedStream.WriteBuffer(HeaderBuf2, Len2);
    FBufferedStream.WriteBuffer(FCompBuf^, CompSize);
    Inc(FBytesWritten, Len1 + Len2 + CompSize);
  end
  else
  begin
    HeaderLen := WriteVarintToBuf(TotalPayloadSize, HeaderBuf, 0);
    FBufferedStream.WriteBuffer(HeaderBuf, HeaderLen);
    FTempStream.WriteToStream;

    TMemoryStream(FTempStream.FStream).Position := 0;
    FBufferedStream.CopyFrom(TMemoryStream(FTempStream.FStream), TotalPayloadSize);

    Inc(FBytesWritten, HeaderLen + TotalPayloadSize);
  end;
end;

function TPartWriter.WriteRawMessage(const AKey: rawbytestring;
  ARawValue: rawbytestring): boolean;
var
  TotalPayloadSize: uint64;
  HeaderBuf: array[0..15] of byte;
  HeaderBuf2: array[0..15] of byte;
  HeaderLen: integer;
  Len1, Len2, CompSize, MaxCompSize: integer;
  PayloadBuf: array of byte;
  KeyLen, ValLen, TotalSize, KLen, VLen, Pos: integer;
  KLenVarint, VLenVarint: array[0..9] of byte;
begin
  Result := True;
  if (FBufferedStream = nil) or (FBytesWritten >= FOptions.MaxPartSize) then
    OpenNextPart;

  KeyLen := Length(AKey);
  ValLen := Length(ARawValue);
  
  KLen := WriteVarintToBuf(uint64(KeyLen), KLenVarint, 0);
  VLen := WriteVarintToBuf(uint64(ValLen), VLenVarint, 0);
  
  TotalSize := 1 + KLen + KeyLen + 1 + VLen + ValLen;
  
  SetLength(PayloadBuf, TotalSize);
  Pos := 0;
  
  PayloadBuf[Pos] := $0A; Inc(Pos);
  Move(KLenVarint[0], PayloadBuf[Pos], KLen); Inc(Pos, KLen);
  if KeyLen > 0 then
  begin
    Move(AKey[1], PayloadBuf[Pos], KeyLen);
    Inc(Pos, KeyLen);
  end;
  
  PayloadBuf[Pos] := $12; Inc(Pos);
  Move(VLenVarint[0], PayloadBuf[Pos], VLen); Inc(Pos, VLen);
  if ValLen > 0 then
  begin
    Move(ARawValue[1], PayloadBuf[Pos], ValLen);
    Inc(Pos, ValLen);
  end;
  
  if FOptions.EnableCompression and (TotalSize > 0) then
  begin
    MaxCompSize := LZ4_compressBound(TotalSize);
    EnsureBuffer(FCompBuf, FCompCap, MaxCompSize);
    CompSize := LZ4_compress_default(@PayloadBuf[0], FCompBuf, TotalSize,
      MaxCompSize);
    if CompSize <= 0 then
      raise EStreamException.Create('LZ4 compression failed for raw record');
    Len1 := WriteVarintToBuf(uint64(TotalSize), HeaderBuf, 0);
    Len2 := WriteVarintToBuf(uint64(CompSize), HeaderBuf2, 0);
    FBufferedStream.WriteBuffer(HeaderBuf, Len1);
    FBufferedStream.WriteBuffer(HeaderBuf2, Len2);
    FBufferedStream.WriteBuffer(FCompBuf^, CompSize);
    Inc(FBytesWritten, Len1 + Len2 + CompSize);
  end
  else
  begin
    HeaderLen := WriteVarintToBuf(uint64(TotalSize), HeaderBuf, 0);
    FBufferedStream.WriteBuffer(HeaderBuf, HeaderLen);
    FBufferedStream.WriteBuffer(PayloadBuf, TotalSize);

    Inc(FBytesWritten, HeaderLen + TotalSize);
  end;
end;

{ TPartWriters }

function TPartWriters.WriteMessage(const AKey: rawbytestring;
  AMessage: TBaseMessage): boolean;
var
  TargetShard: integer;
begin
  TargetShard := HashKey(AKey) mod cardinal(Self.Count);
  Result := Self[TargetShard].WriteMessage(AKey, AMessage);
end;

function TPartWriters.WriteRawMessage(const AKey: rawbytestring;
  ARawValue: rawbytestring): boolean;
var
  TargetShard: integer;
begin
  TargetShard := HashKey(AKey) mod cardinal(Self.Count);
  Result := Self[TargetShard].WriteRawMessage(AKey, ARawValue);
end;

{ TShardWriter }

constructor TShardWriter.Create(AShardIndex: integer;
  const AShardPath, ATimestampStr: string; Options: TOptions);
begin
  inherited Create;

  FShardIndex := AShardIndex;
  FShardPath := AShardPath;
  FTimestampStr := ATimestampStr;
  FileSystemUnit.MustCreateDir(AShardPath);

  FPartZeroWriter := TPartWriter.Create(FShardPath, FTimestampStr, 0, Options);
  FLock := TMutex.Create;
end;

destructor TShardWriter.Destroy;
begin
  FLock.Free;
  FPartZeroWriter.Free;
  inherited Destroy;
end;

procedure TShardWriter.WriteMessage(AMessage: TBaseMessage);
begin
  FLock.Lock;
  try
    FPartZeroWriter.WriteMessage(AMessage);
  finally
    FLock.Unlock;
  end;
end;

function TShardWriter.WriteMessage(const AKey: rawbytestring;
  AMessage: TBaseMessage): boolean;
begin
  FLock.Lock;
  try
    Result := FPartZeroWriter.WriteMessage(AKey, AMessage);
  finally
    FLock.Unlock;
  end;
end;

function TShardWriter.WriteRawMessage(const AKey: rawbytestring;
  ARawValue: rawbytestring): boolean;
begin
  FLock.Lock;
  try
    Result := FPartZeroWriter.WriteRawMessage(AKey, ARawValue);
  finally
    FLock.Unlock;
  end;
end;

{ TDelimitedByteWriter }

constructor TDelimitedByteWriter.Create(aPattern: TPattern;
  Options: TOptions; const AStamp: string);
var
  i: integer;
  RunStamp: string;
begin
  inherited Create;

  if Options = nil then
    Options := TOptions.Default;

  if AStamp <> '' then
    RunStamp := AStamp
  else
    RunStamp := FormatDateTime('yyyymmddhhnnss', Now);

  FPattern := aPattern;
  FOptions := Options;
  FShards := TShardWriters.Create(True);
  FShards.Capacity := FPattern.NumShards;

  for i := 0 to FPattern.NumShards - 1 do
    FShards.Add(TShardWriter.Create(i, FPattern.GetShardPath(i), RunStamp,
      Options));
end;

constructor TDelimitedByteWriter.Create(const aPattern: string;
  Options: TOptions; const AStamp: string);
var
  p: TPattern;
begin
  p := TPattern.Create(aPattern);
  Create(p, Options, AStamp);
end;

destructor TDelimitedByteWriter.Destroy;
begin
  FPattern.Free;
  FShards.Free;
  inherited Destroy;
end;

function TDelimitedByteWriter.GetShardWriters: specialize TObjectList<TShardWriter>;
begin
  Result := FShards;
end;

function TDelimitedByteWriter.NewPartWriters: TPartWriters;
begin
  Result := TPartWriters.Create;
end;

procedure TDelimitedByteWriter.WriteMessage(ShardIndex: integer;
  AMessage: TBaseMessage);
begin
  FShards[ShardIndex].WriteMessage(AMessage);
end;

function TDelimitedByteWriter.WriteMessage(const AKey: rawbytestring;
  AMessage: TBaseMessage): boolean;
begin
  Result := FShards[HashKey(AKey) mod cardinal(FShards.Count)].WriteMessage(AKey, AMessage);
end;

function TDelimitedByteWriter.WriteRawMessage(ShardIndex: integer;
  const AKey: rawbytestring; ARawValue: rawbytestring): boolean;
begin
  Result := FShards[ShardIndex].WriteRawMessage(AKey, ARawValue);
end;

{ TDelimitedWriter }

constructor TDelimitedWriter.Create(aPattern: TPattern;
  Options: TOptions);
begin
  inherited Create;
  FByteWriter := TDelimitedByteWriter.Create(aPattern, Options);
end;

constructor TDelimitedWriter.Create(const aPattern: string;
  Options: TOptions);
begin
  inherited Create;
  FByteWriter := TDelimitedByteWriter.Create(aPattern, Options);
end;

destructor TDelimitedWriter.Destroy;
begin
  FByteWriter.Free;
  inherited Destroy;
end;

procedure TDelimitedWriter.WriteMessage(ShardIndex: integer;
  AMessage: TMessage);
begin
  FByteWriter.WriteMessage(ShardIndex, AMessage);
end;

function TDelimitedWriter.WriteMessage(const AKey: rawbytestring;
  AMessage: TMessage): boolean;
begin
  FByteWriter.WriteMessage(AKey, AMessage);
end;

function HashKey(const Key: rawbytestring): cardinal;
var
  i: integer;
begin
  Result := 0;
  for i := 1 to Length(Key) do
    Result := (Result * 31) + Cardinal(Key[i]);
end;

function TDelimitedWriter.NewPartWriters: TPartWriters;
begin
  Result := FByteWriter.NewPartWriters;
end;

function TDelimitedWriter.GetShardWriter(Index: integer): TShardWriter;
begin
  Result := FByteWriter.GetShardWriters[Index];
end;

end.
