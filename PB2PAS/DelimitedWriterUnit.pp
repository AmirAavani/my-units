unit DelimitedWriterUnit;

{$MODE OBJFPC}{$H+}

interface

{$modeswitch advancedrecords+}

uses
  Classes, SysUtils, BufStream, PatternUnit, ProtoStreamUnit,
  ProtoHelperUnit, Generics.Collections, FileSystemUnit, ctypes;

const
  OneGB = 1000000000;

type
  TIntList = specialize TList<integer>;

  { TDelimitedWriter }
  generic TDelimitedWriter<TMessage: TBaseMessage> = class(TObject)
  private
  type
    TProtoStreamWriter = class(ProtoStreamUnit.TProtoStreamWriter);

  public
  type
    { TOptions }

    TOptions = class(TObject)
    private
      MaxPartSize: int64;
      BufferSize: uint32;
      EnableCompression: boolean;

    public
      class function Default: TOptions; static;
      function SetBufferSize(BSize: uint32): TOptions;
      function SetMaxPartSize(PSize: int64): TOptions;
      function SetEnableCompression: TOptions;
      function ReSetEnableCompression: TOptions;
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

      function WriteMessage(AMessage: TMessage): boolean;
      function WriteMessage(const AKey: rawbytestring; AMessage: TMessage): boolean;

      property BytesWritten: int64 read FBytesWritten;
    end;

    { TPartWriters }
    TPartWriters = class(specialize TObjectList<TPartWriter>)
    public
      function WriteMessage(const AKey: rawbytestring; AMessage: TMessage): boolean;
    end;

    { TShardWriter }
    TShardWriter = class(TObject)
    private
      FShardIndex: integer;
      FShardPath: string;
      FTimestampStr: string;
      FPartZeroWriter: TPartWriter;
    public
      constructor Create(AShardIndex: integer; const AShardPath, ATimestampStr: string;
        Options: TOptions);
      destructor Destroy; override;

      procedure WriteMessage(AMessage: TMessage);
      function WriteMessage(const AKey: rawbytestring; AMessage: TMessage): boolean;
    end;

    TShardWriters = specialize TObjectList<TShardWriter>;

  private
    FPattern: TPattern;
    FOptions: TOptions;
    FShards: TShardWriters;
    FTimestampStr: string;
    FNextWorkerID: integer;

    function GetShardWriter(Index: integer): TShardWriter;

  public
    constructor Create(aPattern: TPattern; Options: TOptions = nil);
    constructor Create(const aPattern: string; Options: TOptions = nil);
    destructor Destroy; override;

    property ShardWriter[Index: integer]: TShardWriter read GetShardWriter;

    function GetShardWriters: TShardWriters;
    function NewPartWriters: TPartWriters;

    procedure WriteMessage(ShardIndex: integer; AMessage: TMessage);
    function WriteMessage(const AKey: rawbytestring; AMessage: TMessage): boolean;
  end;

function HashKey(const Key: rawbytestring): cardinal;

type
  size_t = csize_t;

{$IFDEF DARWIN}
function LZ4_compress_default(src: pointer; srcSize: size_t; dest: pointer;
  destCapacity: size_t): integer; cdecl; external 'lz4';

function LZ4_compressBound(size: size_t): size_t; cdecl; external 'lz4';
{$ELSE}
function LZ4_compress_default(src: pointer; srcSize: size_t; dest: pointer;
  destCapacity: size_t): integer; cdecl; external 'lz4';

function LZ4_compressBound(size: size_t): size_t; cdecl; external 'lz4';
{$ENDIF}

implementation

{ TDelimitedWriter.TPartWriter }

constructor TDelimitedWriter.TPartWriter.Create(const AShardPath, ATimestampStr: string;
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

destructor TDelimitedWriter.TPartWriter.Destroy;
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

function TDelimitedWriter.TPartWriter.GeneratePartPath: string;
begin
  Inc(FSequence);
  Result := Format('%spart-%s-%.5d-%.5d.pb', [FShardPath, FTimestampStr,
    FWriterID, FSequence]);
end;

procedure TDelimitedWriter.TPartWriter.OpenNextPart;
const
  LZ4Magic: array[0..3] of ansichar = ('L', 'Z', '4', #0);
begin
  CloseCurrentPart;
  FBytesWritten := 0;
  FFileStream := TFileStream.Create(GeneratePartPath, fmCreate);
  FBufferedStream := TWriteBufStream.Create(FFileStream, FOptions.BufferSize);
  FBufferedStream.SourceOwner := True;

  if Assigned(FOptions) and FOptions.EnableCompression then
  begin
    FBufferedStream.WriteBuffer(LZ4Magic, SizeOf(LZ4Magic));
    Inc(FBytesWritten, SizeOf(LZ4Magic));
  end;

  if Assigned(FProtoWriter) then
    FProtoWriter.FStream := FBufferedStream;
end;

procedure TDelimitedWriter.TPartWriter.CloseCurrentPart;
begin
  if Assigned(FBufferedStream) then
    FreeAndNil(FBufferedStream)
  else if Assigned(FFileStream) then
    FreeAndNil(FFileStream);
end;

procedure TDelimitedWriter.TPartWriter.EnsureBuffer(var Buf: pbyte;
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

procedure TDelimitedWriter.TPartWriter.CollectNodesToBuffer(RootNode: PLinkedListNode;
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

function TDelimitedWriter.TPartWriter.WriteVarintToBuf(Value: uint64;
  var Buf: array of byte; StartIdx: integer): integer;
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

function TDelimitedWriter.TPartWriter.WriteMessage(AMessage: TMessage): boolean;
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
    CompSize := LZ4_compress_default(FRawBuf, RawSize, FCompBuf, MaxCompSize);
    if CompSize <= 0 then
      Exit(False);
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

function TDelimitedWriter.TPartWriter.WriteMessage(const AKey: rawbytestring;
  AMessage: TMessage): boolean;
var
  TotalPayloadSize: uint64;
  HeaderBuf: array[0..15] of byte;
  HeaderLen: integer;
begin
  Result := True;
  if AMessage = nil then Exit(False);

  if (FBufferedStream = nil) or (FBytesWritten >= FOptions.MaxPartSize) then
    OpenNextPart;

  FTempStream.Clear;

  SaveString(FTempStream, AKey, 1);
  SaveMessage(FTempStream, AMessage, 2);

  TotalPayloadSize := FTempStream.Size;

  HeaderLen := WriteVarintToBuf(TotalPayloadSize, HeaderBuf, 0);
  FBufferedStream.WriteBuffer(HeaderBuf, HeaderLen);
  FTempStream.WriteToStream;

  TMemoryStream(FTempStream.FStream).Position := 0;
  FBufferedStream.CopyFrom(TMemoryStream(FTempStream.FStream), TotalPayloadSize);

  Inc(FBytesWritten, HeaderLen + TotalPayloadSize);
end;

{ TDelimitedWriter.TPartWriters }

function TDelimitedWriter.TPartWriters.WriteMessage(const AKey: rawbytestring;
  AMessage: TMessage): boolean;
var
  TargetShard: integer;
begin
  TargetShard := HashKey(AKey) mod cardinal(Self.Count);
  Result := Self[TargetShard].WriteMessage(AKey, AMessage);
end;

{ TDelimitedWriter.TShardWriter }

constructor TDelimitedWriter.TShardWriter.Create(AShardIndex: integer;
  const AShardPath, ATimestampStr: string; Options: TOptions);
begin
  inherited Create;

  FShardIndex := AShardIndex;
  FShardPath := AShardPath;
  FTimestampStr := ATimestampStr;
  FileSystemUnit.MustCreateDir(AShardPath);

  FPartZeroWriter := TPartWriter.Create(FShardPath, FTimestampStr, 0, Options);
end;

destructor TDelimitedWriter.TShardWriter.Destroy;
begin
  FPartZeroWriter.Free;
  inherited Destroy;
end;

procedure TDelimitedWriter.TShardWriter.WriteMessage(AMessage: TMessage);
begin
  FPartZeroWriter.WriteMessage(AMessage);
end;

function TDelimitedWriter.TShardWriter.WriteMessage(const AKey: rawbytestring;
  AMessage: TMessage): boolean;
begin
  Result := FPartZeroWriter.WriteMessage(AKey, AMessage);
end;

{ TDelimitedWriter }

constructor TDelimitedWriter.Create(aPattern: TPattern; Options: TOptions);
var
  i: integer;
begin
  inherited Create;

  if Options = nil then
    Options := TOptions.Default;

  FPattern := aPattern;
  FOptions := Options;
  FShards := TShardWriters.Create(True);
  FTimestampStr := FormatDateTime('yyyymmddhhnnss', Now);
  FNextWorkerID := 0;
  FileSystemUnit.MustCreateDir(aPattern.BasePath);

  for i := 0 to FPattern.NumShards - 1 do
    FShards.Add(TShardWriter.Create(i, FPattern.GetShardPath(i),
      FTimestampStr, FOptions));
end;

constructor TDelimitedWriter.Create(const aPattern: string; Options: TOptions);
begin
  Create(TPattern.Create(aPattern), Options);
end;

destructor TDelimitedWriter.Destroy;
begin
  FShards.Free;
  FPattern.Free;
  FOptions.Free;

  inherited Destroy;
end;

function TDelimitedWriter.GetShardWriter(Index: integer): TShardWriter;
begin
  if (Index < 0) or (Index >= FShards.Count) then
    raise EShardException.CreateFmt('Shard index %d out of bounds', [Index]);
  Result := FShards[Index];
end;

function HashKey(const Key: rawbytestring): cardinal;
const
  c1 = uint32($cc9e2d51);
  c2 = uint32($1b873593);
var
  H, K: uint32;
  BlockCount, I, Len: integer;
  P: pbyte;
begin
  Len := Length(Key);
  if Len = 0 then Exit(0);

  H := 0;
  BlockCount := Len shr 2;
  P := @Key[1];

  for I := 0 to BlockCount - 1 do
  begin
    K := PUInt32(P)^;
    K := K * c1;
    K := (K shl 15) or (K shr 17);
    K := K * c2;

    H := H xor K;
    H := (H shl 13) or (H shr 19);
    H := H * 5 + uint32($e6546b64);
    Inc(P, 4);
  end;

  K := 0;
  case (Len and 3) of
    3: begin
      K := K xor (uint32(P[2]) shl 16);
      K := K xor (uint32(P[1]) shl 8);
      K := K xor uint32(P[0]);
    end;
    2: begin
      K := K xor (uint32(P[1]) shl 8);
      K := K xor uint32(P[0]);
    end;
    1: begin
      K := K xor uint32(P[0]);
    end;
  end;

  if (Len and 3) <> 0 then
  begin
    K := K * c1;
    K := (K shl 15) or (K shr 17);
    K := K * c2;
    H := H xor K;
  end;

  H := H xor uint32(Len);
  H := H xor (H shr 16);
  H := H * uint32($85ebca6b);
  H := H xor (H shr 13);
  H := H * uint32($c2b2ae35);
  H := H xor (H shr 16);

  Result := H;
end;

function TDelimitedWriter.GetShardWriters: TShardWriters;
begin
  Result := FShards;
end;

function TDelimitedWriter.NewPartWriters: TPartWriters;
var
  WorkerID, i: integer;
begin
  Result := TPartWriters.Create(True);
  WorkerID := InterlockedIncrement(FNextWorkerID);

  for i := 0 to FPattern.NumShards - 1 do
    Result.Add(TPartWriter.Create(FPattern.GetShardPath(i), FTimestampStr,
      WorkerID, FOptions));
end;

procedure TDelimitedWriter.WriteMessage(ShardIndex: integer; AMessage: TMessage);
begin
  GetShardWriter(ShardIndex).WriteMessage(AMessage);
end;

function TDelimitedWriter.WriteMessage(const AKey: rawbytestring;
  AMessage: TMessage): boolean;
var
  TargetShard: integer;
begin
  Result := True;
  if FShards.Count = 0 then Exit(False);

  TargetShard := HashKey(AKey) mod cardinal(FShards.Count);
  Result := GetShardWriter(TargetShard).WriteMessage(AKey, AMessage);
end;

{ TDelimitedWriter.TOptions }

class function TDelimitedWriter.TOptions.Default: TOptions;
begin
  Result := TOptions.Create;
  Result.EnableCompression := False;
  Result.BufferSize := 65536;
  Result.MaxPartSize := OneGB;
end;

function TDelimitedWriter.TOptions.SetBufferSize(BSize: uint32): TOptions;
begin
  Self.BufferSize := BSize;
  Result := Self;
end;

function TDelimitedWriter.TOptions.SetMaxPartSize(PSize: int64): TOptions;
begin
  Self.MaxPartSize := PSize;
  Result := Self;
end;

function TDelimitedWriter.TOptions.SetEnableCompression: TOptions;
begin
  Self.EnableCompression := True;
  Result := Self;
end;

function TDelimitedWriter.TOptions.ReSetEnableCompression: TOptions;
begin
  Self.EnableCompression := False;
  Result := Self;
end;

end.
