unit StopWatchUnit;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils;

type
  TStopWatch = class(TObject)
  public
  type

    { TInterval }

    TInterval = class(TObject)
      StartingTime: double;

    public
      constructor Create(st: double);
    end;

  private
    FBaseMS: double;
    FStoppedAtMS: double;
    FRunning: boolean;

  public
    constructor Create(AStart: boolean = True);
    procedure Start;
    procedure Stop;
    procedure Reset;
    function ElapsedMS: double;
    function SplitMS: double;
    property Running: boolean read FRunning;
    class function NowMS: double; static;

    function StartElapse: TInterval;
    function EndElapse(anInterval: TInterval): double;
    function ElapsedOf(anInterval: TInterval): double;
  end;

implementation

const
  {$IFDEF LINUX}
  MonoClockID = 1;
  {$ENDIF}
  {$IFDEF DARWIN}
  MonoClockID = 6;
  {$ENDIF}

type
  TRawTimespec = record
    tv_sec: int64;
    tv_nsec: int64;
  end;

function clock_gettime(cid: integer; var ts: TRawTimespec): integer; cdecl; external;

function RawMonoMS: double;
var
  TS: TRawTimespec;
begin
  if clock_gettime(MonoClockID, TS) <> 0 then
    RaiseLastOSError;
  Result := TS.tv_sec * 1000 + TS.tv_nsec / 1000000;
end;

constructor TStopWatch.Create(AStart: boolean = True);
begin
  inherited Create;
  FRunning := False;
  FBaseMS := RawMonoMS;
  FStoppedAtMS := FBaseMS;
  if AStart then
    Start;
end;

procedure TStopWatch.Start;
begin
  if not FRunning then
  begin
    FBaseMS := RawMonoMS;
    FRunning := True;
  end;
end;

procedure TStopWatch.Stop;
begin
  if FRunning then
  begin
    FStoppedAtMS := RawMonoMS;
    FRunning := False;
  end;
end;

procedure TStopWatch.Reset;
begin
  FBaseMS := RawMonoMS;
  if not FRunning then
    FStoppedAtMS := FBaseMS;
end;

function TStopWatch.ElapsedMS: double;
begin
  if FRunning then
    Result := RawMonoMS - FBaseMS
  else
    Result := FStoppedAtMS - FBaseMS;
end;

function TStopWatch.SplitMS: double;
var
  Cur: double;
begin
  Cur := RawMonoMS;
  Result := Cur - FBaseMS;
  FBaseMS := Cur;
  if not FRunning then
    FStoppedAtMS := Cur;
end;

class function TStopWatch.NowMS: double;
begin
  Result := RawMonoMS;
end;

constructor TStopWatch.TInterval.Create(st: double);
begin
  inherited Create;
  StartingTime := st;
end;

function TStopWatch.StartElapse: TStopWatch.TInterval;
begin
  Result := TStopWatch.TInterval.Create(RawMonoMS);
end;

function TStopWatch.EndElapse(anInterval: TStopWatch.TInterval): double;
begin
  Result := RawMonoMS - anInterval.StartingTime;
end;

function TStopWatch.ElapsedOf(anInterval: TStopWatch.TInterval): double;
begin
  Result := RawMonoMS - anInterval.StartingTime;
end;

end.