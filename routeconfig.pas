unit routeconfig;

interface

type

  { Holds information about a configured route between two sites. }
  TSpeedFromRouteInfo = record
    Sitename: String;
    Speed: Integer;
    AffilOnly: Boolean;
    NoAffil: Boolean;
    Locked: Boolean;

    { Returs a string representation of this route. }
    function ToString: String;

    { Creates the string to be stored in the sites.dat config file. }
    function ToConfigString: String;

    { Parses the string from the sites.dat config file. }
    constructor CreateFromConfigString(const aStrValue: string);
  end;

  { If you need to store a TSpeedFromRouteInfo record as an object (e.g. in a TStringList). }
  TSpeedFromRouteInfoObjectWrapper = class
    private
      FSpeedInfo: TSpeedFromRouteInfo;
    public
      property SpeedInfo: TSpeedFromRouteInfo read FSpeedInfo;
      constructor Create(const aSpeedInfo: TSpeedFromRouteInfo);
  end;

{ Checks the route stored in sites.dat against the state a client expects before it writes.
  @param(aStored config string of the stored route, empty if there is no route)
  @param(aExpected 'none' if no route must exist, otherwise 'speed,locked,affilonly,noaffil' with flags 0 or 1, e.g. '5,0,1,0')
  @returns(@true if the stored route is exactly the expected one, @false if it differs or aExpected is malformed) }
function RouteMatchesExpected(const aStored, aExpected: String): Boolean;

implementation

uses SysUtils;

const
  CONST_AFFIL_ROUTE_FLAG = 'A';
  CONST_NO_AFFIL_ROUTE_FLAG = 'N';
  CONST_SPEED_LOCK_FLAG = 'F';

{ TSpeedFromRouteInfo }

constructor TSpeedFromRouteInfo.CreateFromConfigString(const aStrValue: string);
begin
  Speed := 0;
  AffilOnly := False;
  if aStrValue.Length > 0 then
  begin
    if not TryStrToInt(aStrValue[1], Speed) then
    begin
      raise Exception.Create(Format('Unable to parse ''%s'' as speed value', [aStrValue]));
    end;
    AffilOnly := aStrValue.Contains(CONST_AFFIL_ROUTE_FLAG);
    NoAffil := aStrValue.Contains(CONST_NO_AFFIL_ROUTE_FLAG);
    Locked := aStrValue.Contains(CONST_SPEED_LOCK_FLAG);
  end;
end;

function TSpeedFromRouteInfo.ToConfigString: String;
var fFlags: String;
begin
  Result := IntToStr(Speed);
  fFlags := '';
  if AffilOnly then
    fFlags := fFlags + CONST_AFFIL_ROUTE_FLAG;
  if NoAffil then
    fFlags := fFlags + CONST_NO_AFFIL_ROUTE_FLAG;
  if Locked then
    fFlags := fFlags + CONST_SPEED_LOCK_FLAG;

  if fFlags <> '' then
    Result := Result + '-' + fFlags;
end;

function TSpeedFromRouteInfo.ToString: String;
var
  fRouteOptionInfo: String;
begin
  fRouteOptionInfo := '';
  if Locked then
    fRouteOptionInfo := fRouteOptionInfo + 'L';
  if AffilOnly then
    fRouteOptionInfo := fRouteOptionInfo + 'A';
  if NoAffil then
    fRouteOptionInfo := fRouteOptionInfo + 'N';

  if fRouteOptionInfo <> '' then
    fRouteOptionInfo := '(' + fRouteOptionInfo + ')';

  Result := IntToStr(Speed) + fRouteOptionInfo;
end;

{ TSpeedFromRouteInfoObjectWrapper }

constructor TSpeedFromRouteInfoObjectWrapper.Create(const aSpeedInfo: TSpeedFromRouteInfo);
begin
  FSpeedInfo := aSpeedInfo;
end;

function RouteMatchesExpected(const aStored, aExpected: String): Boolean;
var
  fInfo: TSpeedFromRouteInfo;
  fFields: array[0..3] of String;
  fRest: String;
  fPos, i, fSpeed: Integer;
begin
  if aExpected = 'none' then
    Exit(aStored = '');
  if aStored = '' then
    Exit(False);

  fRest := aExpected;
  for i := 0 to 2 do
  begin
    fPos := Pos(',', fRest);
    if fPos = 0 then
      Exit(False);
    fFields[i] := Copy(fRest, 1, fPos - 1);
    fRest := Copy(fRest, fPos + 1, MaxInt);
  end;
  fFields[3] := fRest;

  if not TryStrToInt(fFields[0], fSpeed) then
    Exit(False);
  for i := 1 to 3 do
    if (fFields[i] <> '0') and (fFields[i] <> '1') then
      Exit(False);

  fInfo := TSpeedFromRouteInfo.CreateFromConfigString(aStored);
  Result := (fInfo.Speed = fSpeed) and (fInfo.Locked = (fFields[1] = '1')) and
    (fInfo.AffilOnly = (fFields[2] = '1')) and (fInfo.NoAffil = (fFields[3] = '1'));
end;

end.
