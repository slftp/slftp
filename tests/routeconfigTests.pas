unit routeconfigTests;

interface

uses
  {$IFDEF FPC}
    fpcunit, testregistry;
  {$ELSE}
    DUnitX.TestFramework, DUnitX.DUnitCompatibility;
  {$ENDIF}

type
  TTestRouteMatchesExpected = class(TTestCase)
  published
    procedure NoRouteExpectedAndNoneStored;
    procedure NoRouteExpectedButRouteStored;
    procedure RouteExpectedButNoneStored;
    procedure SameSpeedWithoutFlags;
    procedure DifferentSpeed;
    procedure FlagsMustMatch;
    procedure StoredFlagNotExpected;
    procedure MalformedExpectedNeverMatches;
  end;

implementation

uses
  routeconfig;

{ TTestRouteMatchesExpected }

procedure TTestRouteMatchesExpected.NoRouteExpectedAndNoneStored;
begin
  CheckTrue(RouteMatchesExpected('', 'none'));
end;

procedure TTestRouteMatchesExpected.NoRouteExpectedButRouteStored;
begin
  CheckFalse(RouteMatchesExpected('5', 'none'));
end;

procedure TTestRouteMatchesExpected.RouteExpectedButNoneStored;
begin
  CheckFalse(RouteMatchesExpected('', '5,0,0,0'));
end;

procedure TTestRouteMatchesExpected.SameSpeedWithoutFlags;
begin
  CheckTrue(RouteMatchesExpected('5', '5,0,0,0'));
end;

procedure TTestRouteMatchesExpected.DifferentSpeed;
begin
  CheckFalse(RouteMatchesExpected('5', '6,0,0,0'));
end;

procedure TTestRouteMatchesExpected.FlagsMustMatch;
var
  fInfo: TSpeedFromRouteInfo;
begin
  fInfo.Speed := 3;
  fInfo.Locked := True;
  fInfo.AffilOnly := True;
  fInfo.NoAffil := False;
  CheckTrue(RouteMatchesExpected(fInfo.ToConfigString, '3,1,1,0'), 'locked + affil only');

  fInfo.AffilOnly := False;
  fInfo.NoAffil := True;
  CheckTrue(RouteMatchesExpected(fInfo.ToConfigString, '3,1,0,1'), 'locked + no affil');
  CheckFalse(RouteMatchesExpected(fInfo.ToConfigString, '3,1,1,0'), 'affil flags swapped');
end;

procedure TTestRouteMatchesExpected.StoredFlagNotExpected;
var
  fInfo: TSpeedFromRouteInfo;
begin
  fInfo.Speed := 4;
  fInfo.Locked := True;
  fInfo.AffilOnly := False;
  fInfo.NoAffil := False;
  CheckFalse(RouteMatchesExpected(fInfo.ToConfigString, '4,0,0,0'), 'someone locked the route meanwhile');
end;

procedure TTestRouteMatchesExpected.MalformedExpectedNeverMatches;
begin
  CheckFalse(RouteMatchesExpected('5', '5'), 'too few fields');
  CheckFalse(RouteMatchesExpected('5', '5,0,0'), 'too few fields');
  CheckFalse(RouteMatchesExpected('5', 'x,0,0,0'), 'speed is not a number');
  CheckFalse(RouteMatchesExpected('5', '5,0,0,2'), 'flag is not 0 or 1');
  CheckFalse(RouteMatchesExpected('5', '5,0,0,0,9'), 'too many fields');
  CheckFalse(RouteMatchesExpected('5', ''), 'empty expectation');
end;

initialization
  {$IFDEF FPC}
    RegisterTest('routeconfig', TTestRouteMatchesExpected.Suite);
  {$ELSE}
    TDUnitX.RegisterTestFixture(TTestRouteMatchesExpected);
  {$ENDIF}

end.
