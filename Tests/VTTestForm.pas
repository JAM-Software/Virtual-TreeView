unit VTTestForm;

// Base class for all forms that are shown by the unit tests.
//
// TForm.Show() activates the window, so a test run took the keyboard focus away
// from the application the user is working with, once per shown form.
// TVTTestForm is shown and painted like any other form, but never gets activated.
//
// Overriding the methods of the form is not sufficient: Besides ShowWindow() and
// SetWindowPos() in the VCL, the tree itself calls Winapi.Windows.SetFocus() when it
// is clicked, which activates the form too. All of them ask the CBT hook first.

interface

uses
  Vcl.Forms;

type
  /// Use this class instead of TForm in all tests. If there is no DFM file, create the
  /// form with CreateNew(), as Create() raises EResNotFound for descendants of TForm.
  /// As the form is never active, the controls on it do not get the keyboard focus.
  TVTTestForm = class(TForm)
  strict private
    class var fHook: THandle;
    class constructor Create;
    class destructor Destroy;
  end;

implementation

uses
  Winapi.Windows,
  Vcl.Controls;

function CbtHookProc(Code: Integer; WParam: WPARAM; LParam: LPARAM): LRESULT; stdcall;
begin
  // An application with a main form, like VisibilityTest.dpr, needs the normal behavior.
  if (Code = HCBT_ACTIVATE) and not Assigned(Application.MainForm) and (FindControl(HWND(WParam)) is TVTTestForm) then
    Result := 1 // Prevents the activation
  else
    Result := CallNextHookEx(0, Code, WParam, LParam);
end;

{ TVTTestForm }

class constructor TVTTestForm.Create;
begin
  fHook := SetWindowsHookEx(WH_CBT, @CbtHookProc, 0, GetCurrentThreadId);
end;

class destructor TVTTestForm.Destroy;
begin
  if fHook <> 0 then
    UnhookWindowsHookEx(fHook);
end;

end.
