Declare Function WndProcStFin(ByVal hWin As HWND, ByVal msg As UINT, ByVal wParam As WPARAM, ByVal lParam As LPARAM) As LRESULT
Declare Sub StAggiorna()
Declare Sub StManda(ByRef t As String)
Declare Sub StCreaControlli(ByVal genitore As HWND)
Declare Sub StDisponi(ByVal xR As Long, ByVal yC As Long, ByVal fondo As Long)
Declare Sub StMostra(ByVal mostra As Boolean)
Declare Function StComando(ByVal id As Long, ByVal notifica As Long) As Boolean
Declare Sub StElabora(ByVal dati As UByte Ptr, ByVal n As Long)
Declare Sub StScriviLocale(ByRef t As String)
Declare Sub StChiudi()
Declare Sub StPulisci()
Declare Sub RatioAttivaGancio()
Const WM_RATIO_RIATTIVA = WM_APP + 78
Declare Function SimRotellaAltrove(ByVal hWin As HWND, ByVal wParam As WPARAM, ByVal lParam As LPARAM) As Boolean
