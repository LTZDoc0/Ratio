Const IDC_SM_DECOD = 2662
Const IDC_SM_TAB3 = 2663
Const IDC_SM_DECTAB = 2664
Const IDC_SM_DECESP = 2665
Const SD_N = 4

Type SdDec
    proto As Long
    nome As String
    pin(0 To 15) As Long
    opz(0 To 5) As String
End Type

Dim Shared sdD(0 To SD_N - 1) As SdDec
Dim Shared hSdTab As HWND

Declare Function SdAttivi() As Long
Declare Sub SdAvanza()
Declare Sub SdRiparti()
Declare Sub SdSegnaReset()
Declare Function SdComando(ByVal hWin As HWND, ByVal id As Long, ByVal notifica As Long) As Boolean
Declare Sub SdDisponi(ByVal xR As Long, ByVal yC As Long, ByVal fondo As Long)
Declare Sub SdMostra(ByVal mostra As Boolean)
Declare Sub SdApriFinestra(ByVal slot As Long)
Declare Function SdTestoSchema() As String
Declare Sub SdLeggiSchema(ByRef chiave As String, ByRef valore As String)
Declare Sub SdAzzera()
Declare Sub SdCreaTabella(ByVal genitore As HWND)
Declare Sub SdEsporta()
Declare Sub SdAggiornaTabella()
