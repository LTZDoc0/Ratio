#include once "win/mmsystem.bi"

Const IDC_SA_MODELLO = 7861
Const IDC_SA0 = 7900

Type TRsAudio As Function Cdecl (ByVal As Any Ptr, ByVal As Long, ByVal As Short Ptr, ByVal As Long) As Long

Dim Shared rsfParteAudio As TRsAudio
Dim Shared smPropCambio As Long
Dim Shared smPropLarghezza As Long = 408
Dim Shared saBtnN As Long
Dim Shared saBtnI(0 To 127) As Long
Dim Shared saBtnC(0 To 127) As Long
Dim Shared saBtnR(0 To 127) As RECT

Declare Function SaConvertitore(ByVal tipo As Long) As Boolean
Declare Function SaNuovo(ByVal tipo As Long) As Boolean
Declare Function SaModelloTipo(ByVal k As Long) As Long
Declare Function SaIndiceModello(ByVal tipo As Long) As Long
Declare Function SaElencoModelli() As String
Declare Sub SaDefault(ByVal i As Long)
Declare Function SaNomeTipo(ByVal tipo As Long) As String
Declare Function SaNomeBreve(ByVal tipo As Long) As String
Declare Function SaTerminali(ByVal tipo As Long) As String
Declare Function SaDimensioni(ByVal i As Long, ByRef w As Long, ByRef h As Long) As Boolean
Declare Sub SaDisegna(ByVal dc As HDC, ByVal i As Long, ByVal x As Long, ByVal y As Long, ByVal w As Long, ByVal h As Long)
Declare Sub SaIcona(ByVal dc As HDC, ByVal tipo As Long, ByVal cx As Long, ByVal cy As Long)
Declare Sub SaCollegaBus(ByVal i As Long)
Declare Function SaAvviso(ByVal i As Long) As String
Declare Sub SaCrea(ByVal i As Long, pinsC() As Long)
Declare Sub SaDopoCrea()
Declare Sub SaPropCrea(ByVal hWin As HWND, ByVal i As Long, ByRef y As Long)
Declare Sub SaPropOk(ByVal hWin As HWND, ByVal i As Long)
Declare Function SaMouseGiu(ByVal i As Long, ByVal x As Long, ByVal y As Long) As Boolean
Declare Function SaCampoTesto(ByVal i As Long, ByVal k As Long) As String
Declare Sub SaCampoApplica(ByVal i As Long, ByVal k As Long, ByRef t As String)
Declare Sub SaCampoRotella(ByVal i As Long, ByVal k As Long, ByVal passi As Long, ByVal fine As Boolean)
Declare Sub SaCambiaModello(ByVal i As Long, ByVal tipo As Long)
Declare Sub SaDopoCarica()
Declare Sub SaRinumera(ByVal eliminato As Long)
Declare Sub SaComboFonte(ByVal hWin As HWND, ByVal id As Long, ByVal x As Long, ByVal y As Long, ByVal w As Long, ByVal escludi As Long, ByVal codice As Long)
Declare Function SaLeggiFonte(ByVal hWin As HWND, ByVal id As Long) As Long
Declare Function SaFonteNome(ByVal codice As Long) As String
Declare Function SaFonteDll(ByVal codice As Long) As Long
Declare Sub SaAudioPompa()
Declare Sub SaMicPompa()
Declare Sub SaChiudiAudio()
Declare Sub SaCaricaDll(ByVal modulo As HMODULE)
Declare Sub SaAzzeraPulsanti()
