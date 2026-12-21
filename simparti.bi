Const IDC_SPX0 = 7801

Type TRsPixel As Function Cdecl (ByVal As Any Ptr, ByVal As Long, ByVal As ULong Ptr, ByVal As Long) As Long
Type TRsCarica As Sub Cdecl (ByVal As Any Ptr, ByVal As Long, ByVal As UByte Ptr, ByVal As Long)

Dim Shared rsfAdcPin As TRsHII
Dim Shared rsfPartePixel As TRsPixel
Dim Shared rsfParteCarica As TRsCarica
Dim Shared spTocco As Long = -1

Declare Function SpNuovo(ByVal tipo As Long) As Boolean
Declare Sub SpDefault(ByVal i As Long)
Declare Function SpNomeTipo(ByVal tipo As Long) As String
Declare Function SpNomeBreve(ByVal tipo As Long) As String
Declare Function SpTerminali(ByVal tipo As Long) As String
Declare Function SpDimensioni(ByVal i As Long, ByRef w As Long, ByRef h As Long) As Boolean
Declare Sub SpDisegna(ByVal dc As HDC, ByVal i As Long, ByVal x As Long, ByVal y As Long, ByVal w As Long, ByVal h As Long)
Declare Sub SpIcona(ByVal dc As HDC, ByVal tipo As Long, ByVal cx As Long, ByVal cy As Long)
Declare Sub SpCollegaBus(ByVal i As Long)
Declare Function SpAvviso(ByVal i As Long) As String
Declare Sub SpCrea(ByVal i As Long, pinsC() As Long)
Declare Sub SpDopoCrea()
Declare Sub SpMappaAdc()
Declare Sub SpSalvaEeprom()
Declare Sub SpPropCrea(ByVal hWin As HWND, ByVal i As Long, ByRef y As Long)
Declare Sub SpPropOk(ByVal hWin As HWND, ByVal i As Long)
Declare Function SpMouseGiu(ByVal i As Long, ByVal x As Long, ByVal y As Long) As Boolean
Declare Sub SpMouseMuovi(ByVal x As Long, ByVal y As Long)
Declare Sub SpMouseSu()
Declare Sub SpCaricaDll(ByVal modulo As HMODULE)

Dim Shared spRinvii As Boolean
Dim Shared spDrag As Boolean
Dim Shared spDragIdx As Long
Dim Shared spPdf As Long
Dim Shared spNomeRete(0 To 95) As String

Declare Sub SpDisegnaFili(ByVal dc As HDC)
Declare Sub SpAzzeraPercorso(ByVal i As Long, ByVal k As Long)
Declare Function SpFiloGiu(ByVal x As Long, ByVal y As Long) As Boolean
Declare Sub SpFiloMuovi(ByVal x As Long, ByVal y As Long)
Declare Function SpFiloSu() As Boolean
Declare Function SpFiloDoppio(ByVal x As Long, ByVal y As Long) As Boolean
Declare Function SpCursoreFilo(ByVal x As Long, ByVal y As Long) As Long
Declare Sub SpMenuSchema(ByVal hWin As HWND, ByVal x As Long, ByVal y As Long)
Declare Sub SpPdfLinea(ByVal x1 As Long, ByVal y1 As Long, ByVal x2 As Long, ByVal y2 As Long, ByVal tinta As Long, ByVal spessore As Long)
Declare Sub SpPdfRett(ByVal x1 As Long, ByVal y1 As Long, ByVal x2 As Long, ByVal y2 As Long, ByVal riempi As Long)
Declare Sub SpPdfCerchio(ByVal cx As Long, ByVal cy As Long, ByVal r As Long, ByVal riempi As Long, ByVal bordo As Long)
Declare Sub SpPdfTesto(ByVal dc As HDC, ByVal x As Long, ByVal y As Long, ByRef t As String, ByVal tinta As Long, ByVal carattere As HFONT, ByVal allinea As Long)
Declare Sub SpEsportaPdfFinestra()
Declare Function SpRotella(ByVal x As Long, ByVal y As Long, ByVal passi As Long, ByVal fine As Boolean) As Boolean
Declare Function SpTestoSchema() As String
Declare Sub SpLeggiSchema(ByRef chiave As String, ByRef valore As String)
Declare Sub SpImpostaTutti(ByVal rinvii As Boolean)
Declare Sub SpPdfImmagine(ByVal x0 As Long, ByVal y0 As Long, ByVal dw As Long, ByVal dh As Long, ByVal ow As Long, ByVal oh As Long, ByVal pix As ULong Ptr)
Declare Sub SpRegistraCampo(ByVal i As Long, ByVal k As Long, ByVal x1 As Long, ByVal y1 As Long, ByVal x2 As Long, ByVal y2 As Long)
Declare Function SpCampoIn(ByVal x As Long, ByVal y As Long) As Long
Declare Sub SpApriCampo(ByVal c As Long)
Dim Shared spGriglia As Long = 10
Declare Function SpAggancia(ByVal v As Long) As Long
Declare Sub SpDisegnaGriglia(ByVal dc As HDC, ByVal w As Long, ByVal h As Long)
Declare Sub SpMenuGriglia(ByVal hWin As HWND)
