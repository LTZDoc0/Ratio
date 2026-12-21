Const CPT_IN = 1
Const CPT_INPU = 2
Const CPT_OUT = 3
Const CPT_PWM = 4
Const CPT_ADC = 5
Const CPT_INT = 6
Const CPT_PCINT = 7
Const CPT_UART = 10
Const CPT_SPI = 11
Const CPT_I2C = 12
Const CPT_SUART = 20
Const CPT_SSPI = 21
Const CPT_SI2C = 22
Const CPT_OW = 23
Const CPT_GPIB = 24
Const CPT_DIGI = 25
Const CP_RUOLI = 40
Const CP_OPZ = 4

Type CpBlocco
    tipo As Long
    nome As String
    opz(0 To 3) As String
    pad(0 To 39) As String
End Type

Dim Shared cpCartella As String
Dim Shared cpMcu As String
Dim Shared cpNomeMcu As String
Dim Shared cpDef As String
Dim Shared cpPinN As Long
Dim Shared cpPinPad() As String
Dim Shared cpPinFun() As String
Dim Shared cpContN As Long
Dim Shared cpContNome() As String
Dim Shared cpContPad() As String
Dim Shared cpTimer(0 To 9) As String
Dim Shared cpReset As String
Dim Shared cpXtal As String

Dim Shared cpSchN As Long
Dim Shared cpSchId() As String
Dim Shared cpSchNome() As String
Dim Shared cpSchFqbn() As String
Dim Shared cpSchVar() As String
Dim Shared cpSchCont() As String
Dim Shared cpSchFile() As String
Dim Shared cpVarN As Long
Dim Shared cpVarNome() As String
Dim Shared cpVarA0() As Long
Dim Shared cpVarDig() As String

Dim Shared cpScheda As Long = -1
Dim Shared cpCont As Long
Dim Shared cpFcpu As LongInt = 16000000
Dim Shared cpArduino As Boolean

Dim Shared cpBN As Long
Dim Shared cpB() As CpBlocco

Dim Shared cpAvvN As Long
Dim Shared cpAvvTesto() As String
Dim Shared cpAvvLiv() As Long

Dim Shared cpModelli As String
Dim Shared cpFam As String
Dim Shared cpSerie As String
Dim Shared cpRiservati As String
Dim Shared cpElencoN As Long
Dim Shared cpElencoId() As String
Dim Shared cpElencoNome() As String
Dim Shared cpElencoFile() As String
Dim Shared cpgClk As String
Dim Shared cpgFatto As String
Dim Shared cpgAiuti As String
Dim Shared cpgFine As String
Dim Shared cpgLib As String
Dim Shared cpgInclude As String
Dim Shared cpErrore As String

Declare Function CpCaricaMicro(ByRef mcu As String) As Boolean
Declare Sub CpCaricaSchede()
Declare Function CpGenera() As String
Declare Sub CpVerifica()
Declare Function CpAssegna(ByRef pad As String, ByRef codice As String, ByVal preferito As Long) As Long
Declare Sub CpAutoAssegna(ByVal b As Long)
Declare Function CpScelte(ByRef pad As String, codici() As String, testi() As String) As Long
Declare Function CpNuovoBlocco(ByVal tipo As Long, ByVal n As Long) As Long
Declare Sub CpTogliBlocco(ByVal b As Long)
Declare Sub CpTogliPad(ByRef pad As String)
Declare Function CpArmToken(ByRef pad As String, ByRef prefisso As String) As String
Declare Function CpPadAdattoArm(ByVal b As Long, ByVal r As Long, ByRef pad As String) As Boolean
Declare Function CpPunteggioArm(ByRef pad As String) As Long
Declare Function CpScelteArmHw(ByRef pad As String, codici() As String, testi() As String, ByVal n As Long) As Long
Declare Function CpTipiArmHw(codici() As String, testi() As String, ByVal n As Long) As Long
Declare Function CpBloccoArm(ByVal t As Long, ByRef ist As String) As Long
Declare Function CpNuovoBloccoArm(ByVal t As Long, ByRef ist As String) As Long
Declare Sub CpAutoAssegnaArm(ByVal b As Long, ByVal r As Long)
Declare Sub CpVerificaArm(ByVal i As Long)
Declare Function CpArmFile(ByRef id As String) As String
Declare Sub CpCaricaElenco()
Declare Function CpAdcMassimo() As Long
Declare Function CpMacroArm(ByRef n As String, ByRef ruolo As String, ByRef pad As String) As String
Declare Function CpGeneraArmBlocco(ByVal i As Long, ByRef macro As String, ByRef init As String) As String
Declare Function CpArmTesta(ByVal conSoft As Boolean) As String
Declare Function CpArmChiusura() As String
Declare Function CpArmAdattaSoft(ByRef corpo As String) As String
Declare Sub CpArmAzzera()
Declare Function CpArmJtag() As String
Declare Function CpLeggiSezioneArm(ByRef nome As String, ByRef s As String) As Boolean
Dim Shared cpArmDati As String
Dim Shared cpArmDatiCartella As String
Declare Sub CpArmClockPorta(ByRef pad As String)
Declare Function CpArmFw() As String
Declare Function CpArmPinArd(ByRef pad As String) As String
Declare Function CpArmPwmTesto(ByRef x As String) As String
Declare Function CpArmAdcTesto(ByRef tok As String) As String
Declare Function CpElencoIndice(ByRef id As String) As Long

Const IDM_CONFIG_PIN = 1517
Declare Sub ComandoConfiguratorePin()
Declare Function ProgettoConfigurabilePin() As Boolean
Dim Shared cpMpy As Boolean
Declare Function CpGeneraMpy() As String
