
Dim Shared saOscBuf(0 To 65599) As UByte
Dim Shared saFr(0 To 7, 0 To 1, 0 To 999) As Long
Dim Shared saFrN(0 To 7) As Long
Dim Shared saFrNs(0 To 7) As Long
Dim Shared saInfo(0 To 127) As UByte
Dim Shared saTmp(0 To 16383) As Short

Dim Shared saOutH As HWAVEOUT
Dim Shared saOutHz As Long
Dim Shared saOutHdr(0 To 15) As WAVEHDR
Dim Shared saOutDati(0 To 15, 0 To 2047) As Short
Dim Shared saOutAcc(0 To 2047) As Short
Dim Shared saOutAccN As Long
Dim Shared saOutPersi As Long
Dim Shared saOutComp As Long = -1
Dim Shared saOutErrore As String

Dim Shared saMicH As HWAVEIN
Dim Shared saMicHdr(0 To 7) As WAVEHDR
Dim Shared saMicDati(0 To 7, 0 To 2047) As Short
Dim Shared saMicDev As Long = -99
Dim Shared saMicFallito As Boolean
Dim Shared saMicProssimo As Long
Dim Shared saMicErrore As String

Const SA_MIC_HZ = 44100

Sub SaCaricaDll(ByVal modulo As HMODULE)
    rsfParteAudio = Cast(TRsAudio, GetProcAddress(modulo, "rs_parte_audio"))
End Sub

Function SaE(ByVal i As Long, ByVal n As Long, ByVal predef As Long) As Long
    Return SpCampo(smC(i).extra, n, predef)
End Function

Sub SaEImposta(ByVal i As Long, ByVal n As Long, ByVal v As Long)
    smC(i).extra = SpImpostaCampo(smC(i).extra, n, v)
End Sub

Function SaL(ByVal p As UByte Ptr, ByVal k As Long) As Long
    Return Cast(Long Ptr, p)[k]
End Function

Function SaDacI2s(ByVal tipo As Long) As Boolean
    Return tipo >= SC_PCM5102 AndAlso tipo <= SC_PCM5122
End Function

Function SaAdcI2s(ByVal tipo As Long) As Boolean
    Return tipo = SC_PCM1808 OrElse tipo = SC_INMP441
End Function

Function SaConvertitore(ByVal tipo As Long) As Boolean
    Return tipo = SC_ADS1115 OrElse tipo = SC_MCP4725 OrElse (tipo >= SC_ADS1015 AndAlso tipo <= SC_INMP441)
End Function

Function SaNuovo(ByVal tipo As Long) As Boolean
    Return tipo >= SC_NAU7802 AndAlso tipo <= SC_MICROFONO
End Function

Function SaModelloTipo(ByVal k As Long) As Long
    Static t(0 To 14) As Long = {SC_ADS1115, SC_ADS1015, SC_NAU7802, SC_HX711, SC_4067, SC_MCP4725, SC_MCP4728, SC_AD5693, SC_DAC08, SC_PCM5102, SC_UDA1334, SC_MAX98357, SC_PCM5122, SC_PCM1808, SC_INMP441}
    If k < 0 OrElse k > 14 Then
        Return SC_ADS1115
    End If
    Return t(k)
End Function

Function SaIndiceModello(ByVal tipo As Long) As Long
    For k As Long = 0 To 14
        If SaModelloTipo(k) = tipo Then
            Return k
        End If
    Next
    Return 0
End Function

Function SaElencoModelli() As String
    Return TX("sa.m0", "ADS1115 - A/D 16 bit, 4 ingressi, I2C") & "|" & _
           TX("sa.m1", "ADS1015 - A/D 12 bit, 4 ingressi, I2C") & "|" & _
           TX("sa.m2", "NAU7802 - A/D 24 bit per celle di carico, I2C") & "|" & _
           TX("sa.m3", "HX711 - A/D 24 bit per celle di carico, 2 fili") & "|" & _
           TX("sa.m4", "74HC4067 - multiplexer analogico a 16 canali") & "|" & _
           TX("sa.m5", "MCP4725 - D/A 12 bit, I2C") & "|" & _
           TX("sa.m6", "MCP4728 - D/A 12 bit, 4 uscite, I2C") & "|" & _
           TX("sa.m7", "AD5693R - D/A 16 bit, I2C") & "|" & _
           TX("sa.m8", "DAC08 - D/A 8 bit parallelo, uscita in corrente") & "|" & _
           TX("sa.m9", "PCM5102 - D/A audio stereo, I2S") & "|" & _
           TX("sa.m10", "UDA1334A - D/A audio stereo, I2S") & "|" & _
           TX("sa.m11", "MAX98357 - amplificatore audio in classe D, I2S") & "|" & _
           TX("sa.m12", "PCM5122 - D/A audio stereo, I2S con controllo I2C") & "|" & _
           TX("sa.m13", "PCM1808 - A/D audio stereo, I2S") & "|" & _
           TX("sa.m14", "INMP441 - microfono digitale I2S")
End Function

Sub SaDefault(ByVal i As Long)
    Select Case smC(i).tipo
        Case SC_ADS1015
            smC(i).valore2 = &h48
            smC(i).extra = "1000,0,0,0,0,0,0,0"
        Case SC_NAU7802, SC_HX711
            smC(i).valore = 0
            smC(i).extra = "1000,0,0,0,0,0,0,5000,1000," & IIf(smC(i).tipo = SC_NAU7802, 3300, smVcc)
        Case SC_4067
            Dim e As String = ""
            For k As Long = 0 To 31
                e &= IIf(k > 0, ",", "") & "0"
            Next
            smC(i).extra = e
        Case SC_MCP4728
            smC(i).valore2 = 0
            smC(i).extra = "0,0,0,0"
        Case SC_AD5693
            smC(i).valore2 = &h4C
        Case SC_DAC08
            smC(i).valore = 2000
            smC(i).valore2 = 1000
        Case SC_PCM5102, SC_UDA1334
            smC(i).valore = 0
            smC(i).opz = 1
        Case SC_MAX98357
            smC(i).valore = 2
            smC(i).valore2 = 0
            smC(i).tinta = 0
            smC(i).opz = 1
        Case SC_PCM5122
            smC(i).valore2 = &h4C
            smC(i).opz = 1
        Case SC_PCM1808
            smC(i).valore = 0
            smC(i).extra = "0,0,1500"
        Case SC_INMP441
            smC(i).valore = 0
            smC(i).extra = "0,0,1000"
        Case SC_OSCILLO
            smC(i).extra = "0,0,9,6,6,0,0," & (smVcc \ 2) & ",0,0,1,0,1,1"
        Case SC_MICROFONO
            smC(i).valore = -1
            smC(i).valore2 = 1000
            smC(i).extra = LTrim(Str(smVcc \ 2))
        Case SC_GENERATORE
            smC(i).valore = 1000
            smC(i).valore2 = 50
            smC(i).extra = "0," & smVcc & "," & (smVcc \ 2)
    End Select
End Sub

Function SaNomeTipo(ByVal tipo As Long) As String
    Select Case tipo
        Case SC_ADS1015
            Return TX("sim.c_ads1015", "ADS1015 (convertitore A/D a 12 bit, I2C)")
        Case SC_NAU7802
            Return TX("sim.c_nau7802", "NAU7802 (convertitore A/D a 24 bit, I2C)")
        Case SC_HX711
            Return TX("sim.c_hx711", "HX711 (convertitore A/D a 24 bit per celle di carico)")
        Case SC_4067
            Return TX("sim.c_4067", "74HC4067 (multiplexer analogico a 16 canali)")
        Case SC_MCP4728
            Return TX("sim.c_mcp4728", "MCP4728 (4 convertitori D/A a 12 bit, I2C)")
        Case SC_AD5693
            Return TX("sim.c_ad5693", "AD5693R (convertitore D/A a 16 bit, I2C)")
        Case SC_DAC08
            Return TX("sim.c_dac08", "DAC08 (convertitore D/A a 8 bit, uscita in corrente)")
        Case SC_PCM5102
            Return TX("sim.c_pcm5102", "PCM5102 (D/A audio stereo I2S)")
        Case SC_UDA1334
            Return TX("sim.c_uda1334", "UDA1334A (D/A audio stereo I2S)")
        Case SC_MAX98357
            Return TX("sim.c_max98357", "MAX98357 (amplificatore audio I2S in classe D)")
        Case SC_PCM5122
            Return TX("sim.c_pcm5122", "PCM5122 (D/A audio stereo I2S con controllo I2C)")
        Case SC_PCM1808
            Return TX("sim.c_pcm1808", "PCM1808 (A/D audio stereo I2S)")
        Case SC_INMP441
            Return TX("sim.c_inmp441", "INMP441 (microfono digitale I2S)")
        Case SC_OSCILLO
            Return TX("sim.c_oscillo", "Oscilloscopio a 2 canali")
        Case SC_MICROFONO
            Return TX("sim.c_microfono", "Microfono (ingresso audio del PC)")
    End Select
    Return "?"
End Function

Function SaNomeBreve(ByVal tipo As Long) As String
    Select Case tipo
        Case SC_ADS1015
            Return "ADS1015"
        Case SC_NAU7802
            Return "NAU7802"
        Case SC_HX711
            Return "HX711"
        Case SC_4067
            Return "74HC4067"
        Case SC_MCP4728
            Return "MCP4728"
        Case SC_AD5693
            Return "AD5693R"
        Case SC_DAC08
            Return "DAC08"
        Case SC_PCM5102
            Return "PCM5102"
        Case SC_UDA1334
            Return "UDA1334A"
        Case SC_MAX98357
            Return "MAX98357"
        Case SC_PCM5122
            Return "PCM5122"
        Case SC_PCM1808
            Return "PCM1808"
        Case SC_INMP441
            Return "INMP441"
        Case SC_OSCILLO
            Return TX("sim.i_oscillo", "Oscilloscopio")
        Case SC_MICROFONO
            Return TX("sim.i_microfono", "Microfono")
        Case SC_CONV_PAL
            Return "ADC / DAC"
    End Select
    Return ""
End Function

Function SaTerminali(ByVal tipo As Long) As String
    Select Case tipo
        Case SC_ADS1015
            Return "SDA,SCL,ALERT/RDY"
        Case SC_NAU7802
            Return "SDA,SCL,DRDY"
        Case SC_HX711
            Return "DOUT,SCK"
        Case SC_4067
            Return "S0,S1,S2,S3,EN,SIG"
        Case SC_MCP4728
            Return "SDA,SCL,LDAC,RDY,VOUTA,VOUTB,VOUTC,VOUTD"
        Case SC_AD5693
            Return "SDA,SCL,VOUT,LDAC"
        Case SC_DAC08
            Return "B1 (MSB),B2,B3,B4,B5,B6,B7,B8 (LSB),IOUT"
        Case SC_PCM5102
            Return "BCK,DIN,LRCK,XSMT"
        Case SC_UDA1334
            Return "BCLK,DIN,WSEL,MUTE"
        Case SC_MAX98357
            Return "BCLK,DIN,LRCLK,SD"
        Case SC_PCM5122
            Return "BCK,DIN,LRCK,XSMT,SDA,SCL"
        Case SC_PCM1808
            Return "BCK,LRCK,DOUT,SCKI"
        Case SC_INMP441
            Return "SCK,WS,SD"
        Case SC_OSCILLO
            Return "CH1,CH2"
        Case SC_MICROFONO
            Return "OUT"
    End Select
    Return ""
End Function

Function SaDimensioni(ByVal i As Long, ByRef w As Long, ByRef h As Long) As Boolean
    Select Case smC(i).tipo
        Case SC_GENERATORE
            w = 290
            h = 80
        Case SC_NAU7802, SC_HX711
            w = 330
            h = 104
        Case SC_4067
            w = 380
            h = 118
        Case SC_MCP4728
            w = 340
            h = 132
        Case SC_AD5693
            w = 280
            h = 78
        Case SC_DAC08
            w = 280
            h = 144
        Case SC_PCM5102 To SC_PCM5122
            w = 360
            h = 118
        Case SC_PCM1808, SC_INMP441
            w = 340
            h = 92
        Case SC_OSCILLO
            w = 612
            h = 330
        Case SC_MICROFONO
            w = 320
            h = 84
        Case Else
            Return False
    End Select
    Return True
End Function

Function SaCanaliUscita(ByVal tipo As Long) As String
    Select Case tipo
        Case SC_GENERATORE, SC_MICROFONO, SC_MCP4725, SC_AD5693, SC_4067
            Return "OUT"
        Case SC_DAC08
            Return "IOUT"
        Case SC_MCP4728
            Return "VOUTA,VOUTB,VOUTC,VOUTD"
        Case SC_PCM5102, SC_UDA1334, SC_PCM5122
            Return "L,R"
        Case SC_MAX98357
            Return "OUT"
    End Select
    Return ""
End Function

Function SaFonti(ByVal escludi As Long, codici() As Long, nomi() As String) As Long
    Dim n As Long = 0
    For j As Long = 0 To smCN - 1
        If j = escludi Then
            Continue For
        End If
        Dim lista As String = SaCanaliUscita(smC(j).tipo)
        If lista = "" Then
            Continue For
        End If
        Dim parti() As String
        Dim np As Long = SimDividi(lista, parti())
        For c As Long = 0 To np - 1
            ReDim Preserve codici(0 To n)
            ReDim Preserve nomi(0 To n)
            codici(n) = (j + 1) * 8 + c
            nomi(n) = SimNomeComp(j) & IIf(np > 1 OrElse smC(j).tipo = SC_MCP4728, " - " & parti(c), "")
            n += 1
        Next
    Next
    Return n
End Function

Function SaFonteNome(ByVal codice As Long) As String
    If codice < 8 Then
        Return ""
    End If
    Dim j As Long = codice \ 8 - 1
    If j < 0 OrElse j >= smCN Then
        Return ""
    End If
    Dim lista As String = SaCanaliUscita(smC(j).tipo)
    Dim parti() As String
    Dim np As Long = SimDividi(lista, parti())
    Dim c As Long = codice And 7
    If np > 1 AndAlso c < np Then
        Return SimNomeComp(j) & " " & parti(c)
    End If
    Return SimNomeComp(j)
End Function

Function SaFonteDll(ByVal codice As Long) As Long
    If codice < 8 Then
        Return -1
    End If
    Dim j As Long = codice \ 8 - 1
    If j < 0 OrElse j >= smCN Then
        Return -1
    End If
    If smC(j).idDll < 0 Then
        Return -1
    End If
    Return smC(j).idDll * 8 + (codice And 7)
End Function

Sub SaComboFonte(ByVal hWin As HWND, ByVal id As Long, ByVal x As Long, ByVal y As Long, ByVal w As Long, ByVal escludi As Long, ByVal codice As Long)
    Dim h As HWND = CreaControllo("COMBOBOX", "", CBS_DROPDOWNLIST Or WS_TABSTOP, x, y, w, 300, id)
    Dim t As String = TX("sa.fisso", "valore scritto qui")
    SendMessage(h, CB_ADDSTRING, 0, Cast(LPARAM, StrPtr(t)))
    SendMessage(h, CB_SETITEMDATA, 0, 0)
    Dim cod() As Long
    Dim nomi() As String
    Dim n As Long = SaFonti(escludi, cod(), nomi())
    Dim sel As Long = 0
    For k As Long = 0 To n - 1
        Dim ix As Long = SendMessage(h, CB_ADDSTRING, 0, Cast(LPARAM, StrPtr(nomi(k))))
        SendMessage(h, CB_SETITEMDATA, ix, cod(k))
        If cod(k) = codice Then
            sel = ix
        End If
    Next
    SendMessage(h, CB_SETCURSEL, sel, 0)
End Sub

Function SaLeggiFonte(ByVal hWin As HWND, ByVal id As Long) As Long
    Dim h As HWND = GetDlgItem(hWin, id)
    If h = NULL Then
        Return 0
    End If
    Dim s As Long = SendMessage(h, CB_GETCURSEL, 0, 0)
    If s <= 0 Then
        Return 0
    End If
    Return SendMessage(h, CB_GETITEMDATA, s, 0)
End Function

Function SaCampiFonte(ByVal tipo As Long, campi() As Long) As Long
    Select Case tipo
        Case SC_ADS1115, SC_ADS1015
            ReDim campi(0 To 3)
            For k As Long = 0 To 3
                campi(k) = 4 + k
            Next
            Return 4
        Case SC_NAU7802, SC_HX711
            ReDim campi(0 To 1)
            campi(0) = 2
            campi(1) = 3
            Return 2
        Case SC_4067
            ReDim campi(0 To 15)
            For k As Long = 0 To 15
                campi(k) = 16 + k
            Next
            Return 16
        Case SC_PCM1808, SC_OSCILLO
            ReDim campi(0 To 1)
            campi(0) = 0
            campi(1) = 1
            Return 2
        Case SC_INMP441
            ReDim campi(0 To 0)
            campi(0) = 0
            Return 1
    End Select
    Return 0
End Function

Sub SaRinumera(ByVal eliminato As Long)
    For i As Long = 0 To smCN - 1
        Dim campi() As Long
        Dim n As Long = SaCampiFonte(smC(i).tipo, campi())
        For k As Long = 0 To n - 1
            Dim c As Long = SaE(i, campi(k), 0)
            If c >= 8 Then
                Dim j As Long = c \ 8 - 1
                If j = eliminato Then
                    SaEImposta(i, campi(k), 0)
                ElseIf j > eliminato Then
                    SaEImposta(i, campi(k), c - 8)
                End If
            End If
        Next
    Next
End Sub

Sub SaDopoCarica()
    Dim primoDac As Long = -1
    For j As Long = 0 To smCN - 1
        If smC(j).tipo = SC_MCP4725 Then
            primoDac = j
            Exit For
        End If
    Next
    For i As Long = 0 To smCN - 1
        If smC(i).tipo = SC_ADS1115 Then
            For k As Long = 4 To 7
                If SaE(i, k, 0) = 1 Then
                    SaEImposta(i, k, IIf(primoDac >= 0, (primoDac + 1) * 8, 0))
                End If
            Next
        End If
    Next
End Sub

Function SaUv(ByVal i As Long, ByVal ch As Long) As Long
    If ch = 0 AndAlso SaE(i, 5, 0) <> 0 Then
        Dim portata As Double = SaE(i, 7, 5000)
        If portata <= 0 Then
            portata = 1
        End If
        Return CLng(SaE(i, 6, 0) / portata * SaE(i, 8, 1000) * SaE(i, 9, smVcc) / 1000)
    End If
    Return SaE(i, ch, 0)
End Function

Function SaTdiv(ByVal k As Long) As Double
    Static td(0 To 18) As Double = {1e-6, 2e-6, 5e-6, 1e-5, 2e-5, 5e-5, 1e-4, 2e-4, 5e-4, 1e-3, 2e-3, 5e-3, 1e-2, 2e-2, 5e-2, 0.1, 0.2, 0.5, 1}
    If k < 0 Then
        k = 0
    End If
    If k > 18 Then
        k = 18
    End If
    Return td(k)
End Function

Function SaVdiv(ByVal k As Long) As Long
    Static vd(0 To 8) As Long = {10, 20, 50, 100, 200, 500, 1000, 2000, 5000}
    If k < 0 Then
        k = 0
    End If
    If k > 8 Then
        k = 8
    End If
    Return vd(k)
End Function

Sub SaAggiornaDll(ByVal i As Long)
    If smH = NULL OrElse smC(i).idDll < 0 Then
        Exit Sub
    End If
    Dim id As Long = smC(i).idDll
    Select Case smC(i).tipo
        Case SC_GENERATORE
            rsfParteImposta(smH, id, 0, SaE(i, 0, 0))
            rsfParteImposta(smH, id, 1, SaE(i, 1, smVcc))
            rsfParteImposta(smH, id, 2, SaE(i, 2, smVcc \ 2))
            rsfParteImposta(smH, id, 3, smC(i).valore * 1000)
            rsfParteImposta(smH, id, 4, smC(i).valore2)
        Case SC_NAU7802, SC_HX711
            rsfParteImposta(smH, id, 0, SaUv(i, 0))
            rsfParteImposta(smH, id, 1, SaUv(i, 1))
            If smC(i).tipo = SC_HX711 Then
                rsfParteImposta(smH, id, 4, SaE(i, 4, 0))
            End If
        Case SC_4067
            For k As Long = 0 To 15
                rsfParteImposta(smH, id, k, SaE(i, k, 0))
            Next
        Case SC_MICROFONO
            rsfParteImposta(smH, id, 0, SA_MIC_HZ)
            rsfParteImposta(smH, id, 1, smC(i).valore2)
            rsfParteImposta(smH, id, 2, SaE(i, 0, smVcc \ 2))
        Case SC_OSCILLO
            rsfParteImposta(smH, id, 2, CLng(SaTdiv(SaE(i, 2, 9)) * 1e7))
            rsfParteImposta(smH, id, 3, SaE(i, 10, 1))
        Case SC_DAC08
            rsfParteImposta(smH, id, 0, smC(i).valore)
            rsfParteImposta(smH, id, 1, smC(i).valore2)
    End Select
End Sub

Sub SaCrea(ByVal i As Long, pinsC() As Long)
    If smH = NULL Then
        Exit Sub
    End If
    Dim t As Long = smC(i).tipo
    Select Case t
        Case SC_GENERATORE
            smC(i).idDll = rsfParteCrea(smH, 7, @pinsC(0), 1, smC(i).valore * 1000, smC(i).valore2)
        Case SC_ADS1015
            smC(i).idDll = rsfParteCrea(smH, 10, @pinsC(0), 3, (smC(i).valore2 And &h7F) Or &h100, 0)
            If smC(i).idDll >= 0 Then
                For k As Long = 0 To 3
                    rsfParteImposta(smH, smC(i).idDll, k, SaE(i, k, 0))
                Next
            End If
            Exit Sub
        Case SC_NAU7802
            smC(i).idDll = rsfParteCrea(smH, 14, @pinsC(0), 3, 0, 0)
        Case SC_HX711
            smC(i).idDll = rsfParteCrea(smH, 15, @pinsC(0), 2, SaE(i, 4, 0), 0)
        Case SC_4067
            smC(i).idDll = rsfParteCrea(smH, 16, @pinsC(0), 6, 0, 0)
        Case SC_DAC08
            smC(i).idDll = rsfParteCrea(smH, 17, @pinsC(0), 9, smC(i).valore, smC(i).valore2)
        Case SC_MCP4728
            smC(i).idDll = rsfParteCrea(smH, 18, @pinsC(0), 8, smC(i).valore2 And 7, 0)
            If smC(i).idDll >= 0 Then
                For k As Long = 0 To 3
                    rsfParteImposta(smH, smC(i).idDll, k, SaE(i, k, 0))
                Next
                rsfParteImposta(smH, smC(i).idDll, 99, 0)
            End If
            Exit Sub
        Case SC_AD5693
            smC(i).idDll = rsfParteCrea(smH, 19, @pinsC(0), 4, smC(i).valore2 And &h7F, 0)
            Exit Sub
        Case SC_PCM5102 To SC_PCM5122
            Dim o As Long = (t - SC_PCM5102)
            Select Case t
                Case SC_PCM5102, SC_UDA1334
                    o Or= (smC(i).valore And 1) Shl 4
                Case SC_MAX98357
                    o Or= ((smC(i).tinta And 1) Shl 4) Or ((smC(i).valore2 And 3) Shl 8) Or ((smC(i).valore And 7) Shl 12)
                Case SC_PCM5122
                    o Or= (smC(i).valore2 And &h7F) Shl 16
            End Select
            smC(i).idDll = rsfParteCrea(smH, 20, @pinsC(0), IIf(t = SC_PCM5122, 6, 4), o, 0)
            Exit Sub
        Case SC_PCM1808, SC_INMP441
            Dim o2 As Long = IIf(t = SC_INMP441, 1, 0)
            If t = SC_PCM1808 Then
                o2 Or= (smC(i).valore And 1) Shl 4
            Else
                o2 Or= (smC(i).valore And 1) Shl 5
            End If
            smC(i).idDll = rsfParteCrea(smH, 21, @pinsC(0), IIf(t = SC_PCM1808, 4, 3), o2, SaE(i, 2, 1000))
            Exit Sub
        Case SC_OSCILLO
            smC(i).idDll = rsfParteCrea(smH, 22, @pinsC(0), 2, 0, 0)
        Case SC_MICROFONO
            smC(i).idDll = rsfParteCrea(smH, 23, @pinsC(0), 1, 0, 0)
    End Select
    SaAggiornaDll(i)
End Sub

Sub SaDopoCrea()
    If smH = NULL Then
        Exit Sub
    End If
    For i As Long = 0 To smCN - 1
        If smC(i).idDll < 0 Then
            Continue For
        End If
        Dim campi() As Long
        Dim n As Long = SaCampiFonte(smC(i).tipo, campi())
        Dim primoK As Long = 0
        Select Case smC(i).tipo
            Case SC_ADS1115, SC_ADS1015
                primoK = 4
            Case SC_NAU7802, SC_HX711
                primoK = 2
            Case SC_4067
                primoK = 16
            Case Else
                primoK = 0
        End Select
        For k As Long = 0 To n - 1
            rsfParteImposta(smH, smC(i).idDll, primoK + k, SaFonteDll(SaE(i, campi(k), 0)))
        Next
    Next
End Sub

Sub SaCollegaBus(ByVal i As Long)
    Dim a As Long = -1
    Select Case smC(i).tipo
        Case SC_ADS1015, SC_NAU7802, SC_MCP4728, SC_AD5693
            a = 0
        Case SC_PCM5122
            a = 4
    End Select
    If a >= 0 AndAlso smC(i).pin(a) < 0 AndAlso smC(i).pin(a + 1) < 0 Then
        smC(i).pin(a) = smSda
        smC(i).pin(a + 1) = smScl
    End If
End Sub

Function SaAvviso(ByVal i As Long) As String
    Dim a As Long = -1
    Select Case smC(i).tipo
        Case SC_ADS1015, SC_NAU7802, SC_MCP4728, SC_AD5693
            a = 0
        Case SC_PCM5122
            a = 4
    End Select
    If a >= 0 Then
        If (smC(i).pin(a) >= 0 AndAlso smC(i).pin(a) <> smSda) OrElse (smC(i).pin(a + 1) >= 0 AndAlso smC(i).pin(a + 1) <> smScl) Then
            Return TX("sim.a_i2c", "SDA/SCL vanno su") & " " & SimNomePin(smSda) & "/" & SimNomePin(smScl)
        End If
    End If
    Dim analogici As String = ""
    Select Case smC(i).tipo
        Case SC_4067
            analogici = "5"
        Case SC_DAC08
            analogici = "8"
        Case SC_MCP4728
            analogici = "4,5,6,7"
        Case SC_AD5693
            analogici = "2"
        Case SC_MICROFONO
            analogici = "0"
    End Select
    If analogici <> "" Then
        Dim v() As String
        Dim nv As Long = SimDividi(analogici, v())
        Dim nomiT() As String
        SimTerminali(smC(i).tipo, nomiT())
        For k As Long = 0 To nv - 1
            Dim s As Long = ValInt(v(k))
            Dim p As Long = smC(i).pin(s)
            If p >= 0 AndAlso smAdc(p) < 0 Then
                Return nomiT(s) & " " & TX("sim.no_adc", "(non analogico)")
            End If
        Next
    End If
    Return ""
End Function

Sub SaAzzeraPulsanti()
    saBtnN = 0
    spCampiN = 0
End Sub

Sub SaPulsante(ByVal dc As HDC, ByVal i As Long, ByVal codice As Long, ByVal x1 As Long, ByVal y1 As Long, ByVal x2 As Long, ByVal y2 As Long, ByRef t As String, ByVal acceso As Boolean)
    SmRett(dc, x1, y1, x2, y2, IIf(acceso, Colore(205, 225, 250), Colore(238, 238, 234)), Colore(130, 130, 130))
    SmTesto(dc, (x1 + x2) \ 2, y1 + 1, t, Colore(30, 30, 30), smFontP, 1)
    If spPdf <> 0 OrElse saBtnN > 127 Then
        Exit Sub
    End If
    saBtnI(saBtnN) = i
    saBtnC(saBtnN) = codice
    saBtnR(saBtnN).left = x1
    saBtnR(saBtnN).top = y1
    saBtnR(saBtnN).right = x2
    saBtnR(saBtnN).bottom = y2
    saBtnN += 1
End Sub

Sub SaCampo(ByVal dc As HDC, ByVal i As Long, ByVal k As Long, ByVal x1 As Long, ByVal y1 As Long, ByVal x2 As Long, ByRef t As String, ByVal modificabile As Boolean)
    SmRett(dc, x1, y1, x2, y1 + 15, IIf(modificabile, Colore(255, 255, 255), Colore(235, 235, 235)), Colore(150, 150, 150))
    SmTesto(dc, x2 - 4, y1 + 1, t, IIf(modificabile, Colore(40, 40, 40), Colore(110, 110, 110)), smFontP, 2)
    If modificabile Then
        SpRegistraCampo(i, k, x1, y1, x2, y1 + 15)
    End If
End Sub

Sub SaBarra(ByVal dc As HDC, ByVal x As Long, ByVal y As Long, ByVal w As Long, ByVal millesimi As Long)
    Dim f As Long = millesimi
    If f < 0 Then
        f = 0
    End If
    If f > 1000 Then
        f = 1000
    End If
    SmRett(dc, x, y, x + w, y + 9, Colore(225, 225, 225), Colore(150, 150, 150))
    If f > 0 Then
        Dim tinta As Long = IIf(f >= 990, Colore(220, 40, 30), IIf(f > 700, Colore(230, 170, 30), Colore(40, 170, 70)))
        SmRett(dc, x + 1, y + 1, x + 1 + (w - 2) * f \ 1000, y + 8, tinta, -1)
    End If
End Sub

Function SaDbfs(ByVal millesimi As Long) As String
    If millesimi <= 0 Then
        Return "-- dBFS"
    End If
    Return SimNum(20 * Log(millesimi / 1000) / Log(10), 1) & " dBFS"
End Function

Function SaVolt(ByVal mv As Double) As String
    Return SimNum(mv / 1000, 3) & " V"
End Function

Sub SaOnda(ByVal dc As HDC, ByVal forma As Long, ByVal x As Long, ByVal y As Long, ByVal w As Long, ByVal h As Long, ByVal duty As Long, ByVal tinta As Long)
    Dim px As Long = x
    Dim py As Long = y + h \ 2
    For k As Long = 0 To 40
        Dim f As Double = (k Mod 20) / 20
        Dim u As Double
        Select Case forma
            Case 1
                u = Sin(2 * 3.14159265 * f) / 2
            Case 2
                u = IIf(f < 0.5, f * 2 - 0.5, 1.5 - f * 2)
            Case 3
                u = f - 0.5
            Case Else
                u = IIf(f < duty / 100, 0.5, -0.5)
        End Select
        Dim qx As Long = x + w * k \ 40
        Dim qy As Long = y + h \ 2 - CLng(u * (h - 2))
        If k > 0 Then
            SmLinea(dc, px, py, qx, qy, tinta, 2)
        End If
        px = qx
        py = qy
    Next
End Sub

Function SaNomeForma(ByVal forma As Long) As String
    Select Case forma
        Case 1
            Return TX("sa.f_sin", "Sinusoide")
        Case 2
            Return TX("sa.f_tri", "Triangolo")
        Case 3
            Return TX("sa.f_dente", "Dente di sega")
    End Select
    Return TX("sa.f_quadra", "Quadra")
End Function

Function SaOrdOsc(ByVal i As Long) As Long
    Dim n As Long = 0
    For j As Long = 0 To i - 1
        If smC(j).tipo = SC_OSCILLO Then
            n += 1
        End If
    Next
    Return IIf(n > 7, 7, n)
End Function

Sub SaOscAggiorna(ByVal i As Long)
    Dim o As Long = SaOrdOsc(i)
    If smH = NULL OrElse smC(i).idDll < 0 Then
        Exit Sub
    End If
    Dim n As Long = rsfParteDati(smH, smC(i).idDll, @saOscBuf(0), 65600)
    If n < 16 Then
        Exit Sub
    End If
    Dim nTot As Long = SaL(@saOscBuf(0), 0)
    Dim pieni As Long = SaL(@saOscBuf(0), 1)
    Dim ns As Long = SaL(@saOscBuf(0), 2)
    If nTot <= 0 OrElse n < 16 + nTot * 8 Then
        Exit Sub
    End If
    If pieni > nTot Then
        pieni = nTot
    End If
    Dim d As Long Ptr = Cast(Long Ptr, @saOscBuf(16))
    Const LARGO = 1000
    Const PRIMA = 100
    Dim src As Long = SaE(i, 5, 0) And 1
    Dim ds As Long Ptr = d + src * nTot
    Dim liv As Long = SaE(i, 7, smVcc \ 2)
    Dim discesa As Boolean = CBool(SaE(i, 6, 0) <> 0)
    Dim inizio As Long = -1
    Dim quanti As Long = 0
    If pieni >= LARGO Then
        Dim primo As Long = nTot - pieni
        For k As Long = nTot - (LARGO - PRIMA) To primo + PRIMA + 1 Step -1
            Dim a As Long = ds[k - 1]
            Dim b As Long = ds[k]
            If (discesa = False AndAlso a < liv AndAlso b >= liv) OrElse (discesa AndAlso a > liv AndAlso b <= liv) Then
                inizio = k - PRIMA
                quanti = LARGO
                Exit For
            End If
        Next
    End If
    If inizio < 0 Then
        If SaE(i, 11, 0) <> 0 AndAlso saFrN(o) > 0 Then
            Exit Sub
        End If
        quanti = IIf(pieni < LARGO, pieni, LARGO)
        inizio = nTot - quanti
    End If
    For c As Long = 0 To 1
        For k As Long = 0 To quanti - 1
            saFr(o, c, k) = d[c * nTot + inizio + k]
        Next
    Next
    saFrN(o) = quanti
    saFrNs(o) = ns
End Sub

Function SaMisure(ByVal o As Long, ByVal c As Long) As String
    Dim n As Long = saFrN(o)
    If n < 2 Then
        Return TX("sa.nessun_dato", "nessun dato")
    End If
    Dim vmin As Long = saFr(o, c, 0)
    Dim vmax As Long = vmin
    Dim somma As Double = 0
    Dim quad As Double = 0
    For k As Long = 0 To n - 1
        Dim v As Long = saFr(o, c, k)
        If v < vmin Then
            vmin = v
        End If
        If v > vmax Then
            vmax = v
        End If
        somma += v
        quad += CDbl(v) * v
    Next
    Dim media As Double = somma / n
    Dim rms As Double = Sqr(quad / n)
    Dim t As String = "Vpp " & SaVolt(vmax - vmin) & "   " & TX("sa.media", "media") & " " & SaVolt(media) & "   RMS " & SaVolt(rms)
    If vmax - vmin < 20 Then
        Return t
    End If
    Dim meta As Double = (vmax + vmin) / 2
    Dim ist As Double = (vmax - vmin) * 0.1
    Dim alto As Boolean = CBool(saFr(o, c, 0) > meta)
    Dim primo As Long = -1
    Dim ultimo As Long = -1
    Dim fronti As Long = 0
    For k As Long = 1 To n - 1
        Dim v As Long = saFr(o, c, k)
        If alto = False AndAlso v > meta + ist Then
            alto = True
            If primo < 0 Then
                primo = k
            Else
                fronti += 1
                ultimo = k
            End If
        ElseIf alto AndAlso v < meta - ist Then
            alto = False
        End If
    Next
    If fronti >= 1 AndAlso saFrNs(o) > 0 Then
        Dim periodo As Double = (ultimo - primo) / fronti * saFrNs(o) * 1e-9
        Dim sopra As Long = 0
        For k As Long = primo To ultimo - 1
            If saFr(o, c, k) > meta Then
                sopra += 1
            End If
        Next
        t = "f " & SimFrequenza(1 / periodo) & "   T " & SimTempo(periodo) & "   " & t
        t &= "   duty " & SimNum(sopra * 100 / (ultimo - primo), 1) & "%"
    End If
    Return t
End Function

Sub SaTraccia(ByVal dc As HDC, pts() As POINT, ByVal n As Long, ByVal tinta As Long)
    If n < 2 Then
        Exit Sub
    End If
    If spPdf <> 0 Then
        For k As Long = 1 To n - 1
            SmLinea(dc, pts(k - 1).x, pts(k - 1).y, pts(k).x, pts(k).y, tinta, 1)
        Next
        Exit Sub
    End If
    Dim penna As HPEN = CreatePen(PS_SOLID, 1, tinta)
    Dim prima As HGDIOBJ = SelectObject(dc, penna)
    Polyline(dc, @pts(0), n)
    SelectObject(dc, prima)
    DeleteObject(penna)
End Sub

Sub SaDisegnaOsc(ByVal dc As HDC, ByVal i As Long, ByVal x As Long, ByVal y As Long, ByVal w As Long, ByVal h As Long)
    Dim xt As Long = x + 10 + IIf(SimLatoComp(i) > 0, 62, 0)
    Dim sx As Long = xt
    Dim sy As Long = y + 22
    Const SW = 400
    Const SH = 256
    Dim o As Long = SaOrdOsc(i)
    If smC(i).idDll >= 0 AndAlso spPdf = 0 Then
        SaOscAggiorna(i)
    End If
    SmRett(dc, sx, sy, sx + SW, sy + SH, Colore(12, 28, 20), Colore(60, 60, 60))
    For k As Long = 1 To 9
        SmLinea(dc, sx + k * 40, sy + 1, sx + k * 40, sy + SH - 1, IIf(k = 5, Colore(70, 110, 85), Colore(36, 62, 46)), 1)
    Next
    For k As Long = 1 To 7
        SmLinea(dc, sx + 1, sy + k * 32, sx + SW - 1, sy + k * 32, IIf(k = 4, Colore(70, 110, 85), Colore(36, 62, 46)), 1)
    Next
    Dim tinte(0 To 1) As Long = {Colore(250, 220, 40), Colore(60, 210, 250)}
    Dim vd(0 To 1) As Long = {SaVdiv(SaE(i, 3, 6)), SaVdiv(SaE(i, 4, 6))}
    Dim posz(0 To 1) As Long = {SaE(i, 8, 0), SaE(i, 9, 0)}
    Dim acceso(0 To 1) As Boolean = {CBool(SaE(i, 13, 1) <> 0), CBool(SaE(i, 12, 1) <> 0)}
    Dim n As Long = saFrN(o)
    If n > 1 Then
        Dim pts(0 To 999) As POINT
        For c As Long = 0 To 1
            If acceso(c) = False Then
                Continue For
            End If
            For k As Long = 0 To n - 1
                pts(k).x = sx + k * SW \ 1000
                Dim yy As Long = sy + SH \ 2 - CLng((saFr(o, c, k) / vd(c) + posz(c) / 10) * 32)
                If yy < sy Then
                    yy = sy
                End If
                If yy > sy + SH Then
                    yy = sy + SH
                End If
                pts(k).y = yy
            Next
            SaTraccia(dc, pts(), n, tinte(c))
        Next
    End If
    For c As Long = 0 To 1
        If acceso(c) Then
            Dim y0 As Long = sy + SH \ 2 - CLng(posz(c) / 10 * 32)
            If y0 > sy AndAlso y0 < sy + SH Then
                SmTesto(dc, sx + 3, y0 - 7, IIf(c = 0, "1", "2"), tinte(c), smFontP, 0)
            End If
        End If
    Next
    Dim src As Long = SaE(i, 5, 0) And 1
    Dim yl As Long = sy + SH \ 2 - CLng((SaE(i, 7, smVcc \ 2) / vd(src) + posz(src) / 10) * 32)
    If yl > sy AndAlso yl < sy + SH Then
        SmLinea(dc, sx + SW - 8, yl, sx + SW - 1, yl, tinte(src), 2)
        SmTesto(dc, sx + SW - 10, yl - 7, "T", tinte(src), smFontP, 2)
    End If
    SmLinea(dc, sx + 40, sy + 1, sx + 40, sy + 6, Colore(255, 255, 255), 1)
    Dim fonteNome(0 To 1) As String
    For c As Long = 0 To 1
        Dim f As Long = SaE(i, c, 0)
        fonteNome(c) = IIf(f >= 8, SaFonteNome(f), IIf(smC(i).pin(c) >= 0, SimNomePin(smC(i).pin(c)), TX("sa.scollegato", "scollegato")))
    Next
    SmTesto(dc, sx + 4, sy + 3, "CH1 " & SaVolt(vd(0)) & "/div  (" & fonteNome(0) & ")", tinte(0), smFontP, 0)
    SmTesto(dc, sx + 4, sy + 17, "CH2 " & SaVolt(vd(1)) & "/div  (" & fonteNome(1) & ")", tinte(1), smFontP, 0)
    SmTesto(dc, sx + SW - 4, sy + 3, SimTempo(SaTdiv(SaE(i, 2, 9))) & "/div", Colore(230, 230, 230), smFontP, 2)
    If SaE(i, 10, 1) = 0 Then
        SmTesto(dc, sx + SW - 4, sy + 17, "STOP", Colore(250, 80, 80), smFontP, 2)
    End If
    Dim ym As Long = sy + SH + 4
    For c As Long = 0 To 1
        If acceso(c) Then
            SmTesto(dc, sx, ym + c * 15, "CH" & (c + 1) & ": " & SaMisure(o, c), IIf(c = 0, Colore(150, 120, 0), Colore(0, 120, 160)), smFontP, 0)
        End If
    Next
    Dim px As Long = sx + SW + 10
    Dim py As Long = sy
    Dim bw As Long = 22
    SmTesto(dc, px, py, TX("sa.tempo_div", "Tempo/div"), Colore(60, 60, 60), smFontP, 0)
    py += 14
    SaPulsante(dc, i, 1, px, py, px + bw, py + 17, "-", False)
    SmTesto(dc, px + 60, py + 1, SimTempo(SaTdiv(SaE(i, 2, 9))), Colore(30, 30, 30), smFontP, 1)
    SaPulsante(dc, i, 2, px + 98, py, px + 98 + bw, py + 17, "+", False)
    py += 26
    For c As Long = 0 To 1
        SaPulsante(dc, i, 17 + c, px, py, px + 120, py + 17, "CH" & (c + 1) & " " & IIf(acceso(c), TX("sa.acceso", "acceso"), TX("sa.spento", "spento")), acceso(c))
        py += 20
        SaPulsante(dc, i, 3 + c * 4, px, py, px + bw, py + 17, "-", False)
        SmTesto(dc, px + 60, py + 1, SaVolt(vd(c)) & "/div", IIf(c = 0, Colore(150, 120, 0), Colore(0, 120, 160)), smFontP, 1)
        SaPulsante(dc, i, 4 + c * 4, px + 98, py, px + 98 + bw, py + 17, "+", False)
        py += 20
        SaPulsante(dc, i, 5 + c * 4, px, py, px + bw, py + 17, Chr(&h5E), False)
        SmTesto(dc, px + 60, py + 1, TX("sa.posizione", "posizione") & " " & SimNum(posz(c) / 10, 1), Colore(60, 60, 60), smFontP, 1)
        SaPulsante(dc, i, 6 + c * 4, px + 98, py, px + 98 + bw, py + 17, "v", False)
        py += 26
    Next
    SmTesto(dc, px, py, "Trigger", Colore(60, 60, 60), smFontP, 0)
    py += 14
    SaPulsante(dc, i, 11, px, py, px + 58, py + 17, "CH" & (src + 1), False)
    SaPulsante(dc, i, 12, px + 62, py, px + 120, py + 17, IIf(SaE(i, 6, 0) <> 0, TX("sa.discesa", "discesa"), TX("sa.salita", "salita")), False)
    py += 20
    SaPulsante(dc, i, 13, px, py, px + bw, py + 17, "-", False)
    SmTesto(dc, px + 60, py + 1, SaVolt(SaE(i, 7, smVcc \ 2)), Colore(30, 30, 30), smFontP, 1)
    SaPulsante(dc, i, 14, px + 98, py, px + 98 + bw, py + 17, "+", False)
    py += 20
    SaPulsante(dc, i, 15, px, py, px + 120, py + 17, IIf(SaE(i, 11, 0) <> 0, TX("sa.normale", "Normale"), TX("sa.auto", "Automatico")), False)
    py += 26
    Dim corre As Boolean = CBool(SaE(i, 10, 1) <> 0)
    SaPulsante(dc, i, 16, px, py, px + 120, py + 22, IIf(corre, "Run", "Stop"), corre)
End Sub

Sub SaOscComando(ByVal i As Long, ByVal c As Long)
    Select Case c
        Case 1, 2
            Dim t As Long = SaE(i, 2, 9) + IIf(c = 1, -1, 1)
            SaEImposta(i, 2, IIf(t < 0, 0, IIf(t > 18, 18, t)))
        Case 3, 4, 7, 8
            Dim f As Long = IIf(c <= 4, 3, 4)
            Dim v As Long = SaE(i, f, 6) + IIf(c = 3 OrElse c = 7, -1, 1)
            SaEImposta(i, f, IIf(v < 0, 0, IIf(v > 8, 8, v)))
        Case 5, 6, 9, 10
            Dim f As Long = IIf(c <= 6, 8, 9)
            Dim p As Long = SaE(i, f, 0) + IIf(c = 5 OrElse c = 9, 5, -5)
            SaEImposta(i, f, IIf(p < -40, -40, IIf(p > 40, 40, p)))
        Case 11
            SaEImposta(i, 5, 1 - (SaE(i, 5, 0) And 1))
        Case 12
            SaEImposta(i, 6, IIf(SaE(i, 6, 0) <> 0, 0, 1))
        Case 13, 14
            Dim src As Long = SaE(i, 5, 0) And 1
            Dim passo As Long = SaVdiv(SaE(i, 3 + src, 6)) \ 5
            If passo < 1 Then
                passo = 1
            End If
            SaEImposta(i, 7, SaE(i, 7, smVcc \ 2) + IIf(c = 13, -passo, passo))
        Case 15
            SaEImposta(i, 11, IIf(SaE(i, 11, 0) <> 0, 0, 1))
        Case 16
            SaEImposta(i, 10, IIf(SaE(i, 10, 1) <> 0, 0, 1))
        Case 17, 18
            Dim f As Long = IIf(c = 17, 13, 12)
            SaEImposta(i, f, IIf(SaE(i, f, 1) <> 0, 0, 1))
    End Select
    saFrN(SaOrdOsc(i)) = 0
    SaAggiornaDll(i)
End Sub

Sub SaDisegnaGeneratore(ByVal dc As HDC, ByVal i As Long, ByVal x As Long, ByVal y As Long, ByVal w As Long, ByVal h As Long)
    Dim xt As Long = x + 10 + IIf(SimLatoComp(i) > 0, 62, 0)
    Dim forma As Long = SaE(i, 0, 0)
    Dim gv As Long = Colore(0, 140, 0)
    SmRett(dc, xt, y + 22, xt + 50, y + 50, Colore(245, 250, 245), Colore(150, 150, 150))
    SaOnda(dc, forma, xt + 4, y + 26, 42, 20, smC(i).valore2, gv)
    If spPdf = 0 AndAlso saBtnN <= 127 Then
        saBtnI(saBtnN) = i
        saBtnC(saBtnN) = 40
        saBtnR(saBtnN).left = xt
        saBtnR(saBtnN).top = y + 22
        saBtnR(saBtnN).right = xt + 50
        saBtnR(saBtnN).bottom = y + 50
        saBtnN += 1
    End If
    SmTesto(dc, xt + 25, y + 53, SaNomeForma(forma), Colore(60, 60, 60), smFontP, 1)
    Dim xc As Long = xt + 60
    SmTesto(dc, xc, y + 22, TX("sa.freq", "Frequenza"), Colore(60, 60, 60), smFontP, 0)
    SaCampo(dc, i, 1, xc + 62, y + 21, xc + 148, SimFrequenza(smC(i).valore), True)
    SmTesto(dc, xc, y + 40, "Vpp", Colore(60, 60, 60), smFontP, 0)
    SaCampo(dc, i, 2, xc + 26, y + 39, xc + 82, SaVolt(SaE(i, 1, smVcc)), True)
    SmTesto(dc, xc + 88, y + 40, "Offset", Colore(60, 60, 60), smFontP, 0)
    SaCampo(dc, i, 3, xc + 128, y + 39, xc + 184, SaVolt(SaE(i, 2, smVcc \ 2)), True)
    If forma = 0 Then
        SmTesto(dc, xc, y + 58, "Duty", Colore(60, 60, 60), smFontP, 0)
        SaCampo(dc, i, 4, xc + 34, y + 57, xc + 82, smC(i).valore2 & " %", True)
    End If
End Sub

Sub SaDisegnaPesa(ByVal dc As HDC, ByVal i As Long, ByVal xt As Long, ByVal y As Long, ByVal n As Long)
    Dim nero As Long = Colore(40, 40, 40)
    Dim blu As Long = Colore(0, 90, 160)
    Dim cella As Boolean = CBool(SaE(i, 5, 0) <> 0)
    Dim etA As String = IIf(smC(i).tipo = SC_HX711, "A", "1")
    Dim etB As String = IIf(smC(i).tipo = SC_HX711, "B", "2")
    Dim yk As Long = y + 21
    If cella Then
        SmTesto(dc, xt, yk + 1, TX("sa.peso", "Peso sulla cella"), nero, smFontP, 0)
        SaCampo(dc, i, 1, xt + 110, yk, xt + 180, SimNum(SaE(i, 6, 0), 0) & " g", True)
        SmTesto(dc, xt + 188, yk + 1, "= " & SimNum(SaUv(i, 0) / 1000, 4) & " mV", Colore(110, 110, 110), smFontP, 0)
    Else
        Dim fA As Long = SaE(i, 2, 0)
        SmTesto(dc, xt, yk + 1, TX("sa.ingresso", "Ingresso") & " " & etA, nero, smFontP, 0)
        SaCampo(dc, i, 1, xt + 70, yk, xt + 150, IIf(fA >= 8, "", SimNum(SaE(i, 0, 0) / 1000, 3) & " mV"), fA < 8)
        If fA >= 8 Then
            SmTesto(dc, xt + 156, yk + 1, SaFonteNome(fA), Colore(110, 110, 110), smFontP, 0)
        End If
    End If
    yk += 18
    Dim fB As Long = SaE(i, 3, 0)
    SmTesto(dc, xt, yk + 1, TX("sa.ingresso", "Ingresso") & " " & etB, nero, smFontP, 0)
    SaCampo(dc, i, 2, xt + 70, yk, xt + 150, IIf(fB >= 8, "", SimNum(SaE(i, 1, 0) / 1000, 3) & " mV"), fB < 8)
    If fB >= 8 Then
        SmTesto(dc, xt + 156, yk + 1, SaFonteNome(fB), Colore(110, 110, 110), smFontP, 0)
    End If
    yk += 20
    If smC(i).tipo = SC_HX711 Then
        If n >= 24 Then
            Dim sel As Long = SpMv(@smBuf(4))
            Dim st As Long = SpMv(@smBuf(8))
            Dim nomiSel(0 To 3) As String = {"A x128", "A x128", "B x32", "A x64"}
            Dim stato As String = IIf(st = 2, TX("sa.spento_pd", "spento (SCK alto per più di 60 µs)"), IIf(st = 1, TX("sa.assesta", "assestamento dopo l'accensione"), TX("sa.converte", "in conversione")))
            SmTesto(dc, xt, yk, TX("sa.ultima", "Ultima lettura") & " " & SpMv(@smBuf(0)) & "   " & nomiSel(sel And 3) & "   " & SpMv(@smBuf(20)) & " SPS", blu, smFontP, 0)
            SmTesto(dc, xt, yk + 15, stato, Colore(110, 110, 110), smFontP, 0)
        End If
    Else
        If n >= 48 Then
            Dim pu As Long = smBuf(0)
            Dim c1 As Long = smBuf(1)
            Dim c2 As Long = smBuf(2)
            SmTesto(dc, xt, yk, TX("sa.ultima", "Ultima lettura") & " " & SpMv(@smBuf(32)) & "   " & TX("sa.canale", "canale") & " " & IIf((c2 And &h80) <> 0, "2", "1") & _
                    "   x" & (1 Shl (c1 And 7)) & "   " & SpMv(@smBuf(44)) & " SPS", blu, smFontP, 0)
            Dim stato As String = IIf((pu And 6) <> 6, TX("sa.non_acceso", "non acceso (PUD e PUA a zero)"), IIf((pu And &h10) = 0, TX("sa.acceso_fermo", "acceso, conversione ferma (CS a zero)"), TX("sa.converte", "in conversione")))
            SmTesto(dc, xt, yk + 15, stato & "   " & TX("sa.indirizzo", "indirizzo") & " 0x2A", Colore(110, 110, 110), smFontP, 0)
        End If
    End If
End Sub

Sub SaDisegnaI2sDac(ByVal dc As HDC, ByVal i As Long, ByVal xt As Long, ByVal y As Long, ByVal n As Long)
    Dim nero As Long = Colore(40, 40, 40)
    Dim blu As Long = Colore(0, 90, 160)
    Dim grigio As Long = Colore(110, 110, 110)
    Dim hz As Long = 0
    Dim nbit As Long = 0
    Dim st As Long = 0
    If n >= 64 Then
        hz = SpMv(@smBuf(0))
        nbit = SpMv(@smBuf(4))
        st = SpMv(@smBuf(28))
    End If
    Dim yk As Long = y + 21
    If (st And 2) <> 0 Then
        SmTesto(dc, xt, yk, SimNum(hz, 0) & " Hz   " & TX("sa.slot", "parola da") & " " & nbit & " bit   " & IIf((st And 4) <> 0, "left-justified", "I2S"), blu, smFontP, 0)
    Else
        SmTesto(dc, xt, yk, TX("sa.no_i2s", "nessun segnale I2S su BCK/LRCK"), grigio, smFontP, 0)
    End If
    yk += 16
    Dim etichette(0 To 1) As String = {"L", "R"}
    Dim mono As Boolean = CBool(smC(i).tipo = SC_MAX98357)
    For c As Long = 0 To IIf(mono, 0, 1)
        Dim pk As Long = IIf(n >= 64, SpMv(@smBuf(20 + c * 4)), 0)
        SmTesto(dc, xt, yk, IIf(mono, "OUT", etichette(c)), nero, smFontP, 0)
        SaBarra(dc, xt + 30, yk + 3, 120, pk)
        SmTesto(dc, xt + 158, yk, SaDbfs(pk) & "   " & SaVolt(IIf(n >= 64, SpMv(@smBuf(12 + c * 4)), 0)), nero, smFontP, 0)
        yk += 15
    Next
    Dim nota As String = ""
    Select Case smC(i).tipo
        Case SC_MAX98357
            Dim gs(0 To 4) As String = {"3", "6", "9", "12", "15"}
            Dim cs(0 To 2) As String = {TX("sa.sinistro", "sinistro"), TX("sa.destro", "destro"), "(L+R)/2"}
            nota = TX("sa.guadagno", "guadagno") & " " & gs(smC(i).valore Mod 5) & " dB, " & TX("sa.canale", "canale") & " " & cs(smC(i).valore2 Mod 3)
            If (st And 1) <> 0 Then
                nota &= "   " & TX("sa.sd_basso", "spento: SD basso")
            End If
        Case SC_PCM5122
            If n >= 64 Then
                Dim vl As Long = SpMv(@smBuf(32))
                Dim vr As Long = SpMv(@smBuf(36))
                nota = "Volume L " & IIf(vl = 255, "mute", SimNum(24 - vl / 2, 1) & " dB") & "  R " & IIf(vr = 255, "mute", SimNum(24 - vr / 2, 1) & " dB")
            End If
            If (st And 1) <> 0 Then
                nota &= "   mute / standby"
            End If
        Case SC_PCM5102
            If (st And 1) <> 0 Then
                nota = TX("sa.xsmt", "silenziato: XSMT basso")
            End If
        Case SC_UDA1334
            If (st And 1) <> 0 Then
                nota = TX("sa.mute", "silenziato: MUTE alto")
            End If
    End Select
    If nota <> "" Then
        SmTesto(dc, xt, yk, nota, grigio, smFontP, 0)
    End If
    yk += 16
    Dim casse As Boolean = CBool((smC(i).opz And 1) <> 0)
    SaPulsante(dc, i, 30, xt, yk, xt + 120, yk + 17, IIf(casse, "[x] ", "[  ] ") & TX("sa.casse", "Casse del PC"), casse)
    If casse Then
        Dim t As String
        Dim tinta As Long = grigio
        If saOutErrore <> "" Then
            t = saOutErrore
            tinta = Colore(200, 0, 0)
        ElseIf saOutComp = i AndAlso saOutH <> NULL Then
            t = TX("sa.in_uscita", "audio sulle casse a") & " " & saOutHz & " Hz"
            If smInCorsa AndAlso smPercReale < 90 Then
                t = TX("sa.lento", "simulazione al") & " " & CLng(smPercReale) & "% " & TX("sa.lento2", "del tempo reale: l'audio esce a scatti")
                tinta = Colore(200, 0, 0)
            End If
        ElseIf saOutComp >= 0 AndAlso saOutComp <> i Then
            t = TX("sa.altro_dac", "le casse suonano già un altro D/A")
        Else
            t = TX("sa.attesa", "in attesa del segnale I2S")
        End If
        SmTesto(dc, xt + 128, yk + 2, t, tinta, smFontP, 0)
    End If
End Sub

Function SaNomeDispositivoMic(ByVal dev As Long) As String
    If dev < 0 Then
        Return TX("sa.mic_pred", "Dispositivo predefinito di Windows")
    End If
    Dim caps As WAVEINCAPS
    If waveInGetDevCaps(dev, @caps, SizeOf(caps)) = MMSYSERR_NOERROR Then
        Return caps.szPname
    End If
    Return TX("sa.mic_manca", "dispositivo non trovato") & " (" & dev & ")"
End Function

Sub SaDisegna(ByVal dc As HDC, ByVal i As Long, ByVal x As Long, ByVal y As Long, ByVal w As Long, ByVal h As Long)
    Dim xt As Long = x + 10 + IIf(SimLatoComp(i) > 0, 62, 0)
    Dim nero As Long = Colore(40, 40, 40)
    Dim grigio As Long = Colore(110, 110, 110)
    Dim blu As Long = Colore(0, 90, 160)
    Dim tipo As Long = smC(i).tipo
    If tipo = SC_OSCILLO Then
        SaDisegnaOsc(dc, i, x, y, w, h)
        Exit Sub
    End If
    If tipo = SC_GENERATORE Then
        SaDisegnaGeneratore(dc, i, x, y, w, h)
        Exit Sub
    End If
    Dim n As Long = 0
    If smH <> NULL AndAlso smC(i).idDll >= 0 Then
        n = rsfParteDati(smH, smC(i).idDll, @smBuf(0), SM_BUF)
    End If
    Select Case tipo
        Case SC_NAU7802, SC_HX711
            SaDisegnaPesa(dc, i, xt, y, n)
        Case SC_4067
            Dim selC As Long = -1
            Dim attivo As Boolean = True
            If n >= 72 Then
                selC = SpMv(@smBuf(0))
                attivo = CBool(SpMv(@smBuf(4)) <> 0)
            End If
            For c As Long = 0 To 15
                Dim cx As Long = xt + (c Mod 4) * 74
                Dim cy As Long = y + 20 + (c \ 4) * 18
                Dim f As Long = SaE(i, 16 + c, 0)
                Dim mv As Long = IIf(n >= 72, SpMv(@smBuf(8 + c * 4)), SaE(i, c, 0))
                SmTesto(dc, cx, cy + 1, "C" & c, IIf(c = selC AndAlso attivo, Colore(0, 120, 0), grigio), IIf(c = selC, smFontB, smFontP), 0)
                SaCampo(dc, i, 100 + c, cx + 24, cy, cx + 70, SimNum(mv / 1000, 2) & " V", f < 8)
            Next
            SmTesto(dc, xt, y + 94, IIf(attivo, "SIG = C" & IIf(selC >= 0, LTrim(Str(selC)), "?"), TX("sa.en_alto", "EN alto: SIG scollegato")), blu, smFontP, 0)
        Case SC_MCP4728
            SmTesto(dc, x + w - 6, y + 1, "0x" & Hex(&h60 Or (smC(i).valore2 And 7), 2), grigio, smFontP, 2)
            Dim nc(0 To 3) As String = {"A", "B", "C", "D"}
            For c As Long = 0 To 3
                Dim yk As Long = y + 22 + c * 17
                Dim cod As Long = 0
                Dim fl As Long = 0
                Dim mv As Long = 0
                If n >= 64 Then
                    cod = SpMv(@smBuf(c * 16))
                    fl = SpMv(@smBuf(c * 16 + 4))
                    mv = SpMv(@smBuf(c * 16 + 8))
                End If
                Dim rif As String = IIf((fl And 1) <> 0, "2,048 V x" & IIf((fl And 2) <> 0, "2", "1"), "VDD")
                SmTesto(dc, xt, yk, "VOUT" & nc(c) & "  " & SaVolt(mv), blu, smFontP, 0)
                SmTesto(dc, xt + 110, yk, TX("sim.codice", "Codice") & " " & cod & "   Vref " & rif & IIf((fl Shr 2) <> 0, "   power-down", ""), nero, smFontP, 0)
            Next
        Case SC_AD5693
            SmTesto(dc, x + w - 6, y + 1, "0x" & Hex(smC(i).valore2 And &h7F, 2), grigio, smFontP, 2)
            Dim cod As Long = 0
            Dim ctl As Long = 0
            Dim mv As Long = 0
            If n >= 16 Then
                cod = SpMv(@smBuf(0))
                ctl = SpMv(@smBuf(8))
                mv = SpMv(@smBuf(12))
            End If
            SmTesto(dc, xt, y + 24, "VOUT " & SaVolt(mv), blu, smFontB, 0)
            SmTesto(dc, xt, y + 44, TX("sim.codice", "Codice") & " " & cod & "   " & TX("sa.guadagno", "guadagno") & " x" & IIf((ctl And &h800) <> 0, "2", "1") & "   Vref 2,5 V" & IIf((ctl And &h6000) <> 0, "   power-down", ""), nero, smFontP, 0)
        Case SC_DAC08
            Dim cod As Long = 0
            Dim mv As Long = 0
            If n >= 8 Then
                cod = SpMv(@smBuf(0))
                mv = SpMv(@smBuf(4))
            End If
            SmTesto(dc, xt, y + 24, "VOUT " & SaVolt(mv), blu, smFontB, 0)
            SmTesto(dc, xt, y + 44, TX("sim.codice", "Codice") & " " & cod & "  (0x" & Hex(cod, 2) & ")", nero, smFontP, 0)
            SmTesto(dc, xt, y + 60, "IOUT " & SimNum(smC(i).valore * cod / 256 / 1000, 3) & " mA   Iref " & SimNum(smC(i).valore / 1000, 3) & " mA", nero, smFontP, 0)
            SmTesto(dc, xt, y + 76, TX("sa.rl", "resistenza di carico") & " " & smC(i).valore2 & " ohm", grigio, smFontP, 0)
        Case SC_PCM5102 To SC_PCM5122
            If tipo = SC_PCM5122 Then
                SmTesto(dc, x + w - 6, y + 1, "0x" & Hex(smC(i).valore2 And &h7F, 2), grigio, smFontP, 2)
            End If
            SaDisegnaI2sDac(dc, i, xt, y, n)
        Case SC_PCM1808, SC_INMP441
            Dim hz As Long = 0
            Dim st As Long = 0
            If n >= 32 Then
                hz = SpMv(@smBuf(0))
                st = SpMv(@smBuf(12))
            End If
            Dim yk As Long = y + 21
            If (st And 1) <> 0 Then
                SmTesto(dc, xt, yk, SimNum(hz, 0) & " Hz   " & IIf(tipo = SC_INMP441, "I2S", IIf((smC(i).valore And 1) <> 0, "left-justified", "I2S")) & _
                        IIf(tipo = SC_INMP441, "   " & TX("sa.canale", "canale") & " " & IIf((smC(i).valore And 1) <> 0, TX("sa.destro", "destro"), TX("sa.sinistro", "sinistro")), ""), blu, smFontP, 0)
            Else
                SmTesto(dc, xt, yk, TX("sa.no_i2s", "nessun segnale I2S su BCK/LRCK"), grigio, smFontP, 0)
            End If
            yk += 16
            For c As Long = 0 To IIf(tipo = SC_INMP441, 0, 1)
                Dim pk As Long = IIf(n >= 32, SpMv(@smBuf(4 + c * 4)), 0)
                Dim f As Long = SaE(i, c, 0)
                SmTesto(dc, xt, yk, IIf(tipo = SC_INMP441, TX("sa.suono", "Suono"), IIf(c = 0, "L", "R")), nero, smFontP, 0)
                SaBarra(dc, xt + 40, yk + 3, 100, pk)
                SmTesto(dc, xt + 148, yk, IIf(f >= 8, SaFonteNome(f), TX("sa.silenzio", "nessuna sorgente: silenzio")), IIf(f >= 8, nero, grigio), smFontP, 0)
                yk += 15
            Next
            If tipo = SC_PCM1808 AndAlso (st And 2) = 0 Then
                SmTesto(dc, xt, yk, TX("sa.no_scki", "manca il clock di sistema su SCKI: il convertitore è fermo"), Colore(200, 0, 0), smFontP, 0)
            ElseIf tipo = SC_PCM1808 AndAlso smC(i).pin(3) < 0 Then
                SmTesto(dc, xt, yk, TX("sa.scki_est", "SCKI non collegato al micro: si suppone un oscillatore sul modulo"), grigio, smFontP, 0)
            End If
        Case SC_MICROFONO
            Dim pk As Long = 0
            Dim mv As Long = SaE(i, 0, smVcc \ 2)
            Dim rit As Long = 0
            If n >= 24 Then
                pk = SpMv(@smBuf(4))
                rit = SpMv(@smBuf(12))
                mv = SpMv(@smBuf(16))
            End If
            SmTesto(dc, xt, y + 21, SaNomeDispositivoMic(smC(i).valore), nero, smFontP, 0)
            SaBarra(dc, xt, y + 39, 120, pk)
            SmTesto(dc, xt + 128, y + 36, SaDbfs(pk) & "   OUT " & SaVolt(mv), blu, smFontP, 0)
            SmTesto(dc, xt, y + 55, TX("sa.ampiezza", "Fondo scala"), nero, smFontP, 0)
            SaCampo(dc, i, 1, xt + 76, y + 54, xt + 140, "+/- " & SaVolt(smC(i).valore2), True)
            SmTesto(dc, xt + 148, y + 55, "offset " & SaVolt(SaE(i, 0, smVcc \ 2)), grigio, smFontP, 0)
            If saMicErrore <> "" Then
                SmTesto(dc, xt, y + 69, saMicErrore, Colore(200, 0, 0), smFontP, 0)
            ElseIf saMicH <> NULL Then
                SmTesto(dc, xt, y + 69, SA_MIC_HZ & " Hz   " & TX("sa.ritardo", "ritardo") & " " & rit & " ms", grigio, smFontP, 0)
            End If
    End Select
End Sub

Sub SaIcona(ByVal dc As HDC, ByVal tipo As Long, ByVal cx As Long, ByVal cy As Long)
    Select Case tipo
        Case SC_OSCILLO
            SmRett(dc, cx - 15, cy - 11, cx + 15, cy + 10, Colore(12, 28, 20), Colore(60, 60, 60))
            SaOnda(dc, 1, cx - 12, cy - 7, 24, 12, 50, Colore(250, 220, 40))
        Case SC_MICROFONO
            SmRett(dc, cx - 5, cy - 12, cx + 5, cy + 2, Colore(70, 70, 80), -1)
            SmCerchio(dc, cx, cy - 12, 5, Colore(70, 70, 80), -1)
            SmLinea(dc, cx - 8, cy - 2, cx - 8, cy + 2, Colore(60, 60, 60), 2)
            SmLinea(dc, cx + 8, cy - 2, cx + 8, cy + 2, Colore(60, 60, 60), 2)
            SmLinea(dc, cx - 8, cy + 3, cx + 8, cy + 3, Colore(60, 60, 60), 2)
            SmLinea(dc, cx, cy + 4, cx, cy + 10, Colore(60, 60, 60), 2)
        Case Else
            SmRett(dc, cx - 11, cy - 11, cx + 11, cy + 11, Colore(40, 40, 45), -1)
            For k As Long = 0 To 4
                SmLinea(dc, cx - 15, cy - 9 + k * 4, cx - 11, cy - 9 + k * 4, Colore(150, 150, 150), 1)
                SmLinea(dc, cx + 11, cy - 9 + k * 4, cx + 15, cy - 9 + k * 4, Colore(150, 150, 150), 1)
            Next
            If tipo = SC_CONV_PAL Then
                SmTesto(dc, cx, cy - 10, "A/D", Colore(230, 230, 230), smFontP, 1)
                SmTesto(dc, cx, cy, "D/A", Colore(230, 230, 230), smFontP, 1)
            Else
                SmTesto(dc, cx, cy - 6, IIf(tipo = SC_PCM1808 OrElse tipo = SC_INMP441 OrElse tipo = SC_NAU7802 OrElse tipo = SC_HX711 OrElse tipo = SC_ADS1015, "A/D", IIf(tipo = SC_4067, "MUX", "D/A")), Colore(230, 230, 230), smFontP, 1)
            End If
    End Select
End Sub

Function SaMouseGiu(ByVal i As Long, ByVal x As Long, ByVal y As Long) As Boolean
    For b As Long = saBtnN - 1 To 0 Step -1
        If saBtnI(b) <> i Then
            Continue For
        End If
        If x >= saBtnR(b).left AndAlso x < saBtnR(b).right AndAlso y >= saBtnR(b).top AndAlso y < saBtnR(b).bottom Then
            Dim c As Long = saBtnC(b)
            If c >= 1 AndAlso c <= 18 Then
                SaOscComando(i, c)
            ElseIf c = 30 Then
                smC(i).opz = smC(i).opz Xor 1
            ElseIf c = 40 Then
                SaEImposta(i, 0, (SaE(i, 0, 0) + 1) Mod 4)
                SaAggiornaDll(i)
            End If
            SimSalvaSchema()
            SimAggiornaVista()
            Return True
        End If
    Next
    Dim cf As Long = SpCampoIn(x, y)
    If cf >= 0 AndAlso spCampoI(cf) = i Then
        SpApriCampo(cf)
        Return True
    End If
    Return False
End Function

Function SaCampoTesto(ByVal i As Long, ByVal k As Long) As String
    Select Case smC(i).tipo
        Case SC_GENERATORE
            Select Case k
                Case 1
                    Return LTrim(Str(smC(i).valore))
                Case 2
                    Return SimNum(SaE(i, 1, smVcc) / 1000, 3)
                Case 3
                    Return SimNum(SaE(i, 2, smVcc \ 2) / 1000, 3)
                Case 4
                    Return LTrim(Str(smC(i).valore2))
            End Select
        Case SC_NAU7802, SC_HX711
            If k = 1 AndAlso SaE(i, 5, 0) <> 0 Then
                Return LTrim(Str(SaE(i, 6, 0)))
            End If
            If k = 1 OrElse k = 2 Then
                Return SimNum(SaE(i, k - 1, 0) / 1000, 3)
            End If
        Case SC_4067
            If k >= 100 AndAlso k < 116 Then
                Return SimNum(SaE(i, k - 100, 0) / 1000, 3)
            End If
        Case SC_MICROFONO
            If k = 1 Then
                Return SimNum(smC(i).valore2 / 1000, 3)
            End If
    End Select
    Return ""
End Function

Sub SaLimita(ByRef v As Double, ByVal minimo As Double, ByVal massimo As Double)
    If v < minimo Then
        v = minimo
    End If
    If v > massimo Then
        v = massimo
    End If
End Sub

Sub SaCampoValore(ByVal i As Long, ByVal k As Long, ByVal v As Double)
    Select Case smC(i).tipo
        Case SC_GENERATORE
            Select Case k
                Case 1
                    SaLimita(v, 1, 1000000)
                    smC(i).valore = CLng(v)
                Case 2
                    SaLimita(v, 0, 2 * smVcc + 1000)
                    SaEImposta(i, 1, CLng(v))
                Case 3
                    SaLimita(v, -smVcc, 2 * smVcc)
                    SaEImposta(i, 2, CLng(v))
                Case 4
                    SaLimita(v, 1, 99)
                    smC(i).valore2 = CLng(v)
            End Select
        Case SC_NAU7802, SC_HX711
            If k = 1 AndAlso SaE(i, 5, 0) <> 0 Then
                SaLimita(v, -1e9, 1e9)
                SaEImposta(i, 6, CLng(v))
            ElseIf k = 1 OrElse k = 2 Then
                SaLimita(v, -2000000, 2000000)
                SaEImposta(i, k - 1, CLng(v))
            End If
        Case SC_4067
            SaLimita(v, -300, smVcc + 300)
            SaEImposta(i, k - 100, CLng(v))
        Case SC_MICROFONO
            SaLimita(v, 1, 2 * smVcc)
            smC(i).valore2 = CLng(v)
    End Select
    SaAggiornaDll(i)
End Sub

Function SaScala(ByVal i As Long, ByVal k As Long) As Double
    Select Case smC(i).tipo
        Case SC_GENERATORE
            Return IIf(k = 2 OrElse k = 3, 1000, 1)
        Case SC_NAU7802, SC_HX711
            Return IIf(k = 1 AndAlso SaE(i, 5, 0) <> 0, 1, 1000)
        Case SC_4067, SC_MICROFONO
            Return 1000
    End Select
    Return 1
End Function

Sub SaCampoApplica(ByVal i As Long, ByVal k As Long, ByRef t As String)
    If Trim(t) = "" Then
        Exit Sub
    End If
    SaCampoValore(i, k, Val(t) * SaScala(i, k))
End Sub

Sub SaCampoRotella(ByVal i As Long, ByVal k As Long, ByVal passi As Long, ByVal fine As Boolean)
    Dim attuale As Double = Val(SostituisciTesto(SaCampoTesto(i, k), ",", ".")) * SaScala(i, k)
    Dim nuovo As Double
    If smC(i).tipo = SC_GENERATORE AndAlso k = 1 Then
        nuovo = attuale * (1.01 ^ (passi * IIf(fine, 1, 10)))
        If CLng(nuovo) = CLng(attuale) Then
            nuovo = attuale + Sgn(passi)
        End If
    ElseIf smC(i).tipo = SC_GENERATORE AndAlso k = 4 Then
        nuovo = attuale + passi * IIf(fine, 1, 5)
    ElseIf (smC(i).tipo = SC_NAU7802 OrElse smC(i).tipo = SC_HX711) AndAlso k = 1 AndAlso SaE(i, 5, 0) <> 0 Then
        nuovo = attuale + passi * IIf(fine, 1, 10)
    ElseIf smC(i).tipo = SC_NAU7802 OrElse smC(i).tipo = SC_HX711 Then
        nuovo = attuale + passi * IIf(fine, 10, 100)
    Else
        nuovo = attuale + passi * IIf(fine, 10, 100)
    End If
    SaCampoValore(i, k, nuovo)
End Sub

Function SaNomePulito(ByRef t As String) As String
    Dim k As Long = InStr(t, " (")
    Return UCase(IIf(k > 0, Left(t, k - 1), t))
End Function

Sub SaCambiaModello(ByVal i As Long, ByVal tipo As Long)
    Dim vecchi() As String
    Dim nv As Long = SimTerminali(smC(i).tipo, vecchi())
    Dim pinV(0 To 15) As Long
    For k As Long = 0 To 15
        pinV(k) = smC(i).pin(k)
        smC(i).pin(k) = -1
    Next
    Dim nuovi() As String
    smC(i).tipo = tipo
    Dim nn As Long = SimTerminali(tipo, nuovi())
    For k As Long = 0 To nn - 1
        For j As Long = 0 To nv - 1
            If SaNomePulito(nuovi(k)) = SaNomePulito(vecchi(j)) Then
                smC(i).pin(k) = pinV(j)
                Exit For
            End If
        Next
    Next
    smC(i).opz = 0
    smC(i).valore = 0
    smC(i).valore2 = 0
    smC(i).tinta = 0
    smC(i).extra = ""
    smC(i).percorsi = ""
    smC(i).idDll = -1
    If SaNuovo(tipo) OrElse tipo = SC_ADS1015 Then
        SaDefault(i)
    Else
        SpDefault(i)
    End If
    SimCollegaBus(i)
End Sub

Sub SaEtichetta(ByRef t As String, ByVal x As Long, ByVal y As Long, ByVal w As Long)
    CreaControllo("STATIC", t, SS_LEFT, x, y + 3, w, 20, -1)
End Sub

Function SaNum(ByVal hWin As HWND, ByVal id As Long, ByVal predef As Double) As Double
    Dim t As String = Trim(SostituisciTesto(TestoControlloIntero(GetDlgItem(hWin, id)), ",", "."))
    If t = "" Then
        Return predef
    End If
    Return Val(t)
End Function

Sub SaPropCrea(ByVal hWin As HWND, ByVal i As Long, ByRef y As Long)
    Dim tipo As Long = smC(i).tipo
    Select Case tipo
        Case SC_GENERATORE
            SpEtichetta(TX("sa.p_forma", "Forma d'onda:"), y)
            SpCombo(hWin, IDC_SA0, 170, y, 222, SaNomeForma(0) & "|" & SaNomeForma(1) & "|" & SaNomeForma(2) & "|" & SaNomeForma(3), SaE(i, 0, 0))
            y += 30
            SpEtichetta(TX("sim.p_freq", "Frequenza (Hz):"), y)
            SpCampoEdit(IDC_SA0 + 1, LTrim(Str(smC(i).valore)), 170, y, 100)
            y += 30
            SpEtichetta(TX("sa.p_vpp", "Ampiezza picco-picco (mV):"), y)
            SpCampoEdit(IDC_SA0 + 2, LTrim(Str(SaE(i, 1, smVcc))), 170, y, 100)
            y += 30
            SpEtichetta(TX("sa.p_offset", "Valore medio (mV):"), y)
            SpCampoEdit(IDC_SA0 + 3, LTrim(Str(SaE(i, 2, smVcc \ 2))), 170, y, 100)
            y += 30
            SpEtichetta(TX("sa.p_duty", "Duty cycle (%), solo quadra:"), y)
            SpCampoEdit(IDC_SA0 + 4, LTrim(Str(smC(i).valore2)), 170, y, 100)
            y += 30
            CreaControllo("STATIC", TX("sa.p_gen_nota", "L'uscita va sul pin collegato e si può scegliere come sorgente negli altri componenti."), SS_LEFT, 16, y, 380, 36, -1)
            y += 40
        Case SC_ADS1015
            SpEtichetta(TX("sim.p_indirizzo", "Indirizzo I2C (hex):"), y)
            SpCombo(hWin, IDC_SPX0, 170, y, 222, "0x48 (ADDR = GND)|0x49 (ADDR = VDD)|0x4A (ADDR = SDA)|0x4B (ADDR = SCL)", (smC(i).valore2 And 3))
            y += 34
            For k As Long = 0 To 3
                SpEtichetta("AIN" & k & " (mV):", y)
                SpCampoEdit(IDC_SPX0 + 1 + k, Str(SaE(i, k, 0)), 170, y, 80)
                SaComboFonte(hWin, IDC_SPX0 + 5 + k, 262, y, 160, i, SaE(i, 4 + k, 0))
                y += 30
            Next
        Case SC_NAU7802, SC_HX711
            If tipo = SC_HX711 Then
                SpEtichetta(TX("sa.p_rate", "Piedino RATE:"), y)
                SpCombo(hWin, IDC_SA0, 170, y, 252, TX("sa.p_rate10", "a GND: 10 campioni al secondo") & "|" & TX("sa.p_rate80", "a VCC: 80 campioni al secondo"), SaE(i, 4, 0))
                y += 30
            Else
                SpEtichetta(TX("sim.p_indirizzo", "Indirizzo I2C (hex):"), y)
                CreaControllo("STATIC", "0x2A", SS_LEFT, 170, y + 3, 100, 20, -1)
                y += 30
            End If
            SpEtichetta(TX("sa.p_modo", "Ingresso A / 1:"), y)
            SpCombo(hWin, IDC_SA0 + 1, 170, y, 252, TX("sa.p_tensione", "tensione differenziale") & "|" & TX("sa.p_cella", "cella di carico (peso)"), SaE(i, 5, 0))
            y += 30
            SpEtichetta(TX("sa.p_mva", "Tensione A / 1 (mV):"), y)
            SpCampoEdit(IDC_SA0 + 2, SimNum(SaE(i, 0, 0) / 1000, 3), 170, y, 80)
            SaComboFonte(hWin, IDC_SA0 + 3, 262, y, 160, i, SaE(i, 2, 0))
            y += 30
            SpEtichetta(TX("sa.p_mvb", "Tensione B / 2 (mV):"), y)
            SpCampoEdit(IDC_SA0 + 4, SimNum(SaE(i, 1, 0) / 1000, 3), 170, y, 80)
            SaComboFonte(hWin, IDC_SA0 + 5, 262, y, 160, i, SaE(i, 3, 0))
            y += 34
            SpEtichetta(TX("sa.p_peso", "Peso sulla cella (g):"), y)
            SpCampoEdit(IDC_SA0 + 6, LTrim(Str(SaE(i, 6, 0))), 170, y, 80)
            y += 30
            SpEtichetta(TX("sa.p_portata", "Portata della cella (g):"), y)
            SpCampoEdit(IDC_SA0 + 7, LTrim(Str(SaE(i, 7, 5000))), 170, y, 80)
            y += 30
            SpEtichetta(TX("sa.p_sens", "Sensibilità (mV/V):"), y)
            SpCampoEdit(IDC_SA0 + 8, SimNum(SaE(i, 8, 1000) / 1000, 3), 170, y, 80)
            y += 30
            SpEtichetta(TX("sa.p_ecc", "Eccitazione del ponte (V):"), y)
            SpCampoEdit(IDC_SA0 + 9, SimNum(SaE(i, 9, smVcc) / 1000, 3), 170, y, 80)
            y += 34
            smPropLarghezza = 440
        Case SC_4067
            smPropLarghezza = 820
            For c As Long = 0 To 15
                Dim cx As Long = 16 + (c \ 8) * 400
                Dim cy As Long = y + (c Mod 8) * 30
                SaEtichetta("C" & c & " (mV):", cx, cy, 70)
                CreaControllo("EDIT", LTrim(Str(SaE(i, c, 0))), ES_AUTOHSCROLL Or WS_TABSTOP, cx + 74, cy, 70, 24, IDC_SA0 + c, WS_EX_CLIENTEDGE)
                SaComboFonte(hWin, IDC_SA0 + 16 + c, cx + 152, cy, 220, i, SaE(i, 16 + c, 0))
            Next
            y += 8 * 30 + 4
        Case SC_MCP4728
            SpEtichetta(TX("sim.p_indirizzo", "Indirizzo I2C (hex):"), y)
            SpCombo(hWin, IDC_SA0, 170, y, 222, "0x60|0x61|0x62|0x63|0x64|0x65|0x66|0x67", (smC(i).valore2 And 7))
            y += 30
            CreaControllo("STATIC", TX("sa.p_ee4728", "Contenuto della EEPROM all'accensione:"), SS_LEFT, 16, y + 3, 380, 20, -1)
            y += 26
            Dim nc(0 To 3) As String = {"A", "B", "C", "D"}
            For c As Long = 0 To 3
                Dim ew As Long = SaE(i, c, 0)
                SaEtichetta(nc(c) & ":", 16, y, 20)
                CreaControllo("EDIT", LTrim(Str(ew And &hFFF)), ES_AUTOHSCROLL Or WS_TABSTOP, 40, y, 60, 24, IDC_SA0 + 1 + c * 3, WS_EX_CLIENTEDGE)
                SpCombo(hWin, IDC_SA0 + 2 + c * 3, 108, y, 150, "Vref = VDD|Vref 2,048 V x1|Vref 2,048 V x2", IIf((ew And &h8000) = 0, 0, IIf((ew And &h1000) <> 0, 2, 1)))
                SpCombo(hWin, IDC_SA0 + 3 + c * 3, 266, y, 130, TX("sa.p_acceso", "acceso") & "|power-down 1k|power-down 100k|power-down 500k", (ew Shr 13) And 3)
                y += 30
            Next
        Case SC_AD5693
            SpEtichetta(TX("sim.p_indirizzo", "Indirizzo I2C (hex):"), y)
            SpCombo(hWin, IDC_SA0, 170, y, 222, "0x4C (A0 = GND)|0x4E (A0 = VDD)", IIf(smC(i).valore2 = &h4E, 1, 0))
            y += 34
        Case SC_DAC08
            SpEtichetta(TX("sa.p_iref", "Corrente di riferimento (uA):"), y)
            SpCampoEdit(IDC_SA0, LTrim(Str(smC(i).valore)), 170, y, 100)
            y += 30
            SpEtichetta(TX("sa.p_rl", "Resistenza di carico (ohm):"), y)
            SpCampoEdit(IDC_SA0 + 1, LTrim(Str(smC(i).valore2)), 170, y, 100)
            y += 30
            CreaControllo("STATIC", TX("sa.p_dac08", "Uscita = Iref x codice / 256 x resistenza. B1 è il bit più significativo."), SS_LEFT, 16, y, 380, 36, -1)
            y += 40
        Case SC_PCM5102, SC_UDA1334, SC_MAX98357, SC_PCM5122
            Select Case tipo
                Case SC_PCM5102
                    SpEtichetta(TX("sa.p_formato", "Formato dei dati:"), y)
                    SpCombo(hWin, IDC_SA0, 170, y, 222, "I2S (FMT a GND)|Left-justified (FMT a VCC)", smC(i).valore And 1)
                    y += 30
                Case SC_UDA1334
                    SpEtichetta(TX("sa.p_formato", "Formato dei dati:"), y)
                    SpCombo(hWin, IDC_SA0, 170, y, 222, "I2S (SF0 = SF1 = GND)|MSB-justified (SF0 = SF1 = VCC)", smC(i).valore And 1)
                    y += 30
                Case SC_MAX98357
                    SpEtichetta(TX("sa.p_versione", "Versione:"), y)
                    SpCombo(hWin, IDC_SA0 + 2, 170, y, 222, "MAX98357A (I2S)|MAX98357B (left-justified)", smC(i).tinta And 1)
                    y += 30
                    SpEtichetta(TX("sa.p_guadagno", "Guadagno (piedino GAIN):"), y)
                    SpCombo(hWin, IDC_SA0, 170, y, 222, "3 dB|6 dB|9 dB|12 dB|15 dB", smC(i).valore Mod 5)
                    y += 30
                    SpEtichetta(TX("sa.p_canale", "Canale riprodotto:"), y)
                    SpCombo(hWin, IDC_SA0 + 1, 170, y, 222, TX("sa.sinistro", "sinistro") & "|" & TX("sa.destro", "destro") & "|(L+R)/2", smC(i).valore2 Mod 3)
                    y += 30
                Case SC_PCM5122
                    SpEtichetta(TX("sim.p_indirizzo", "Indirizzo I2C (hex):"), y)
                    SpCombo(hWin, IDC_SA0 + 1, 170, y, 222, "0x4C|0x4D|0x4E|0x4F", (smC(i).valore2 - &h4C) And 3)
                    y += 30
            End Select
            SpSpunta(hWin, IDC_SA0 + 3, TX("sa.p_casse", "Fai sentire l'uscita sulle casse del PC"), y, CBool((smC(i).opz And 1) <> 0))
            y += 30
        Case SC_PCM1808, SC_INMP441
            If tipo = SC_PCM1808 Then
                SpEtichetta(TX("sa.p_formato", "Formato dei dati:"), y)
                SpCombo(hWin, IDC_SA0, 170, y, 252, "I2S (FMT a GND)|Left-justified (FMT a VCC)", smC(i).valore And 1)
                y += 30
                SpEtichetta(TX("sa.p_sorg_l", "Sorgente canale L:"), y)
                SaComboFonte(hWin, IDC_SA0 + 1, 170, y, 252, i, SaE(i, 0, 0))
                y += 30
                SpEtichetta(TX("sa.p_sorg_r", "Sorgente canale R:"), y)
                SaComboFonte(hWin, IDC_SA0 + 2, 170, y, 252, i, SaE(i, 1, 0))
                y += 30
            Else
                SpEtichetta(TX("sa.p_lr", "Piedino L/R:"), y)
                SpCombo(hWin, IDC_SA0, 170, y, 252, TX("sa.p_lr0", "a GND: canale sinistro") & "|" & TX("sa.p_lr1", "a VDD: canale destro"), smC(i).valore And 1)
                y += 30
                SpEtichetta(TX("sa.p_suono", "Suono che arriva al microfono:"), y)
                SaComboFonte(hWin, IDC_SA0 + 1, 170, y, 252, i, SaE(i, 0, 0))
                y += 30
            End If
            SpEtichetta(TX("sa.p_fondo", "Fondo scala (mV di picco):"), y)
            SpCampoEdit(IDC_SA0 + 3, LTrim(Str(SaE(i, 2, 1000))), 170, y, 80)
            y += 30
            CreaControllo("STATIC", TX("sa.p_ac", "L'ingresso è accoppiato in alternata: il valore medio della sorgente viene tolto."), SS_LEFT, 16, y, 400, 36, -1)
            y += 40
            smPropLarghezza = 440
        Case SC_OSCILLO
            For c As Long = 0 To 1
                SpEtichetta(TX("sa.p_ch", "Ingresso CH") & (c + 1) & ":", y)
                Dim h As HWND = CreaControllo("COMBOBOX", "", CBS_DROPDOWNLIST Or WS_TABSTOP, 170, y, 252, 300, IDC_SA0 + c)
                Dim t As String = TX("sa.p_term", "il piedino CH") & (c + 1) & " " & TX("sa.p_term2", "(collegato al micro)")
                SendMessage(h, CB_ADDSTRING, 0, Cast(LPARAM, StrPtr(t)))
                SendMessage(h, CB_SETITEMDATA, 0, 0)
                Dim cod() As Long
                Dim nomi() As String
                Dim nf As Long = SaFonti(i, cod(), nomi())
                Dim sel As Long = 0
                For k As Long = 0 To nf - 1
                    Dim ix As Long = SendMessage(h, CB_ADDSTRING, 0, Cast(LPARAM, StrPtr(nomi(k))))
                    SendMessage(h, CB_SETITEMDATA, ix, cod(k))
                    If cod(k) = SaE(i, c, 0) Then
                        sel = ix
                    End If
                Next
                SendMessage(h, CB_SETCURSEL, sel, 0)
                y += 30
            Next
            CreaControllo("STATIC", TX("sa.p_osc_nota", "Tempo/div, volt/div, posizione e trigger si regolano con i pulsanti sull'oscilloscopio."), SS_LEFT, 16, y, 400, 36, -1)
            y += 40
            smPropLarghezza = 440
        Case SC_MICROFONO
            SpEtichetta(TX("sa.p_disp", "Ingresso audio del PC:"), y)
            Dim hd As HWND = CreaControllo("COMBOBOX", "", CBS_DROPDOWNLIST Or WS_TABSTOP, 170, y, 282, 300, IDC_SA0)
            Dim tp As String = SaNomeDispositivoMic(-1)
            SendMessage(hd, CB_ADDSTRING, 0, Cast(LPARAM, StrPtr(tp)))
            Dim nd As Long = waveInGetNumDevs()
            For k As Long = 0 To nd - 1
                Dim tn As String = SaNomeDispositivoMic(k)
                SendMessage(hd, CB_ADDSTRING, 0, Cast(LPARAM, StrPtr(tn)))
            Next
            SendMessage(hd, CB_SETCURSEL, IIf(smC(i).valore >= 0 AndAlso smC(i).valore < nd, smC(i).valore + 1, 0), 0)
            y += 30
            SpEtichetta(TX("sa.p_fs_mic", "Fondo scala (mV di picco):"), y)
            SpCampoEdit(IDC_SA0 + 1, LTrim(Str(smC(i).valore2)), 170, y, 80)
            y += 30
            SpEtichetta(TX("sa.p_off_mic", "Tensione a riposo (mV):"), y)
            SpCampoEdit(IDC_SA0 + 2, LTrim(Str(SaE(i, 0, smVcc \ 2))), 170, y, 80)
            y += 30
            CreaControllo("STATIC", TX("sa.p_mic_nota", "Il segnale del PC a fondo scala diventa +/- il fondo scala attorno alla tensione a riposo, come un modulo microfonico con preamplificatore."), SS_LEFT, 16, y, 440, 36, -1)
            y += 40
            smPropLarghezza = 470
    End Select
End Sub

Sub SaPropOk(ByVal hWin As HWND, ByVal i As Long)
    Dim tipo As Long = smC(i).tipo
    Select Case tipo
        Case SC_GENERATORE
            SaEImposta(i, 0, SpSel(hWin, IDC_SA0))
            Dim f As Double = SaNum(hWin, IDC_SA0 + 1, smC(i).valore)
            SaLimita(f, 1, 1000000)
            smC(i).valore = CLng(f)
            Dim v As Double = SaNum(hWin, IDC_SA0 + 2, SaE(i, 1, smVcc))
            SaLimita(v, 0, 2 * smVcc + 1000)
            SaEImposta(i, 1, CLng(v))
            v = SaNum(hWin, IDC_SA0 + 3, SaE(i, 2, smVcc \ 2))
            SaLimita(v, -smVcc, 2 * smVcc)
            SaEImposta(i, 2, CLng(v))
            v = SaNum(hWin, IDC_SA0 + 4, smC(i).valore2)
            SaLimita(v, 1, 99)
            smC(i).valore2 = CLng(v)
        Case SC_ADS1015
            smC(i).valore2 = &h48 + SpSel(hWin, IDC_SPX0)
            For k As Long = 0 To 3
                Dim mv As Double = SaNum(hWin, IDC_SPX0 + 1 + k, 0)
                SaLimita(mv, -300, smVcc + 300)
                SaEImposta(i, k, CLng(mv))
                SaEImposta(i, 4 + k, SaLeggiFonte(hWin, IDC_SPX0 + 5 + k))
            Next
        Case SC_NAU7802, SC_HX711
            If tipo = SC_HX711 Then
                SaEImposta(i, 4, SpSel(hWin, IDC_SA0))
            End If
            SaEImposta(i, 5, SpSel(hWin, IDC_SA0 + 1))
            SaEImposta(i, 0, CLng(SaNum(hWin, IDC_SA0 + 2, 0) * 1000))
            SaEImposta(i, 2, SaLeggiFonte(hWin, IDC_SA0 + 3))
            SaEImposta(i, 1, CLng(SaNum(hWin, IDC_SA0 + 4, 0) * 1000))
            SaEImposta(i, 3, SaLeggiFonte(hWin, IDC_SA0 + 5))
            SaEImposta(i, 6, CLng(SaNum(hWin, IDC_SA0 + 6, 0)))
            Dim p As Double = SaNum(hWin, IDC_SA0 + 7, 5000)
            SaLimita(p, 1, 1e9)
            SaEImposta(i, 7, CLng(p))
            SaEImposta(i, 8, CLng(SaNum(hWin, IDC_SA0 + 8, 1) * 1000))
            SaEImposta(i, 9, CLng(SaNum(hWin, IDC_SA0 + 9, smVcc / 1000) * 1000))
        Case SC_4067
            For c As Long = 0 To 15
                Dim mv As Double = SaNum(hWin, IDC_SA0 + c, 0)
                SaLimita(mv, -300, smVcc + 300)
                SaEImposta(i, c, CLng(mv))
                SaEImposta(i, 16 + c, SaLeggiFonte(hWin, IDC_SA0 + 16 + c))
            Next
        Case SC_MCP4728
            smC(i).valore2 = SpSel(hWin, IDC_SA0)
            For c As Long = 0 To 3
                Dim cod As Double = SaNum(hWin, IDC_SA0 + 1 + c * 3, 0)
                SaLimita(cod, 0, 4095)
                Dim r As Long = SpSel(hWin, IDC_SA0 + 2 + c * 3)
                Dim ew As Long = CLng(cod) Or IIf(r > 0, &h8000, 0) Or IIf(r = 2, &h1000, 0) Or ((SpSel(hWin, IDC_SA0 + 3 + c * 3) And 3) Shl 13)
                SaEImposta(i, c, ew)
            Next
        Case SC_AD5693
            smC(i).valore2 = IIf(SpSel(hWin, IDC_SA0) = 1, &h4E, &h4C)
        Case SC_DAC08
            Dim ir As Double = SaNum(hWin, IDC_SA0, 2000)
            SaLimita(ir, 1, 5000)
            smC(i).valore = CLng(ir)
            Dim rl As Double = SaNum(hWin, IDC_SA0 + 1, 1000)
            SaLimita(rl, 1, 1000000)
            smC(i).valore2 = CLng(rl)
        Case SC_PCM5102, SC_UDA1334, SC_MAX98357, SC_PCM5122
            Select Case tipo
                Case SC_PCM5102, SC_UDA1334
                    smC(i).valore = SpSel(hWin, IDC_SA0)
                Case SC_MAX98357
                    smC(i).tinta = SpSel(hWin, IDC_SA0 + 2)
                    smC(i).valore = SpSel(hWin, IDC_SA0)
                    smC(i).valore2 = SpSel(hWin, IDC_SA0 + 1)
                Case SC_PCM5122
                    smC(i).valore2 = &h4C + SpSel(hWin, IDC_SA0 + 1)
            End Select
            smC(i).opz = IIf(SpSpuntato(hWin, IDC_SA0 + 3), 1, 0)
        Case SC_PCM1808, SC_INMP441
            smC(i).valore = SpSel(hWin, IDC_SA0)
            SaEImposta(i, 0, SaLeggiFonte(hWin, IDC_SA0 + 1))
            SaEImposta(i, 1, IIf(tipo = SC_PCM1808, SaLeggiFonte(hWin, IDC_SA0 + 2), 0))
            Dim fs As Double = SaNum(hWin, IDC_SA0 + 3, 1000)
            SaLimita(fs, 1, 20000)
            SaEImposta(i, 2, CLng(fs))
        Case SC_OSCILLO
            For c As Long = 0 To 1
                SaEImposta(i, c, SaLeggiFonte(hWin, IDC_SA0 + c))
            Next
        Case SC_MICROFONO
            smC(i).valore = SpSel(hWin, IDC_SA0) - 1
            Dim a As Double = SaNum(hWin, IDC_SA0 + 1, 1000)
            SaLimita(a, 1, 2 * smVcc)
            smC(i).valore2 = CLng(a)
            Dim o As Double = SaNum(hWin, IDC_SA0 + 2, smVcc \ 2)
            SaLimita(o, -smVcc, 2 * smVcc)
            SaEImposta(i, 0, CLng(o))
    End Select
End Sub

Sub SaOutChiudi()
    If saOutH <> NULL Then
        waveOutReset(saOutH)
        For k As Long = 0 To 15
            waveOutUnprepareHeader(saOutH, @saOutHdr(k), SizeOf(WAVEHDR))
        Next
        waveOutClose(saOutH)
        saOutH = NULL
    End If
    saOutHz = 0
    saOutAccN = 0
End Sub

Function SaOutApri(ByVal hz As Long) As Boolean
    Dim fmt As WAVEFORMATEX
    fmt.wFormatTag = WAVE_FORMAT_PCM
    fmt.nChannels = 2
    fmt.nSamplesPerSec = hz
    fmt.wBitsPerSample = 16
    fmt.nBlockAlign = 4
    fmt.nAvgBytesPerSec = hz * 4
    fmt.cbSize = 0
    Dim r As MMRESULT = waveOutOpen(@saOutH, WAVE_MAPPER, @fmt, 0, 0, CALLBACK_NULL)
    If r <> MMSYSERR_NOERROR Then
        saOutH = NULL
        saOutErrore = TX("sa.out_no", "Windows non apre l'uscita audio a") & " " & hz & " Hz (" & TX("sa.errore", "errore") & " " & r & ")"
        Return False
    End If
    For k As Long = 0 To 15
        saOutHdr(k).lpData = Cast(LPSTR, @saOutDati(k, 0))
        saOutHdr(k).dwBufferLength = 4096
        saOutHdr(k).dwFlags = 0
        saOutHdr(k).dwLoops = 0
        waveOutPrepareHeader(saOutH, @saOutHdr(k), SizeOf(WAVEHDR))
    Next
    saOutHz = hz
    saOutErrore = ""
    Return True
End Function

Sub SaOutInvia()
    For k As Long = 0 To 15
        If (saOutHdr(k).dwFlags And WHDR_INQUEUE) = 0 Then
            For j As Long = 0 To 2047
                saOutDati(k, j) = saOutAcc(j)
            Next
            waveOutWrite(saOutH, @saOutHdr(k), SizeOf(WAVEHDR))
            Exit Sub
        End If
    Next
    saOutPersi += 1
End Sub

Sub SaAudioPompa()
    If smH = NULL OrElse rsfParteAudio = 0 Then
        Exit Sub
    End If
    Dim c As Long = -1
    For i As Long = 0 To smCN - 1
        If SaDacI2s(smC(i).tipo) AndAlso (smC(i).opz And 1) <> 0 AndAlso smC(i).idDll >= 0 Then
            c = i
            Exit For
        End If
    Next
    If c < 0 Then
        SaOutChiudi()
        saOutComp = -1
        saOutErrore = ""
        Exit Sub
    End If
    saOutComp = c
    Dim hz As Long = 0
    If rsfParteDati(smH, smC(c).idDll, @saInfo(0), 128) >= 64 Then
        hz = SaL(@saInfo(0), 0)
    End If
    Do
        Dim nf As Long = rsfParteAudio(smH, smC(c).idDll, @saTmp(0), 8192)
        If nf <= 0 Then
            Exit Do
        End If
        If hz < 4000 OrElse hz > 200000 Then
            Continue Do
        End If
        If saOutH = NULL OrElse saOutHz <> hz Then
            SaOutChiudi()
            If SaOutApri(hz) = False Then
                Exit Sub
            End If
        End If
        For k As Long = 0 To nf - 1
            saOutAcc(saOutAccN * 2) = saTmp(k * 2)
            saOutAcc(saOutAccN * 2 + 1) = saTmp(k * 2 + 1)
            saOutAccN += 1
            If saOutAccN = 1024 Then
                SaOutInvia()
                saOutAccN = 0
            End If
        Next
    Loop
End Sub

Sub SaMicChiudi()
    If saMicH <> NULL Then
        waveInStop(saMicH)
        waveInReset(saMicH)
        For k As Long = 0 To 7
            waveInUnprepareHeader(saMicH, @saMicHdr(k), SizeOf(WAVEHDR))
        Next
        waveInClose(saMicH)
        saMicH = NULL
    End If
    saMicDev = -99
End Sub

Function SaMicApri(ByVal dev As Long) As Boolean
    Dim fmt As WAVEFORMATEX
    fmt.wFormatTag = WAVE_FORMAT_PCM
    fmt.nChannels = 1
    fmt.nSamplesPerSec = SA_MIC_HZ
    fmt.wBitsPerSample = 16
    fmt.nBlockAlign = 2
    fmt.nAvgBytesPerSec = SA_MIC_HZ * 2
    fmt.cbSize = 0
    saMicDev = dev
    Dim r As MMRESULT = waveInOpen(@saMicH, IIf(dev < 0, WAVE_MAPPER, dev), @fmt, 0, 0, CALLBACK_NULL)
    If r <> MMSYSERR_NOERROR Then
        saMicH = NULL
        saMicFallito = True
        saMicErrore = TX("sa.mic_no", "Windows non apre l'ingresso audio scelto") & " (" & TX("sa.errore", "errore") & " " & r & ")"
        Return False
    End If
    For k As Long = 0 To 7
        saMicHdr(k).lpData = Cast(LPSTR, @saMicDati(k, 0))
        saMicHdr(k).dwBufferLength = 4096
        saMicHdr(k).dwFlags = 0
        saMicHdr(k).dwBytesRecorded = 0
        waveInPrepareHeader(saMicH, @saMicHdr(k), SizeOf(WAVEHDR))
        waveInAddBuffer(saMicH, @saMicHdr(k), SizeOf(WAVEHDR))
    Next
    saMicProssimo = 0
    waveInStart(saMicH)
    saMicFallito = False
    saMicErrore = ""
    Return True
End Function

Sub SaMicPompa()
    If smH = NULL OrElse rsfParteCarica = 0 Then
        Exit Sub
    End If
    Dim m As Long = -1
    For i As Long = 0 To smCN - 1
        If smC(i).tipo = SC_MICROFONO AndAlso smC(i).idDll >= 0 Then
            m = i
            Exit For
        End If
    Next
    If m < 0 Then
        SaMicChiudi()
        saMicFallito = False
        saMicErrore = ""
        Exit Sub
    End If
    Dim dev As Long = smC(m).valore
    If saMicH = NULL OrElse saMicDev <> dev Then
        If saMicFallito AndAlso saMicDev = dev Then
            Exit Sub
        End If
        SaMicChiudi()
        If SaMicApri(dev) = False Then
            Exit Sub
        End If
    End If
    For giro As Long = 0 To 7
        Dim k As Long = saMicProssimo
        If (saMicHdr(k).dwFlags And WHDR_DONE) = 0 Then
            Exit For
        End If
        Dim nb As Long = saMicHdr(k).dwBytesRecorded
        If nb > 0 Then
            For j As Long = 0 To smCN - 1
                If smC(j).tipo = SC_MICROFONO AndAlso smC(j).idDll >= 0 AndAlso smC(j).valore = dev Then
                    rsfParteCarica(smH, smC(j).idDll, Cast(UByte Ptr, saMicHdr(k).lpData), nb)
                End If
            Next
        End If
        saMicHdr(k).dwBytesRecorded = 0
        waveInAddBuffer(saMicH, @saMicHdr(k), SizeOf(WAVEHDR))
        saMicProssimo = (k + 1) Mod 8
    Next
End Sub

Sub SaChiudiAudio()
    SaOutChiudi()
    SaMicChiudi()
    saOutComp = -1
    saOutErrore = ""
    saMicFallito = False
    saMicErrore = ""
    For o As Long = 0 To 7
        saFrN(o) = 0
    Next
End Sub
