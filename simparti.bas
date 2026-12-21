Dim Shared spPix(0 To 480 * 320 - 1) As ULong
Dim Shared spRot(0 To 480 * 320 - 1) As ULong
Dim Shared spBufEe(0 To 65600) As UByte
Dim Shared spToccoX0 As Long
Dim Shared spToccoY0 As Long
Dim Shared spCampiN As Long
Dim Shared spCampoI(0 To 63) As Long
Dim Shared spCampoK(0 To 63) As Long
Dim Shared spCampoR(0 To 63) As RECT
Dim Shared hSpEdit As HWND
Dim Shared spEditCampo As Long = -1
Dim Shared spEditVecchia As WNDPROC
Dim Shared spDragI As Long
Dim Shared spDragK As Long
Dim Shared spDragV0 As Long
Dim Shared spDragM0 As Long
Dim Shared spDragBase As String
Dim Shared spDragMosso As Boolean
Dim Shared spAuto() As String
Dim Shared spBandFatta(0 To 95) As Boolean
Dim Shared spMx0 As Double
Dim Shared spMy0 As Double
Dim Shared spMx1 As Double
Dim Shared spMy1 As Double
Dim Shared spPk As Double
Dim Shared spPox As Double
Dim Shared spPoy As Double
Dim Shared spPh As Double
Dim Shared spPdfCorpo As String
Dim Shared spPdfUsati As Long
Dim Shared spPdfImm() As String
Dim Shared spPdfImmN As Long
Dim Shared spClasseAnte As ZString * 32 = "RatioSimPdfAnte"
Dim Shared spClassePdf As ZString * 32 = "RatioSimPdf"
Dim Shared spClasseTesto As ZString * 32 = "RatioSimTesto"

Sub SpCaricaDll(ByVal modulo As HMODULE)
    rsfAdcPin = Cast(TRsHII, GetProcAddress(modulo, "rs_adc_pin"))
    rsfPartePixel = Cast(TRsPixel, GetProcAddress(modulo, "rs_parte_pixel"))
    rsfParteCarica = Cast(TRsCarica, GetProcAddress(modulo, "rs_parte_carica"))
    SaCaricaDll(modulo)
End Sub

Function SpNuovo(ByVal tipo As Long) As Boolean
    Return tipo >= SC_TFT_SPI AndAlso tipo <= SC_ULTIMO
End Function

Function SpCampo(ByRef t As String, ByVal n As Long, ByVal predef As Long) As Long
    Dim resto As String = t & ","
    For k As Long = 0 To n
        Dim p As Long = InStr(resto, ",")
        If p = 0 Then
            Return predef
        End If
        If k = n Then
            Dim v As String = Trim(Left(resto, p - 1))
            If v = "" Then
                Return predef
            End If
            Return ValInt(v)
        End If
        resto = Mid(resto, p + 1)
    Next
    Return predef
End Function

Function SpImpostaCampo(ByRef t As String, ByVal n As Long, ByVal v As Long) As String
    Dim parti(0 To 31) As String
    Dim resto As String = t & ","
    Dim np As Long = 0
    Do While resto <> "" AndAlso np < 32
        Dim p As Long = InStr(resto, ",")
        parti(np) = Left(resto, p - 1)
        np += 1
        resto = Mid(resto, p + 1)
    Loop
    If n >= np Then
        np = n + 1
    End If
    parti(n) = LTrim(Str(v))
    Dim r As String
    For k As Long = 0 To np - 1
        r &= IIf(k > 0, ",", "") & parti(k)
    Next
    Return r
End Function

Function SpModelloTft(ByVal i As Long) As Long
    If smC(i).tipo = SC_TFT_PAR Then
        Select Case smC(i).valore
            Case 1
                Return 6
            Case 2
                Return 7
        End Select
        Return 0
    End If
    Return smC(i).valore
End Function

Sub SpMisureTft(ByVal i As Long, ByRef w As Long, ByRef h As Long)
    Select Case SpModelloTft(i)
        Case 0, 5
            w = 240
            h = 320
        Case 1, 2
            w = 128
            h = 160
        Case 3
            w = 128
            h = 128
        Case 4
            w = 240
            h = 240
        Case Else
            w = 320
            h = 480
    End Select
End Sub

Sub SpVistaTft(ByVal i As Long, ByRef vw As Long, ByRef vh As Long, ByRef zoom As Double)
    Dim w As Long
    Dim h As Long
    SpMisureTft(i, w, h)
    If (smC(i).valore2 And 1) <> 0 Then
        vw = h
        vh = w
    Else
        vw = w
        vh = h
    End If
    Select Case smC(i).tinta
        Case 1
            zoom = 0.5
        Case 2
            zoom = 0.75
        Case 3
            zoom = 1
        Case Else
            zoom = IIf(vw > 400 OrElse vh > 400, 0.75, 1)
    End Select
End Sub

Sub SpDefault(ByVal i As Long)
    Select Case smC(i).tipo
        Case SC_TFT_SPI
            smC(i).valore = 0
            smC(i).valore2 = 0
        Case SC_TFT_PAR
            smC(i).valore = 1
            smC(i).valore2 = 1
            smC(i).extra = "1,300,300,400,102,920,102,920,2"
        Case SC_ADS1115
            smC(i).valore2 = &h48
            smC(i).extra = "1000,0,0,0,0,0,0,0"
        Case SC_MCP4725
            smC(i).valore2 = &h60
            smC(i).valore = 0
        Case SC_DS18B20
            smC(i).valore = 2500
            smC(i).valore2 = (CLng(Timer() * 1000) And &hFFFFFF) Or &h100000
        Case SC_EEPROM
            smC(i).valore = 8
            smC(i).valore2 = &h50
            Dim m As Long = 0
            For k As Long = 0 To smCN - 1
                If k <> i AndAlso smC(k).tipo = SC_EEPROM AndAlso smC(k).tinta > m Then
                    m = smC(k).tinta
                End If
            Next
            smC(i).tinta = m + 1
        Case Else
            SaDefault(i)
    End Select
End Sub

Function SpNomeTipo(ByVal tipo As Long) As String
    Select Case tipo
        Case SC_TFT_SPI
            Return TX("sim.c_tft_spi", "Display TFT a colori (SPI)")
        Case SC_TFT_PAR
            Return TX("sim.c_tft_par", "Shield TFT parallelo con touch (MCUFRIEND)")
        Case SC_ADS1115
            Return TX("sim.c_ads1115", "ADS1115 (convertitore A/D a 16 bit, I2C)")
        Case SC_MCP4725
            Return TX("sim.c_mcp4725", "MCP4725 (convertitore D/A a 12 bit, I2C)")
        Case SC_DS18B20
            Return TX("sim.c_ds18b20", "DS18B20 (sensore di temperatura 1-Wire)")
        Case SC_EEPROM
            Return TX("sim.c_eeprom", "EEPROM I2C 24LCxx")
        Case Else
            Return SaNomeTipo(tipo)
    End Select
    Return "?"
End Function

Function SpNomeBreve(ByVal tipo As Long) As String
    Select Case tipo
        Case SC_TFT_SPI
            Return "TFT SPI"
        Case SC_TFT_PAR
            Return TX("sim.i_tft_par", "TFT shield")
        Case SC_ADS1115
            Return "ADS1115"
        Case SC_MCP4725
            Return "MCP4725"
        Case SC_DS18B20
            Return "DS18B20"
        Case SC_EEPROM
            Return "24LCxx"
        Case Else
            Return SaNomeBreve(tipo)
    End Select
    Return ""
End Function

Function SpTerminali(ByVal tipo As Long) As String
    Select Case tipo
        Case SC_TFT_SPI
            Return "CS,DC (RS),RST,MOSI (SDA),SCK,MISO"
        Case SC_TFT_PAR
            Return "LCD_RD,LCD_WR,LCD_RS,LCD_CS,LCD_RST,LCD_D0,LCD_D1,LCD_D2,LCD_D3,LCD_D4,LCD_D5,LCD_D6,LCD_D7"
        Case SC_ADS1115
            Return "SDA,SCL,ALERT/RDY"
        Case SC_MCP4725
            Return "SDA,SCL,VOUT"
        Case SC_DS18B20
            Return "DQ"
        Case SC_EEPROM
            Return "SDA,SCL,WP"
        Case Else
            Return SaTerminali(tipo)
    End Select
    Return ""
End Function

Function SpDimensioni(ByVal i As Long, ByRef w As Long, ByRef h As Long) As Boolean
    Select Case smC(i).tipo
        Case SC_TFT_SPI, SC_TFT_PAR
            Dim vw As Long
            Dim vh As Long
            Dim z As Double
            SpVistaTft(i, vw, vh, z)
            w = CLng(vw * z) + 20 + 70
            h = CLng(vh * z) + 36
            Return True
        Case SC_ADS1115, SC_ADS1015
            w = 330
            h = 112
            Return True
        Case SC_MCP4725
            w = 230
            h = 74
            Return True
        Case SC_DS18B20
            w = 170
            h = 74
            Return True
        Case SC_EEPROM
            w = 270
            h = 74
            Return True
        Case Else
            Return SaDimensioni(i, w, h)
    End Select
    Return False
End Function

Function SpNumero(ByVal v As Double, ByVal dec As Long) As String
    Return SimNum(v, dec)
End Function

Sub SpAreaTft(ByVal i As Long, ByRef x0 As Long, ByRef y0 As Long, ByRef dw As Long, ByRef dh As Long, ByRef z As Double)
    Dim vw As Long
    Dim vh As Long
    SpVistaTft(i, vw, vh, z)
    dw = CLng(vw * z)
    dh = CLng(vh * z)
    x0 = smC(i).x + 10 + IIf(SimLatoComp(i) > 0, 70, 0)
    y0 = smC(i).y + 26
End Sub

Sub SpDisegnaTft(ByVal dc As HDC, ByVal i As Long)
    Dim x0 As Long
    Dim y0 As Long
    Dim dw As Long
    Dim dh As Long
    Dim z As Double
    SpAreaTft(i, x0, y0, dw, dh, z)
    SmRett(dc, x0 - 3, y0 - 3, x0 + dw + 3, y0 + dh + 3, Colore(25, 25, 28), Colore(60, 60, 60))
    If smH = NULL OrElse smC(i).idDll < 0 OrElse rsfPartePixel = 0 Then
        SmRett(dc, x0, y0, x0 + dw, y0 + dh, Colore(0, 0, 0), -1)
        Exit Sub
    End If
    Dim r As Long = rsfPartePixel(smH, smC(i).idDll, @spPix(0), 480 * 320)
    Dim w As Long = r And &hFFFF
    Dim h As Long = (r Shr 16) And &hFFFF
    If w <= 0 OrElse h <= 0 OrElse w * h > 480 * 320 Then
        Exit Sub
    End If
    Dim rot As Long = smC(i).valore2 And 3
    Dim ow As Long = IIf((rot And 1) <> 0, h, w)
    Dim oh As Long = IIf((rot And 1) <> 0, w, h)
    For yo As Long = 0 To oh - 1
        Dim baseO As Long = yo * ow
        For xo As Long = 0 To ow - 1
            Dim xs As Long
            Dim ys As Long
            Select Case rot
                Case 1
                    xs = w - 1 - yo
                    ys = xo
                Case 2
                    xs = w - 1 - xo
                    ys = h - 1 - yo
                Case 3
                    xs = yo
                    ys = h - 1 - xo
                Case Else
                    xs = xo
                    ys = yo
            End Select
            spRot(baseO + xo) = spPix(ys * w + xs)
        Next
    Next
    Dim bmi As BITMAPINFO
    bmi.bmiHeader.biSize = SizeOf(BITMAPINFOHEADER)
    bmi.bmiHeader.biWidth = ow
    bmi.bmiHeader.biHeight = -oh
    bmi.bmiHeader.biPlanes = 1
    bmi.bmiHeader.biBitCount = 32
    bmi.bmiHeader.biCompression = BI_RGB
    If spPdf <> 0 Then
        SpPdfImmagine(x0, y0, dw, dh, ow, oh, @spRot(0))
        Exit Sub
    End If
    SetStretchBltMode(dc, IIf(z < 1, HALFTONE, COLORONCOLOR))
    SetBrushOrgEx(dc, 0, 0, NULL)
    StretchDIBits(dc, x0, y0, dw, dh, 0, 0, ow, oh, @spRot(0), @bmi, DIB_RGB_COLORS, SRCCOPY)
End Sub

Function SpMv(ByVal p As UByte Ptr) As Long
    Return CLng(p[0]) Or (CLng(p[1]) Shl 8) Or (CLng(p[2]) Shl 16) Or (CLng(p[3]) Shl 24)
End Function

Sub SpDisegna(ByVal dc As HDC, ByVal i As Long, ByVal x As Long, ByVal y As Long, ByVal w As Long, ByVal h As Long)
    Dim xt As Long = x + 10 + IIf(SimLatoComp(i) > 0, 62, 0)
    Dim xd As Long = x + w - 10 - IIf(SimLatoComp(i) < 0, 62, 0)
    Dim nero As Long = Colore(40, 40, 40)
    Dim grigio As Long = Colore(110, 110, 110)
    Dim n As Long = 0
    If smH <> NULL AndAlso smC(i).idDll >= 0 AndAlso smC(i).tipo <> SC_TFT_SPI AndAlso smC(i).tipo <> SC_TFT_PAR Then
        If SaNuovo(smC(i).tipo) = False Then
            n = rsfParteDati(smH, smC(i).idDll, @smBuf(0), SM_BUF)
        End If
    End If
    Select Case smC(i).tipo
        Case SC_TFT_SPI, SC_TFT_PAR
            SpDisegnaTft(dc, i)
            If smC(i).tipo = SC_TFT_PAR AndAlso SpCampo(smC(i).extra, 0, 1) > 0 Then
                SmTesto(dc, x + w - 6, y + 1, TX("sim.touch", "touch: tieni premuto il mouse"), grigio, smFontP, 2)
            End If
        Case SC_ADS1115, SC_ADS1015
            SmTesto(dc, x + w - 6, y + 1, "0x" & Hex(smC(i).valore2 And &h7F, 2), grigio, smFontP, 2)
            Dim cfg As Long = 0
            Dim conv As Long = 0
            If n >= 32 Then
                cfg = smBuf(2) Or (CLng(smBuf(3)) Shl 8)
                conv = CShort(smBuf(0) Or (CLng(smBuf(1)) Shl 8))
            End If
            For k As Long = 0 To 3
                Dim mv As Long = SpCampo(smC(i).extra, k, 0)
                If n >= 32 Then
                    mv = SpMv(@smBuf(8 + k * 4))
                End If
                Dim dalDac As Boolean = CBool(SpCampo(smC(i).extra, 4 + k, 0) >= 8)
                Dim yk As Long = y + 21 + k * 16
                SmTesto(dc, xt, yk + 1, "AIN" & k, nero, smFontP, 0)
                SmRett(dc, xt + 34, yk, xt + 104, yk + 15, IIf(dalDac, Colore(235, 235, 235), Colore(255, 255, 255)), Colore(150, 150, 150))
                SmTesto(dc, xt + 100, yk + 1, SpNumero(mv / 1000, 3) & " V", IIf(dalDac, grigio, nero), smFontP, 2)
                If dalDac Then
                    SmTesto(dc, xt + 110, yk + 1, SaFonteNome(SpCampo(smC(i).extra, 4 + k, 0)), grigio, smFontP, 0)
                End If
                SpRegistraCampo(i, k, xt + 34, yk, xt + 104, yk + 15)
            Next
            Static fs(0 To 7) As Double = {6.144, 4.096, 2.048, 1.024, 0.512, 0.256, 0.256, 0.256}
            Dim pga As Long = (cfg Shr 9) And 7
            Dim mux As Long = (cfg Shr 12) And 7
            Dim nomiMux(0 To 7) As String = {"AIN0-AIN1", "AIN0-AIN3", "AIN1-AIN3", "AIN2-AIN3", "AIN0", "AIN1", "AIN2", "AIN3"}
            If smC(i).tipo = SC_ADS1015 Then
                conv = conv \ 16
                SmTesto(dc, xt, y + 22 + 4 * 16 + 4, TX("sim.ultima", "Ultima lettura") & " " & nomiMux(mux) & ": " & conv & "  = " & _
                        SpNumero(conv * fs(pga) / 2048, 4) & " V", Colore(0, 90, 160), smFontP, 0)
            Else
                SmTesto(dc, xt, y + 22 + 4 * 16 + 4, TX("sim.ultima", "Ultima lettura") & " " & nomiMux(mux) & ": " & conv & "  = " & _
                        SpNumero(conv * fs(pga) / 32768, 4) & " V", Colore(0, 90, 160), smFontP, 0)
            End If
        Case SC_MCP4725
            SmTesto(dc, x + w - 6, y + 1, "0x" & Hex(smC(i).valore2 And &h7F, 2), grigio, smFontP, 2)
            Dim codice As Long = 0
            Dim ee As Long = smC(i).valore
            Dim mvOut As Long = 0
            If n >= 12 Then
                codice = smBuf(0) Or (CLng(smBuf(1)) Shl 8)
                ee = smBuf(2) Or (CLng(smBuf(3)) Shl 8)
                mvOut = SpMv(@smBuf(8))
            End If
            SmTesto(dc, xt, y + 24, "VOUT " & SpNumero(mvOut / 1000, 3) & " V", Colore(0, 90, 160), smFontB, 0)
            SmTesto(dc, xt, y + 44, TX("sim.codice", "Codice") & " " & codice & "   EEPROM " & ee, nero, smFontP, 0)
        Case SC_DS18B20
            Dim tc As Double = smC(i).valore / 100
            SmRett(dc, xt, y + 24, xt + 16, y + 46, Colore(30, 30, 30), -1)
            SmCerchio(dc, xt + 8, y + 26, 8, Colore(30, 30, 30), -1)
            SmTesto(dc, xt + 26, y + 24, SpNumero(tc, 2) & " " & Chr(176) & "C", Colore(0, 90, 160), smFontB, 0)
            Dim xb As Long = xt + 26
            SmRett(dc, xb, y + 48, xb + 26, y + 66, Colore(235, 235, 235), Colore(120, 120, 120))
            SmTesto(dc, xb + 13, y + 49, "-", nero, smFontB, 1)
            SmRett(dc, xb + 32, y + 48, xb + 58, y + 66, Colore(235, 235, 235), Colore(120, 120, 120))
            SmTesto(dc, xb + 45, y + 49, "+", nero, smFontB, 1)
        Case SC_EEPROM
            Dim nomi(0 To 9) As String = {"24C01", "24C02", "24C04", "24C08", "24C16", "24C32", "24C64", "24C128", "24LC256", "24LC512"}
            Dim km As Long = smC(i).valore
            If km < 0 OrElse km > 9 Then
                km = 8
            End If
            SmTesto(dc, x + w - 6, y + 1, "0x" & Hex(smC(i).valore2 And &h7F, 2), grigio, smFontP, 2)
            SmTesto(dc, xt, y + 22, nomi(km) & "  (" & (128 Shl km) & " byte)", nero, smFontP, 0)
            Dim riga As String = ""
            If smH <> NULL AndAlso smC(i).idDll >= 0 Then
                Dim ne As Long = rsfParteDati(smH, smC(i).idDll, @spBufEe(0), 65600)
                If ne > 8 Then
                    For k As Long = 0 To 11
                        If 8 + k < ne Then
                            riga &= Hex(spBufEe(8 + k), 2) & " "
                        End If
                    Next
                End If
            End If
            SmTesto(dc, xt, y + 40, riga, Colore(0, 90, 160), smFontP, 0)
        Case Else
            SaDisegna(dc, i, x, y, w, h)
    End Select
End Sub

Sub SpIcona(ByVal dc As HDC, ByVal tipo As Long, ByVal cx As Long, ByVal cy As Long)
    Select Case tipo
        Case SC_TFT_SPI, SC_TFT_PAR
            SmRett(dc, cx - 14, cy - 11, cx + 14, cy + 10, Colore(20, 20, 30), Colore(60, 60, 60))
            SmRett(dc, cx - 11, cy - 8, cx - 1, cy - 1, Colore(230, 40, 40), -1)
            SmRett(dc, cx + 1, cy - 8, cx + 11, cy - 1, Colore(40, 190, 60), -1)
            SmRett(dc, cx - 11, cy + 1, cx + 11, cy + 7, Colore(50, 100, 240), -1)
            If tipo = SC_TFT_PAR Then
                SmCerchio(dc, cx + 9, cy + 9, 4, Colore(250, 250, 250), Colore(60, 60, 60))
            End If
        Case SC_ADS1115, SC_MCP4725
            SmRett(dc, cx - 9, cy - 11, cx + 9, cy + 11, Colore(40, 40, 45), -1)
            For k As Long = 0 To 4
                SmLinea(dc, cx - 13, cy - 9 + k * 4, cx - 9, cy - 9 + k * 4, Colore(150, 150, 150), 1)
                SmLinea(dc, cx + 9, cy - 9 + k * 4, cx + 13, cy - 9 + k * 4, Colore(150, 150, 150), 1)
            Next
            SmTesto(dc, cx, cy - 6, IIf(tipo = SC_ADS1115, "A/D", "D/A"), Colore(230, 230, 230), smFontP, 1)
        Case SC_DS18B20
            SmRett(dc, cx - 6, cy - 6, cx + 6, cy + 4, Colore(30, 30, 30), -1)
            SmCerchio(dc, cx, cy - 6, 6, Colore(30, 30, 30), -1)
            For k As Long = -1 To 1
                SmLinea(dc, cx + k * 4, cy + 4, cx + k * 4, cy + 12, Colore(150, 150, 150), 1)
            Next
        Case SC_EEPROM
            SmRett(dc, cx - 8, cy - 10, cx + 8, cy + 10, Colore(40, 40, 45), -1)
            For k As Long = 0 To 3
                SmLinea(dc, cx - 12, cy - 7 + k * 5, cx - 8, cy - 7 + k * 5, Colore(150, 150, 150), 1)
                SmLinea(dc, cx + 8, cy - 7 + k * 5, cx + 12, cy - 7 + k * 5, Colore(150, 150, 150), 1)
            Next
        Case Else
            SaIcona(dc, tipo, cx, cy)
    End Select
End Sub

Function SpPinAlias(ByRef nome As String) As Long
    For p As Long = 0 To SM_NPIN - 1
        If smAlias(p) = nome Then
            Return p
        End If
    Next
    Return -1
End Function

Sub SpCollegaBus(ByVal i As Long)
    Select Case smC(i).tipo
        Case SC_ADS1115, SC_MCP4725, SC_EEPROM
            If smC(i).pin(0) < 0 AndAlso smC(i).pin(1) < 0 Then
                smC(i).pin(0) = smSda
                smC(i).pin(1) = smScl
            End If
        Case SC_TFT_SPI
            If smC(i).pin(3) < 0 AndAlso smC(i).pin(4) < 0 Then
                smC(i).pin(3) = smMosi
                smC(i).pin(4) = smSck
            End If
        Case SC_TFT_PAR
            Dim libero As Boolean = True
            For k As Long = 0 To 12
                If smC(i).pin(k) >= 0 Then
                    libero = False
                End If
            Next
            If libero Then
                Dim nomi(0 To 12) As String = {"A0", "A1", "A2", "A3", "A4", "D8", "D9", "D2", "D3", "D4", "D5", "D6", "D7"}
                For k As Long = 0 To 12
                    smC(i).pin(k) = SpPinAlias(nomi(k))
                Next
            End If
        Case Else
            SaCollegaBus(i)
    End Select
End Sub

Function SpAvviso(ByVal i As Long) As String
    Select Case smC(i).tipo
        Case SC_ADS1115, SC_MCP4725, SC_EEPROM
            If (smC(i).pin(0) >= 0 AndAlso smC(i).pin(0) <> smSda) OrElse (smC(i).pin(1) >= 0 AndAlso smC(i).pin(1) <> smScl) Then
                Return TX("sim.a_i2c", "SDA/SCL vanno su") & " " & SimNomePin(smSda) & "/" & SimNomePin(smScl)
            End If
            If smC(i).tipo = SC_MCP4725 AndAlso smC(i).pin(2) >= 0 Then
                If smAdc(smC(i).pin(2)) < 0 Then
                    Return "VOUT " & TX("sim.no_adc", "(non analogico)")
                End If
            End If
        Case SC_TFT_PAR
            If SpCampo(smC(i).extra, 0, 1) > 0 Then
                Static mappe(0 To 4, 0 To 3) As Long = {{-1, -1, -1, -1}, {5, 2, 3, 6}, {11, 2, 1, 12}, {12, 1, 2, 11}, {6, 3, 2, 5}}
                Dim m As Long = SpCampo(smC(i).extra, 0, 1)
                If m >= 1 AndAlso m <= 4 Then
                    For k As Long = 1 To 2
                        Dim p As Long = smC(i).pin(mappe(m, k))
                        If p >= 0 AndAlso smAdc(p) < 0 Then
                            Return TX("sim.a_touch", "Il touch ha bisogno di XM e YP su ingressi analogici")
                        End If
                    Next
                End If
            End If
        Case Else
            Return SaAvviso(i)
    End Select
    Return ""
End Function

Function SpFileEeprom(ByVal i As Long) As String
    Dim c As String = CartellaProgetto()
    If c = "" Then
        Return ""
    End If
    Return c & "\simulatore_eeprom" & smC(i).tinta & ".bin"
End Function

Sub SpCrea(ByVal i As Long, pinsC() As Long)
    If smH = NULL Then
        Exit Sub
    End If
    Select Case smC(i).tipo
        Case SC_TFT_SPI
            Dim o As Long = SpModelloTft(i) Or ((smC(i).opz And 1) Shl 12) Or (((smC(i).opz Shr 1) And 1) Shl 13)
            smC(i).idDll = rsfParteCrea(smH, 8, @pinsC(0), 6, o, 0)
        Case SC_TFT_PAR
            Dim mappa As Long = SpCampo(smC(i).extra, 0, 1)
            Dim o As Long = SpModelloTft(i) Or (mappa Shl 8) Or ((smC(i).opz And 1) Shl 12) Or (((smC(i).opz Shr 1) And 1) Shl 13)
            smC(i).idDll = rsfParteCrea(smH, 9, @pinsC(0), 13, o, 0)
            If smC(i).idDll >= 0 Then
                rsfParteImposta(smH, smC(i).idDll, 3, SpCampo(smC(i).extra, 1, 300))
                rsfParteImposta(smH, smC(i).idDll, 4, SpCampo(smC(i).extra, 2, 300))
                For k As Long = 0 To 3
                    rsfParteImposta(smH, smC(i).idDll, 5 + k, SpCampo(smC(i).extra, 4 + k, IIf((k And 1) = 0, 102, 920)))
                Next
                rsfParteImposta(smH, smC(i).idDll, 9, SpCampo(smC(i).extra, 8, 2))
                rsfParteImposta(smH, smC(i).idDll, 2, 0)
            End If
        Case SC_ADS1115
            smC(i).idDll = rsfParteCrea(smH, 10, @pinsC(0), 3, smC(i).valore2 And &h7F, 0)
            If smC(i).idDll >= 0 Then
                For k As Long = 0 To 3
                    rsfParteImposta(smH, smC(i).idDll, k, SpCampo(smC(i).extra, k, 0))
                Next
            End If
        Case SC_MCP4725
            smC(i).idDll = rsfParteCrea(smH, 11, @pinsC(0), 3, smC(i).valore2 And &h7F, smC(i).valore And &hFFF)
        Case SC_DS18B20
            If pinsC(0) >= 0 Then
                smC(i).idDll = rsfParteCrea(smH, 12, @pinsC(0), 1, smC(i).valore2, smC(i).valore * 10)
            End If
        Case SC_EEPROM
            smC(i).idDll = rsfParteCrea(smH, 13, @pinsC(0), 3, (smC(i).valore2 And &h7F) Or ((smC(i).valore And 15) Shl 8), 0)
            If smC(i).idDll >= 0 AndAlso rsfParteCarica <> 0 Then
                Dim f As String = SpFileEeprom(i)
                Dim t As String
                If f <> "" AndAlso LeggiFileBinario(f, t) AndAlso Len(t) > 0 Then
                    rsfParteCarica(smH, smC(i).idDll, Cast(UByte Ptr, StrPtr(t)), Len(t))
                End If
            End If
        Case Else
            SaCrea(i, pinsC())
    End Select
End Sub

Sub SpDopoCrea()
    SaDopoCrea()
End Sub

Sub SpMappaAdc()
    If smH = NULL OrElse rsfAdcPin = 0 Then
        Exit Sub
    End If
    For p As Long = 0 To SM_NPIN - 1
        If smAdc(p) >= 0 Then
            rsfAdcPin(smH, smAdc(p), p)
        End If
    Next
End Sub

Sub SpSalvaEeprom()
    If smH = NULL Then
        Exit Sub
    End If
    For i As Long = 0 To smCN - 1
        If smC(i).tipo <> SC_EEPROM OrElse smC(i).idDll < 0 Then
            Continue For
        End If
        Dim n As Long = rsfParteDati(smH, smC(i).idDll, @spBufEe(0), 65600)
        If n <= 8 OrElse spBufEe(0) = 0 Then
            Continue For
        End If
        Dim f As String = SpFileEeprom(i)
        If f = "" Then
            Continue For
        End If
        Dim t As String = Space(n - 8)
        For k As Long = 0 To n - 9
            t[k] = spBufEe(8 + k)
        Next
        If ScriviFileBinario(f, t) Then
            rsfParteImposta(smH, smC(i).idDll, 0, 0)
        End If
    Next
End Sub

Function SpCombo(ByVal hWin As HWND, ByVal id As Long, ByVal x As Long, ByVal y As Long, ByVal w As Long, ByRef voci As String, ByVal sel As Long) As HWND
    Dim h As HWND = CreaControllo("COMBOBOX", "", CBS_DROPDOWNLIST Or WS_TABSTOP, x, y, w, 300, id)
    Dim resto As String = voci & "|"
    Do While resto <> ""
        Dim p As Long = InStr(resto, "|")
        Dim t As String = Left(resto, p - 1)
        SendMessage(h, CB_ADDSTRING, 0, Cast(LPARAM, StrPtr(t)))
        resto = Mid(resto, p + 1)
    Loop
    SendMessage(h, CB_SETCURSEL, sel, 0)
    Return h
End Function

Sub SpEtichetta(ByRef t As String, ByVal y As Long)
    CreaControllo("STATIC", t, SS_LEFT, 16, y + 3, 200, 20, -1)
End Sub

Sub SpCampoEdit(ByVal id As Long, ByRef t As String, ByVal x As Long, ByVal y As Long, ByVal w As Long)
    CreaControllo("EDIT", t, ES_AUTOHSCROLL Or WS_TABSTOP, x, y, w, 24, id, WS_EX_CLIENTEDGE)
End Sub

Sub SpSpunta(ByVal hWin As HWND, ByVal id As Long, ByRef t As String, ByVal y As Long, ByVal acceso As Boolean)
    CreaControllo("BUTTON", t, BS_AUTOCHECKBOX Or WS_TABSTOP, 16, y, 380, 22, id)
    If acceso Then
        CheckDlgButton(hWin, id, BST_CHECKED)
    End If
End Sub

Sub SpPropCrea(ByVal hWin As HWND, ByVal i As Long, ByRef y As Long)
    Dim orient As String = TX("sim.o_vert", "Verticale") & "|" & TX("sim.o_oriz", "Orizzontale") & "|" & _
                           TX("sim.o_vert2", "Verticale capovolto") & "|" & TX("sim.o_oriz2", "Orizzontale capovolto")
    Dim dimens As String = TX("sim.d_auto", "Automatica") & "|50%|75%|100%"
    If SaConvertitore(smC(i).tipo) Then
        SpEtichetta(TX("sa.p_modello", "Modello:"), y)
        SpCombo(hWin, IDC_SA_MODELLO, 170, y, 252, SaElencoModelli(), SaIndiceModello(smC(i).tipo))
        y += 36
    End If
    Select Case smC(i).tipo
        Case SC_TFT_SPI, SC_TFT_PAR
            If smC(i).tipo = SC_TFT_SPI Then
                SpEtichetta(TX("sim.p_modello", "Controller e formato:"), y)
                SpCombo(hWin, IDC_SPX0, 170, y, 222, "ILI9341 240 x 320|ST7735 128 x 160 (black tab)|ST7735 128 x 160 (green tab)|ST7735 128 x 128|ST7789 240 x 240|ST7789 240 x 320|ILI9486 320 x 480|ILI9488 320 x 480", smC(i).valore)
            Else
                SpEtichetta(TX("sim.p_modello", "Controller e formato:"), y)
                SpCombo(hWin, IDC_SPX0, 170, y, 222, "ILI9341 240 x 320|ILI9486 320 x 480|ILI9488 320 x 480", smC(i).valore)
            End If
            y += 30
            SpEtichetta(TX("sim.p_orient", "Orientamento nello schema:"), y)
            SpCombo(hWin, IDC_SPX0 + 1, 170, y, 222, orient, smC(i).valore2 And 3)
            y += 30
            SpEtichetta(TX("sim.p_dimens", "Dimensione nello schema:"), y)
            SpCombo(hWin, IDC_SPX0 + 2, 170, y, 222, dimens, smC(i).tinta And 3)
            y += 30
            SpSpunta(hWin, IDC_SPX0 + 3, TX("sim.p_rb", "Rosso e blu scambiati"), y, CBool((smC(i).opz And 1) <> 0))
            y += 26
            SpSpunta(hWin, IDC_SPX0 + 4, TX("sim.p_inv", "Colori invertiti"), y, CBool((smC(i).opz And 2) <> 0))
            y += 30
            If smC(i).tipo = SC_TFT_PAR Then
                Dim e As String = smC(i).extra
                SpEtichetta(TX("sim.p_touch", "Pin del touch:"), y)
                SpCombo(hWin, IDC_SPX0 + 5, 170, y, 222, TX("sim.t_nessuno", "Nessun touch") & "|XP=8 XM=A2 YP=A3 YM=9|XP=6 XM=A2 YP=A1 YM=7|XP=7 XM=A1 YP=A2 YM=6|XP=9 XM=A3 YP=A2 YM=8", SpCampo(e, 0, 1))
                y += 30
                SpEtichetta(TX("sim.p_lastre", "Lastre X e Y (ohm):"), y)
                SpCampoEdit(IDC_SPX0 + 6, Str(SpCampo(e, 1, 300)), 170, y, 70)
                SpCampoEdit(IDC_SPX0 + 7, Str(SpCampo(e, 2, 300)), 250, y, 70)
                y += 30
                SpEtichetta(TX("sim.p_contatto", "Resistenza di contatto (ohm):"), y)
                SpCampoEdit(IDC_SPX0 + 8, Str(SpCampo(e, 3, 400)), 170, y, 70)
                y += 30
                SpEtichetta(TX("sim.p_grezzi_x", "Valori grezzi X da / a:"), y)
                SpCampoEdit(IDC_SPX0 + 9, Str(SpCampo(e, 4, 102)), 170, y, 70)
                SpCampoEdit(IDC_SPX0 + 10, Str(SpCampo(e, 5, 920)), 250, y, 70)
                y += 30
                SpEtichetta(TX("sim.p_grezzi_y", "Valori grezzi Y da / a:"), y)
                SpCampoEdit(IDC_SPX0 + 11, Str(SpCampo(e, 6, 102)), 170, y, 70)
                SpCampoEdit(IDC_SPX0 + 12, Str(SpCampo(e, 7, 920)), 250, y, 70)
                y += 30
                Dim fl As Long = SpCampo(e, 8, 2)
                SpSpunta(hWin, IDC_SPX0 + 13, TX("sim.p_inv_x", "Asse X del touch invertito"), y, CBool((fl And 1) <> 0))
                y += 26
                SpSpunta(hWin, IDC_SPX0 + 14, TX("sim.p_inv_y", "Asse Y del touch invertito"), y, CBool((fl And 2) <> 0))
                y += 26
                SpSpunta(hWin, IDC_SPX0 + 15, TX("sim.p_scambia", "Assi X e Y del touch scambiati"), y, CBool((fl And 4) <> 0))
                y += 30
            End If
        Case SC_ADS1115
            SpEtichetta(TX("sim.p_indirizzo", "Indirizzo I2C (hex):"), y)
            SpCombo(hWin, IDC_SPX0, 170, y, 222, "0x48 (ADDR = GND)|0x49 (ADDR = VDD)|0x4A (ADDR = SDA)|0x4B (ADDR = SCL)", (smC(i).valore2 And 3))
            y += 34
            For k As Long = 0 To 3
                SpEtichetta("AIN" & k & " (mV):", y)
                SpCampoEdit(IDC_SPX0 + 1 + k, Str(SpCampo(smC(i).extra, k, 0)), 170, y, 80)
                SaComboFonte(hWin, IDC_SPX0 + 5 + k, 262, y, 160, i, SpCampo(smC(i).extra, 4 + k, 0))
                y += 30
            Next
        Case SC_MCP4725
            SpEtichetta(TX("sim.p_indirizzo", "Indirizzo I2C (hex):"), y)
            SpCombo(hWin, IDC_SPX0, 170, y, 222, "0x60|0x61|0x62|0x63|0x64|0x65|0x66|0x67", (smC(i).valore2 And 7))
            y += 30
            SpEtichetta(TX("sim.p_dac_ee", "Codice in EEPROM (0-4095):"), y)
            SpCampoEdit(IDC_SPX0 + 1, Str(smC(i).valore), 170, y, 80)
            y += 34
        Case SC_DS18B20
            SpEtichetta(TX("sim.p_temp", "Temperatura (" & Chr(176) & "C):"), y)
            SpCampoEdit(IDC_SPX0, SpNumero(smC(i).valore / 100, 2), 170, y, 80)
            y += 34
        Case SC_EEPROM
            SpEtichetta(TX("sim.p_modello_ee", "Modello:"), y)
            SpCombo(hWin, IDC_SPX0, 170, y, 222, "24C01 (128 byte)|24C02 (256 byte)|24C04 (512 byte)|24C08 (1 KB)|24C16 (2 KB)|24C32 (4 KB)|24C64 (8 KB)|24C128 (16 KB)|24LC256 (32 KB)|24LC512 (64 KB)", smC(i).valore)
            y += 30
            SpEtichetta(TX("sim.p_indirizzo", "Indirizzo I2C (hex):"), y)
            SpCampoEdit(IDC_SPX0 + 1, Hex(smC(i).valore2 And &h7F, 2), 170, y, 80)
            y += 30
            SpSpunta(hWin, IDC_SPX0 + 2, TX("sim.p_svuota", "Cancella il contenuto (tutti i byte a FF)"), y, False)
            y += 30
        Case Else
            SaPropCrea(hWin, i, y)
    End Select
    If SaConvertitore(smC(i).tipo) AndAlso smPropLarghezza < 440 Then
        smPropLarghezza = 440
    End If
End Sub

Function SpLeggiNum(ByVal hWin As HWND, ByVal id As Long, ByVal predef As Long) As Long
    Dim t As String = Trim(TestoControlloIntero(GetDlgItem(hWin, id)))
    If t = "" Then
        Return predef
    End If
    Return ValInt(t)
End Function

Function SpSel(ByVal hWin As HWND, ByVal id As Long) As Long
    Dim s As Long = SendMessage(GetDlgItem(hWin, id), CB_GETCURSEL, 0, 0)
    Return IIf(s < 0, 0, s)
End Function

Function SpSpuntato(ByVal hWin As HWND, ByVal id As Long) As Boolean
    Return CBool(IsDlgButtonChecked(hWin, id) = BST_CHECKED)
End Function

Sub SpPropOk(ByVal hWin As HWND, ByVal i As Long)
    Select Case smC(i).tipo
        Case SC_TFT_SPI, SC_TFT_PAR
            smC(i).valore = SpSel(hWin, IDC_SPX0)
            smC(i).valore2 = SpSel(hWin, IDC_SPX0 + 1)
            smC(i).tinta = SpSel(hWin, IDC_SPX0 + 2)
            smC(i).opz = IIf(SpSpuntato(hWin, IDC_SPX0 + 3), 1, 0) Or IIf(SpSpuntato(hWin, IDC_SPX0 + 4), 2, 0)
            If smC(i).tipo = SC_TFT_PAR Then
                Dim e As String = smC(i).extra
                e = SpImpostaCampo(e, 0, SpSel(hWin, IDC_SPX0 + 5))
                For k As Long = 1 To 7
                    Dim v As Long = SpLeggiNum(hWin, IDC_SPX0 + 5 + k, SpCampo(e, k, 0))
                    If v < 0 Then
                        v = 0
                    End If
                    If k >= 4 AndAlso v > 1023 Then
                        v = 1023
                    End If
                    e = SpImpostaCampo(e, k, v)
                Next
                e = SpImpostaCampo(e, 8, IIf(SpSpuntato(hWin, IDC_SPX0 + 13), 1, 0) Or IIf(SpSpuntato(hWin, IDC_SPX0 + 14), 2, 0) Or IIf(SpSpuntato(hWin, IDC_SPX0 + 15), 4, 0))
                smC(i).extra = e
                SpCollegaBus(i)
            End If
        Case SC_ADS1115
            smC(i).valore2 = &h48 + SpSel(hWin, IDC_SPX0)
            Dim e As String = smC(i).extra
            For k As Long = 0 To 3
                Dim mv As Long = SpLeggiNum(hWin, IDC_SPX0 + 1 + k, 0)
                If mv < -300 Then
                    mv = -300
                End If
                If mv > smVcc + 300 Then
                    mv = smVcc + 300
                End If
                e = SpImpostaCampo(e, k, mv)
                e = SpImpostaCampo(e, 4 + k, SaLeggiFonte(hWin, IDC_SPX0 + 5 + k))
            Next
            smC(i).extra = e
        Case SC_MCP4725
            smC(i).valore2 = &h60 + SpSel(hWin, IDC_SPX0)
            Dim c As Long = SpLeggiNum(hWin, IDC_SPX0 + 1, 0)
            If c < 0 Then
                c = 0
            End If
            If c > 4095 Then
                c = 4095
            End If
            smC(i).valore = c
        Case SC_DS18B20
            Dim t As String = SostituisciTesto(Trim(TestoControlloIntero(GetDlgItem(hWin, IDC_SPX0))), ",", ".")
            Dim v As Double = Val(t)
            If v < -55 Then
                v = -55
            End If
            If v > 125 Then
                v = 125
            End If
            smC(i).valore = CLng(v * 100)
        Case SC_EEPROM
            smC(i).valore = SpSel(hWin, IDC_SPX0)
            Dim a As Long = ValInt("&h" & Trim(TestoControlloIntero(GetDlgItem(hWin, IDC_SPX0 + 1))))
            If a > 0 AndAlso a < 128 Then
                smC(i).valore2 = a
            End If
            If SpSpuntato(hWin, IDC_SPX0 + 2) Then
                Dim f As String = SpFileEeprom(i)
                If f <> "" Then
                    Kill f
                End If
                smC(i).idDll = -1
            End If
        Case Else
            SaPropOk(hWin, i)
    End Select
End Sub

Sub SpImpostaTocco(ByVal i As Long, ByVal x As Long, ByVal y As Long, ByVal premuto As Boolean)
    If smH = NULL OrElse smC(i).idDll < 0 Then
        Exit Sub
    End If
    Dim x0 As Long
    Dim y0 As Long
    Dim dw As Long
    Dim dh As Long
    Dim z As Double
    SpAreaTft(i, x0, y0, dw, dh, z)
    Dim u As Double = (x - x0) / dw
    Dim v As Double = (y - y0) / dh
    If u < 0 Then
        u = 0
    End If
    If u > 1 Then
        u = 1
    End If
    If v < 0 Then
        v = 0
    End If
    If v > 1 Then
        v = 1
    End If
    Dim nx As Double
    Dim ny As Double
    Select Case smC(i).valore2 And 3
        Case 1
            nx = 1 - v
            ny = u
        Case 2
            nx = 1 - u
            ny = 1 - v
        Case 3
            nx = v
            ny = 1 - u
        Case Else
            nx = u
            ny = v
    End Select
    rsfParteImposta(smH, smC(i).idDll, 0, CLng(nx * 65535))
    rsfParteImposta(smH, smC(i).idDll, 1, CLng(ny * 65535))
    rsfParteImposta(smH, smC(i).idDll, 2, IIf(premuto, SpCampo(smC(i).extra, 3, 400), 0))
End Sub

Function SpMouseGiu(ByVal i As Long, ByVal x As Long, ByVal y As Long) As Boolean
    Select Case smC(i).tipo
        Case SC_ADS1115, SC_ADS1015
            Dim c As Long = SpCampoIn(x, y)
            If c < 0 Then
                Return False
            End If
            If spCampoI(c) <> i Then
                Return False
            End If
            SpApriCampo(c)
            Return True
        Case SC_TFT_PAR
            If SpCampo(smC(i).extra, 0, 1) <= 0 Then
                Return False
            End If
            Dim x0 As Long
            Dim y0 As Long
            Dim dw As Long
            Dim dh As Long
            Dim z As Double
            SpAreaTft(i, x0, y0, dw, dh, z)
            If x < x0 OrElse x >= x0 + dw OrElse y < y0 OrElse y >= y0 + dh Then
                Return False
            End If
            spTocco = i
            SpImpostaTocco(i, x, y, True)
            Return True
        Case SC_DS18B20
            Dim xt As Long = smC(i).x + 10 + IIf(SimLatoComp(i) > 0, 62, 0) + 26
            Dim yb As Long = smC(i).y + 48
            If y < yb OrElse y > yb + 18 Then
                Return False
            End If
            Dim passo As Long = 0
            If x >= xt AndAlso x <= xt + 26 Then
                passo = -50
            ElseIf x >= xt + 32 AndAlso x <= xt + 58 Then
                passo = 50
            End If
            If passo = 0 Then
                Return False
            End If
            smC(i).valore += passo
            If smC(i).valore < -5500 Then
                smC(i).valore = -5500
            End If
            If smC(i).valore > 12500 Then
                smC(i).valore = 12500
            End If
            If smH <> NULL AndAlso smC(i).idDll >= 0 Then
                rsfParteImposta(smH, smC(i).idDll, 0, smC(i).valore * 10)
            End If
            SimSalvaSchema()
            Return True
        Case SC_TFT_SPI, SC_MCP4725, SC_EEPROM
            Return False
        Case Else
            Return SaMouseGiu(i, x, y)
    End Select
    Return False
End Function

Sub SpMouseMuovi(ByVal x As Long, ByVal y As Long)
    If spTocco >= 0 AndAlso spTocco < smCN Then
        SpImpostaTocco(spTocco, x, y, True)
    End If
End Sub

Sub SpMouseSu()
    If spTocco >= 0 AndAlso spTocco < smCN Then
        SpImpostaTocco(spTocco, 0, 0, False)
    End If
    spTocco = -1
End Sub

Sub SpRegistraCampo(ByVal i As Long, ByVal k As Long, ByVal x1 As Long, ByVal y1 As Long, ByVal x2 As Long, ByVal y2 As Long)
    If spPdf <> 0 OrElse spCampiN > 63 Then
        Exit Sub
    End If
    spCampoI(spCampiN) = i
    spCampoK(spCampiN) = k
    spCampoR(spCampiN).left = x1
    spCampoR(spCampiN).top = y1
    spCampoR(spCampiN).right = x2
    spCampoR(spCampiN).bottom = y2
    spCampiN += 1
End Sub

Function SpCampoIn(ByVal x As Long, ByVal y As Long) As Long
    For c As Long = 0 To spCampiN - 1
        If x >= spCampoR(c).left AndAlso x < spCampoR(c).right AndAlso y >= spCampoR(c).top AndAlso y < spCampoR(c).bottom Then
            Return c
        End If
    Next
    Return -1
End Function

Sub SpImpostaTensione(ByVal i As Long, ByVal k As Long, ByVal mv As Long)
    If mv < -300 Then
        mv = -300
    End If
    If mv > smVcc + 300 Then
        mv = smVcc + 300
    End If
    smC(i).extra = SpImpostaCampo(smC(i).extra, k, mv)
    If smH <> NULL AndAlso smC(i).idDll >= 0 Then
        rsfParteImposta(smH, smC(i).idDll, k, mv)
    End If
End Sub

Sub SpChiudiCampo(ByVal applica As Boolean)
    If hSpEdit = NULL Then
        Exit Sub
    End If
    Dim h As HWND = hSpEdit
    hSpEdit = NULL
    If applica AndAlso spEditCampo >= 0 Then
        Dim t As String = SostituisciTesto(Trim(TestoControlloIntero(h)), ",", ".")
        If t <> "" Then
            Dim i As Long = spCampoI(spEditCampo)
            Dim k As Long = spCampoK(spEditCampo)
            If i >= 0 AndAlso i < smCN Then
                If smC(i).tipo = SC_ADS1115 OrElse smC(i).tipo = SC_ADS1015 Then
                    SpImpostaTensione(i, k, CLng(Val(t) * 1000))
                Else
                    SaCampoApplica(i, k, t)
                End If
                SimSalvaSchema()
            End If
        End If
    End If
    spEditCampo = -1
    DestroyWindow(h)
    SimAggiornaVista()
End Sub

Function WndProcSpEdit(ByVal hWin As HWND, ByVal msg As UINT, ByVal wParam As WPARAM, ByVal lParam As LPARAM) As LRESULT
    Select Case msg
        Case WM_KEYDOWN
            If wParam = VK_RETURN Then
                SpChiudiCampo(True)
                Return 0
            ElseIf wParam = VK_ESCAPE Then
                SpChiudiCampo(False)
                Return 0
            End If
        Case WM_CHAR
            If wParam = 13 OrElse wParam = 27 Then
                Return 0
            End If
        Case WM_KILLFOCUS
            If hSpEdit = hWin Then
                Dim r As LRESULT = CallWindowProc(spEditVecchia, hWin, msg, wParam, lParam)
                SpChiudiCampo(True)
                Return r
            End If
    End Select
    Return CallWindowProc(spEditVecchia, hWin, msg, wParam, lParam)
End Function

Sub SpApriCampo(ByVal c As Long)
    SpChiudiCampo(True)
    Dim i As Long = spCampoI(c)
    Dim k As Long = spCampoK(c)
    Dim t As String
    If smC(i).tipo = SC_ADS1115 OrElse smC(i).tipo = SC_ADS1015 Then
        If SpCampo(smC(i).extra, 4 + k, 0) >= 8 Then
            Exit Sub
        End If
        t = SpNumero(SpCampo(smC(i).extra, k, 0) / 1000, 3)
    Else
        t = SaCampoTesto(i, k)
        If t = "" Then
            Exit Sub
        End If
    End If
    spEditCampo = c
    SetWindowLongPtr(hSimSchema, GWL_STYLE, GetWindowLongPtr(hSimSchema, GWL_STYLE) Or WS_CLIPCHILDREN)
    Dim r As RECT = spCampoR(c)
    hSpEdit = CreateWindowEx(0, "EDIT", StrPtr(t), WS_CHILD Or WS_VISIBLE Or WS_BORDER Or ES_RIGHT Or ES_AUTOHSCROLL, _
                             r.left, r.top - 1, r.right - r.left, r.bottom - r.top + 3, hSimSchema, NULL, hIst, NULL)
    SendMessage(hSpEdit, WM_SETFONT, Cast(WPARAM, smFontP), TRUE)
    spEditVecchia = Cast(WNDPROC, SetWindowLongPtr(hSpEdit, GWLP_WNDPROC, Cast(LONG_PTR, @WndProcSpEdit)))
    SetFocus(hSpEdit)
    SendMessage(hSpEdit, EM_SETSEL, 0, -1)
End Sub

Function SpRotella(ByVal x As Long, ByVal y As Long, ByVal passi As Long, ByVal fine As Boolean) As Boolean
    Dim c As Long = SpCampoIn(x, y)
    If c < 0 Then
        Return False
    End If
    Dim i As Long = spCampoI(c)
    Dim k As Long = spCampoK(c)
    If i < 0 OrElse i >= smCN Then
        Return True
    End If
    If smC(i).tipo <> SC_ADS1115 AndAlso smC(i).tipo <> SC_ADS1015 Then
        If SaCampoTesto(i, k) <> "" Then
            SaCampoRotella(i, k, passi, fine)
            SimSalvaSchema()
            SimAggiornaVista()
        End If
        Return True
    End If
    If SpCampo(smC(i).extra, 4 + k, 0) >= 8 Then
        Return True
    End If
    SpImpostaTensione(i, k, SpCampo(smC(i).extra, k, 0) + passi * IIf(fine, 10, 100))
    SimSalvaSchema()
    SimAggiornaVista()
    Return True
End Function

Function SpPercorsoGet(ByVal i As Long, ByVal k As Long, ByRef modo As Long, ByRef lista As String) As Boolean
    modo = 0
    lista = ""
    Dim resto As String = smC(i).percorsi & ";"
    Do While resto <> ""
        Dim p As Long = InStr(resto, ";")
        Dim e As String = Left(resto, p - 1)
        resto = Mid(resto, p + 1)
        Dim a As Long = InStr(e, ":")
        If a = 0 Then
            Continue Do
        End If
        If ValInt(Left(e, a - 1)) <> k Then
            Continue Do
        End If
        Dim b As Long = InStr(a + 1, e, ":")
        If b = 0 Then
            modo = ValInt(Mid(e, a + 1))
        Else
            modo = ValInt(Mid(e, a + 1, b - a - 1))
            lista = Mid(e, b + 1)
        End If
        Return True
    Loop
    Return False
End Function

Sub SpPercorsoSet(ByVal i As Long, ByVal k As Long, ByVal modo As Long, ByRef lista As String)
    Dim r As String = ""
    Dim resto As String = smC(i).percorsi & ";"
    Do While resto <> ""
        Dim p As Long = InStr(resto, ";")
        Dim e As String = Left(resto, p - 1)
        resto = Mid(resto, p + 1)
        Dim a As Long = InStr(e, ":")
        If a = 0 Then
            Continue Do
        End If
        If ValInt(Left(e, a - 1)) = k Then
            Continue Do
        End If
        r &= IIf(r <> "", ";", "") & e
    Loop
    If modo <> 0 OrElse lista <> "" Then
        r &= IIf(r <> "", ";", "") & k & ":" & modo & ":" & lista
    End If
    smC(i).percorsi = r
End Sub

Sub SpAzzeraPercorso(ByVal i As Long, ByVal k As Long)
    Dim modo As Long
    Dim lista As String
    SpPercorsoGet(i, k, modo, lista)
    SpPercorsoSet(i, k, modo, "")
End Sub

Function SpListaArray(ByRef lista As String, a() As Long) As Long
    Dim n As Long = 0
    Dim resto As String = lista & "/"
    Do While resto <> ""
        Dim p As Long = InStr(resto, "/")
        Dim v As String = Left(resto, p - 1)
        resto = Mid(resto, p + 1)
        If v = "" Then
            Continue Do
        End If
        ReDim Preserve a(0 To n)
        a(n) = ValInt(v) + IIf((n And 1) = 0, smChip.left, smChip.top)
        n += 1
    Loop
    If (n And 1) = 0 AndAlso n > 0 Then
        n -= 1
    End If
    Return n
End Function

Function SpArrayLista(a() As Long, ByVal n As Long) As String
    Dim r As String
    For j As Long = 0 To n - 1
        r &= IIf(j > 0, "/", "") & LTrim(Str(a(j) - IIf((j And 1) = 0, smChip.left, smChip.top)))
    Next
    Return r
End Function

Function SpVertici(ByVal px As Long, ByVal py As Long, ByRef lista As String, ByVal xT As Long, ByVal yT As Long, vx() As Long, vy() As Long) As Long
    Dim a() As Long
    Dim n As Long = SpListaArray(lista, a())
    ReDim vx(0 To n + 2)
    ReDim vy(0 To n + 2)
    Dim cx As Long = px
    Dim cy As Long = py
    vx(0) = px
    vy(0) = py
    For j As Long = 0 To n - 1
        If (j And 1) = 0 Then
            cx = a(j)
        Else
            cy = a(j)
        End If
        vx(j + 1) = cx
        vy(j + 1) = cy
    Next
    vx(n + 1) = cx
    vy(n + 1) = yT
    vx(n + 2) = xT
    vy(n + 2) = yT
    Return n + 3
End Function

Sub SpRegistraSeg(ByVal x1 As Long, ByVal y1 As Long, ByVal x2 As Long, ByVal y2 As Long, ByVal i As Long, ByVal k As Long)
    If smSegN <= UBound(smSegX1) Then
        smSegX1(smSegN) = x1
        smSegY1(smSegN) = y1
        smSegX2(smSegN) = x2
        smSegY2(smSegN) = y2
        smSegI(smSegN) = i
        smSegK(smSegN) = k
        smSegN += 1
    End If
End Sub

Function SpTestoRete(ByVal p As Long) As String
    If p >= 0 AndAlso p <= 95 AndAlso spNomeRete(p) <> "" Then
        Return spNomeRete(p)
    End If
    Return SimNomePinLungo(p)
End Function

Sub SpBandiera(ByVal dc As HDC, ByVal x As Long, ByVal y As Long, ByVal dirz As Long, ByRef testo As String, ByVal tinta As Long, ByVal i As Long, ByVal k As Long)
    Dim x0 As Long = x + dirz * 12
    SmLinea(dc, x, y, x0, y, tinta, 2)
    Dim tw As Long = SmLarghezzaTesto(dc, testo, smFontP)
    Dim x1 As Long = x0 + dirz * (tw + 16)
    Dim xa As Long = IIf(dirz > 0, x0, x1)
    Dim xb As Long = IIf(dirz > 0, x1, x0)
    SmRett(dc, xa, y - 7, xb + 1, y + 8, Colore(255, 252, 235), -1)
    Dim xp As Long = x1 - dirz * 7
    SmLinea(dc, x0, y - 7, xp, y - 7, tinta, 1)
    SmLinea(dc, xp, y - 7, x1, y, tinta, 1)
    SmLinea(dc, x1, y, xp, y + 7, tinta, 1)
    SmLinea(dc, xp, y + 7, x0, y + 7, tinta, 1)
    SmLinea(dc, x0, y + 7, x0, y - 7, tinta, 1)
    SmTesto(dc, (x0 + xp) \ 2, y - 7, testo, Colore(40, 40, 40), smFontP, 1)
    If i >= 0 Then
        SpRegistraSeg(x, y, x1, y, i, k)
    End If
End Sub

Function SpRinvioDi(ByVal i As Long, ByVal k As Long) As Boolean
    Dim modo As Long
    Dim lista As String
    SpPercorsoGet(i, k, modo, lista)
    Return CBool(modo = 2) OrElse (CBool(modo = 0) AndAlso spRinvii)
End Function

Sub SpDisegnaFili(ByVal dc As HDC)
    Dim ordineSx As Long = 0
    Dim ordineDx As Long = 0
    Dim ordineSotto As Long = 0
    smSegN = 0
    spCampiN = 0
    If smCN > 0 Then
        ReDim spAuto(0 To smCN * 16)
    End If
    For p As Long = 0 To 95
        spBandFatta(p) = False
    Next
    For i As Long = 0 To smCN - 1
        Dim nomiT() As String
        Dim nt As Long = SimTerminali(smC(i).tipo, nomiT())
        Dim latoC As Long = SimLatoComp(i)
        For k As Long = 0 To nt - 1
            Dim p As Long = smC(i).pin(k)
            If p < 0 Then
                Continue For
            End If
            If smPinLato(p) = 0 Then
                Continue For
            End If
            Dim xT As Long
            Dim yT As Long
            SimTerminale(i, k, xT, yT)
            Dim px As Long = smPinX(p)
            Dim py As Long = smPinY(p)
            Dim latoP As Long = smPinLato(p)
            Dim tinta As Long = SimColoreFilo(p)
            Dim scost As Long
            If latoP < 0 Then
                scost = 10 + (ordineSx Mod 14) * 6
                ordineSx += 1
            Else
                scost = 10 + (ordineDx Mod 14) * 6
                ordineDx += 1
            End If
            Dim xa As Long = px + latoP * scost
            Dim au(0 To 2) As Long
            Dim na As Long
            If latoP = latoC Then
                au(0) = xa
                na = 1
            Else
                au(0) = xa
                au(1) = smChip.bottom + 14 + (ordineSotto Mod 12) * 5
                au(2) = IIf(latoC < 0, smChip.left - 30 - scost, smChip.right + 30 + scost)
                ordineSotto += 1
                na = 3
            End If
            Dim listaAuto As String = SpArrayLista(au(), na)
            spAuto(i * 16 + k) = listaAuto
            If SpRinvioDi(i, k) Then
                SpBandiera(dc, xT, yT, -latoC, SpTestoRete(p), tinta, i, k)
                If spBandFatta(p) = False Then
                    spBandFatta(p) = True
                    SpBandiera(dc, px, py, latoP, SpTestoRete(p), tinta, i, k)
                End If
                Continue For
            End If
            Dim modo As Long
            Dim lista As String
            SpPercorsoGet(i, k, modo, lista)
            If lista = "" Then
                lista = listaAuto
            End If
            Dim vx() As Long
            Dim vy() As Long
            Dim nv As Long = SpVertici(px, py, lista, xT, yT, vx(), vy())
            For s As Long = 0 To nv - 2
                SimSegmento(dc, vx(s), vy(s), vx(s + 1), vy(s + 1), tinta, i, k)
            Next
        Next
    Next
End Sub

Function SpSegmentoIn(ByVal x As Long, ByVal y As Long, ByRef i As Long, ByRef k As Long, ByRef s As Long, ByRef lista As String) As Boolean
    If SimFiloIn(x, y, i, k) = False Then
        Return False
    End If
    If CBool(i < 0) OrElse CBool(i >= smCN) OrElse SpRinvioDi(i, k) Then
        Return False
    End If
    Dim p As Long = smC(i).pin(k)
    If p < 0 Then
        Return False
    End If
    Dim modo As Long
    SpPercorsoGet(i, k, modo, lista)
    If lista = "" AndAlso i * 16 + k <= UBound(spAuto) Then
        lista = spAuto(i * 16 + k)
    End If
    If lista = "" Then
        Return False
    End If
    Dim xT As Long
    Dim yT As Long
    SimTerminale(i, k, xT, yT)
    Dim vx() As Long
    Dim vy() As Long
    Dim nv As Long = SpVertici(smPinX(p), smPinY(p), lista, xT, yT, vx(), vy())
    For q As Long = 0 To nv - 2
        Dim xa As Long = vx(q)
        Dim xb As Long = vx(q + 1)
        Dim ya As Long = vy(q)
        Dim yb As Long = vy(q + 1)
        If xa > xb Then
            Swap xa, xb
        End If
        If ya > yb Then
            Swap ya, yb
        End If
        If x >= xa - 4 AndAlso x <= xb + 4 AndAlso y >= ya - 4 AndAlso y <= yb + 4 Then
            s = q
            Return True
        End If
    Next
    Return False
End Function

Function SpCursoreFilo(ByVal x As Long, ByVal y As Long) As Long
    Dim i As Long
    Dim k As Long
    Dim s As Long
    Dim lista As String
    If SpSegmentoIn(x, y, i, k, s, lista) = False Then
        Return 0
    End If
    Dim p As Long = smC(i).pin(k)
    Dim xT As Long
    Dim yT As Long
    SimTerminale(i, k, xT, yT)
    Dim vx() As Long
    Dim vy() As Long
    Dim nv As Long = SpVertici(smPinX(p), smPinY(p), lista, xT, yT, vx(), vy())
    If s < 0 OrElse s > nv - 2 Then
        Return 0
    End If
    Return IIf(vx(s) = vx(s + 1), 1, 2)
End Function

Function SpFiloGiu(ByVal x As Long, ByVal y As Long) As Boolean
    Dim i As Long
    Dim k As Long
    Dim s As Long
    Dim lista As String
    If SpSegmentoIn(x, y, i, k, s, lista) = False Then
        Return False
    End If
    Dim a() As Long
    Dim n As Long = SpListaArray(lista, a())
    Dim p As Long = smC(i).pin(k)
    If s = 0 Then
        Dim b(0 To n + 1) As Long
        b(0) = smPinX(p) + smPinLato(p) * 10
        b(1) = smPinY(p)
        For j As Long = 0 To n - 1
            b(j + 2) = a(j)
        Next
        lista = SpArrayLista(b(), n + 2)
        s = 2
        n = SpListaArray(lista, a())
    ElseIf s = n + 1 Then
        Dim xT As Long
        Dim yT As Long
        SimTerminale(i, k, xT, yT)
        Dim b(0 To n + 1) As Long
        For j As Long = 0 To n - 1
            b(j) = a(j)
        Next
        b(n) = yT
        b(n + 1) = xT + IIf(a(n - 1) < xT, -10, 10)
        lista = SpArrayLista(b(), n + 2)
        s = n + 1
        n = SpListaArray(lista, a())
    End If
    If s < 1 OrElse s > n Then
        Return False
    End If
    spDragBase = lista
    spDragMosso = False
    spDrag = True
    spDragI = i
    spDragK = k
    spDragIdx = s - 1
    spDragV0 = a(s - 1)
    spDragM0 = IIf((spDragIdx And 1) = 0, x, y)
    Return True
End Function

Sub SpFiloMuovi(ByVal x As Long, ByVal y As Long)
    If spDrag = False OrElse spDragI >= smCN Then
        Exit Sub
    End If
    Dim modo As Long
    Dim lista As String
    SpPercorsoGet(spDragI, spDragK, modo, lista)
    Dim a() As Long
    Dim n As Long = SpListaArray(spDragBase, a())
    If spDragIdx >= n Then
        Exit Sub
    End If
    Dim m As Long = IIf((spDragIdx And 1) = 0, x, y)
    If spDragMosso = False AndAlso Abs(m - spDragM0) < 3 Then
        Exit Sub
    End If
    spDragMosso = True
    a(spDragIdx) = SpAggancia(spDragV0 + (m - spDragM0))
    SpPercorsoSet(spDragI, spDragK, modo, SpArrayLista(a(), n))
    InvalidateRect(hSimSchema, NULL, FALSE)
End Sub

Function SpFiloSu() As Boolean
    If spDrag = False Then
        Return False
    End If
    spDrag = False
    If spDragMosso Then
        SimSalvaSchema()
    End If
    spDragMosso = False
    Return True
End Function

Function SpFiloDoppio(ByVal x As Long, ByVal y As Long) As Boolean
    Dim i As Long
    Dim k As Long
    Dim s As Long
    Dim lista As String
    If SpSegmentoIn(x, y, i, k, s, lista) = False Then
        Return False
    End If
    Dim a() As Long
    Dim n As Long = SpListaArray(lista, a())
    Dim p As Long = smC(i).pin(k)
    Dim xT As Long
    Dim yT As Long
    SimTerminale(i, k, xT, yT)
    Dim b(0 To n + 1) As Long
    Dim m As Long = 0
    If s = 0 Then
        b(0) = (smPinX(p) + a(0)) \ 2
        b(1) = smPinY(p) + 20
        m = 2
        For j As Long = 0 To n - 1
            b(m) = a(j)
            m += 1
        Next
    ElseIf s = n + 1 Then
        For j As Long = 0 To n - 1
            b(m) = a(j)
            m += 1
        Next
        b(m) = yT + 20
        b(m + 1) = (a(n - 1) + xT) \ 2
        m += 2
    Else
        For j As Long = 0 To s - 1
            b(m) = a(j)
            m += 1
        Next
        Dim idx As Long = s - 1
        If (idx And 1) = 0 Then
            Dim y1 As Long = IIf(idx = 0, smPinY(p), a(idx - 1))
            Dim y2 As Long = IIf(idx + 1 < n, a(idx + 1), yT)
            b(m) = (y1 + y2) \ 2
            b(m + 1) = a(idx) + 20
        Else
            Dim x2 As Long = IIf(idx + 1 < n, a(idx + 1), xT)
            b(m) = (a(idx - 1) + x2) \ 2
            b(m + 1) = a(idx) + 20
        End If
        m += 2
        For j As Long = s To n - 1
            b(m) = a(j)
            m += 1
        Next
    End If
    Dim modo As Long
    Dim vecchia As String
    SpPercorsoGet(i, k, modo, vecchia)
    SpPercorsoSet(i, k, modo, SpArrayLista(b(), m))
    SimSalvaSchema()
    SimAggiornaVista()
    Return True
End Function

Function SpChiediTesto(ByRef titolo As String, ByRef valore As String) As String
    Dim stile As DWORD = WS_POPUP Or WS_CAPTION Or WS_SYSMENU
    Dim stileEx As DWORD = WS_EX_DLGMODALFRAME
    Dim rc As RECT
    rc.right = 360
    rc.bottom = 86
    AdjustWindowRectEx(@rc, stile, FALSE, stileEx)
    Dim rcS As RECT
    GetWindowRect(hSim, @rcS)
    Dim w As Long = rc.right - rc.left
    Dim h As Long = rc.bottom - rc.top
    Static fatta As Boolean
    If fatta = False Then
        fatta = True
        Dim wc As WNDCLASSEX
        wc.cbSize = SizeOf(WNDCLASSEX)
        wc.lpfnWndProc = @DefWindowProc
        wc.hInstance = hIst
        wc.hCursor = LoadCursor(NULL, IDC_ARROW)
        wc.hbrBackground = Cast(HBRUSH, COLOR_BTNFACE + 1)
        wc.lpszClassName = @spClasseTesto
        RegisterClassEx(@wc)
    End If
    Dim hW As HWND = CreateWindowEx(stileEx, @spClasseTesto, StrPtr(titolo), stile, rcS.left + ((rcS.right - rcS.left) - w) \ 2, _
                                    rcS.top + ((rcS.bottom - rcS.top) - h) \ 2, w, h, hSim, NULL, hIst, NULL)
    If hW = NULL Then
        Return valore
    End If
    Dim hE As HWND = CreateWindowEx(WS_EX_CLIENTEDGE, "EDIT", StrPtr(valore), WS_CHILD Or WS_VISIBLE Or WS_TABSTOP Or ES_AUTOHSCROLL, 12, 12, 336, 24, hW, Cast(HMENU, 100), hIst, NULL)
    Dim hOk As HWND = CreateWindowEx(0, "BUTTON", StrPtr("OK"), WS_CHILD Or WS_VISIBLE Or WS_TABSTOP Or BS_DEFPUSHBUTTON, 154, 48, 94, 28, hW, Cast(HMENU, IDOK), hIst, NULL)
    Dim annulla As String = TX("ui.annulla", "Annulla")
    Dim hAn As HWND = CreateWindowEx(0, "BUTTON", StrPtr(annulla), WS_CHILD Or WS_VISIBLE Or WS_TABSTOP, 254, 48, 94, 28, hW, Cast(HMENU, IDCANCEL), hIst, NULL)
    Dim f As HFONT = Cast(HFONT, GetStockObject(DEFAULT_GUI_FONT))
    SendMessage(hE, WM_SETFONT, Cast(WPARAM, f), TRUE)
    SendMessage(hOk, WM_SETFONT, Cast(WPARAM, f), TRUE)
    SendMessage(hAn, WM_SETFONT, Cast(WPARAM, f), TRUE)
    EnableWindow(hSim, FALSE)
    ShowWindow(hW, SW_SHOW)
    SetFocus(hE)
    SendMessage(hE, EM_SETSEL, 0, -1)
    Dim esito As Long = 0
    Dim risultato As String = valore
    Dim m As MSG
    Do While IsWindow(hW)
        If GetMessage(@m, NULL, 0, 0) <= 0 Then
            Exit Do
        End If
        If m.message = WM_KEYDOWN AndAlso m.wParam = VK_RETURN Then
            esito = 1
        ElseIf m.message = WM_KEYDOWN AndAlso m.wParam = VK_ESCAPE Then
            esito = 2
        ElseIf m.message = WM_LBUTTONUP AndAlso m.hwnd = hOk Then
            esito = 1
        ElseIf m.message = WM_LBUTTONUP AndAlso m.hwnd = hAn Then
            esito = 2
        ElseIf m.message = WM_NCLBUTTONDOWN AndAlso m.hwnd = hW AndAlso m.wParam = HTCLOSE Then
            esito = 2
        End If
        If esito <> 0 Then
            If esito = 1 Then
                risultato = Trim(TestoControlloIntero(hE))
            End If
            Exit Do
        End If
        If IsDialogMessage(hW, @m) = 0 Then
            TranslateMessage(@m)
            DispatchMessage(@m)
        End If
    Loop
    EnableWindow(hSim, TRUE)
    If IsWindow(hW) Then
        DestroyWindow(hW)
    End If
    SetForegroundWindow(hSim)
    Return risultato
End Function

Sub SpImpostaTutti(ByVal rinvii As Boolean)
    spRinvii = rinvii
    For q As Long = 0 To smCN - 1
        For kk As Long = 0 To 15
            Dim mq As Long
            Dim lq As String
            If SpPercorsoGet(q, kk, mq, lq) Then
                SpPercorsoSet(q, kk, 0, lq)
            End If
        Next
    Next
    If hSimPalette <> NULL Then
        InvalidateRect(hSimPalette, NULL, FALSE)
    End If
    SimSalvaSchema()
    SimAggiornaVista()
End Sub

Sub SpMenuSchema(ByVal hWin As HWND, ByVal x As Long, ByVal y As Long)
    Dim i As Long = -1
    Dim k As Long = -1
    Dim suFilo As Boolean = SimFiloIn(x, y, i, k)
    If suFilo AndAlso (CBool(i < 0) OrElse CBool(i >= smCN) OrElse CBool(smC(i).pin(k) < 0)) Then
        suFilo = False
    End If
    Dim hm As HMENU = CreatePopupMenu()
    Dim modo As Long
    Dim lista As String
    If suFilo Then
        SpPercorsoGet(i, k, modo, lista)
        Dim rinv As Boolean = SpRinvioDi(i, k)
        AppendMenu(hm, MF_STRING Or IIf(rinv, 0, MF_CHECKED), 1, TX("sim.m_filo", "Mostra come filo"))
        AppendMenu(hm, MF_STRING Or IIf(rinv, MF_CHECKED, 0), 2, TX("sim.m_rinvio", "Mostra come rinvio"))
        AppendMenu(hm, MF_STRING Or IIf(lista <> "" AndAlso rinv = False, 0, MF_GRAYED), 3, TX("sim.m_auto", "Percorso automatico"))
        AppendMenu(hm, MF_STRING, 7, TX("sim.m_nome", "Nome del rinvio...") & "  (" & SpTestoRete(smC(i).pin(k)) & ")")
        AppendMenu(hm, MF_SEPARATOR, 0, NULL)
    End If
    AppendMenu(hm, MF_STRING Or IIf(spRinvii, 0, MF_CHECKED), 4, TX("sim.m_tutti_fili", "Tutti i collegamenti come fili"))
    AppendMenu(hm, MF_STRING Or IIf(spRinvii, MF_CHECKED, 0), 5, TX("sim.m_tutti_rinvii", "Tutti i collegamenti come rinvii"))
    AppendMenu(hm, MF_SEPARATOR, 0, NULL)
    AppendMenu(hm, MF_STRING, 6, TX("sim.m_pdf", "Esporta lo schema in PDF..."))
    Dim pt As POINT
    pt.x = x
    pt.y = y
    ClientToScreen(hWin, @pt)
    Dim cmd As Long = TrackPopupMenu(hm, TPM_RETURNCMD Or TPM_RIGHTBUTTON, pt.x, pt.y, 0, hWin, NULL)
    DestroyMenu(hm)
    Select Case cmd
        Case 1
            SpPercorsoSet(i, k, IIf(spRinvii, 1, 0), lista)
        Case 2
            SpPercorsoSet(i, k, IIf(spRinvii, 0, 2), lista)
        Case 3
            SpPercorsoSet(i, k, modo, "")
        Case 4, 5
            SpImpostaTutti(CBool(cmd = 5))
        Case 6
            SpEsportaPdfFinestra()
            Exit Sub
        Case 7
            Dim p As Long = smC(i).pin(k)
            Dim t As String = SpChiediTesto(TX("sim.m_nome_t", "Nome del rinvio per il pin") & " " & SimNomePinLungo(p), IIf(spNomeRete(p) <> "", spNomeRete(p), SimNomePinLungo(p)))
            If t = SimNomePinLungo(p) Then
                t = ""
            End If
            spNomeRete(p) = SostituisciTesto(t, "|", "/")
        Case Else
            Exit Sub
    End Select
    SimSalvaSchema()
    SimAggiornaVista()
End Sub

Function SpTestoSchema() As String
    Dim t As String = "collegamenti=" & IIf(spRinvii, "rinvii", "fili") & NL() & "griglia=" & spGriglia & NL()
    For p As Long = 0 To 95
        If spNomeRete(p) <> "" Then
            t &= "rete=" & SimNomePin(p) & "|" & spNomeRete(p) & NL()
        End If
    Next
    Return t
End Function

Sub SpLeggiSchema(ByRef chiave As String, ByRef valore As String)
    If chiave = "griglia" Then
        spGriglia = ValInt(valore)
    ElseIf chiave = "collegamenti" Then
        spRinvii = CBool(LCase(Trim(valore)) = "rinvii")
    ElseIf chiave = "rete" Then
        Dim k As Long = InStr(valore, "|")
        If k > 1 Then
            Dim p As Long = SimIndiceDaNome(Left(valore, k - 1))
            If p >= 0 AndAlso p <= 95 Then
                spNomeRete(p) = Mid(valore, k + 1)
            End If
        End If
    End If
End Sub

Sub SpMisuraPunto(ByVal x As Double, ByVal y As Double)
    If x < spMx0 Then
        spMx0 = x
    End If
    If x > spMx1 Then
        spMx1 = x
    End If
    If y < spMy0 Then
        spMy0 = y
    End If
    If y > spMy1 Then
        spMy1 = y
    End If
End Sub

Function SpPx(ByVal x As Double) As String
    Return PdfNum(spPox + (x - spMx0) * spPk)
End Function

Function SpPy(ByVal y As Double) As String
    Return PdfNum(spPh - (spPoy + (y - spMy0) * spPk))
End Function

Sub SpPdfScrivi(ByRef s As String)
    AccodaTesto(spPdfCorpo, spPdfUsati, s & Chr(10))
End Sub

Sub SpPdfLinea(ByVal x1 As Long, ByVal y1 As Long, ByVal x2 As Long, ByVal y2 As Long, ByVal tinta As Long, ByVal spessore As Long)
    If spPdf = 1 Then
        SpMisuraPunto(x1, y1)
        SpMisuraPunto(x2, y2)
        Exit Sub
    End If
    SpPdfScrivi(PdfColore(tinta) & " RG " & PdfNum(spessore * spPk) & " w " & SpPx(x1 + 0.5) & " " & SpPy(y1 + 0.5) & " m " & SpPx(x2 + 0.5) & " " & SpPy(y2 + 0.5) & " l S")
End Sub

Sub SpPdfRett(ByVal x1 As Long, ByVal y1 As Long, ByVal x2 As Long, ByVal y2 As Long, ByVal riempi As Long)
    If spPdf = 1 Then
        SpMisuraPunto(x1, y1)
        SpMisuraPunto(x2, y2)
        Exit Sub
    End If
    SpPdfScrivi(PdfColore(riempi) & " rg " & SpPx(x1) & " " & SpPy(y2) & " " & PdfNum((x2 - x1) * spPk) & " " & PdfNum((y2 - y1) * spPk) & " re f")
End Sub

Sub SpPdfCerchio(ByVal cx As Long, ByVal cy As Long, ByVal r As Long, ByVal riempi As Long, ByVal bordo As Long)
    If spPdf = 1 Then
        SpMisuraPunto(cx - r, cy - r)
        SpMisuraPunto(cx + r, cy + r)
        Exit Sub
    End If
    Dim c As Double = 0.5523 * r
    Dim x As Double = cx + 0.5
    Dim y As Double = cy + 0.5
    Dim t As String = SpPx(x + r) & " " & SpPy(y) & " m " & _
        SpPx(x + r) & " " & SpPy(y + c) & " " & SpPx(x + c) & " " & SpPy(y + r) & " " & SpPx(x) & " " & SpPy(y + r) & " c " & _
        SpPx(x - c) & " " & SpPy(y + r) & " " & SpPx(x - r) & " " & SpPy(y + c) & " " & SpPx(x - r) & " " & SpPy(y) & " c " & _
        SpPx(x - r) & " " & SpPy(y - c) & " " & SpPx(x - c) & " " & SpPy(y - r) & " " & SpPx(x) & " " & SpPy(y - r) & " c " & _
        SpPx(x + c) & " " & SpPy(y - r) & " " & SpPx(x + r) & " " & SpPy(y - c) & " " & SpPx(x + r) & " " & SpPy(y) & " c h"
    If riempi >= 0 AndAlso bordo >= 0 Then
        SpPdfScrivi(PdfColore(riempi) & " rg " & PdfColore(bordo) & " RG " & PdfNum(spPk) & " w " & t & " B")
    ElseIf riempi >= 0 Then
        SpPdfScrivi(PdfColore(riempi) & " rg " & t & " f")
    ElseIf bordo >= 0 Then
        SpPdfScrivi(PdfColore(bordo) & " RG " & PdfNum(spPk) & " w " & t & " S")
    End If
End Sub

Sub SpPdfTesto(ByVal dc As HDC, ByVal x As Long, ByVal y As Long, ByRef t As String, ByVal tinta As Long, ByVal carattere As HFONT, ByVal allinea As Long)
    Dim w As Long = SmLarghezzaTesto(dc, t, carattere)
    Dim xx As Long = x
    If allinea = 1 Then
        xx = x - w \ 2
    ElseIf allinea = 2 Then
        xx = x - w
    End If
    Dim dimPx As Double = 10
    Dim f As Long = 1
    If carattere = smFont Then
        dimPx = 12
    ElseIf carattere = smFontB Then
        dimPx = 12
        f = 2
    ElseIf carattere = smFontM Then
        dimPx = 13
        f = 3
    End If
    If spPdf = 1 Then
        SpMisuraPunto(xx, y)
        SpMisuraPunto(xx + w, y + dimPx * 1.3)
        Exit Sub
    End If
    Dim scala As Double = 1
    If f <> 3 Then
        Dim stima As Double = Len(t) * dimPx * 0.5
        If stima > 0 AndAlso w > 0 Then
            scala = w / stima
            If scala > 1.15 Then
                scala = 1.15
            End If
            If scala < 0.85 Then
                scala = 0.85
            End If
        End If
    End If
    SpPdfScrivi("BT /F" & f & " " & PdfNum(dimPx * spPk) & " Tf " & PdfNum(scala * 100) & " Tz " & PdfColore(tinta) & " rg " & _
                SpPx(xx) & " " & SpPy(y + dimPx * 0.95) & " Td " & PdfStringa(t) & " Tj ET")
End Sub

Sub SpPdfImmagine(ByVal x0 As Long, ByVal y0 As Long, ByVal dw As Long, ByVal dh As Long, ByVal ow As Long, ByVal oh As Long, ByVal pix As ULong Ptr)
    If spPdf = 1 Then
        SpMisuraPunto(x0, y0)
        SpMisuraPunto(x0 + dw, y0 + dh)
        Exit Sub
    End If
    Dim d As String = Space(ow * oh * 3)
    Dim q As Long = 0
    For j As Long = 0 To ow * oh - 1
        Dim c As ULong = pix[j]
        d[q] = (c Shr 16) And 255
        d[q + 1] = (c Shr 8) And 255
        d[q + 2] = c And 255
        q += 3
    Next
    ReDim Preserve spPdfImm(0 To spPdfImmN)
    Dim l As String = CodificaRle(d)
    spPdfImm(spPdfImmN) = "<< /Type /XObject /Subtype /Image /Width " & ow & " /Height " & oh & _
        " /ColorSpace /DeviceRGB /BitsPerComponent 8 /Filter /RunLengthDecode /Length " & Len(l) & " >>" & Chr(10) & "stream" & Chr(10) & l & Chr(10) & "endstream"
    SpPdfScrivi("q " & PdfNum(dw * spPk) & " 0 0 " & PdfNum(dh * spPk) & " " & SpPx(x0) & " " & SpPy(y0 + dh) & " cm /Im" & (spPdfImmN + 1) & " Do Q")
    spPdfImmN += 1
End Sub

Sub SpDisegnaSoloSchema(ByVal dc As HDC)
    Dim rc As RECT
    GetClientRect(hSimSchema, @rc)
    SimDisponi(rc.right, rc.bottom)
    Dim sel As Long = smSel
    smSel = -1
    SimDisegnaFili(dc)
    SimDisegnaChip(dc)
    For i As Long = 0 To smCN - 1
        SimDisegnaComp(dc, i)
    Next
    smSel = sel
End Sub

Dim Shared spPgFormato As Long
Dim Shared spPgOrient As Long
Dim Shared spPgScala As Long
Dim Shared spPgCollegamenti As Boolean
Dim Shared hSpPdf As HWND
Dim Shared hSpAnte As HWND
Dim Shared spAnteBmp As HBITMAP
Dim Shared spAnteW As Long
Dim Shared spAnteH As Long

Sub SpPagina(ByRef pw As Double, ByRef ph As Double)
    If spPgFormato = 1 Then
        pw = 841.89
        ph = 1190.55
    Else
        pw = 595.28
        ph = 841.89
    End If
    If spPgOrient = 0 Then
        Swap pw, ph
    End If
End Sub

Sub SpMisura()
    Dim dcS As HDC = GetDC(hSimSchema)
    Dim dc As HDC = CreateCompatibleDC(dcS)
    ReleaseDC(hSimSchema, dcS)
    spMx0 = 1e9
    spMy0 = 1e9
    spMx1 = -1e9
    spMy1 = -1e9
    spPdf = 1
    SpDisegnaSoloSchema(dc)
    spPdf = 0
    DeleteDC(dc)
    If spMx1 < spMx0 Then
        spMx0 = 0
        spMy0 = 0
        spMx1 = 100
        spMy1 = 100
    End If
    spMx0 -= 4
    spMy0 -= 4
    spMx1 += 4
    spMy1 += 4
End Sub

Sub SpCalcolaPagina(ByRef k As Double, ByRef ox As Double, ByRef oy As Double, ByRef aw As Double, ByRef ah As Double, ByRef ax As Double, ByRef ay As Double)
    Dim pw As Double
    Dim ph As Double
    SpPagina(pw, ph)
    ax = 28
    ay = 50
    aw = pw - 56
    ah = ph - 50 - 28
    Dim bw As Double = spMx1 - spMx0
    Dim bh As Double = spMy1 - spMy0
    Select Case spPgScala
        Case 1
            k = 0.75
        Case 2
            k = 0.75 * 0.75
        Case 3
            k = 0.75 * 0.5
        Case Else
            k = aw / bw
            If ah / bh < k Then
                k = ah / bh
            End If
    End Select
    ox = ax + IIf(bw * k < aw, (aw - bw * k) / 2, 0)
    oy = ay + IIf(bh * k < ah, (ah - bh * k) / 2, 0)
End Sub

Function SpTagliati(ByRef elenco As String) As Boolean
    Dim k As Double
    Dim ox As Double
    Dim oy As Double
    Dim aw As Double
    Dim ah As Double
    Dim ax As Double
    Dim ay As Double
    SpCalcolaPagina(k, ox, oy, aw, ah, ax, ay)
    elenco = ""
    Dim taglio As Boolean = CBool((spMx1 - spMx0) * k > aw + 0.5) OrElse CBool((spMy1 - spMy0) * k > ah + 0.5)
    If taglio = False Then
        Return False
    End If
    For i As Long = 0 To smCN - 1
        Dim w As Long
        Dim h As Long
        SimDimensioni(i, w, h)
        Dim x2 As Double = ox + (smC(i).x + w - spMx0) * k
        Dim y2 As Double = oy + (smC(i).y + h - spMy0) * k
        If x2 > ax + aw OrElse y2 > ay + ah Then
            elenco &= IIf(elenco <> "", ", ", "") & SimNomeComp(i)
        End If
    Next
    Dim cx2 As Double = ox + (smChip.right + 40 - spMx0) * k
    Dim cy2 As Double = oy + (smChip.bottom - spMy0) * k
    If cx2 > ax + aw OrElse cy2 > ay + ah Then
        elenco = TX("sim.pdf_chip", "il microcontrollore") & IIf(elenco <> "", ", ", "") & elenco
    End If
    Return True
End Function

Sub SpTabellaCollegamenti(righe() As String, ByRef n As Long)
    n = 0
    Dim chiavi() As String
    For i As Long = 0 To smCN - 1
        Dim nomiT() As String
        Dim nt As Long = SimTerminali(smC(i).tipo, nomiT())
        For k As Long = 0 To nt - 1
            Dim p As Long = smC(i).pin(k)
            If p < 0 Then
                Continue For
            End If
            ReDim Preserve righe(0 To n)
            ReDim Preserve chiavi(0 To n)
            righe(n) = SpTestoRete(p) & Chr(9) & SimNomePin(p) & Chr(9) & smAlias(p) & Chr(9) & SimNomeComp(i) & Chr(9) & nomiT(k)
            chiavi(n) = Right("000" & p, 3) & SimNomeComp(i) & Right("00" & k, 2)
            n += 1
        Next
    Next
    For a As Long = 1 To n - 1
        Dim ka As String = chiavi(a)
        Dim ra As String = righe(a)
        Dim b As Long = a - 1
        Do While b >= 0 AndAlso chiavi(b) > ka
            chiavi(b + 1) = chiavi(b)
            righe(b + 1) = righe(b)
            b -= 1
        Loop
        chiavi(b + 1) = ka
        righe(b + 1) = ra
    Next
End Sub

Function SpEsportaPdf(ByRef percorso As String) As Boolean
    SpMisura()
    Dim pw As Double
    Dim ph As Double
    SpPagina(pw, ph)
    Dim k As Double
    Dim ox As Double
    Dim oy As Double
    Dim aw As Double
    Dim ah As Double
    Dim ax As Double
    Dim ay As Double
    SpCalcolaPagina(k, ox, oy, aw, ah, ax, ay)
    spPk = k
    spPox = ox
    spPoy = oy
    spPh = ph
    spPdfImmN = 0
    Erase spPdfImm
    Dim pagine() As String
    Dim np As Long = 0
    spPdfCorpo = Space(262144)
    spPdfUsati = 0
    Dim grigio As Long = Colore(110, 110, 110)
    Dim intest As String = NomeSketch() & "   -   " & UCase(smMcu) & "   -   " & Date
    SpPdfScrivi("BT /F2 11 Tf " & PdfColore(0) & " rg 28 " & PdfNum(ph - 32) & " Td " & PdfStringa(intest) & " Tj ET")
    SpPdfScrivi(PdfColore(grigio) & " RG 0.5 w 28 " & PdfNum(ph - 40) & " m " & PdfNum(pw - 28) & " " & PdfNum(ph - 40) & " l S")
    SpPdfScrivi("BT /F1 7 Tf " & PdfColore(grigio) & " rg 28 16 Td " & PdfStringa(NOME_COMPLETO & " " & VERSIONE_PROGRAMMA) & " Tj ET")
    SpPdfScrivi("q " & PdfNum(ax) & " " & PdfNum(ph - ay - ah) & " " & PdfNum(aw) & " " & PdfNum(ah) & " re W n")
    Dim dcS As HDC = GetDC(hSimSchema)
    Dim dc As HDC = CreateCompatibleDC(dcS)
    ReleaseDC(hSimSchema, dcS)
    spPdf = 2
    SpDisegnaSoloSchema(dc)
    spPdf = 0
    DeleteDC(dc)
    SpPdfScrivi("Q")
    ReDim pagine(0 To 0)
    pagine(0) = Left(spPdfCorpo, spPdfUsati)
    np = 1
    If spPgCollegamenti Then
        Dim righe() As String
        Dim nr As Long
        SpTabellaCollegamenti(righe(), nr)
        Dim r As Long = 0
        Do
            spPdfCorpo = Space(65536)
            spPdfUsati = 0
            SpPdfScrivi("BT /F2 11 Tf " & PdfColore(0) & " rg 28 " & PdfNum(ph - 32) & " Td " & PdfStringa(intest & "   -   " & TX("sim.pdf_coll", "Collegamenti")) & " Tj ET")
            SpPdfScrivi(PdfColore(grigio) & " RG 0.5 w 28 " & PdfNum(ph - 40) & " m " & PdfNum(pw - 28) & " " & PdfNum(ph - 40) & " l S")
            Dim col(0 To 4) As Double
            Dim larg As Double = pw - 56
            col(0) = 28
            col(1) = 28 + larg * 0.3
            col(2) = 28 + larg * 0.42
            col(3) = 28 + larg * 0.54
            col(4) = 28 + larg * 0.8
            Dim tit(0 To 4) As String
            tit(0) = TX("sim.pdf_rete", "Rete / rinvio")
            tit(1) = TX("sim.pdf_pin", "Pin")
            tit(2) = "Arduino"
            tit(3) = TX("sim.pdf_comp", "Componente")
            tit(4) = TX("sim.pdf_piedino", "Piedino")
            Dim y As Double = ph - 62
            For c As Long = 0 To 4
                SpPdfScrivi("BT /F2 9 Tf " & PdfColore(0) & " rg " & PdfNum(col(c)) & " " & PdfNum(y) & " Td " & PdfStringa(tit(c)) & " Tj ET")
            Next
            y -= 5
            SpPdfScrivi(PdfColore(0) & " RG 0.6 w 28 " & PdfNum(y) & " m " & PdfNum(pw - 28) & " " & PdfNum(y) & " l S")
            y -= 13
            Dim reteP As String = ""
            Do While r < nr AndAlso y > 36
                Dim campi() As String
                Dim nc As Long = DividiCampi(righe(r), Chr(9), campi())
                If campi(0) <> reteP AndAlso reteP <> "" Then
                    SpPdfScrivi(PdfColore(Colore(210, 210, 210)) & " RG 0.4 w 28 " & PdfNum(y + 10) & " m " & PdfNum(pw - 28) & " " & PdfNum(y + 10) & " l S")
                End If
                For c As Long = 0 To 4
                    If c < nc AndAlso (c > 0 OrElse campi(0) <> reteP) Then
                        SpPdfScrivi("BT /F1 9 Tf " & PdfColore(Colore(30, 30, 30)) & " rg " & PdfNum(col(c)) & " " & PdfNum(y) & " Td " & PdfStringa(campi(c)) & " Tj ET")
                    End If
                Next
                reteP = campi(0)
                y -= 13
                r += 1
            Loop
            ReDim Preserve pagine(0 To np)
            pagine(np) = Left(spPdfCorpo, spPdfUsati)
            np += 1
        Loop While r < nr
    End If
    Dim ogg() As String
    Dim no As Long = 0
    ReDim ogg(0 To 6 + spPdfImmN + np * 2)
    ogg(0) = "<< /Type /Catalog /Pages 2 0 R >>"
    ogg(2) = "<< /Type /Font /Subtype /Type1 /BaseFont /Helvetica /Encoding /WinAnsiEncoding >>"
    ogg(3) = "<< /Type /Font /Subtype /Type1 /BaseFont /Helvetica-Bold /Encoding /WinAnsiEncoding >>"
    ogg(4) = "<< /Type /Font /Subtype /Type1 /BaseFont /Courier /Encoding /WinAnsiEncoding >>"
    no = 5
    Dim risImm As String = ""
    For j As Long = 0 To spPdfImmN - 1
        ogg(no) = spPdfImm(j)
        no += 1
        risImm &= " /Im" & (j + 1) & " " & no & " 0 R"
    Next
    Dim figli As String = ""
    For j As Long = 0 To np - 1
        ogg(no) = "<< /Length " & Len(pagine(j)) & " >>" & Chr(10) & "stream" & Chr(10) & pagine(j) & Chr(10) & "endstream"
        no += 1
        Dim nCont As Long = no
        ogg(no) = "<< /Type /Page /Parent 2 0 R /MediaBox [0 0 " & PdfNum(pw) & " " & PdfNum(ph) & "] /Contents " & nCont & " 0 R" & _
                  " /Resources << /Font << /F1 3 0 R /F2 4 0 R /F3 5 0 R >>" & IIf(risImm <> "", " /XObject <<" & risImm & " >>", "") & " >> >>"
        no += 1
        figli &= " " & no & " 0 R"
    Next
    ogg(1) = "<< /Type /Pages /Kids [" & figli & " ] /Count " & np & " >>"
    Dim f As String = "%PDF-1.4" & Chr(10) & "%" & Chr(226, 227, 207, 211) & Chr(10)
    Dim offs() As Long
    ReDim offs(0 To no - 1)
    For j As Long = 0 To no - 1
        offs(j) = Len(f)
        f &= (j + 1) & " 0 obj" & Chr(10) & ogg(j) & Chr(10) & "endobj" & Chr(10)
    Next
    Dim xref As Long = Len(f)
    f &= "xref" & Chr(10) & "0 " & (no + 1) & Chr(10) & "0000000000 65535 f " & Chr(10)
    For j As Long = 0 To no - 1
        f &= Right("0000000000" & offs(j), 10) & " 00000 n " & Chr(10)
    Next
    f &= "trailer" & Chr(10) & "<< /Size " & (no + 1) & " /Root 1 0 R >>" & Chr(10) & "startxref" & Chr(10) & xref & Chr(10) & "%%EOF" & Chr(10)
    Erase spPdfImm
    Return ScriviFileBinario(percorso, f)
End Function

Const IDC_SPP_FORMATO = 7851
Const IDC_SPP_ORIENT = 7852
Const IDC_SPP_SCALA = 7853
Const IDC_SPP_COLL = 7854
Const IDC_SPP_INFO = 7855
Const IDC_SPP_ESPORTA = 7856
Const IDC_SPP_ANTE = 7857

Sub SpPreparaAnteprima()
    SpMisura()
    If spAnteBmp <> NULL Then
        DeleteObject(spAnteBmp)
        spAnteBmp = NULL
    End If
    spAnteW = CLng(spMx1 - spMx0)
    spAnteH = CLng(spMy1 - spMy0)
    If spAnteW < 1 OrElse spAnteH < 1 Then
        Exit Sub
    End If
    Dim dcS As HDC = GetDC(hSimSchema)
    Dim dc As HDC = CreateCompatibleDC(dcS)
    spAnteBmp = CreateCompatibleBitmap(dcS, spAnteW, spAnteH)
    ReleaseDC(hSimSchema, dcS)
    Dim vb As HGDIOBJ = SelectObject(dc, spAnteBmp)
    SmRett(dc, 0, 0, spAnteW, spAnteH, Colore(255, 255, 255), -1)
    SetViewportOrgEx(dc, -CLng(spMx0), -CLng(spMy0), NULL)
    SpDisegnaSoloSchema(dc)
    SetViewportOrgEx(dc, 0, 0, NULL)
    SelectObject(dc, vb)
    DeleteDC(dc)
End Sub

Sub SpAggiornaInfoPdf()
    If hSpPdf = NULL Then
        Exit Sub
    End If
    Dim elenco As String
    Dim t As String
    Dim k As Double
    Dim ox As Double
    Dim oy As Double
    Dim aw As Double
    Dim ah As Double
    Dim ax As Double
    Dim ay As Double
    SpCalcolaPagina(k, ox, oy, aw, ah, ax, ay)
    If SpTagliati(elenco) Then
        t = TX("sim.pdf_taglio", "Attenzione: lo schema esce dalla pagina e viene tagliato.") & NL() & _
            IIf(elenco <> "", TX("sim.pdf_tagliati", "Parti tagliate:") & " " & elenco, "")
    Else
        t = TX("sim.pdf_ok", "Lo schema sta tutto nella pagina.") & "  " & TX("sim.pdf_scala", "Scala:") & " " & CLng(k / 0.75 * 100) & "%"
    End If
    SetWindowText(GetDlgItem(hSpPdf, IDC_SPP_INFO), StrPtr(t))
    InvalidateRect(hSpAnte, NULL, FALSE)
End Sub

Function WndProcSpAnte(ByVal hWin As HWND, ByVal msg As UINT, ByVal wParam As WPARAM, ByVal lParam As LPARAM) As LRESULT
    Select Case msg
        Case WM_PAINT
            Dim ps As PAINTSTRUCT
            Dim dcF As HDC = BeginPaint(hWin, @ps)
            Dim rc As RECT
            GetClientRect(hWin, @rc)
            Dim dc As HDC = CreateCompatibleDC(dcF)
            Dim bm As HBITMAP = CreateCompatibleBitmap(dcF, rc.right, rc.bottom)
            Dim vb As HGDIOBJ = SelectObject(dc, bm)
            SmRett(dc, 0, 0, rc.right, rc.bottom, Colore(200, 200, 205), -1)
            Dim pw As Double
            Dim ph As Double
            SpPagina(pw, ph)
            Dim z As Double = (rc.right - 20) / pw
            If (rc.bottom - 20) / ph < z Then
                z = (rc.bottom - 20) / ph
            End If
            Dim px0 As Long = (rc.right - CLng(pw * z)) \ 2
            Dim py0 As Long = (rc.bottom - CLng(ph * z)) \ 2
            SmRett(dc, px0 + 3, py0 + 3, px0 + CLng(pw * z) + 3, py0 + CLng(ph * z) + 3, Colore(150, 150, 155), -1)
            SmRett(dc, px0, py0, px0 + CLng(pw * z), py0 + CLng(ph * z), Colore(255, 255, 255), Colore(120, 120, 120))
            Dim k As Double
            Dim ox As Double
            Dim oy As Double
            Dim aw As Double
            Dim ah As Double
            Dim ax As Double
            Dim ay As Double
            SpCalcolaPagina(k, ox, oy, aw, ah, ax, ay)
            If spAnteBmp <> NULL Then
                Dim dcB As HDC = CreateCompatibleDC(dc)
                Dim vb2 As HGDIOBJ = SelectObject(dcB, spAnteBmp)
                SetStretchBltMode(dc, HALFTONE)
                SetBrushOrgEx(dc, 0, 0, NULL)
                Dim sx As Long = px0 + CLng(ox * z)
                Dim sy As Long = py0 + CLng(oy * z)
                Dim sw As Long = CLng(spAnteW * k * z)
                Dim sh As Long = CLng(spAnteH * k * z)
                StretchBlt(dc, sx, sy, sw, sh, dcB, 0, 0, spAnteW, spAnteH, SRCCOPY)
                SelectObject(dcB, vb2)
                DeleteDC(dcB)
                Dim rx1 As Long = px0 + CLng((ax + aw) * z)
                Dim ry1 As Long = py0 + CLng((ay + ah) * z)
                Dim rosso As HBRUSH = CreateHatchBrush(HS_BDIAGONAL, Colore(220, 0, 0))
                SetBkMode(dc, TRANSPARENT)
                If sx + sw > rx1 Then
                    Dim r1 As RECT
                    r1.left = rx1
                    r1.top = sy
                    r1.right = sx + sw
                    r1.bottom = sy + sh
                    FillRect(dc, @r1, rosso)
                End If
                If sy + sh > ry1 Then
                    Dim r2 As RECT
                    r2.left = sx
                    r2.top = ry1
                    r2.right = sx + sw
                    r2.bottom = sy + sh
                    FillRect(dc, @r2, rosso)
                End If
                DeleteObject(rosso)
            End If
            SmRett(dc, px0 + CLng(ax * z), py0 + CLng(ay * z), px0 + CLng((ax + aw) * z), py0 + CLng((ay + ah) * z), -1, Colore(0, 120, 215))
            BitBlt(dcF, 0, 0, rc.right, rc.bottom, dc, 0, 0, SRCCOPY)
            SelectObject(dc, vb)
            DeleteObject(bm)
            DeleteDC(dc)
            EndPaint(hWin, @ps)
            Return 0
        Case WM_ERASEBKGND
            Return 1
    End Select
    Return DefWindowProc(hWin, msg, wParam, lParam)
End Function

Function WndProcSpPdf(ByVal hWin As HWND, ByVal msg As UINT, ByVal wParam As WPARAM, ByVal lParam As LPARAM) As LRESULT
    Select Case msg
        Case WM_CREATE
            hSpPdf = hWin
            hGenitoreControlli = hWin
            Dim y As Long = 16
            SpEtichetta(TX("sim.pdf_formato", "Formato:"), y)
            SpCombo(hWin, IDC_SPP_FORMATO, 130, y, 190, "A4|A3", spPgFormato)
            y += 32
            SpEtichetta(TX("sim.pdf_orient", "Orientamento:"), y)
            SpCombo(hWin, IDC_SPP_ORIENT, 130, y, 190, TX("sim.o_oriz", "Orizzontale") & "|" & TX("sim.o_vert", "Verticale"), spPgOrient)
            y += 32
            SpEtichetta(TX("sim.pdf_scala_t", "Scala:"), y)
            SpCombo(hWin, IDC_SPP_SCALA, 130, y, 190, TX("sim.pdf_adatta", "Adatta alla pagina") & "|100%|75%|50%", spPgScala)
            y += 36
            CreaControllo("BUTTON", TX("sim.pdf_coll_chk", "Aggiungi la pagina dei collegamenti"), BS_AUTOCHECKBOX Or WS_TABSTOP, 16, y, 300, 22, IDC_SPP_COLL)
            If spPgCollegamenti Then
                CheckDlgButton(hWin, IDC_SPP_COLL, BST_CHECKED)
            End If
            y += 36
            CreaControllo("STATIC", "", SS_LEFT, 16, y, 304, 200, IDC_SPP_INFO)
            CreaControllo("BUTTON", TX("sim.pdf_esporta", "Esporta..."), BS_DEFPUSHBUTTON Or WS_TABSTOP, 16, 470, 150, 30, IDC_SPP_ESPORTA)
            CreaControllo("BUTTON", TX("cp.chiudi", "Chiudi"), BS_PUSHBUTTON Or WS_TABSTOP, 172, 470, 148, 30, IDCANCEL)
            Static fatta As Boolean
            If fatta = False Then
                fatta = True
                Dim wc As WNDCLASSEX
                wc.cbSize = SizeOf(WNDCLASSEX)
                wc.lpfnWndProc = @WndProcSpAnte
                wc.hInstance = hIst
                wc.hCursor = LoadCursor(NULL, IDC_ARROW)
                wc.lpszClassName = @spClasseAnte
                RegisterClassEx(@wc)
            End If
            hSpAnte = CreateWindowEx(WS_EX_CLIENTEDGE, @spClasseAnte, NULL, WS_CHILD Or WS_VISIBLE, 340, 16, 520, 484, hWin, Cast(HMENU, IDC_SPP_ANTE), hIst, NULL)
            SpPreparaAnteprima()
            SpAggiornaInfoPdf()
            Return 0
        Case WM_COMMAND
            Dim id As Long = LOWORD(wParam)
            Dim nt As Long = HIWORD(wParam)
            Select Case id
                Case IDC_SPP_FORMATO, IDC_SPP_ORIENT, IDC_SPP_SCALA
                    If nt = CBN_SELCHANGE Then
                        spPgFormato = SpSel(hWin, IDC_SPP_FORMATO)
                        spPgOrient = SpSel(hWin, IDC_SPP_ORIENT)
                        spPgScala = SpSel(hWin, IDC_SPP_SCALA)
                        SpAggiornaInfoPdf()
                    End If
                Case IDC_SPP_COLL
                    spPgCollegamenti = SpSpuntato(hWin, IDC_SPP_COLL)
                Case IDC_SPP_ESPORTA
                    Dim buffer As ZString * 1024
                    buffer = NomeSketch() & "_schema.pdf"
                    Dim filtro As String = "PDF (*.pdf)" & Chr(0) & "*.pdf" & Chr(0) & Chr(0)
                    Dim estensione As String = "pdf"
                    Dim cartella As String = CartellaProgetto()
                    Dim ofn As OPENFILENAME
                    ofn.lStructSize = SizeOf(OPENFILENAME)
                    ofn.hwndOwner = hWin
                    ofn.lpstrFilter = StrPtr(filtro)
                    ofn.lpstrFile = @buffer
                    ofn.nMaxFile = 1024
                    ofn.lpstrDefExt = StrPtr(estensione)
                    ofn.lpstrInitialDir = StrPtr(cartella)
                    ofn.Flags = OFN_OVERWRITEPROMPT Or OFN_PATHMUSTEXIST
                    If GetSaveFileName(@ofn) <> 0 Then
                        Dim percorso As String = buffer
                        Dim cursore As HCURSOR = SetCursor(LoadCursor(NULL, IDC_WAIT))
                        Dim ok As Boolean = SpEsportaPdf(percorso)
                        SetCursor(cursore)
                        If ok = False Then
                            MessaggioVoce(hWin, TX("msg.non_sono_riuscito_a_salvare_il_file", "Non sono riuscito a salvare il file:") & NL() & percorso, NOME_APP, MB_ICONERROR)
                        Else
                            SendMessage(hWin, WM_CLOSE, 0, 0)
                        End If
                    End If
                Case IDCANCEL
                    SendMessage(hWin, WM_CLOSE, 0, 0)
            End Select
            Return 0
        Case WM_CLOSE
            EnableWindow(hSim, TRUE)
            SetForegroundWindow(hSim)
            DestroyWindow(hWin)
            Return 0
        Case WM_DESTROY
            hSpPdf = NULL
            hSpAnte = NULL
            If spAnteBmp <> NULL Then
                DeleteObject(spAnteBmp)
                spAnteBmp = NULL
            End If
            Return 0
    End Select
    Return DefWindowProc(hWin, msg, wParam, lParam)
End Function

Sub SpEsportaPdfFinestra()
    If hSpPdf <> NULL OrElse hSim = NULL Then
        Exit Sub
    End If
    Static fatta As Boolean
    If fatta = False Then
        fatta = True
        Dim wc As WNDCLASSEX
        wc.cbSize = SizeOf(WNDCLASSEX)
        wc.lpfnWndProc = @WndProcSpPdf
        wc.hInstance = hIst
        wc.hCursor = LoadCursor(NULL, IDC_ARROW)
        wc.hbrBackground = Cast(HBRUSH, COLOR_BTNFACE + 1)
        wc.lpszClassName = @spClassePdf
        RegisterClassEx(@wc)
    End If
    Dim stile As DWORD = WS_POPUP Or WS_CAPTION Or WS_SYSMENU
    Dim stileEx As DWORD = WS_EX_DLGMODALFRAME Or WS_EX_CONTROLPARENT
    Dim rc As RECT
    rc.right = 876
    rc.bottom = 516
    AdjustWindowRectEx(@rc, stile, FALSE, stileEx)
    Dim w As Long = rc.right - rc.left
    Dim h As Long = rc.bottom - rc.top
    Dim rcS As RECT
    GetWindowRect(hSim, @rcS)
    Dim titolo As String = TX("sim.pdf_titolo", "Esporta lo schema in PDF")
    CreateWindowEx(stileEx, @spClassePdf, StrPtr(titolo), stile, rcS.left + ((rcS.right - rcS.left) - w) \ 2, _
                   rcS.top + ((rcS.bottom - rcS.top) - h) \ 2, w, h, hSim, NULL, hIst, NULL)
    If hSpPdf = NULL Then
        Exit Sub
    End If
    EnableWindow(hSim, FALSE)
    ShowWindow(hSpPdf, SW_SHOW)
    Dim m As MSG
    Do While hSpPdf <> NULL
        Dim r As Long = GetMessage(@m, NULL, 0, 0)
        If r <= 0 Then
            Exit Do
        End If
        If IsDialogMessage(hSpPdf, @m) = 0 Then
            TranslateMessage(@m)
            DispatchMessage(@m)
        End If
    Loop
    hGenitoreControlli = hSim
End Sub

Function SpAggancia(ByVal v As Long) As Long
    If spGriglia <= 1 Then
        Return v
    End If
    If v >= 0 Then
        Return ((v + spGriglia \ 2) \ spGriglia) * spGriglia
    End If
    Return -(((-v) + spGriglia \ 2) \ spGriglia) * spGriglia
End Function

Sub SpDisegnaGriglia(ByVal dc As HDC, ByVal w As Long, ByVal h As Long)
    If spGriglia < 4 OrElse spPdf <> 0 Then
        Exit Sub
    End If
    Dim g As Long = spGriglia
    Dim dcB As HDC = CreateCompatibleDC(dc)
    Dim bm As HBITMAP = CreateCompatibleBitmap(dc, g, g)
    Dim vb As HGDIOBJ = SelectObject(dcB, bm)
    Dim r As RECT
    r.right = g
    r.bottom = g
    Dim bianco As HBRUSH = CreateSolidBrush(Colore(255, 255, 255))
    FillRect(dcB, @r, bianco)
    DeleteObject(bianco)
    SetPixel(dcB, 0, 0, Colore(170, 170, 180))
    SelectObject(dcB, vb)
    DeleteDC(dcB)
    Dim pennello As HBRUSH = CreatePatternBrush(bm)
    SetBrushOrgEx(dc, 0, 0, NULL)
    Dim rr As RECT
    rr.right = w
    rr.bottom = h
    FillRect(dc, @rr, pennello)
    DeleteObject(pennello)
    DeleteObject(bm)
End Sub

Sub SpMenuGriglia(ByVal hWin As HWND)
    Dim hm As HMENU = CreatePopupMenu()
    Dim passi(0 To 4) As Long = {0, 5, 10, 15, 20}
    For q As Long = 0 To 4
        Dim t As String = IIf(passi(q) = 0, TX("sim.g_nessuna", "Nessuna griglia"), TX("sim.g_passo", "Griglia") & " " & passi(q) & " px")
        AppendMenu(hm, MF_STRING Or IIf(spGriglia = passi(q), MF_CHECKED, 0), 100 + q, StrPtr(t))
    Next
    Dim pt As POINT
    GetCursorPos(@pt)
    Dim cmd As Long = TrackPopupMenu(hm, TPM_RETURNCMD, pt.x, pt.y, 0, hWin, NULL)
    DestroyMenu(hm)
    If cmd >= 100 AndAlso cmd <= 104 Then
        spGriglia = passi(cmd - 100)
        SimSalvaSchema()
        If hSimPalette <> NULL Then
            InvalidateRect(hSimPalette, NULL, FALSE)
        End If
        SimAggiornaVista()
    End If
End Sub
