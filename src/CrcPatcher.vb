Imports System
Imports System.Globalization
Imports System.IO

Namespace AntiCRC_VB
    Public NotInheritable Class CrcPatcherVB
        Private Sub New()
        End Sub

        Private Shared ReadOnly _crcTable(255) As UInteger
        Private Shared _crcInit As Boolean = False
        Private Shared ReadOnly _lockObj As New Object()

        Private Shared Sub BuildTableIfNeeded()
            If _crcInit Then Return
            SyncLock _lockObj
                If _crcInit Then Return
                For i As Integer = 0 To 255
                    Dim c As UInteger = CUInt(i)
                    For j As Integer = 0 To 7
                        If (c And 1UI) <> 0UI Then
                            c = (c >> 1) Xor &HEDB88320UI
                        Else
                            c >>= 1
                        End If
                    Next
                    _crcTable(CInt(i)) = c
                Next
                _crcInit = True
            End SyncLock
        End Sub

        Private Shared Function Crc32Standard(data As Byte(), length As Integer) As UInteger
            BuildTableIfNeeded()
            Dim c As UInteger = &HFFFFFFFFUI
            For i As Integer = 0 To length - 1
                c = _crcTable(CInt(((c Xor data(i)) And &HFFUI))) Xor (c >> 8)
            Next
            Return c Xor &HFFFFFFFFUI
        End Function

        Private Shared Function Crc32StandardZeros(length As Integer) As UInteger
            BuildTableIfNeeded()
            Dim c As UInteger = &HFFFFFFFFUI
            For i As Integer = 0 To length - 1
                c = _crcTable(CInt(((c Xor 0UI) And &HFFUI))) Xor (c >> 8)
            Next
            Return c Xor &HFFFFFFFFUI
        End Function

        Private Shared Function Crc32StandardInfluenceBit(totalLen As Integer, pos As Integer, bitIndex As Integer) As UInteger
            BuildTableIfNeeded()
            Dim c As UInteger = &HFFFFFFFFUI
            For i As Integer = 0 To totalLen - 1
                Dim b As Byte = If(i = pos, CByte(1 << bitIndex), CByte(0))
                c = _crcTable(CInt(((c Xor b) And &HFFUI))) Xor (c >> 8)
            Next
            Return c Xor &HFFFFFFFFUI
        End Function

        Private Shared Function Gf2Gauss32x32(rows As UInteger(), b As UInteger, ByRef xbits As UInteger) As Boolean
            Dim rhs(31) As UInteger
            Dim leadcol(31) As Integer
            For i = 0 To 31
                rhs(i) = (b >> i) And 1UI
                leadcol(i) = -1
            Next

            Dim r As Integer = 0
            For col = 0 To 31
                If r >= 32 Then Exit For
                Dim pivot As Integer = -1
                For i = r To 31
                    If (rows(i) And (1UI << col)) <> 0UI Then
                        pivot = i : Exit For
                    End If
                Next
                If pivot = -1 Then Continue For

                If pivot <> r Then
                    Dim tmp As UInteger = rows(r)
                    rows(r) = rows(pivot)
                    rows(pivot) = tmp
                    Dim t2 As UInteger = rhs(r)
                    rhs(r) = rhs(pivot)
                    rhs(pivot) = t2
                End If

                For i = 0 To 31
                    If i <> r AndAlso (rows(i) And (1UI << col)) <> 0UI Then
                        rows(i) = rows(i) Xor rows(r)
                        rhs(i) = rhs(i) Xor rhs(r)
                    End If
                Next
                leadcol(r) = col
                r += 1
            Next

            For i = r To 31
                If rows(i) = 0UI AndAlso rhs(i) <> 0UI Then
                    xbits = 0UI
                    Return False
                End If
            Next

            Dim x As UInteger = 0UI
            For i = r - 1 To 0 Step -1
                Dim lc As Integer = leadcol(i)
                If lc < 0 Then Continue For
                Dim sum As UInteger = 0UI
                Dim rowmask As UInteger = rows(i) And Not (1UI << lc)
                For k = lc + 1 To 31
                    If (rowmask And (1UI << k)) <> 0UI Then
                        sum = sum Xor ((x >> k) And 1UI)
                    End If
                Next
                If ((rhs(i) Xor sum) And 1UI) <> 0UI Then
                    x = x Or (1UI << lc)
                End If
            Next
            xbits = x
            Return True
        End Function

        Private Shared Function TryParseHexU32(s As String, ByRef value As UInteger) As Boolean
            value = 0UI
            If String.IsNullOrEmpty(s) Then Return False
            s = s.Trim()
            If s.StartsWith("0x", StringComparison.OrdinalIgnoreCase) Then s = s.Substring(2)
            If s.Length <> 8 Then Return False
            Dim v As UInteger
            If Not UInteger.TryParse(s, Globalization.NumberStyles.HexNumber, CultureInfo.InvariantCulture, v) Then Return False
            value = v
            Return True
        End Function

        Private Shared Function MakeBackupPathWithTimestamp(filePath As String) As String
            Dim dir = System.IO.Path.GetDirectoryName(filePath)
            If dir Is Nothing Then dir = ""
            Dim name = System.IO.Path.GetFileName(filePath)
            Dim stamp = DateTime.Now.ToString(".bak_yyyyMMdd_HHmmss", CultureInfo.InvariantCulture)
            Return System.IO.Path.Combine(dir, name & stamp)
        End Function

        Private Shared Function ApplyDelta(oldByte As Byte, xbits As UInteger, bitBase As Integer) As Byte
            Dim v As UInteger = 0UI
            For k = 0 To 7
                If ((xbits >> (bitBase + k)) And 1UI) <> 0UI Then v = v Or (1UI << k)
            Next
            Return CByte(oldByte Xor CByte(v And &HFFUI))
        End Function

        Public Shared Function PatchFileToTarget( _
            filePath As String, _
            targetHex As String, _
            hasOffset As Boolean, _
            offset As Integer, _
            dryRun As Boolean, _
            quiet As Boolean, _
            outPath As String _
        ) As Boolean

            If String.IsNullOrEmpty(filePath) Then Throw New ArgumentException("filePath is required")
            Dim targetCrc As UInteger
            If Not TryParseHexU32(targetHex, targetCrc) Then
                Throw New ArgumentException("Invalid target CRC hex (expect 8 hex digits, optional 0x prefix).")
            End If

            Dim data As Byte() = File.ReadAllBytes(filePath)
            Dim N As Integer = data.Length
            Dim original As Byte() = CType(data.Clone(), Byte())

            Dim start As Integer
            Dim appended As Boolean = False
            If Not hasOffset Then
                Array.Resize(data, N + 4)
                data(N) = 0 : data(N + 1) = 0 : data(N + 2) = 0 : data(N + 3) = 0
                start = N
                N = data.Length
                appended = True
            Else
                If offset >= 0 Then
                    start = offset
                Else
                    Dim tmp As Long = CLng(N) + CLng(offset)
                    If tmp < 0 Then Throw New ArgumentOutOfRangeException(NameOf(offset), "offset from tail underflow")
                    start = CInt(tmp)
                End If
                If start + 3 >= N Then Throw New ArgumentOutOfRangeException(NameOf(offset), "offset out of range or no room for 4 bytes")
            End If

            Dim b0 = data(start + 0)
            Dim b1 = data(start + 1)
            Dim b2 = data(start + 2)
            Dim b3 = data(start + 3)

            Dim crcCurrent As UInteger = Crc32Standard(data, N)
            Dim need As UInteger = targetCrc Xor crcCurrent
            Dim crcZero As UInteger = Crc32StandardZeros(N)

            Dim rows(31) As UInteger
            Dim col As Integer = 0
            For j = 0 To 3
                For k = 0 To 7
                    Dim fBit As UInteger = Crc32StandardInfluenceBit(N, start + j, k)
                    Dim v As UInteger = fBit Xor crcZero
                    For r = 0 To 31
                        If ((v >> r) And 1UI) <> 0UI Then rows(r) = rows(r) Or (1UI << col)
                    Next
                    col += 1
                Next
            Next

            Dim xbits As UInteger = 0UI
            If Not Gf2Gauss32x32(CType(rows.Clone(), UInteger()), need, xbits) Then
                If Not quiet Then Console.Error.WriteLine("ERROR: rank-deficient patch window, try another offset.")
                Return False
            End If

            Dim nb0 As Byte = ApplyDelta(b0, xbits, 0)
            Dim nb1 As Byte = ApplyDelta(b1, xbits, 8)
            Dim nb2 As Byte = ApplyDelta(b2, xbits, 16)
            Dim nb3 As Byte = ApplyDelta(b3, xbits, 24)
            data(start + 0) = nb0
            data(start + 1) = nb1
            data(start + 2) = nb2
            data(start + 3) = nb3

            Dim crcFinal As UInteger = Crc32Standard(data, N)
            If crcFinal <> targetCrc Then
                If Not quiet Then Console.Error.WriteLine($"ERROR: verification failed (expected 0x{targetCrc:X8}, got 0x{crcFinal:X8})")
                Return False
            End If

            If Not dryRun Then
                If Not String.IsNullOrEmpty(outPath) Then
                    If File.Exists(outPath) Then Throw New IOException("Out file exists: " & outPath)
                    File.WriteAllBytes(outPath, data)
                Else
                    Dim bak = MakeBackupPathWithTimestamp(filePath)
                    If File.Exists(bak) Then Throw New IOException("Backup exists: " & bak)
                    File.WriteAllBytes(bak, CType(original.Clone(), Byte()))
                    File.WriteAllBytes(filePath, data)
                End If
            End If

            If Not quiet Then
                Console.WriteLine($"File      : {filePath}")
                Console.WriteLine($"Length    : {N} bytes (appended: {appended})")
                Console.WriteLine($"Offset    : {start} (0-based)")
                Console.WriteLine($"TargetCRC : 0x{targetCrc:X8}")
                Console.WriteLine($"Old patch : {b0:X2} {b1:X2} {b2:X2} {b3:X2}")
                Console.WriteLine($"New patch : {nb0:X2} {nb1:X2} {nb2:X2} {nb3:X2}")
                Console.WriteLine($"Result    : 0x{crcFinal:X8} OK")
                If dryRun Then Console.WriteLine("(dry-run: no file written)")
                If Not String.IsNullOrEmpty(outPath) AndAlso Not dryRun Then Console.WriteLine($"Written   : {outPath}")
            End If

            Return True
        End Function
    End Class
End Namespace