Imports System
Imports System.Globalization
Imports System.Runtime.InteropServices

Module Program
#Region "Win32 P/Invoke"
    Private Const STD_OUTPUT_HANDLE As Integer = -11
    Private Const FILE_TYPE_CHAR As Integer = &H2
    ' FIX: In Module, members are implicitly Shared; do not use "Shared" on fields.
    Private ReadOnly INVALID_HANDLE_VALUE As IntPtr = New IntPtr(-1)
    Private Const TH32CS_SNAPPROCESS As UInteger = &H2UI
    Private Const MB_ICONINFORMATION As UInteger = &H40UI
    Private Const MB_OK As UInteger = &H0UI

    <DllImport("kernel32.dll", SetLastError:=False)>
    Private Function GetStdHandle(nStdHandle As Integer) As IntPtr
    End Function

    <DllImport("kernel32.dll", SetLastError:=False)>
    Private Function GetFileType(hFile As IntPtr) As Integer
    End Function

    <DllImport("kernel32.dll", SetLastError:=True)>
    Private Function CreateToolhelp32Snapshot(dwFlags As UInteger, th32ProcessID As UInteger) As IntPtr
    End Function

    <StructLayout(LayoutKind.Sequential, CharSet:=CharSet.Auto)>
    Private Structure PROCESSENTRY32
        Public dwSize As UInteger
        Public cntUsage As UInteger
        Public th32ProcessID As UInteger
        Public th32DefaultHeapID As IntPtr
        Public th32ModuleID As UInteger
        Public cntThreads As UInteger
        Public th32ParentProcessID As UInteger
        Public pcPriClassBase As Integer
        Public dwFlags As UInteger
        <MarshalAs(UnmanagedType.ByValTStr, SizeConst:=260)>
        Public szExeFile As String
    End Structure

    <DllImport("kernel32.dll", CharSet:=CharSet.Auto, SetLastError:=True)>
    Private Function Process32First(hSnapshot As IntPtr, ByRef lppe As PROCESSENTRY32) As Boolean
    End Function

    <DllImport("kernel32.dll", CharSet:=CharSet.Auto, SetLastError:=True)>
    Private Function Process32Next(hSnapshot As IntPtr, ByRef lppe As PROCESSENTRY32) As Boolean
    End Function

    <DllImport("kernel32.dll", SetLastError:=True)>
    Private Function CloseHandle(hObject As IntPtr) As Boolean
    End Function

    <DllImport("kernel32.dll")>
    Private Function GetCurrentProcessId() As UInteger
    End Function

    <DllImport("user32.dll", CharSet:=CharSet.Unicode)>
    Private Function MessageBoxW(hWnd As IntPtr, lpText As String, lpCaption As String, uType As UInteger) As Integer
    End Function
#End Region

    Private ReadOnly UsageEN As String =
"AntiCRC CRC Patcher (.NET VB) - Author: aCr/UpK" & vbCrLf & _
"Usage:" & vbCrLf & _
"  AntiCRC_CrcPatcher_VB --file <path> --target <hex8> [--offset <int>] [--out <newfile>] [--dry-run] [--quiet]" & vbCrLf & vbCrLf & _
"  --file, -f     input file path" & vbCrLf & _
"  --target, -t   target CRC32 (8 hex digits, e.g. E96B48DE or 0xE96B48DE)" & vbCrLf & _
"  --offset, -o   4-byte patch start offset: >=0 from head (0-based); <0 from tail (-4 is last 4 bytes);" & vbCrLf & _
"                 if not specified, append 4 bytes at end and patch them." & vbCrLf & _
"  --out          write to new file (do not overwrite if exists; no backup)" & vbCrLf & _
"  --dry-run, -n  compute and print only; no file written" & vbCrLf & _
"  --quiet,  -q   less output" & vbCrLf

    Private ReadOnly UsageZH As String =
"AntiCRC CRC Patcher（.NET VB）- 作者: aCr/UpK" & vbCrLf & _
"用法:" & vbCrLf & _
"  AntiCRC_CrcPatcher_VB --file <路径> --target <8位十六进制> [--offset <整数>] [--out <新文件>] [--dry-run] [--quiet]" & vbCrLf & vbCrLf & _
"  --file, -f     输入文件路径" & vbCrLf & _
"  --target, -t   目标 CRC32（8 位十六进制，如 E96B48DE 或 0xE96B48DE）" & vbCrLf & _
"  --offset, -o   4 字节补丁起始偏移：>=0 从文件头（0-based）；<0 从文件尾（-4 表示最后 4 字节）" & vbCrLf & _
"                 未指定时会在文件末尾追加 4 字节并在该处修补。" & vbCrLf & _
"  --out          输出到新文件（若已存在则报错；不创建备份）" & vbCrLf & _
"  --dry-run, -n  仅演示计算，不写入任何文件" & vbCrLf & _
"  --quiet,  -q   减少打印" & vbCrLf

    Private Function IsZh() As Boolean
        Dim lang As String = CultureInfo.CurrentUICulture.TwoLetterISOLanguageName
        Return String.Equals(lang, "zh", StringComparison.OrdinalIgnoreCase)
    End Function

    Private Function HasConsoleAttached() As Boolean
#If WINDOWS Then
        Dim hOut = GetStdHandle(STD_OUTPUT_HANDLE)
        If hOut = IntPtr.Zero OrElse hOut = INVALID_HANDLE_VALUE Then Return False
        Dim t = GetFileType(hOut)
        Return t = FILE_TYPE_CHAR
#Else
        Return True
#End If
    End Function

    Private Function EndsWithIcase(s As String, suf As String) As Boolean
        If s Is Nothing OrElse suf Is Nothing Then Return False
        If s.Length < suf.Length Then Return False
        Return String.Compare(s, s.Length - suf.Length, suf, 0, suf.Length, True, CultureInfo.InvariantCulture) = 0
    End Function

    Private Function LaunchedFromExplorer() As Boolean
#If WINDOWS Then
        Dim cur As UInteger = GetCurrentProcessId()
        Dim snap As IntPtr = CreateToolhelp32Snapshot(TH32CS_SNAPPROCESS, 0UI)
        If snap = INVALID_HANDLE_VALUE Then Return False
        Try
            Dim pe As New PROCESSENTRY32()
            pe.dwSize = CUInt(Marshal.SizeOf(GetType(PROCESSENTRY32)))
            Dim ppid As UInteger = 0UI
            If Process32First(snap, pe) Then
                Do
                    If pe.th32ProcessID = cur Then
                        ppid = pe.th32ParentProcessID
                        Exit Do
                    End If
                Loop While Process32Next(snap, pe)
            End If

            If ppid <> 0UI Then
                pe = New PROCESSENTRY32()
                pe.dwSize = CUInt(Marshal.SizeOf(GetType(PROCESSENTRY32)))
                If Process32First(snap, pe) Then
                    Do
                        If pe.th32ProcessID = ppid Then
                            Dim parentExe As String = pe.szExeFile
                            Return EndsWithIcase(parentExe, "explorer.exe")
                        End If
                    Loop While Process32Next(snap, pe)
                End If
            End If
        Finally
            CloseHandle(snap)
        End Try
#End If
        Return False
    End Function

    Private Sub ShowUsageMsgBox()
#If WINDOWS Then
        Dim title As String = If(IsZh(), "AntiCRC CRC Patcher（.NET VB）- aCr/UpK", "AntiCRC CRC Patcher (.NET VB) - aCr/UpK")
        Dim body As String = If(IsZh(), UsageZH, UsageEN)
        MessageBoxW(IntPtr.Zero, body, title, MB_ICONINFORMATION Or MB_OK)
#End If
    End Sub

    Sub Main(args As String())
        Dim filePath As String = Nothing
        Dim target As String = Nothing
        Dim hasOffset As Boolean = False
        Dim offset As Integer = 0
        Dim dryRun As Boolean = False
        Dim quiet As Boolean = False
        Dim outPath As String = Nothing

        If args Is Nothing OrElse args.Length = 0 Then
#If WINDOWS Then
            Dim showGui As Boolean = LaunchedFromExplorer() OrElse Not HasConsoleAttached()
            If showGui Then ShowUsageMsgBox()
#End If
            Console.Write(If(IsZh(), UsageZH, UsageEN))
            Environment.[Exit](0)
        End If

        Dim i As Integer = 0
        While i < args.Length
            Dim a As String = args(i)
            If a = "--help" OrElse a = "-h" Then
                Console.Write(If(IsZh(), UsageZH, UsageEN))
                Environment.[Exit](0)
            ElseIf a = "--file" OrElse a = "-f" Then
                i += 1 : If i >= args.Length Then Throw New ArgumentException("missing value for --file")
                filePath = args(i)
            ElseIf a = "--target" OrElse a = "-t" Then
                i += 1 : If i >= args.Length Then Throw New ArgumentException("missing value for --target")
                target = args(i)
            ElseIf a = "--offset" OrElse a = "-o" Then
                i += 1 : If i >= args.Length Then Throw New ArgumentException("missing value for --offset")
                offset = Integer.Parse(args(i), Globalization.CultureInfo.InvariantCulture)
                hasOffset = True
            ElseIf a = "--out" Then
                i += 1 : If i >= args.Length Then Throw New ArgumentException("missing value for --out")
                outPath = args(i)
            ElseIf a = "--dry-run" OrElse a = "-n" Then
                dryRun = True
            ElseIf a = "--quiet" OrElse a = "-q" Then
                quiet = True
            Else
                Throw New ArgumentException("unknown argument: " & a)
            End If
            i += 1
        End While

        If String.IsNullOrEmpty(filePath) Then Throw New ArgumentException("missing --file")
        If String.IsNullOrEmpty(target) Then Throw New ArgumentException("missing --target")

        Dim ok As Boolean = AntiCRC_VB.CrcPatcherVB.PatchFileToTarget(filePath, target, hasOffset, offset, dryRun, quiet, outPath)
        Environment.[Exit](If(ok, 0, 1))
    End Sub
End Module