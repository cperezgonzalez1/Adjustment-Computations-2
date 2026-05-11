Cls

Print "======================================="
Print "TRILATERATION LEAST SQUARES ADJUSTMENT"
Print "======================================="
Print

'---------------------------------------
' INPUT FIXED CONTROL COORDINATES
'---------------------------------------

Input "XA = ", XA
Input "YA = ", YA

Input "XB = ", XB
Input "YB = ", YB

Input "XC = ", XC
Input "YC = ", YC

Print

'---------------------------------------
' INPUT OBSERVED DISTANCES
'---------------------------------------

Input "Observed AU = ", lAU
Input "Observed BU = ", lBU
Input "Observed CU = ", lCU

Print

'---------------------------------------
' INPUT APPROXIMATE COORDINATES
'---------------------------------------

Input "Approximate Xu = ", Xu
Input "Approximate Yu = ", Yu

Print

'---------------------------------------
' ITERATION SETTINGS
'---------------------------------------

Tolerance = .001

MaxIter = 10

Print "STARTING ITERATIVE ADJUSTMENT..."
Print

'=======================================
' START ITERATIVE LOOP
'=======================================

For Iter = 1 To MaxIter

    Print "======================================="
    Print "ITERATION "; Iter
    Print "======================================="
    Print

    '---------------------------------------
    ' COMPUTED DISTANCES
    '---------------------------------------

    AU0 = Sqr((Xu - XA) ^ 2 + (Yu - YA) ^ 2)

    BU0 = Sqr((Xu - XB) ^ 2 + (Yu - YB) ^ 2)

    CU0 = Sqr((Xu - XC) ^ 2 + (Yu - YC) ^ 2)

    Print "AU0 = "; AU0

    Print "BU0 = "; BU0

    Print "CU0 = "; CU0

    Print

    '---------------------------------------
    ' MIS-CLOSURE VECTOR K
    '---------------------------------------

    k1 = lAU - AU0

    k2 = lBU - BU0

    k3 = lCU - CU0

    Print "K VECTOR"

    Print k1

    Print k2

    Print k3

    Print

    '---------------------------------------
    ' JACOBIAN MATRIX
    '---------------------------------------

    j11 = (Xu - XA) / AU0

    j12 = (Yu - YA) / AU0

    j21 = (Xu - XB) / BU0

    j22 = (Yu - YB) / BU0

    j31 = (Xu - XC) / CU0

    j32 = (Yu - YC) / CU0

    Print "J MATRIX"

    Print j11; j12

    Print j21; j22

    Print j31; j32

    Print

    '---------------------------------------
    ' NORMAL MATRIX
    '---------------------------------------

    N11 = j11 * j11 + j21 * j21 + j31 * j31

    N12 = j11 * j12 + j21 * j22 + j31 * j32

    N21 = N12

    N22 = j12 * j12 + j22 * j22 + j32 * j32

    Print "NORMAL MATRIX"

    Print N11; N12

    Print N21; N22

    Print

    '---------------------------------------
    ' RIGHT HAND SIDE VECTOR
    '---------------------------------------

    U1 = j11 * k1 + j21 * k2 + j31 * k3

    U2 = j12 * k1 + j22 * k2 + j32 * k3

    Print "RIGHT HAND SIDE VECTOR"

    Print U1

    Print U2

    Print

    '---------------------------------------
    ' DETERMINANT
    '---------------------------------------

    DET = N11 * N22 - N12 * N21

    Print "DETERMINANT = "; DET

    Print

    '---------------------------------------
    ' COORDINATE CORRECTIONS
    '---------------------------------------

    dxu = (N22 * U1 - N12 * U2) / DET

    dyu = (-N21 * U1 + N11 * U2) / DET

    Print "CORRECTIONS"

    Print "dx = "; dxu

    Print "dy = "; dyu

    Print

    '---------------------------------------
    ' UPDATE COORDINATES
    '---------------------------------------

    Xu = Xu + dxu

    Yu = Yu + dyu

    Print "UPDATED COORDINATES"

    Print "Xu = "; Xu

    Print "Yu = "; Yu

    Print

    '---------------------------------------
    ' CONVERGENCE TEST
    '---------------------------------------

    If Abs(dxu) < Tolerance And Abs(dyu) < Tolerance Then

        Print "CONVERGENCE ACHIEVED"

        Exit For

    End If

Next Iter

'=======================================
' FINAL ADJUSTED OBSERVATIONS
'=======================================

AUf = Sqr((Xu - XA) ^ 2 + (Yu - YA) ^ 2)

BUf = Sqr((Xu - XB) ^ 2 + (Yu - YB) ^ 2)

CUf = Sqr((Xu - XC) ^ 2 + (Yu - YC) ^ 2)

'=======================================
' RESIDUALS
'=======================================

vAU = AUf - lAU

vBU = BUf - lBU

vCU = CUf - lCU

Print
Print "======================================="
Print "FINAL RESULTS"
Print "======================================="
Print

'---------------------------------------
' FINAL COORDINATES
'---------------------------------------

Print "Xu = "; Xu

Print "Yu = "; Yu

Print

'---------------------------------------
' ADJUSTED OBSERVATIONS
'---------------------------------------

Print "AU adjusted = "; AUf

Print "BU adjusted = "; BUf

Print "CU adjusted = "; CUf

Print

'---------------------------------------
' RESIDUALS OF OBSERVATIONS
'---------------------------------------

Print Using "vAU = #######.######"; vAU
Print Using "vBU = #######.######"; vBU
Print Using "vCU = #######.######"; vCU

Print
Print "ADJUSTMENT COMPLETE"

End

