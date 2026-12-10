param(
    [string]$PastaInicial = ""
)

Add-Type -AssemblyName System.Windows.Forms
Add-Type -AssemblyName System.Drawing

$dialogo = New-Object System.Windows.Forms.OpenFileDialog
$dialogo.Title = "Selecione o arquivo de controle do CE-QUAL-W2"
$dialogo.Filter = "Arquivo de controle (*.npt)|*.npt|Todos os arquivos (*.*)|*.*"
$dialogo.CheckFileExists = $true
$dialogo.Multiselect = $false

if ($PastaInicial -and (Test-Path -LiteralPath $PastaInicial -PathType Container)) {
    $dialogo.InitialDirectory = $PastaInicial
}

# O PowerShell aberto pelo app não está em primeiro plano (o navegador está),
# e o Windows abriria o diálogo atrás das outras janelas. Uma janela dona
# invisível e "sempre no topo" faz o diálogo aparecer na frente.
$dona = New-Object System.Windows.Forms.Form
$dona.TopMost = $true
$dona.ShowInTaskbar = $false
$dona.FormBorderStyle = [System.Windows.Forms.FormBorderStyle]::None
$dona.StartPosition = [System.Windows.Forms.FormStartPosition]::Manual
$dona.Location = New-Object System.Drawing.Point(-32000, -32000)
$dona.Size = New-Object System.Drawing.Size(1, 1)
$dona.Show()
$dona.Activate()

$resultado = $dialogo.ShowDialog($dona)
$dona.Close()
$dona.Dispose()

if ($resultado -eq [System.Windows.Forms.DialogResult]::OK) {
    [Console]::OutputEncoding = [System.Text.Encoding]::UTF8
    Write-Output $dialogo.FileName
    exit 0
}

exit 1
