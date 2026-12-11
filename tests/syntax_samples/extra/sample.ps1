# List large files
param([string]$Path = ".", [int]$MinSize = 1MB)

function Get-Large {
    Get-ChildItem -Path $Path -Recurse -File |
        Where-Object { $_.Length -gt $MinSize } |
        Sort-Object Length -Descending
}

$files = Get-Large
foreach ($f in $files) {
    Write-Host "$($f.Name): $([math]::Round($f.Length / 1MB, 2)) MB"
}
if ($files.Count -eq 0) { Write-Warning 'none found' }
