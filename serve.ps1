# Minimal static file server for the LODES commute explorer.
# No external dependencies (Python/Node aren't reliably available in this
# environment) -- uses .NET's built-in HttpListener. Ctrl+C or close the
# window to stop.
param([int]$Port = 8731)

$root = Split-Path -Parent $MyInvocation.MyCommand.Path
$listener = New-Object System.Net.HttpListener
$listener.Prefixes.Add("http://localhost:$Port/")
try {
  $listener.Start()
} catch [System.Net.HttpListenerException] {
  Write-Host "A server is already running on port $Port -- reusing it."
  exit 0
}
Write-Host "Serving $root"
Write-Host "  -> http://localhost:$Port/explorer.html"
Write-Host "Close this window (or Ctrl+C) to stop the server."

$mime = @{
  '.html'='text/html'; '.htm'='text/html'; '.js'='application/javascript'
  '.css'='text/css'; '.json'='application/json'; '.geojson'='application/json'
  '.csv'='text/csv'; '.png'='image/png'; '.jpg'='image/jpeg'; '.svg'='image/svg+xml'
  '.ico'='image/x-icon'
}

try {
  while ($listener.IsListening) {
    $context = $listener.GetContext()
    $req = $context.Request
    $res = $context.Response
    try {
      $path = [System.Uri]::UnescapeDataString($req.Url.AbsolutePath)
      if ($path -eq '/') { $path = '/explorer.html' }
      $filePath = Join-Path $root ($path.TrimStart('/'))
      $fullRoot = (Resolve-Path $root).Path
      $resolved = [System.IO.Path]::GetFullPath($filePath)
      if ($resolved.StartsWith($fullRoot) -and (Test-Path $filePath -PathType Leaf)) {
        $ext = [System.IO.Path]::GetExtension($filePath).ToLower()
        $ct = $mime[$ext]; if (-not $ct) { $ct = 'application/octet-stream' }
        $bytes = [System.IO.File]::ReadAllBytes($filePath)
        $res.ContentType = $ct
        $res.ContentLength64 = $bytes.Length
        $res.OutputStream.Write($bytes, 0, $bytes.Length)
      } else {
        $res.StatusCode = 404
        $msg = [System.Text.Encoding]::UTF8.GetBytes("404 Not Found: $path")
        $res.OutputStream.Write($msg, 0, $msg.Length)
      }
    } catch {
      $res.StatusCode = 500
    } finally {
      $res.OutputStream.Close()
    }
  }
} finally {
  $listener.Stop()
}
