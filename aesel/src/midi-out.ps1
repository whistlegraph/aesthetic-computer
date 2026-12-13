# General MIDI out for the typing voice and concert mode, through the WinRT synth.
#
# Reads one command per line on stdin:  on CH NOTE VEL · off CH NOTE · prog CH N · quiet
# Windows.Devices.Midi.MidiSynthesizer plays the same GS sound set as winmm's
# wavetable synth and answers in about 35 ms where that one takes over 200.
# It serves where midi-synth.cs cannot be built or will not open a stream.
# Runs in Windows PowerShell 5.1, which reaches WinRT without an SDK. Prints
# `ready` once the synth is open; exits when it cannot open, and midi-out.py serves.
$ErrorActionPreference = 'Stop'
[void][Windows.Devices.Midi.MidiSynthesizer, Windows.Devices.Midi, ContentType = WindowsRuntime]
Add-Type -AssemblyName System.Runtime.WindowsRuntime
$asTask = [System.WindowsRuntimeSystemExtensions].GetMethods() | Where-Object {
  $_.Name -eq 'AsTask' -and $_.IsGenericMethod -and $_.GetParameters().Count -eq 1 -and $_.GetParameters()[0].ParameterType.Name -eq 'IAsyncOperation`1'
} | Select-Object -First 1
$task = $asTask.MakeGenericMethod([Windows.Devices.Midi.MidiSynthesizer]).Invoke($null, @([Windows.Devices.Midi.MidiSynthesizer]::CreateAsync()))
if (-not $task.Wait(10000)) { exit 1 }
$synth = $task.Result
[Console]::Out.WriteLine('ready')

$in = [Console]::In
while ($null -ne ($line = $in.ReadLine())) {
  $p = $line.Split(' ', [StringSplitOptions]::RemoveEmptyEntries)
  if ($p.Length -eq 0) { continue }
  try {
    switch ($p[0]) {
      'on' { $synth.SendMessage([Windows.Devices.Midi.MidiNoteOnMessage]::new([int]$p[1] -band 15, [int]$p[2] -band 127, [int]$p[3] -band 127)) }
      'off' { $synth.SendMessage([Windows.Devices.Midi.MidiNoteOffMessage]::new([int]$p[1] -band 15, [int]$p[2] -band 127, 0)) }
      'prog' { $synth.SendMessage([Windows.Devices.Midi.MidiProgramChangeMessage]::new([int]$p[1] -band 15, [int]$p[2] -band 127)) }
      'quiet' { foreach ($ch in 0..15) { $synth.SendMessage([Windows.Devices.Midi.MidiControlChangeMessage]::new($ch, 123, 0)) } }  # all notes off
    }
  } catch { continue }
}
foreach ($ch in 0..15) { $synth.SendMessage([Windows.Devices.Midi.MidiControlChangeMessage]::new($ch, 123, 0)) }
$synth.Dispose()
