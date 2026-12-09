import Foundation

if CommandLine.arguments.dropFirst().first == "--mcp-read" {
    nccdMCPRead(Array(CommandLine.arguments.dropFirst(2)))
} else {
    nccdRun()
}
