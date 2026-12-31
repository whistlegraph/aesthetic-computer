import Foundation

if !NCCdMCP.handleCommand(Array(CommandLine.arguments.dropFirst())) {
    nccdRun()
}
