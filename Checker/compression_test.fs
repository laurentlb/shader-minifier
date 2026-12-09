module CompressionTests

open ShaderMinifier
open System.Runtime.InteropServices
open System.IO
open System.Text

#nowarn "51" // use of native pointers

module Crinkler =
    [<DllImport(@"Compressor.dll", CallingConvention = CallingConvention.Cdecl)>]
    extern void InitCompressor()

    [<DllImport(@"Compressor.dll", CallingConvention = CallingConvention.Cdecl)>]
    extern single ApproximateModels4k(byte* data, int datasize)


let testFiles = [
    "audio-flight-v2.frag"
    "buoy.frag"
    "controllable-machinery.frag"
    "ed-209.frag"
    "elevated.hlsl"
    "endeavour.frag"
    "from-the-seas-to-the-stars.frag"
    "frozen-wasteland.frag"
    "kinder_painter.frag"
    "leizex.frag"
    "lunaquatic.frag"
    "mandelbulb.frag"
    "ohanami.frag"
    "orchard.frag"
    "oscars_chair.frag"
    "robin.frag"
    "slisesix.frag"
    "terrarium.frag"
    "the_real_party_is_in_your_pocket.frag"
    "valley_ball.glsl"
    "yx_long_way_from_home.frag"
    "moutard.frag"
]

let writer = new StringWriter()

let log fmt =
    let logger str =
        printf "%s" str
        writer.Write(str)

    Printf.ksprintf logger fmt

let compressionTest args filenames =
    let options = Options.init(args)
    let minified =
        use out = new StringWriter()
        let files = [|for f in filenames -> f, File.ReadAllText("tests/real/" + f)|]
        let minifier = Minifier(options, files)
        minifier.Format(out)
        // Crinkler works on bytes: don't pass .NET chars (UTF-16).
        System.Text.Encoding.UTF8.GetBytes(out.ToString())

    let pointer = &&minified.[0]
    log "%-40s " (match filenames with [f] -> f | f::_ -> f + " (and others)" | [] -> "?")
    log "%5d " minified.Length
    let compressedSize = Crinkler.ApproximateModels4k(pointer, minified.Length)
    log "=> %8.3f\n" compressedSize
    minified.Length, float compressedSize

let compressFile (file: string) =
    let langArg = if file.EndsWith("hlsl") then [|"--hlsl"|] else [||]
    let extraArgs = [|"--format"; "text"|]
    compressionTest (Array.append langArg extraArgs) [file]

let run () =
    Crinkler.InitCompressor() // Platform must be set to x64

    writer.GetStringBuilder().Clear() |> ignore<StringBuilder>

    // Tests for minifying multiple files together.
    // We don't have good examples of files that fit together, but these files use the same uniforms (e.g. time, tex0).
    let multifileInputs1 = ["clod.frag"; "leizex.frag"; "slisesix.frag"; "motion_blur.frag"; "mandel.frag"; "kaleidoscope.frag"]
    let multifileOutput1 = compressionTest [|"--format"; "text"|] multifileInputs1

    let multifileInputs2 = ["mouton/mouton.vert"; "mouton/mouton.frag"; "mouton/fxaa.frag"]
    let multifileOutput2 = compressionTest [|"--format"; "text"|] multifileInputs2

    let multifileInputs3 = ["vestige/music.frag"; "vestige/post.frag"; "vestige/render.frag"]
    let multifileOutput3 = compressionTest [|"--format"; "text"|] multifileInputs3

    // Tests for individual files.
    let sizes = multifileOutput1 :: multifileOutput2 :: multifileOutput3 :: List.map compressFile testFiles
    let minifiedSum = List.sumBy fst sizes
    let compressedSum = List.sumBy snd sizes
    log "Total: %5d => %9.3f\n" minifiedSum compressedSum

    File.WriteAllText("tests/compression_results.log", writer.ToString())
