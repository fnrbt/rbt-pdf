/// Parser tolerance and page-copy tests on small hand-built PDFs.
/// Run: dotnet run --project tests/Rbt.Pdf.Tests
module Rbt.Pdf.Tests.Program

open System
open System.Text
open Rbt.Pdf
open Rbt.Pdf.Types
open Rbt.Renderer
open Rbt.Pdf.Render.Render

let latin1 (s: string) = Encoding.Latin1.GetBytes s
let text (b: byte[]) = Encoding.Latin1.GetString b

/// A minimal PDF from (object number, body) pairs: header, objects, an xref
/// table, trailer and startxref, with correct offsets unless `layout` says
/// otherwise.
type Layout =
    { Prefix: string                 // bytes before %PDF (junk)
      OffsetsIncludePrefix: bool     // xref offsets counted from file start
      TrailerOnXRefLine: bool        // "trailer <<...>>" on one line
      OmitXRef: bool                 // no xref, trailer or startxref at all
      GarbleOffsets: bool            // every xref offset wrong
      StartXRefBogus: bool }         // startxref points into an object

let normal =
    { Prefix = ""; OffsetsIncludePrefix = false; TrailerOnXRefLine = false
      OmitXRef = false; GarbleOffsets = false; StartXRefBogus = false }

let build (layout: Layout) (objects: (int * string) list) (rootNum: int) =
    let sb = StringBuilder()
    sb.Append("%PDF-1.4\n%\xe2\xe3\xcf\xd3\n") |> ignore
    let offsets = Collections.Generic.Dictionary<int, int>()
    for num, body in objects do
        offsets.[num] <- sb.Length
        sb.Append($"{num} 0 obj\n{body}\nendobj\n") |> ignore
    let size = (objects |> List.map fst |> List.max) + 1
    if not layout.OmitXRef then
        let xrefPos = sb.Length
        sb.Append($"xref\n0 {size}\n0000000000 65535 f\r\n") |> ignore
        for n in 1 .. size - 1 do
            match offsets.TryGetValue n with
            | true, off ->
                let off =
                    if layout.GarbleOffsets then off + 3
                    elif layout.OffsetsIncludePrefix then off + layout.Prefix.Length
                    else off
                sb.Append(off.ToString("D10")).Append(" 00000 n\r\n") |> ignore
            | _ -> sb.Append("0000000000 00000 f\r\n") |> ignore
        let trailer = $"<</Size {size} /Root {rootNum} 0 R>>"
        if layout.TrailerOnXRefLine then sb.Append($"trailer {trailer}\n\n") |> ignore
        else sb.Append($"trailer\n{trailer}\n") |> ignore
        let startxref =
            if layout.StartXRefBogus then offsets.[rootNum] + 4
            elif layout.OffsetsIncludePrefix then xrefPos + layout.Prefix.Length
            else xrefPos
        sb.Append($"startxref\n{startxref}\n%%%%EOF\n") |> ignore
    Array.append (latin1 layout.Prefix) (latin1 (sb.ToString()))

/// One page with inline content "BT (Hello) Tj ET".
let onePage =
    [ 1, "<</Type /Catalog /Pages 2 0 R>>"
      2, "<</Type /Pages /Kids [3 0 R] /Count 1>>"
      3, "<</Type /Page /Parent 2 0 R /MediaBox [0 0 300 400] /Contents 4 0 R>>"
      4, "<</Length 18>>\nstream\nBT (Hello) Tj ET\n\nendstream" ]

let mutable failures = 0
let check name cond =
    if cond then printfn "ok   %s" name
    else
        failures <- failures + 1
        printfn "FAIL %s" name

let test name (f: unit -> unit) =
    try f ()
    with ex ->
        failures <- failures + 1
        printfn "FAIL %s: %s" name (ex.ToString())

let pageContent (doc: PdfDocument) (n: int) =
    let page = Pdf.getPageRefs doc |> List.item (n - 1)
    PageOps.getPageContents doc page |> text

let assertHello name (bytes: byte[]) =
    let doc = Pdf.openData bytes
    check $"{name}: one page" (Pdf.getPageRefs doc |> List.length = 1)
    check $"{name}: content" ((pageContent doc 1).Contains "BT (Hello) Tj ET")
    // And it survives a round trip through merge.
    let merged = Operations.merge [ doc ] |> Operations.toBytes |> Pdf.openData
    check $"{name}: merged content" ((pageContent merged 1).Contains "BT (Hello) Tj ET")

let renderFixture pageEntries parentEntries resources extraObjects content scale =
    let objects =
        [ yield 1, "<</Type /Catalog /Pages 2 0 R>>"
          yield 2, $"<</Type /Pages /Kids [3 0 R] /Count 1 {parentEntries}>>"
          yield 3, $"<</Type /Page /Parent 2 0 R {pageEntries} /Resources <<{resources}>> /Contents 4 0 R>>"
          yield 4, $"<</Length {String.length content}>>\nstream\n{content}\nendstream"
          yield! extraObjects ]
    let doc = Pdf.openData (build normal objects 1)
    renderPage (RenderOptions.native ()) doc 1 scale |> Option.get

let renderWidgetFixture (annotations: string) (acro: string) (objects: (int * string) list) =
    let page = $"<</Type /Page /Parent 2 0 R /MediaBox [0 0 180 120] /Annots [{annotations}]>>"
    let document =
        build normal ([1, $"<</Type /Catalog /Pages 2 0 R /AcroForm <<{acro}>>>>"
                       2, "<</Type /Pages /Kids [3 0 R] /Count 1>>"
                       3, page
                       ] @ objects) 1
    renderPage (RenderOptions.native ()) (Pdf.openData document) 1 1.0 |> Option.get

let renderContent content =
    let cmds, _, _, _ = renderFixture "/MediaBox [0 0 300 400]" "" "" [] content 1.0
    cmds

let rasterize (cmds, width, height, _) =
    let backend = Raster.create ()
    backend.Init (int (ceil width)) (int (ceil height))
    backend.Submit (Clear Color.white :: cmds)
    backend.Finish () |> Framebuffer.tryGetArray |> Option.get

let predictedImageFixtures () =
    let flate (bytes: byte[]) =
        use output = new IO.MemoryStream()
        do
            use stream = new IO.Compression.ZLibStream(output, IO.Compression.CompressionLevel.Fastest, true)
            stream.Write(bytes, 0, bytes.Length)
        output.ToArray()
    // One PNG Sub row containing red then green, with three components per pixel.
    let rgb = flate [|1uy;255uy;0uy;0uy;1uy;255uy;0uy|]
    let parms = "<</Predictor 15 /Columns 2 /Colors 3>>"
    let hex = latin1 "FF000000FF00"
    let predictedHex = Array.init (hex.Length+1) (fun i ->
        if i = 0 then 1uy elif i = 1 then hex.[0] else hex.[i-1] - hex.[i-2])
    let cases =
        [ "direct", "/FlateDecode", parms, rgb
          "indirect", "/FlateDecode", "6 0 R", rgb
          "array-last", "[/ASCIIHexDecode /FlateDecode]", "[null 6 0 R]", latin1 (Convert.ToHexString(rgb) + ">")
          "array-first", "[/FlateDecode /ASCIIHexDecode]", "[7 0 R null]", flate predictedHex ]
    let content = "20 0 0 10 0 0 cm /Im Do"
    cases |> List.map (fun (label, filter, dp, data) ->
        let image = $"<</Type /XObject /Subtype /Image /Width 2 /Height 1 /BitsPerComponent 8 /ColorSpace /DeviceRGB /Filter {filter} /DecodeParms {dp} /Length {data.Length}>>\nstream\n{text data}\nendstream"
        label, build normal
            [ 1,"<</Type /Catalog /Pages 2 0 R>>"
              2,"<</Type /Pages /Count 1 /Kids [3 0 R]>>"
              3,"<</Type /Page /Parent 2 0 R /MediaBox [0 0 20 10] /Contents 4 0 R /Resources <</XObject <</Im 5 0 R>>>>>>"
              4,$"<</Length {content.Length}>>\nstream\n{content}\nendstream"
              5,image; 6,parms; 7,"<</Predictor 15 /Columns 12>>" ] 1)

let predictedImageRegression () =
    for label, bytes in predictedImageFixtures () do
        let doc = Pdf.openData bytes
        let pixels = renderPage (RenderOptions.native ()) doc 1 1.0 |> Option.get |> rasterize
        check ("predicted RGB image: " + label)
            (pixels.[105] = Pixel.pack 0uy 0uy 255uy 255uy && pixels.[115] = Pixel.pack 0uy 255uy 0uy 255uy)

let joinedOperatorsFixture () =
    let stream (s: string) = $"<</Length {s.Length}>>\nstream\n{s}\nendstream"
    build normal
        [ 1,"<</Type /Catalog /Pages 2 0 R>>"
          2,"<</Type /Pages /Count 1 /Kids [3 0 R]>>"
          3,"<</Type /Page /Parent 2 0 R /MediaBox [0 0 40 8] /Resources <</XObject <</Im 8 0 R>>>> /Contents [4 0 R 5 0 R 6 0 R 7 0 R]>>"
          4,stream "q 16 0 0 8 0 0 cm /Im Do"
          5,stream "Q"
          // Do+Q+q has two real junctions. Qq later in this same stream does not.
          6,stream "q 0 0 1 rg 16 0 8 8 re f Q q 1 0 0 1 24 0 cm Qq 1 0 0 rg 0 0 8 8 re f Q q 8 0 0 8 32 0 cm /Im D"
          7,stream "o Q"
          8,"<</Type /XObject /Subtype /Image /Width 2 /Height 1 /ColorSpace /DeviceGray /BitsPerComponent 8 /Length 2>>\nstream\n\x40\xc0\nendstream" ] 1

let joinedOperatorsRegression () =
    let pixels = joinedOperatorsFixture () |> Pdf.openData |> fun doc ->
        renderPage (RenderOptions.native ()) doc 1 1.0 |> Option.get |> rasterize
    let sample x = pixels.[4*40+x]
    let gray n = Pixel.pack n n n 255uy
    check "a Do before a separate restore stream paints both samples" (sample 4 = gray 64uy && sample 12 = gray 192uy)
    check "the next paint restores page coordinates" (sample 20 = Pixel.pack 255uy 0uy 0uy 255uy)
    check "an unknown word within one stream stays unknown" (sample 28 = Pixel.pack 0uy 0uy 255uy 255uy)
    check "a valid operator split across streams stays intact" (sample 34 = gray 64uy && sample 38 = gray 192uy)

let joinedContentFixture () =
    let stream (s: string) = $"<</Length {s.Length}>>\nstream\n{s}\nendstream"
    build normal
        [ 1,"<</Type /Catalog /Pages 2 0 R>>"
          2,"<</Type /Pages /Count 1 /Kids [3 0 R]>>"
          3,"<</Type /Page /Parent 2 0 R /MediaBox [0 0 50 10] /Resources <<>> /Contents [4 0 R 5 0 R 6 0 R 7 0 R]>>"
          // A missing separator after Q must not leak the preceding cm.
          4,stream "q 1 0 0 1 40 0 cm 1 0 0 rg 0 0 10 10 re f Q"
          // The next two junctions intentionally split a number and image samples.
          5,stream "0.0 0 1 rg 0 0 10 10 re f 0 1 0 rg 10 0 1"
          6,stream "0 10 re f q 10 0 0 10 20 0 cm BI /W 1 /H 1 /CS /RGB /BPC 8 ID Q"
          7,stream "01 EI Q q 1 0 0 1 30 0 cm BX Q0 EX 0 0 0 rg 0 0 10 10 re f Q" ] 1

let joinedContentRegression () =
    let pixels = joinedContentFixture () |> Pdf.openData |> fun doc ->
        renderPage (RenderOptions.native ()) doc 1 1.0 |> Option.get |> rasterize
    check "Q and the next stream's color operand preserve painting positions"
        (pixels.[255] = Pixel.pack 255uy 0uy 0uy 255uy && pixels.[295] = Pixel.pack 0uy 0uy 255uy 255uy)
    check "a split width and active fill color survive the stream junction" (pixels.[265] = Pixel.pack 0uy 255uy 0uy 255uy)
    check "binary samples spanning streams remain byte-exact" (pixels.[275] = Pixel.pack 49uy 48uy 81uy 255uy)
    check "an unknown compatibility operator does not pop the graphics state" (pixels.[285] = Pixel.pack 0uy 0uy 0uy 255uy)

let deviceNShadingFixture () =
    let tint = "{ 0 }" // Map independent tints (u, v) to RGB (u, v, 0).
    let colors = "[/DeviceN [/Warm /Cool] /DeviceRGB 6 0 R << /Subtype /DeviceN >>]"
    let fn = "<</FunctionType 2 /Domain [0 1] /C0 [1 0] /C1 [0 1] /N 1>>"
    let shading = $"<</ShadingType 2 /ColorSpace 7 0 R /Coords [0 0 100 0] /Function {fn}>>"
    let content = "q 0 10 100 30 re W n /Gradient sh Q /Inks cs 0 0 10 10 re f 0.25 0.75 scn 10 0 10 10 re f"
    build normal
        [ 1,"<</Type /Catalog /Pages 2 0 R>>"
          2,"<</Type /Pages /Count 1 /Kids [3 0 R]>>"
          3,"<</Type /Page /Parent 2 0 R /MediaBox [0 0 100 40] /Contents 4 0 R /Resources <</Shading <</Gradient 5 0 R>> /ColorSpace <</Inks 7 0 R>>>>>>"
          4,$"<</Length {content.Length}>>\nstream\n{content}\nendstream"
          5,shading
          6,$"<</FunctionType 4 /Domain [0 1 0 1] /Range [0 1 0 1 0 1] /Length {tint.Length}>>\nstream\n{tint}\nendstream"
          7,colors ] 1

let deviceNShadingRegression () =
    let doc = deviceNShadingFixture () |> Pdf.openData
    let pixels = renderPage (RenderOptions.native ()) doc 1 1.0 |> Option.get |> rasterize
    for x in [10;50;90] do
        let p = pixels.[2000+x]
        let g = int ((float x+0.5)*255.0/100.0)
        check $"DeviceN gradient mixes independent tints at {x}"
            (abs(int (Pixel.r p) - (255-g)) < 3 && abs(int (Pixel.g p) - g) < 3 && Pixel.b p = 0uy)
    check "DeviceN initially sets every tint to one" (pixels.[3505] = Pixel.pack 0uy 255uy 255uy 255uy)
    check "DeviceN path uses both explicit tints" (pixels.[3515] = Pixel.pack 0uy 191uy 64uy 255uy)

let near expected actual = abs (expected - actual) < 0.0001

let testFont = "/Font <</F1 <</Type /Font /Subtype /Type1 /BaseFont /Helvetica /FirstChar 65 /LastChar 66 /Widths [500 250]>>>>"

// Observe page-space geometry and painting order, independent of grouping.
let rec drawingEvents matrix clipped commands =
    [ for cmd in commands do
        match cmd with
        | Group (m, _, children) ->
            yield! drawingEvents (Matrix3x2.multiply m matrix) clipped children
        | Clip (_, _, children) -> yield! drawingEvents matrix true children
        | TransparencyGroup (_, _, _, _, _, children)
        | ColorManagedGroup (_, _, _, _, _, _, children)
        | ColorManagedGroup4 (_, _, _, _, _, _, children) ->
            yield! drawingEvents matrix clipped children
        | WithShape (_, children) -> yield! drawingEvents matrix clipped children
        | Components4 (first, _) -> yield! drawingEvents matrix clipped [first]
        | FillPath (segments, _, _) | StrokePath (segments, _) ->
            yield "path", clipped, [ for seg in segments do
                                        match seg with
                                        | MoveTo p | LineTo p -> yield Matrix3x2.transformVec2 matrix p
                                        | CubicTo (a, b, c) ->
                                            yield Matrix3x2.transformVec2 matrix a
                                            yield Matrix3x2.transformVec2 matrix b
                                            yield Matrix3x2.transformVec2 matrix c
                                        | _ -> () ]
        | DrawGlyphs (origin, _, _) ->
            yield "text", clipped, [Matrix3x2.transformVec2 matrix origin]
        | _ -> () ]

let renderPixels content =
    let backend = Raster.create ()
    backend.Init 300 400
    backend.Submit (Clear Color.white :: renderContent content)
    backend.Finish () |> Framebuffer.tryGetArray |> Option.get

let rgbJpeg =
    // 8x8 red JFIF/Y'CbCr JPEG with no embedded profile or orientation.
    Convert.FromBase64String("/9j/4AAQSkZJRgABAgAAAQABAAD//gAQTGF2YzYyLjExLjEwMAD/2wBDAAgEBAQEBAUFBQUFBQYGBgYGBgYGBgYGBgYHBwcICAgHBwcGBgcHCAgICAkJCQgICAgJCQoKCgwMCwsODg4RERT/xABMAAEBAAAAAAAAAAAAAAAAAAAABgEBAQAAAAAAAAAAAAAAAAAABgcQAQAAAAAAAAAAAAAAAAAAAAARAQAAAAAAAAAAAAAAAAAAAAD/wAARCAAIAAgDASIAAhEAAxEA/9oADAMBAAIRAxEAPwCLAE1/f//Z")
let darkRgbJpeg =
    // Constant dark RGB #336699, retaining a nonzero K when blended in CMYK.
    Convert.FromBase64String("/9j/4AAQSkZJRgABAQAAAQABAAD/2wBDAAIBAQEBAQIBAQECAgICAgQDAgICAgUEBAMEBgUGBgYFBgYGBwkIBgcJBwYGCAsICQoKCgoKBggLDAsKDAkKCgr/2wBDAQICAgICAgUDAwUKBwYHCgoKCgoKCgoKCgoKCgoKCgoKCgoKCgoKCgoKCgoKCgoKCgoKCgoKCgoKCgoKCgoKCgoKCgr/wAARCAAIAAgDASIAAhEBAxEB/8QAFQABAQAAAAAAAAAAAAAAAAAAAAj/xAAUEAEAAAAAAAAAAAAAAAAAAAAA/8QAFQEBAQAAAAAAAAAAAAAAAAAABwj/xAAUEQEAAAAAAAAAAAAAAAAAAAAA/9oADAMBAAIRAxEAPwCcwFEAd//Z")

let grayJpeg =
    // Single-component 8x8 JPEG: unit quantization, zero DC, AC EOB = gray 128.
    Convert.FromBase64String("/9j/2wBDAAEBAQEBAQEBAQEBAQEBAQEBAQEBAQEBAQEBAQEBAQEBAQEBAQEBAQEBAQEBAQEBAQEBAQEBAQEBAQEBAQEBAQH/wAALCAAIAAgBAREA/8QAJgABAAAAAAAAAAAAAAAAAAAAABABAAAAAAAAAAAAAAAAAAAAAP/aAAgBAQAAPwA//9k=")

let cmykJpeg =
    // 8x8 constant CMYK (0,128,128,0) with Adobe APP14 transform zero.
    Convert.FromBase64String("/9j/7gAOQWRvYmUAZAAAAAAA/9sAQwABAQEBAQEBAQEBAQEBAQEBAQEBAQEBAQEBAQEBAQEBAQEBAQEBAQEBAQEBAQEBAQEBAQEBAQEBAQEBAQEBAQEBAQEB/8AAFAgACAAIBAERAAIRAAMRAAQRAP/EACcAAAIAAAAAAAAAAAAAAAAAAAALEAEAAAAAAAAAAAAAAAAAAAAA/9oADgQBAAIAAwAEAAA/AF/4Bf8Av//Z")

// ------------------------------------------------------------ encryption
/// The host side of Encryption.Crypto, on System.Security.Cryptography.
let netCrypto : Encryption.Crypto =
    let aes (key: byte[]) =
        let a = Security.Cryptography.Aes.Create()
        a.Key <- key
        a
    { Md5 = fun b -> async { return Security.Cryptography.MD5.HashData b }
      Sha256 = fun b -> async { return Security.Cryptography.SHA256.HashData b }
      Sha384 = fun b -> async { return Security.Cryptography.SHA384.HashData b }
      Sha512 = fun b -> async { return Security.Cryptography.SHA512.HashData b }
      AesCbcEncrypt = fun key iv data -> async { use a = aes key in return a.EncryptCbc(data, iv, Security.Cryptography.PaddingMode.None) }
      AesCbcDecrypt = fun key iv data -> async { use a = aes key in return a.DecryptCbc(data, iv, Security.Cryptography.PaddingMode.None) } }

/// Test-side encryptor (the spec's encryption algorithms, written apart from
/// the library's decryption) for RC4-128 (R3), AES-128 (R4) and AES-256 (R6).
module Encrypt =
    open System.Security.Cryptography
    let md5 (b: byte[]) = MD5.HashData b
    let pad =
        [| 0x28uy; 0xBFuy; 0x4Euy; 0x5Euy; 0x4Euy; 0x75uy; 0x8Auy; 0x41uy; 0x64uy; 0x00uy; 0x4Euy; 0x56uy; 0xFFuy; 0xFAuy; 0x01uy; 0x08uy
           0x2Euy; 0x2Euy; 0x00uy; 0xB6uy; 0xD0uy; 0x68uy; 0x3Euy; 0x80uy; 0x2Fuy; 0x0Cuy; 0xA9uy; 0xFEuy; 0x64uy; 0x53uy; 0x69uy; 0x7Auy |]
    let padded (pw: string) = let b = latin1 pw in Array.append b (Array.sub pad 0 (32 - b.Length))
    let rc4 (key: byte[]) (data: byte[]) =
        let s = Array.init 256 id
        let mutable j = 0
        for i in 0 .. 255 do
            j <- (j + s.[i] + int key.[i % key.Length]) % 256
            let t = s.[i] in s.[i] <- s.[j]; s.[j] <- t
        let mutable i = 0
        j <- 0
        data |> Array.map (fun b ->
            i <- (i + 1) % 256
            j <- (j + s.[i]) % 256
            let t = s.[i] in s.[i] <- s.[j]; s.[j] <- t
            b ^^^ byte s.[(s.[i] + s.[j]) % 256])
    let xorKey (key: byte[]) i = key |> Array.map (fun b -> b ^^^ byte i)
    let aesRaw encrypt (key: byte[]) (iv: byte[]) (data: byte[]) mode =
        use a = Aes.Create()
        a.Key <- key
        if encrypt then a.EncryptCbc(data, iv, mode) else a.DecryptCbc(data, iv, mode)
    let hash2B (pw: byte[]) (salt: byte[]) (udata: byte[]) =
        let mutable k = SHA256.HashData(Array.concat [ pw; salt; udata ])
        let mutable round = 0
        let mutable e = Array.empty
        while round < 64 || int e.[e.Length - 1] > round - 32 do
            let k1 = Array.concat [ pw; k; udata ]
            e <- aesRaw true (Array.sub k 0 16) (Array.sub k 16 16) (Array.concat (List.replicate 64 k1)) PaddingMode.None
            let m = Numerics.BigInteger(Array.append (Array.rev (Array.sub e 0 16)) [| 0uy |]) % Numerics.BigInteger 3
            k <- (if m.IsZero then SHA256.HashData e elif m.IsOne then SHA384.HashData e else SHA512.HashData e)
            round <- round + 1
        Array.sub k 0 32
    let le32 (v: int) = BitConverter.GetBytes v

    /// `plain` encrypted with revision `r` (3, 4 or 6), P = `p`.
    let pdf (r: int) (user: string) (owner: string) (p: int) (plain: byte[]) =
        let doc = Pdf.openData plain
        let id0 = Array.init 16 (fun i -> byte (i * 7 + 1))
        let objects =
            [ for n in 1 .. doc.XRef.Length - 1 do
                match doc.XRef.[n] with
                | InUse _ -> yield n, Pdf.deref doc (PdfIndirect (n, 0))
                | _ -> () ]
        let hex (b: byte[]) = "<" + bytesToHex b + ">"
        let fileKey, encDict =
            if r = 6 then
                let fk = RandomNumberGenerator.GetBytes 32
                let salts = RandomNumberGenerator.GetBytes 32
                let vs, ks, ovs, oks = salts.[0..7], salts.[8..15], salts.[16..23], salts.[24..31]
                let u = Array.concat [ hash2B (Encoding.UTF8.GetBytes user) vs [||]; vs; ks ]
                let ue = aesRaw true (hash2B (Encoding.UTF8.GetBytes user) ks [||]) (Array.zeroCreate 16) fk PaddingMode.None
                let o = Array.concat [ hash2B (Encoding.UTF8.GetBytes owner) ovs u; ovs; oks ]
                let oe = aesRaw true (hash2B (Encoding.UTF8.GetBytes owner) oks u) (Array.zeroCreate 16) fk PaddingMode.None
                fk, $"<</Filter /Standard /V 5 /R 6 /Length 256 /CF <</StdCF <</CFM /AESV3 /AuthEvent /DocOpen /Length 32>>>> /StmF /StdCF /StrF /StdCF /O {hex o} /U {hex u} /OE {hex oe} /UE {hex ue} /P {p} /Perms {hex (Array.zeroCreate 16)}>>"
            else
                let n = 16
                let iterate (h: byte[]) = let mutable h = h in (for _ in 1 .. 50 do h <- md5 (Array.sub h 0 n)); Array.sub h 0 n
                let ok = iterate (md5 (padded owner))
                let mutable o = rc4 ok (padded user)
                for i in 1 .. 19 do o <- rc4 (xorKey ok i) o
                let fk = iterate (md5 (Array.concat [ padded user; o; le32 p; id0 ]))
                let mutable u = rc4 fk (md5 (Array.append pad id0))
                for i in 1 .. 19 do u <- rc4 (xorKey fk i) u
                let u = Array.append u (Array.zeroCreate 16)
                let filters = if r = 4 then "/V 4 /R 4 /Length 128 /CF <</StdCF <</CFM /AESV2 /Length 16>>>> /StmF /StdCF /StrF /StdCF" else "/V 2 /R 3 /Length 128"
                fk, $"<</Filter /Standard {filters} /O {hex o} /U {hex u} /P {p}>>"
        let objKey num =
            if r = 6 then fileKey
            else
                let salt = if r = 4 then "sAlT"B else [||]
                let h = md5 (Array.concat [ fileKey; [| byte num; byte (num >>> 8); byte (num >>> 16); 0uy; 0uy |]; salt ])
                Array.sub h 0 16
        let enc num (data: byte[]) =
            if r = 3 then rc4 (objKey num) data
            else
                let iv = RandomNumberGenerator.GetBytes 16
                Array.append iv (aesRaw true (objKey num) iv data PaddingMode.PKCS7)
        let rec strings num obj =
            match obj with
            | PdfString b -> PdfString (enc num b)
            | PdfArray xs -> PdfArray (xs |> List.map (strings num))
            | PdfDict d -> PdfDict (d |> Map.map (fun _ v -> strings num v))
            | PdfStream (h, data) -> PdfStream (h |> Map.map (fun _ v -> strings num v), enc num data)
            | o -> o
        let encNum = (objects |> List.map fst |> List.max) + 1
        let sb = StringBuilder()
        sb.Append("%PDF-1.7\n") |> ignore
        let offsets = Collections.Generic.Dictionary<int, int>()
        for num, obj in objects do
            offsets.[num] <- sb.Length
            sb.Append($"{num} 0 obj\n").Append(Output.serialize (strings num obj)).Append("\nendobj\n") |> ignore
        offsets.[encNum] <- sb.Length
        sb.Append($"{encNum} 0 obj\n{encDict}\nendobj\n") |> ignore
        let xrefPos = sb.Length
        sb.Append($"xref\n0 {encNum + 1}\n0000000000 65535 f \n") |> ignore
        for n in 1 .. encNum do
            match offsets.TryGetValue n with
            | true, off -> sb.Append(off.ToString("D10")).Append(" 00000 n \n") |> ignore
            | _ -> sb.Append("0000000000 00000 f \n") |> ignore
        sb.Append($"trailer\n<</Size {encNum + 1} /Root 1 0 R /Encrypt {encNum} 0 R /ID [{hex id0} {hex id0}]>>\nstartxref\n{xrefPos}\n%%%%EOF\n") |> ignore
        latin1 (sb.ToString())

// The page tree lives inside one encrypted object stream. A wide direct
// array and many compressed members exercise both kinds of serial traversal.
let bulkRc4Fixture () =
    let stream header (s: string) = $"<<{header} /Length {s.Length}>>\nstream\n{s}\nendstream"
    let count = 1536
    let first = 7
    let last = first + count - 1
    let xrefNum = last + 1
    let page n = $"<</Type /Page /Parent 2 0 R /MediaBox [0 0 20 20] /Contents {n} 0 R>>"
    let index, members = StringBuilder(), StringBuilder()
    for i in 0 .. count - 1 do
        index.Append($"{first + i} {members.Length} ") |> ignore
        members.Append(if i = 0 then page 3 elif i = count - 1 then page 4 else "null").Append('\n') |> ignore
    let markers = String.replicate 512 "0 "
    let encrypted =
        build normal
            [ 1, $"<</Type /Catalog /Pages 2 0 R /Markers [(first) {markers}(last)]>>"
              2, $"<</Type /Pages /Kids [{first} 0 R {last} 0 R] /Count 2>>"
              3, stream "" "1 0 0 rg 5 5 10 10 re f"
              4, stream "" "0 0 1 rg 5 5 10 10 re f"
              5, stream $"/Type /ObjStm /N {count} /First {index.Length}" (string index + string members) ] 1
        |> Encrypt.pdf 3 "" "owner" -1052
    // The unencrypted incremental xref locates the compressed objects. The
    // /Prev section supplies all direct objects, including /Encrypt.
    let baseDoc = Pdf.openData encrypted
    let prev = (text encrypted).Split("startxref\n").[1].Split('\n').[0]
    let id = Output.serialize baseDoc.Trailer.["ID"]
    let entries = ResizeArray<byte>()
    let entry tag n slot =
        entries.AddRange [| tag; byte (n >>> 16); byte (n >>> 8); byte n; byte (slot >>> 8); byte slot |]
    for slot in 0 .. count - 1 do entry 2uy 5 slot
    entry 1uy encrypted.Length 0
    let header = $"/Type /XRef /Size {xrefNum + 1} /Index [{first} {count + 1}] /W [1 3 2] /Prev {prev} /Root 1 0 R /Encrypt 6 0 R /ID {id}"
    let xref = stream header (text (entries.ToArray()))
    Array.append encrypted (latin1 $"{xrefNum} 0 obj\n{xref}\nendobj\nstartxref\n{encrypted.Length}\n%%%%EOF\n")

let bulkRc4Regression () =
    let encrypted = bulkRc4Fixture ()
    let decrypt password = Encryption.decrypt netCrypto password encrypted |> Async.RunSynchronously
    let result = decrypt ""
    let doc = Pdf.openData result.Data
    check "bulk RC4: regular user retains restricted access" (not result.Owner && not result.Permissions.Modify)
    check "bulk RC4: wrong password rejected"
        (try decrypt "wrong" |> ignore; false with e -> e.Message = "The password is not correct for this PDF.")
    check "bulk RC4: both object-stream pages and their encrypted drawing streams survive"
        (not (Encryption.isEncrypted doc) && Pdf.getPageRefs doc |> List.length = 2
         && (pageContent doc 1).Contains("1 0 0 rg") && (pageContent doc 2).Contains("0 0 1 rg"))
    check "bulk RC4: decrypts strings at both ends of the wide direct array"
        (match Pdf.dictGet doc "Markers" (PdfIndirect (1, 0)) with
         | Some (PdfArray values) -> List.head values = PdfString "first"B && List.last values = PdfString "last"B
         | _ -> false)

// Same annotation-only page for a valid encrypted PDF and an old writer that
// emitted bare '#' in names. Both its dictionary and its content use the image name.
let stampFixture stampName imageName left =
    let stream header (bytes: string) =
        $"<<{header} /Length {bytes.Length}>>\nstream\n{bytes}\nendstream"
    let stamp rect flags =
        $"<</Subtype /Stamp /Name {stampName} /F {flags} /Rect [{rect}] /AP <</N 6 0 R>>>>"
    let objects =
        [ 1, "<</Type /Catalog /Pages 2 0 R>>"
          2, "<</Type /Pages /Kids [3 0 R] /Count 1>>"
          3, "<</Type /Page /Parent 2 0 R /MediaBox [0 0 80 60] /Annots [4 0 R 5 0 R]>>"
          4, stamp $"{left} 10 50 30" 132 // Print + Locked: visible on screen
          5, stamp "10 35 50 55" 164 // also NoView
          6, stream ($"/Subtype /Form /BBox [0 0 2 1] /Resources <</XObject <<{imageName} 7 0 R>>>>") ($"2 0 0 1 0 0 cm {imageName} Do")
          7, stream "/Subtype /Image /Width 2 /Height 1 /ColorSpace /DeviceRGB /BitsPerComponent 8" "\xff\x00\x00\x00\x00\xff" ]
    build normal objects 1

let encryptedStampFixture () =
    stampFixture "/#2341Sample" "/Tile#2342#20#2F#FE" "0.00000001" |> Encrypt.pdf 6 "" "owner" -4

let encryptedStampRegression () =
    let plain = encryptedStampFixture () |> Encryption.decrypt netCrypto "" |> Async.RunSynchronously
    for label, bytes, expected in
        ["decrypted", plain.Data, "#41Sample"; "legacy", stampFixture "/#Sample" "/Tile#" "1.0E-08", "#Sample"] do
        let doc = Pdf.openData bytes
        check $"{label}: preserves the literal stamp name"
            (Pdf.dictGet doc "Name" (PdfIndirect (4, 0)) = Some (PdfName expected))
        check $"{label}: preserves the small placement coordinate"
            (match Pdf.dictGet doc "Rect" (PdfIndirect (4, 0)) with
             | Some (PdfArray (PdfReal x :: _)) -> x = 1e-8
             | _ -> false)
        for scale in [1.0; 1.5] do
            let pixels = renderPage (RenderOptions.native ()) doc 1 scale |> Option.get |> rasterize
            let pixel x y = pixels.[int (float y * scale) * int (80. * scale) + int (float x * scale)]
            check $"{label} stamp at {scale}x: red and blue image halves inside Rect"
                (pixel 18 40 = Pixel.pack 0uy 0uy 255uy 255uy && pixel 42 40 = Pixel.pack 255uy 0uy 0uy 255uy)
            check $"{label} stamp at {scale}x: outside Rect and NoView stamp remain white"
                (pixel 65 40 = 0xffffffffu && pixel 18 15 = 0xffffffffu)
    for n in [1e-8; -2.5e-22; 1.25e25] do
        let token = Output.serialize (PdfReal n)
        check $"serialized real {n} is a plain decimal and round trips"
            (token.TrimEnd() |> Seq.forall (fun c -> Char.IsDigit c || c = '-' || c = '.')
             && Parser.parseObj (Lexer.create (latin1 token) 0) = PdfReal n)

let freeTextEncodingFixture () =
    let stream header (data: string) = $"<<{header} /Length {data.Length}>>\nstream\n{data}\nendstream"
    build normal
        [ 1, "<</Type /Catalog /Pages 2 0 R>>"
          2, "<</Type /Pages /Kids [3 0 R] /Count 1>>"
          3, "<</Type /Page /Parent 2 0 R /MediaBox [0 0 80 60] /Annots [4 0 R]>>"
          4, "<</Type /Annot /Subtype /FreeText /F 4 /Rect [10 20 60 40] /AP <</N 5 0 R>>>>"
          5, stream "/Subtype /Form /BBox [10 20 60 40] /Matrix [1 0 0 1 -10 -20] /Resources <</Font <</F0 6 0 R>>>>"
                 "1 0 0 rg BT /F0 12 Tf 1 0 0 1 18 23 Tm <01> Tj ET"
          6, "<</Type /Font /Subtype /Type3 /FontBBox [0 0 1000 1000] /FontMatrix [.001 0 0 .001 0 0] /FirstChar 1 /LastChar 1 /Widths [1000] /Encoding 7 0 R /CharProcs <</Custom 9 0 R>>>>"
          7, "<</Type /Encoding /Differences 8 0 R>>"
          8, "[1 /Custom]"
          9, stream "" "1000 0 0 0 1000 1000 d1 0 0 1000 1000 re f" ] 1

let freeTextEncodingRegression () =
    let doc = Pdf.openData (freeTextEncodingFixture ())
    let pixels = renderPage (RenderOptions.native ()) doc 1 1.0 |> Option.get |> rasterize
    check "FreeText paints the Type3 CharProc selected by indirect Differences"
        (pixels.[30*80+24] = Pixel.pack 0uy 0uy 255uy 255uy && pixels.[30*80+35] = 0xffffffffu)

// Self-contained three-glyph TrueType font: .notdef is empty, glyphs 1 and 2
// are rectangles in the left and right halves of the em. The (3,0) cmap maps
// F041/F042 to 1/2; its MacRoman and Windows Unicode cmaps map A/B to 2/1.
let symbolicCmapFixture () =
    use stream = Reflection.Assembly.GetExecutingAssembly().GetManifestResourceStream("symbol-rectangles.base64")
    use reader = new IO.StreamReader(stream)
    let data = text (Convert.FromBase64String(reader.ReadToEnd()))
    let content = "BT /Sym 20 Tf 10 40 Td (AB) Tj ET BT /Latin 20 Tf 10 10 Td (AB) Tj ET"
    let font encoding descriptor =
        $"<</Type /Font /Subtype /TrueType /BaseFont /SymbolFixture /FirstChar 65 /LastChar 66 /Widths [1000 1000] /FontDescriptor {descriptor} 0 R {encoding}>>"
    let descriptor flags =
        $"<</Type /FontDescriptor /FontName /SymbolFixture /Flags {flags} /FontBBox [100 200 900 800] /Ascent 800 /Descent -200 /CapHeight 800 /ItalicAngle 0 /StemV 80 /FontFile2 9 0 R>>"
    build normal
        [ 1, "<</Type /Catalog /Pages 2 0 R>>"
          2, "<</Type /Pages /Kids [3 0 R] /Count 1>>"
          3, "<</Type /Page /Parent 2 0 R /MediaBox [0 0 60 70] /Resources <</Font <</Sym 5 0 R /Latin 6 0 R>>>> /Contents 4 0 R>>"
          4, $"<</Length {content.Length}>>\nstream\n{content}\nendstream"
          5, font "" 7
          6, font "/Encoding /WinAnsiEncoding" 8
          7, descriptor "10 0 R"
          8, descriptor "32"
          9, $"<</Length {data.Length} /Length1 {data.Length}>>\nstream\n{data}\nendstream"
          10, "4" ] 1

let symbolicCmapRegression () =
    let doc = Pdf.openData (symbolicCmapFixture ())
    let pixels = renderPage (RenderOptions.native ()) doc 1 1.0 |> Option.get |> rasterize
    let row y = [for x in [15; 25; 35; 45] -> pixels.[y * 60 + x] = 0xff000000u]
    check "Windows Symbol byte codes select left/right glyphs" (row 20 = [true; false; false; true])
    check "nonsymbolic WinAnsi A/B still select Unicode right/left glyphs" (row 50 = [false; true; true; false])

let readOnlyFontRegression () =
    let session width1 width2 =
        let page font = $"<</Type /Page /Parent 2 0 R /MediaBox [0 0 60 60] /Resources <</Font <</F {font} 0 R>>>> /Contents 5 0 R>>"
        let font width = $"<</Type /Font /Subtype /Type1 /BaseFont /Helvetica /FirstChar 65 /LastChar 65 /Widths [{width}] /ToUnicode 8 0 R>>"
        let stream (body: string) = $"<</Length {body.Length}>>\nstream\n{body}\nendstream"
        let bytes = build normal
                        [ 1, "<</Type /Catalog /Pages 2 0 R>>"
                          2, "<</Type /Pages /Kids [3 0 R 4 0 R] /Count 2>>"
                          3, page 6; 4, page 7; 5, stream "BT /F 20 Tf 10 30 Td (A) Tj ET"
                          6, font width1; 7, font width2; 8, stream "/Labels usecmap" ] 1
        ReadOnlyPageRenderer(Pdf.openData bytes)
    let options label =
        let cmap = latin1 $"1 beginbfchar\n<41> <{label}>\nendbfchar"
        { RenderOptions.native () with CMaps = Map.ofList ["Labels", cmap] }
    let selected (renderer: ReadOnlyPageRenderer) opts page scale =
        let _, _, _, boxes = renderer.RenderPage opts page scale |> Option.get
        boxes |> Array.map (fun b -> b.Char, b.W)
    let first, other = session 300 900, session 500 700
    let alpha, beta = options "03B1", options "03B2"
    check "session fonts distinguish dictionaries, documents, zoom and CMaps"
        (selected first alpha 1 1.0 = [|"α", 6.0|] &&
         selected first alpha 2 1.0 = [|"α", 18.0|] &&
         selected other alpha 1 1.0 = [|"α", 10.0|] &&
         selected first alpha 1 2.0 = [|"α", 12.0|] &&
         selected first beta 1 1.0 = [|"β", 6.0|])

let private runTests () =
    test "FreeText appearance with indirect font encoding differences" freeTextEncodingRegression
    test "baseline" (fun () -> assertHello "baseline" (build normal onePage 1))
    JpxRegression.run test check

    test "JBIG2 page and PDF image dimensions" (fun () ->
        let uint32Bytes n =
            [| byte (n >>> 24); byte (n >>> 16); byte (n >>> 8); byte n |]
        let pageInfo pageWidth pageHeight =
            Array.concat
                [ [| 0uy; 0uy; 0uy; 0uy; 48uy; 0uy; 1uy; 0uy; 0uy; 0uy; 19uy |]
                  uint32Bytes pageWidth; uint32Bytes pageHeight
                  Array.zeroCreate 8; [| 4uy; 0uy; 0uy |] ]
        let decode data w h = Rbt.Pdf.Render.Jbig2Decode.decode data None w h
        let data = pageInfo 9 2
        check "JBIG2 crops to PDF row stride and pads height"
            (decode data 8 3 = Some [| 0uy; 0uy; 255uy |])
        check "JBIG2 pads outside page bounds even with black default"
            (decode data 10 2 = Some [| 0uy; 127uy; 0uy; 127uy |])
        check "JBIG2 rejects zero page width" (decode (pageInfo 0 2) 8 2 = None))

    test "JBIG2 extreme adaptive coordinates stay outside bitmap" (fun () ->
        let data = Array.create 64 0x55uy
        let context () = Rbt.Pdf.Render.Jbig2Bitmaps.Context(data, 0, data.Length)
        let generic dx =
            Rbt.Pdf.Render.Jbig2Bitmaps.decodeBitmap false 3 3 3 false None [| dx, 0 |] (context ())
        check "JBIG2 generic coordinate arithmetic does not wrap"
            (generic Int32.MinValue = generic (-1000))
        let reference = [| [| 1uy; 0uy; 1uy |]; [| 0uy; 1uy; 0uy |] |]
        let refinement offset adaptive =
            Rbt.Pdf.Render.Jbig2Bitmaps.decodeRefinement 3 2 0 reference offset offset true
                [| (-1, 0); (adaptive, adaptive) |] (context ())
        check "JBIG2 refinement coordinate arithmetic does not wrap"
            (refinement Int32.MinValue Int32.MaxValue = refinement 1000 (-1000)))

    test "JPX odd-phase multilevel tiles reconstruct pixels" (fun () ->
        // Generated from the formula below using FFmpeg jpeg2000, dwt53,
        // 32x24 tiles in a 64x48 image (six decomposition levels).
        use stream = Reflection.Assembly.GetExecutingAssembly().GetManifestResourceStream("jpx-tiled.base64")
        use reader = new IO.StreamReader(stream)
        let data = Convert.FromBase64String(reader.ReadToEnd())
        match Rbt.Pdf.Render.JpxDecode.decode data with
        | Some (64, 48, 3, pixels) ->
            let mutable matches = true
            for y in 0 .. 47 do
                for x in 0 .. 63 do
                    let i = (y * 64 + x) * 3
                    matches <- matches
                        && int pixels.[i] = (x * 4 + y * 3) % 256
                        && int pixels.[i+1] = (y * 5 + (x / 8 % 2) * 100) % 256
                        && int pixels.[i+2] = ((x / 8 + y / 8) % 2) * 255
            check "all tiled JPX RGB samples match source pixels" matches
        | _ -> check "tiled JPX dimensions and components" false)

    test "JPX tiled irreversible color transform reconstructs pixels" (fun () ->
        // OpenJPEG: same 64x48 source formula, 32x24 tiles, four resolution
        // levels, irreversible 9/7 and MCT. Expected pixels decoded by FFmpeg.
        use stream = Reflection.Assembly.GetExecutingAssembly().GetManifestResourceStream("jpx-tiled-mct.base64")
        use reader = new IO.StreamReader(stream)
        let data = Convert.FromBase64String(reader.ReadToEnd())
        match Rbt.Pdf.Render.JpxDecode.decode data with
        | Some (64, 48, 3, pixels) ->
            let digest = Security.Cryptography.SHA256.HashData pixels |> Convert.ToHexStringLower
            check "tiled irreversible MCT pixels match independent decoder"
                (digest = "a9070589b0c09b9a70cc23f04447295ddd863f2bef6509994f898a73c96fe7e9")
        | _ -> check "irreversible MCT JPX dimensions and components" false)

    test "simple fonts retain byte codes despite a wider ToUnicode codespace" (fun () ->
        let cmap = "1 begincodespacerange\n<0000> <FFFF>\nendcodespacerange\n2 beginbfchar\n<41> <0041>\n<42> <0042>\nendbfchar\n"
        let font = "<</Type /Font /Subtype /Type1 /BaseFont /Helvetica /Encoding /WinAnsiEncoding /FirstChar 65 /LastChar 66 /Widths [600 600] /ToUnicode 6 0 R>>"
        let mapped = $"<</Length {cmap.Length}>>\nstream\n{cmap}endstream"
        let commands, width, height, chars =
            renderFixture "/MediaBox [0 0 100 100]" "" "/Font <</F1 5 0 R>>"
                [5,font; 6,mapped] "BT /F1 20 Tf 10 50 Td (AB) Tj ET" 1.0
        check "both simple-font characters remain readable" (chars |> Array.map (fun box -> box.Char) = [|"A"; "B"|])
        let expected = renderFixture "/MediaBox [0 0 100 100]" "" "/Font <</F1 5 0 R>>"
                           [5,font.Replace(" /ToUnicode 6 0 R", "")] "BT /F1 20 Tf 10 50 Td (AB) Tj ET" 1.0 |> rasterize
        check "ToUnicode codespace cannot change simple-font painted glyphs"
            (rasterize (commands, width, height, chars) = expected))

    test "symbolic and Unicode TrueType encodings select distinct visible glyphs" symbolicCmapRegression
    test "read-only viewer font identity" readOnlyFontRegression

    test "symbolic TrueType format-0 cmap maps PDF bytes to glyphs" (fun () ->
        let data = Array.zeroCreate<byte> 302
        data.[5] <- 1uy
        latin1 "cmap" |> Array.iteri (fun i b -> data.[12+i] <- b)
        data.[23] <- 28uy
        data.[31] <- 1uy
        data.[33] <- 1uy
        data.[39] <- 12uy
        data.[42] <- 1uy
        data.[43] <- 6uy
        data.[47] <- 3uy
        let descriptor = PdfDict (Map.ofList ["Flags", PdfInt 4L; "FontFile2", PdfStream (Map.empty, data)])
        let font = PdfDict (Map.ofList ["Subtype", PdfName "TrueType"; "FontDescriptor", descriptor])
        let resources = PdfDict (Map.ofList ["Font", PdfDict (Map.ofList ["F1", font])])
        let info = FontResolve.resolve (Pdf.openData (build normal onePage 1)) resources "F1"
        check "format-0 byte selects embedded glyph, not Unicode fallback"
            (info.ByteToGlyph |> Option.exists (fun map -> map.[1] = 3 && map.[2] = 0)))

    test "annotation-only pages place normal appearances and respect state and visibility" (fun () ->
        let red = "1 0 0 rg -100 -100 300 300 re f\n"
        let blue = "0 0 1 rg -100 -100 300 300 re f\n"
        let form paint = $"<</Subtype /Form /BBox [0 0 100 20] /Matrix [1 0 0 1 10 0] /Length {String.length paint}>>\nstream\n{paint}endstream"
        let objects =
            [ 5, "<</Type /Annot /Subtype /Widget /Rect [10 20 60 50] /AS /On /AP <</N <</Off 6 0 R /On 7 0 R>>>>>>"
              6, form red
              7, form blue
              8, "<</Type /Annot /Subtype /Widget /Rect [65 20 95 50] /F 32 /AP <</N 6 0 R>>>>" ]
        let pixels = renderFixture "/MediaBox [0 0 100 100] /Annots [5 0 R 8 0 R]" "" "" objects "" 1.0 |> rasterize
        check "selected normal appearance lands in annotation Rect" (pixels.[65*100+35] = Pixel.pack 255uy 0uy 0uy 255uy)
        check "appearance overflow is clipped" (pixels.[65*100+5] = 0xffffffffu)
        check "NoView appearance is absent" (pixels.[65*100+80] = 0xffffffffu))

    test "annotation appearances retain transformed Form clipping and transparency groups" (fun () ->
        let paint = "1 0 0 rg -100 -100 300 300 re f /Difference gs 0 0 1 rg -100 -100 300 300 re f"
        let form = $"<</Subtype /Form /BBox [0 0 10 10] /Matrix [1 1 -1 1 0 0] /Group <</S /Transparency /I true>> /Resources <</ExtGState <</Difference <</BM /Difference>>>>>> /Length {paint.Length}>>\nstream\n{paint}endstream"
        let objects = [5, "<</Type /Annot /Subtype /Widget /Rect [10 10 90 90] /AP <</N 6 0 R>>>>"; 6,form]
        let pixels = renderFixture "/MediaBox [0 0 100 100] /Annots [5 0 R]" "" "" objects "" 1.0 |> rasterize
        check "appearance group blends its paints" (pixels.[50*100+50] = Pixel.pack 255uy 0uy 255uy 255uy)
        check "rotated Form BBox excludes annotation corner" (pixels.[85*100+15] = 0xffffffffu))

    test "missing widget normal appearances inherit text state and AcroForm fonts" (fun () ->
        let font = "<</Type /Font /Subtype /Type1 /BaseFont /Helvetica /FirstChar 65 /LastChar 68 /Widths [500 500 500 500]>>"
        let objects =
            [ 5, "<</Type /Annot /Subtype /Widget /Rect [10 10 110 35] /Parent 6 0 R /MK <</BG [1 0 0]>>>>"
              6, "<</FT /Tx /V (ABCD) /Q 2 /MaxLen 3 /Kids [5 0 R] /Parent 7 0 R>>"
              7, "<</DA (/F1 10 Tf 0 0 1 rg)>>"
              8, font ]
        let cmds, w, h, chars = renderWidgetFixture "5 0 R" "/DR <</Font <</F1 8 0 R>>>>" objects
        check "inherited text value and MaxLen clip to three glyphs" (chars |> Array.map (fun c -> c.Char) = [|"A";"B";"C"|])
        check "inherited right alignment positions the first glyph in the right half" (chars.Length = 3 && chars.[0].X > 75.)
        let pixels = rasterize (cmds, w, h, chars)
        check "widget MK background paints red within Rect" (pixels.[97*180+35] = Pixel.pack 0uy 0uy 255uy 255uy)
        check "missing widget does not paint outside Rect" (pixels.[97*180+5] = 0xffffffffu))

    test "cyclic field parents stop at AcroForm DA and hidden widgets stay invisible" (fun () ->
        let font = "<</Type /Font /Subtype /Type1 /BaseFont /Helvetica /FirstChar 65 /LastChar 90 /Widths ["
                   + (String.replicate 26 "500 ") + "]>>"
        let objects =
            [ 5, "<</Type /Annot /Subtype /Widget /Rect [20 20 100 50] /Parent 6 0 R>>"
              6, "<</FT /Tx /V (A) /Parent 7 0 R /Kids [5 0 R]>>"
              7, "<</Parent 6 0 R>>"
              8, "<</Type /Annot /Subtype /Widget /Rect [110 20 170 50] /FT /Tx /V (H) /F 2 /MK <</BG [1 0 0]>>>>"
              9, font ]
        let cmds, w, h, chars =
            renderWidgetFixture "5 0 R 8 0 R"
                "/DA (/F1 0 Tf 0 g) /DR <</Font <</F1 9 0 R>>>>" objects
        check "cyclic Parents resolve AcroForm DA and inherited value" (chars |> Array.map (fun c -> c.Char) = [|"A"|])
        let pixels = rasterize (cmds, w, h, chars)
        check "Hidden widget background and text remain absent" (pixels.[85*180+130] = 0xffffffffu))

    test "missing widget appearances distinguish off, selected radio and supplied AP" (fun () ->
        let blue = "0 0 1 rg 0 0 20 20 re f\n"
        let blueForm = $"<</BBox [0 0 20 20] /Length {blue.Length}>>\nstream\n{blue}endstream"
        let objects =
            [ 5, "<</Type /Annot /Subtype /Widget /Rect [10 10 30 30] /Parent 11 0 R /AS /Off /MK <</BC [0]>>>>"
              6, "<</Type /Annot /Subtype /Widget /Rect [40 10 60 30] /Parent 12 0 R /AS /Off>>"
              7, "<</Type /Annot /Subtype /Widget /Rect [70 10 90 30] /Parent 13 0 R /AS /Off /MK <</BC [0]>> /AP <</N <</Oui 15 0 R>>>>>>"
              8, "<</Type /Annot /Subtype /Widget /Rect [100 10 120 30] /Parent 13 0 R /AS /Non /AP <</N <</Non 14 0 R>>>>>>"
              9, "<</Type /Annot /Subtype /Widget /Rect [130 10 150 30] /FT /Btn /V /Off /AP <</N 14 0 R>>>>"
              10, "<</Type /Annot /Subtype /Widget /Rect [155 10 175 30] /FT /Btn /Ff 65536>>"
              11, "<</FT /Btn /V /Off /Kids [5 0 R]>>"
              12, "<</FT /Btn /V /Yes /Kids [6 0 R]>>"
              13, "<</FT /Btn /Ff 32768 /V /Non /Kids [7 0 R 8 0 R]>>"
              14, blueForm
              15, blueForm ]
        let result = renderWidgetFixture "5 0 R 6 0 R 7 0 R 8 0 R 9 0 R 10 0 R" "" objects
        let pixels = rasterize result
        let at x y = pixels.[(120-y)*180+x]
        let darkInterior x = [ for y in 15..25 do for offset in -6..6 -> at (x+offset) y ] |> List.filter ((=) 0xff000000u) |> List.length
        check "Off checkbox paints outline without a check" (darkInterior 20 = 0 && at 10 20 <> 0xffffffffu)
        check "field V paints check even if widget AS is stale Off" (darkInterior 50 > 0)
        check "missing radio Off paints an empty circle, not a square" (at 80 20 = 0xffffffffu && at 72 20 <> 0xffffffffu && at 70 20 = 0xffffffffu)
        check "selected radio supplied normal appearance remains authoritative" (at 110 20 = Pixel.pack 255uy 0uy 0uy 255uy)
        check "supplied stream wins over widget value" (at 140 20 = Pixel.pack 255uy 0uy 0uy 255uy)
        check "pushbutton without AP is not a checkbox" (at 165 20 = 0xffffffffu))

    test "radio /Opt names Kids indices even with duplicate export values" (fun () ->
        let objects =
            [ 5, "<</Type /Annot /Subtype /Widget /Rect [20 20 50 50] /Parent 7 0 R /AS /Off>>"
              6, "<</Type /Annot /Subtype /Widget /Rect [80 20 110 50] /Parent 7 0 R /AS /Off>>"
              7, "<</FT /Btn /Ff 32768 /V /1 /Opt [(Same) (Same)] /Kids [5 0 R 6 0 R]>>"
              8, "<</Type /Annot /Subtype /Widget /Rect [120 20 140 40] /Parent 10 0 R /AS /Off>>"
              9, "<</Type /Annot /Subtype /Widget /Rect [150 20 170 40] /Parent 10 0 R /AS /Off>>"
              10, "<</FT /Btn /Ff 33587200 /V /0 /Opt [(Same) (Same)] /Kids [8 0 R 9 0 R]>>" ]
        let pixels = renderWidgetFixture "5 0 R 6 0 R 8 0 R 9 0 R" "" objects |> rasterize
        let at x y = pixels.[(120-y)*180+x]
        check "numeric /1 selects only the second duplicate export" (at 35 35 = 0xffffffffu && at 95 35 = 0xff000000u)
        check "RadiosInUnison selects equal exports together" (at 130 30 = 0xff000000u && at 160 30 = 0xff000000u))

    test "duplicate radio on-state respects explicit AS unless RadiosInUnison" (fun () ->
        let blue = "0 0 1 rg 0 0 20 20 re f\n"
        let form = $"<</BBox [0 0 20 20] /Length {blue.Length}>>\nstream\n{blue}endstream"
        let objects =
            [ 5, "<</Type /Annot /Subtype /Widget /Rect [20 20 50 50] /Parent 7 0 R /AS /Yes /AP <</N <</Yes 11 0 R>>>>>>"
              6, "<</Type /Annot /Subtype /Widget /Rect [70 20 100 50] /Parent 7 0 R /AS /Off /AP <</N <</Yes 11 0 R>>>>>>"
              7, "<</FT /Btn /Ff 32768 /V /Yes /Kids [5 0 R 6 0 R]>>"
              8, "<</Type /Annot /Subtype /Widget /Rect [120 20 140 40] /Parent 10 0 R /AS /Off /AP <</N <</Yes 11 0 R>>>>>>"
              9, "<</Type /Annot /Subtype /Widget /Rect [150 20 170 40] /Parent 10 0 R /AS /Off /AP <</N <</Yes 11 0 R>>>>>>"
              10, "<</FT /Btn /Ff 33587200 /V /Yes /Kids [8 0 R 9 0 R]>>"
              11, form ]
        let pixels = renderWidgetFixture "5 0 R 6 0 R 8 0 R 9 0 R" "" objects |> rasterize
        let at x y = pixels.[(120-y)*180+x]
        check "supplied selected radio wins, sibling missing Off stays unselected"
            (at 35 35 = Pixel.pack 255uy 0uy 0uy 255uy && at 85 35 = 0xffffffffu)
        check "unison with duplicated on-state paints both marks"
            (at 130 30 = 0xff000000u && at 160 30 = 0xff000000u))

    test "MK caption styling and transparent border retain separate DA ink" (fun () ->
        let objects =
            [ 5, "<</Type /Annot /Subtype /Widget /Rect [10 20 40 50] /FT /Btn /Ff 32768 /V /Off /MK <</CA (8) /BC []>> /BS <</W 3>>>>"
              6, "<</Type /Annot /Subtype /Widget /Rect [50 20 80 50] /FT /Btn /Ff 32768 /V /Yes /MK <</CA (8) /BC []>> /BS <</W 3>>>>"
              7, "<</Type /Annot /Subtype /Widget /Rect [90 20 120 50] /FT /Btn /Ff 32768 /V /Off /MK <</CA (8) /BC [0]>>>>"
              8, "<</Type /Annot /Subtype /Widget /Rect [130 20 160 50] /FT /Btn /V /Yes /MK <</BC [1 0 0]>> /DA (/Z 12 Tf 0 0 1 rg)>>"
              9, "<</Type /Font /Subtype /Type1 /BaseFont /ZapfDingbats>>"
              10, "<</Type /Annot /Subtype /Widget /Rect [10 70 40 100] /FT /Btn /Ff 32768 /V /Off /MK <</CA (8)>> /BS <</W 3>>>>" ]
        let pixels =
            renderWidgetFixture "5 0 R 6 0 R 7 0 R 8 0 R 10 0 R"
                "/DA (/Z 12 Tf 0 g) /DR <</Font <</Z 9 0 R>>>>" objects |> rasterize
        let at x y = pixels.[(120-y)*180+x]
        check "explicit empty BC leaves Off caption border transparent" (at 10 35 = 0xffffffffu && at 25 35 = 0xffffffffu)
        check "absent BC does not invent an Off border even with explicit width" (at 10 85 = 0xffffffffu && at 25 85 = 0xffffffffu)
        check "ZapfDingbats caption 8 selects an X without forcing a circle" (at 65 35 = 0xff000000u && at 50 35 = 0xffffffffu)
        check "caption-styled Off uses a square outline without a round glyph" (at 90 35 <> 0xffffffffu && at 93 35 = 0xffffffffu)
        let interior = [for x in 135..155 do for y in 26..44 -> at x y]
        check "red MK border does not override blue DA check mark"
            (at 130 35 = Pixel.pack 0uy 0uy 255uy 255uy
             && (interior |> List.exists ((=) (Pixel.pack 255uy 0uy 0uy 255uy)))))

    test "radio Off honors circular border color and explicit stroke width" (fun () ->
        let objects =
            [ 5, "<</Type /Annot /Subtype /Widget /Rect [20 20 50 50] /FT /Btn /V /Off /Ff 32768 /AS /Off /BS <</W 3>> /MK <</BC [1 0 0]>>>>" ]
        let pixels = renderWidgetFixture "5 0 R" "" objects |> rasterize
        let at x y = pixels.[(120-y)*180+x]
        check "radio border uses MK red rather than black" (at 23 35 = Pixel.pack 0uy 0uy 255uy 255uy)
        check "radio center and rectangular bounding-box edge stay empty" (at 35 35 = 0xffffffffu && at 20 35 = 0xffffffffu))

    test "comb fields honor alignment and size font for an individual cell" (fun () ->
        let objects =
            [ 5, "<</Type /Annot /Subtype /Widget /Rect [10 20 40 50] /FT /Tx /Ff 16777216 /MaxLen 5 /Q 0 /V (A)>>"
              6, "<</Type /Annot /Subtype /Widget /Rect [70 20 100 50] /FT /Tx /Ff 16777216 /MaxLen 5 /Q 1 /V (A)>>"
              7, "<</Type /Annot /Subtype /Widget /Rect [130 20 160 50] /FT /Tx /Ff 16777216 /MaxLen 5 /Q 2 /V (A)>>"
              8, "<</Type /Font /Subtype /Type1 /BaseFont /Helvetica /FirstChar 65 /LastChar 65 /Widths [1000]>>" ]
        let _, _, _, chars =
            renderWidgetFixture "5 0 R 6 0 R 7 0 R" "/DA (/F1 0 Tf 0 g) /DR <</Font <</F1 8 0 R>>>>" objects
        check "comb right and center alignment offset cells" (chars.Length = 3
            && chars.[0].X - 10. < chars.[1].X - 70. && chars.[1].X - 70. < chars.[2].X - 130.)
        check "comb auto-size fits glyph inside a single cell" (chars.Length = 3 && chars.[0].W <= 5.))

    test "text fields decode PDFDocEncoding and select actual font source codes" (fun () ->
        let cmap = "1 begincodespacerange\n<0000> <FFFF>\nendcodespacerange\n1 beginbfchar\n<002A> <2022>\nendbfchar\n"
        let font = "<</Type /Font /Subtype /Type1 /BaseFont /Helvetica /Encoding <</BaseEncoding /MacRomanEncoding /Differences [199 /bullet]>> /FirstChar 199 /LastChar 199 /Widths [1000]>>"
        let cid = "<</Type /Font /Subtype /CIDFontType2 /BaseFont /Helvetica /CIDSystemInfo <</Registry (Adobe) /Ordering (Identity) /Supplement 0>> /DW 1000>>"
        let composite = "<</Type /Font /Subtype /Type0 /BaseFont /Helvetica /Encoding /Identity-H /DescendantFonts [10 0 R] /ToUnicode 11 0 R>>"
        let objects =
            [ 5, "<</Type /Annot /Subtype /Widget /Rect [20 20 80 50] /FT /Tx /V (\\200) /DA (/S 12 Tf 0 g)>>"
              6, "<</Type /Annot /Subtype /Widget /Rect [100 20 160 50] /FT /Tx /V <FEFF2022> /DA (/C 12 Tf 0 g)>>"
              8, font
              9, composite
              10, cid
              11, $"<</Length {cmap.Length}>>\nstream\n{cmap}endstream" ]
        let _, _, _, chars =
            renderWidgetFixture "5 0 R 6 0 R" "/DR <</Font <</S 8 0 R /C 9 0 R>>>>" objects
        check "PDFDoc byte 0x80 and UTF-16 field values both paint bullet" (chars |> Array.map (fun c -> c.Char) = [|"\u2022";"\u2022"|])
        check "simple custom Differences and composite ToUnicode use real source widths" (chars.Length = 2 && chars.[0].W > 10. && chars.[1].W > 10.))

    test "multiline wraps unbroken text at glyph boundaries without dropping spaces" (fun () ->
        let font = "<</Type /Font /Subtype /Type1 /BaseFont /Helvetica /FirstChar 32 /LastChar 72 /Widths ["
                   + (String.replicate 41 "500 ") + "]>>"
        let objects =
            [ 5, "<</Type /Annot /Subtype /Widget /Rect [20 10 50 100] /FT /Tx /Ff 4096 /V (ABCDEFGH) /DA (/F1 12 Tf 0 g)>>"
              6, "<</Type /Annot /Subtype /Widget /Rect [70 10 110 100] /FT /Tx /Ff 4096 /V (A  B) /DA (/F1 12 Tf 0 g)>>"
              7, font ]
        let _, _, _, chars =
            renderWidgetFixture "5 0 R 6 0 R" "/DR <</Font <</F1 7 0 R>>>>" objects
        let word = chars |> Array.filter (fun c -> c.X < 55.)
        let spaced = chars |> Array.filter (fun c -> c.X > 65.)
        check "long word retains all glyphs and wraps before clipping" (word.Length = 8
            && word.[0].Y = word.[3].Y && abs (word.[0].Y - word.[4].Y) > 6.)
        check "multiline preserves repeated spaces as source characters" (spaced |> Array.map (fun c -> c.Char) = [|"A";" ";" ";"B"|]))

    test "multiline, password, comb, auto-size and rotation are distinct widget layouts" (fun () ->
        let font = "<</Type /Font /Subtype /Type1 /BaseFont /Helvetica /FirstChar 32 /LastChar 122 /Widths ["
                   + (String.replicate 91 "500 ") + "]>>"
        let objects =
            [ 5, "<</Type /Annot /Subtype /Widget /Rect [10 55 90 110] /Parent 9 0 R>>"
              6, "<</Type /Annot /Subtype /Widget /Rect [95 75 175 105] /Parent 10 0 R>>"
              7, "<</Type /Annot /Subtype /Widget /Rect [10 10 110 40] /Parent 11 0 R>>"
              8, "<</Type /Annot /Subtype /Widget /Rect [125 10 175 40] /Parent 12 0 R /MK <</R 90 /BG [0 1 0]>>>>"
              9, "<</FT /Tx /Ff 4096 /DA (/F1 12 Tf 0 g) /V (AA\\nBB) /Kids [5 0 R]>>"
              10, "<</FT /Tx /Ff 8192 /DA (/F1 12 Tf 0 g) /V (SECRET) /Kids [6 0 R]>>"
              11, "<</FT /Tx /Ff 16777216 /MaxLen 5 /DA (/F1 12 Tf 0 g) /V (ABC) /Kids [7 0 R]>>"
              12, "<</FT /Tx /DA (/F1 0 Tf 0 g) /V (A) /Kids [8 0 R]>>"
              13, font ]
        let cmds, w, h, chars = renderWidgetFixture "5 0 R 6 0 R 7 0 R 8 0 R" "/DR <</Font <</F1 13 0 R>>>>" objects
        let aa = chars |> Array.filter (fun c -> c.Char = "A" && c.Y < 65. && c.X < 90.)
        let bb = chars |> Array.filter (fun c -> c.Char = "B" && c.Y < 65. && c.X < 90.)
        check "multiline text uses separate rows" (aa.Length = 2 && bb.Length = 2 && abs (aa.[0].Y-bb.[0].Y) > 6.)
        let stars = chars |> Array.filter (fun c -> c.Char = "*")
        check "password never reveals source letters" (stars.Length = 6 && not (chars |> Array.exists (fun c -> c.Char = "S")))
        let comb = chars |> Array.filter (fun c -> c.Y > 75. && c.X < 120.)
        check "comb cells space glyph origins by MaxLen" (comb.Length = 3 && comb.[1].X-comb.[0].X > 15.)
        let pixels = rasterize (cmds, w, h, chars)
        check "rotated MK background remains in widget Rect" (pixels.[95*180+145] = Pixel.pack 0uy 255uy 0uy 255uy
                                                                  && pixels.[95*180+122] = 0xffffffffu))

    test "closed stroke joins differ from coincident open endpoints" (fun () ->
        let closed = renderPixels "8 w 10 10 20 20 re S"
        let openPath = renderPixels "8 w 10 10 m 30 10 l 30 30 l 10 30 l 10 10 l S"
        check "explicit Close joins the starting corner" (closed.[393*300+6] = 0xff000000u)
        check "coincident open endpoints retain butt caps" (openPath.[393*300+6] = 0xffffffffu)
        check "closed miter stays within stroke bounds" (closed.[395*300+5] = 0xffffffffu))

    test "native hairlines preserve device width without clamping positive strokes" (fun () ->
        let stroke width x0 x1 =
            StrokePath ([MoveTo (vec2 x0 58.0); LineTo (vec2 x1 58.0)],
                { Width = width; Cap = Butt; Join = Miter; Paint = Solid Color.black
                  DashArray = []; DashOffset = 0.0<px>; MiterLimit = 10.0 })
        let backend = Raster.create ()
        backend.Init 64 40
        backend.Submit [Clear Color.white; AntiAlias (4,
            [Group (Matrix3x2.scale 0.35 0.35, 1.0,
                [stroke 0.8<px> 20.0 70.0; stroke 0.0<px> 100.0 150.0])])]
        let pixels = backend.Finish () |> Framebuffer.tryGetArray |> Option.get
        let coverage x = [19..21] |> List.sumBy (fun y -> 255 - int (Pixel.r pixels.[y*64+x]))
        let thin, hairline = coverage 15, coverage 42
        check "zero-width stroke covers one device pixel under a shrinking transform" (hairline >= 240 && hairline <= 270)
        check "positive fractional width retains less coverage than a hairline" (thin > 0 && thin < hairline))

    test "nested transparency groups retain their working or knockout backdrop" (fun () ->
        let square = [MoveTo (vec2 0.0 0.0); LineTo (vec2 16.0 0.0); LineTo (vec2 16.0 16.0); LineTo (vec2 0.0 16.0); Close]
        let paint (r,g,b) = FillPath (square, Solid (Color.rgb (byte r) (byte g) (byte b)), NonZero)
        let draw command =
            let backend = Raster.create ()
            backend.Init 16 16
            backend.Submit [Clear Color.white; command]
            let pixels = backend.Finish () |> Framebuffer.tryGetArray |> Option.get
            pixels.[8*16+8]
        let assertRgb label (r,g,b) pixel =
            check label (abs (int (Pixel.r pixel)-r) <= 2 && abs (int (Pixel.g pixel)-g) <= 2
                         && abs (int (Pixel.b pixel)-b) <= 2 && Pixel.a pixel = 255uy)
        for isolated, knockout, expected in
            [true,false,(180,140,10); false,false,(180,140,10)
             true,true,(20,180,30); false,true,(235,75,225)] do
            for childIsolated in [false;true] do
                let nested = TransparencyGroup (childIsolated, false, 1.0, Difference, None, [paint (20,180,30)])
                let wrapped = AntiAlias (4, [SaveRestore [Group (Matrix3x2.identity, 1.0, [Clip (square, NonZero, [nested])])]])
                draw (TransparencyGroup (isolated, knockout, 1.0, Normal, None, [paint (200,40,20); wrapped]))
                |> assertRgb $"nested boundary mode: isolated={isolated}, knockout={knockout}, child isolated={childIsolated}" expected
        let internalBlend = TransparencyGroup (false, false, 1.0, Normal, None, [Blend (Difference, [paint (200,180,10)])])
        draw (TransparencyGroup (true, false, 1.0, Normal, None, [paint (10,20,200); internalBlend]))
        |> assertRgb "nested internal blend sees the parent's painted backdrop" (190,160,190)
        let halfMask = [FillPath (square, Solid (Color.rgba 255uy 255uy 255uy 128uy), NonZero)]
        let masked = TransparencyGroup (false, false, 0.5, Difference, Some halfMask, [paint (200,180,10)])
        draw (TransparencyGroup (false, false, 1.0, Normal, None, [paint (10,20,200); masked]))
        |> assertRgb "nested opacity and mask each apply once" (55,55,198))

    test "packed blending preserves opaque alpha and rounds by 255" (fun () ->
        let destination = Pixel.pack 21uy 90uy 201uy 255uy
        let mutable exact = true
        for alpha in 0 .. 255 do
            let r, g, b = alpha, alpha/2, alpha/3
            let pixel = Pixel.blend (Pixel.pack (byte b) (byte g) (byte r) (byte alpha)) destination
            let expected source backdrop = source + (backdrop * (255-alpha) + 127)/255
            exact <- exact && Pixel.a pixel = 255uy
                     && int (Pixel.r pixel) = expected r 201
                     && int (Pixel.g pixel) = expected g 90
                     && int (Pixel.b pixel) = expected b 21
        check "all source alpha values match scalar source-over" exact)

    test "premultiplication preserves constant color through source-over" (fun () ->
        let mutable exact = true
        for channel in 0 .. 255 do
            let color = Color.rgb (byte channel) (byte (255-channel)) (byte ((79*channel)%256))
            let destination = Pixel.fromColorPremul color
            for alpha in 0 .. 255 do
                let source = Pixel.fromColorPremul { color with A = byte alpha }
                exact <- exact && Pixel.blend source destination = destination
        check "every component and alpha preserve unchanged source-over color" exact)

    test "managed groups convert contributions before parent compositing" (fun () ->
        let square = [MoveTo (vec2 0.0 0.0); LineTo (vec2 16.0 0.0); LineTo (vec2 16.0 16.0); LineTo (vec2 0.0 16.0); Close]
        let paint color = FillPath (square, Solid color, NonZero)
        let conversion =
            { ToGroup = fun r g b -> struct(r*r, g*g, b*b)
              ToParent = fun r g b -> struct(sqrt r, sqrt g, sqrt b) }
        let children = [paint (Color.rgb 255uy 0uy 0uy); paint (Color.rgba 0uy 0uy 255uy 128uy)]
        let draw command =
            let backend = Raster.create ()
            backend.Init 16 16
            backend.Submit [Clear (Color.rgb 0uy 255uy 0uy); command]
            let pixels = backend.Finish () |> Framebuffer.tryGetArray |> Option.get
            pixels.[8*16+8]
        let assertRgb label (r,g,b) pixel =
            check label (abs (int (Pixel.r pixel)-r) <= 2 && abs (int (Pixel.g pixel)-g) <= 2
                         && abs (int (Pixel.b pixel)-b) <= 2 && Pixel.a pixel = 255uy)
        for isolated in [false;true] do
            for knockout in [false;true] do
                let expected = if knockout then (0,127,128) else (180,0,181)
                draw (ColorManagedGroup(conversion, isolated, knockout, 1.0, Normal, None, children))
                |> assertRgb $"managed isolation={isolated}, knockout={knockout}" expected
        draw (ColorManagedGroup(conversion, true, false, 0.5, Normal, None, children))
        |> assertRgb "group opacity composites encoded parent components" (90,128,90)
        draw (ColorManagedGroup(conversion, true, false, 0.5, Multiply, None, children))
        |> assertRgb "boundary Multiply uses parent space" (0,128,0)
        let mask = [paint (Color.rgba 255uy 255uy 255uy 128uy)]
        draw (ColorManagedGroup(conversion, true, false, 0.5, Normal, Some mask, children))
        |> assertRgb "managed mask and opacity apply once" (45,191,45))

    test "four-component groups preserve K across blending and nested boundaries" (fun () ->
        let bounds = rect 0.0 0.0 16.0 16.0
        let paint r g b k a =
            Components4 (FillRect (bounds, Color.rgba r g b a),
                         FillRect (bounds, Color.rgba k k k a))
        let rgbToFour : ColorSpaceConversion4 =
            { ParentComponents = 3; GroupComponents = 4; Complement = true
              ToGroup = fun r g b _ -> struct (r, g, 0.0, b)
              ToParent = fun c m _ k -> struct (c, m, k, 0.0) }
        let swap : ColorSpaceConversion4 =
            { ParentComponents = 4; GroupComponents = 4; Complement = true
              ToGroup = fun c m y k -> struct (k, m, y, c)
              ToParent = fun c m y k -> struct (k, m, y, c) }
        let draw backdrop command =
            let backend = Raster.create ()
            backend.Init 16 16
            backend.Submit [Clear backdrop; command]
            let pixels = backend.Finish () |> Framebuffer.tryGetArray |> Option.get
            pixels.[8*16+8]
        let assertRgb label (r,g,b) pixel =
            check label (abs (int (Pixel.r pixel) - r) <= 3
                         && abs (int (Pixel.g pixel) - g) <= 3
                         && abs (int (Pixel.b pixel) - b) <= 3
                         && Pixel.a pixel = 255uy)
        let group children = ColorManagedGroup4 (rgbToFour, true, false, 1.0, Normal, None, children)
        draw Color.white (group [paint 51uy 76uy 0uy 0uy 255uy])
        |> assertRgb "zero K" (51,76,0)
        draw Color.white (group [paint 51uy 76uy 0uy 204uy 255uy])
        |> assertRgb "independent K" (51,76,204)
        let multiply =
            ColorManagedGroup4 (rgbToFour, false, false, 1.0, Normal, None,
                                [Blend (Multiply, [paint 128uy 153uy 0uy 128uy 255uy])])
        draw (Color.rgb 51uy 76uy 102uy) multiply
        |> assertRgb "subtractive nonisolated Multiply includes K" (153,183,179)
        let identityFour : ColorSpaceConversion4 =
            { ParentComponents = 4; GroupComponents = 4; Complement = true
              ToGroup = fun c m y k -> struct (c, m, y, k)
              ToParent = fun c m y k -> struct (c, m, y, k) }
        let clipPath =
            [MoveTo (vec2 0.0 0.0); LineTo (vec2 12.0 0.0)
             LineTo (vec2 12.0 12.0); LineTo (vec2 0.0 12.0); Close]
        let inner =
            ColorManagedGroup4 (identityFour, false, false, 1.0, Normal, None,
                                [Blend (Multiply, [paint 128uy 153uy 0uy 128uy 255uy])])
        let wrapped =
            Group (Matrix3x2.translate 2.0 2.0, 1.0,
                   [Clip (clipPath, NonZero,
                          [WithShape (lazy [FillRect (bounds, Color.white)], [inner])])])
        draw Color.white (group [paint 51uy 76uy 0uy 102uy 255uy; wrapped])
        |> assertRgb "transformed clipped nested nonisolated Multiply preserves K" (153,183,179)
        let nested =
            ColorManagedGroup4 (swap, true, false, 0.5, Normal, None,
                                [paint 204uy 26uy 0uy 153uy 255uy])
        draw Color.white (group [paint 51uy 76uy 0uy 102uy 255uy; nested])
        |> assertRgb "nested conversion and opacity include K" (102,51,153)
        let image = Framebuffer.create 1 1 (Color.rgb 20uy 30uy 40uy)
        let blackPlane = Framebuffer.create 1 1 (Color.rgb 210uy 210uy 210uy)
        let imagePaint =
            Components4 (DrawImage (image, rect 0.0 0.0 1.0 1.0, bounds, false),
                         DrawImage (blackPlane, rect 0.0 0.0 1.0 1.0, bounds, false))
        draw Color.white (group [imagePaint])
        |> assertRgb "image fourth component survives sampling" (20,30,210)
        let firstPlane, fourthPlane =
            Raster.rasterizeComponents 16 16 Matrix3x2.identity 0 true
                [paint 20uy 30uy 40uy 210uy 128uy]
        let firstPixel = (Framebuffer.tryGetArray firstPlane |> Option.get).[8*16+8]
        let fourthPixel = (Framebuffer.tryGetArray fourthPlane |> Option.get).[8*16+8]
        check "offscreen components preserve premultiplied alpha and K"
            (Pixel.a firstPixel = 128uy && Pixel.a fourthPixel = 128uy
             && abs (int (Pixel.r firstPixel) - 10) <= 1
             && abs (int (Pixel.r fourthPixel) - 105) <= 1)
        let halfMask = [FillRect (bounds, Color.rgba 255uy 255uy 255uy 128uy)]
        let translucentInner =
            ColorManagedGroup4 (identityFour, false, false, 0.5, Normal, Some halfMask,
                                [paint 204uy 26uy 0uy 153uy 128uy])
        let shapedInner = WithShape (lazy [FillRect (bounds, Color.white)], [translucentInner])
        let basePaint = paint 51uy 76uy 0uy 102uy 255uy
        draw Color.white (group [basePaint; shapedInner])
        |> assertRgb "nested nonisolated alpha, opacity and mask" (70,70,108)
        let knockoutNested =
            ColorManagedGroup4 (rgbToFour, true, true, 1.0, Normal, None, [basePaint; shapedInner])
        draw Color.white knockoutNested
        |> assertRgb "nested nonisolated alpha under knockout" (249,226,242)
        let masked =
            ColorManagedGroup4 (rgbToFour, true, false, 1.0, Normal, Some halfMask,
                                [paint 51uy 76uy 0uy 204uy 255uy])
        draw Color.white masked
        |> assertRgb "mask modulates K and color together" (153,165,229)
        let knockout =
            ColorManagedGroup4 (rgbToFour, true, true, 1.0, Normal, None,
                                [paint 20uy 0uy 0uy 200uy 255uy
                                 paint 50uy 0uy 0uy 100uy 128uy])
        draw Color.white knockout
        |> assertRgb "knockout uses one shared shape for all components" (152,127,177)
        let difference =
            group [paint 50uy 100uy 150uy 20uy 255uy
                   Blend (Difference, [paint 200uy 100uy 50uy 200uy 255uy])]
        draw Color.white difference
        |> assertRgb "subtractive Difference includes K" (105,255,75)
        for mode, expectedK in [Hue, 20; Saturation, 20; ColorMode, 20; Luminosity, 200] do
            let blended =
                group [paint 50uy 100uy 150uy 20uy 255uy
                       Blend (mode, [paint 200uy 100uy 50uy 200uy 255uy])]
            let pixel = draw Color.white blended
            check $"nonseparable {mode} selects the correct K" (abs (int (Pixel.b pixel) - expectedK) <= 3))

    test "DeviceGray soft masks retain alpha and luminosity semantics" (fun () ->
        for subtype, paint in ["Alpha", "/Half gs 1 g"; "Luminosity", "0.5 g"] do
            let content = paint + " 0 0 100 100 re f"
            let mask =
                $"<</Type /XObject /Subtype /Form /BBox [0 0 100 100] /Group <</S /Transparency /CS /DeviceGray /I true>> "
                + $"/Resources <</ExtGState <</Half <</ca 0.5>>>>>> /Length {content.Length}>>\nstream\n{content}\nendstream"
            let resources = $"/ExtGState <</M <</SMask <</S /{subtype} /G 5 0 R>>>>>>"
            let pixels = renderFixture "/MediaBox [0 0 100 100]" "" resources [5,mask]
                             "1 0 0 rg /M gs 0 0 100 100 re f" 1.0 |> rasterize
            let pixel = pixels.[50*100+50]
            check $"{subtype} DeviceGray mask composites half red over opaque white"
                (Pixel.a pixel = 255uy && Pixel.r pixel = 255uy
                 && abs (int (Pixel.g pixel)-128) <= 2 && abs (int (Pixel.b pixel)-128) <= 2))

    test "PDF AIS defaults to opacity, inherits into groups, and is saved by q/Q" (fun () ->
        let content = "0 0 1 rg 0 0 100 100 re f /Half gs 1 0 0 rg 0 0 100 100 re f"
        let form = $"<</Type /XObject /Subtype /Form /BBox [0 0 100 100] /Group <</S /Transparency /I true /K true>> /Resources <</ExtGState <</Half <</ca 0.5>>>>>> /Length {content.Length}>>\nstream\n{content}\nendstream"
        let resources = "/XObject <</F 5 0 R>> /ExtGState <</Shape <</AIS 7 0 R>> /Opacity <</AIS false>>>>"
        let sample prefix =
            renderFixture "/MediaBox [0 0 100 100]" "" resources [5,form; 7,"true"]
                (prefix + " /F Do") 1.0 |> rasterize |> fun pixels -> pixels.[50*100+50]
        let defaultPixel = sample ""
        let shapePixel = sample "/Shape gs"
        let restoredPixel = sample "q /Shape gs Q"
        let explicitFalse = sample "/Shape gs /Opacity gs"
        check "default alpha is opacity: knocked-out blue does not survive" (Pixel.r defaultPixel > 245uy && Pixel.g defaultPixel > 110uy && Pixel.b defaultPixel > 110uy)
        check "indirect AIS true preserves blue underneath partial shape" (Pixel.r shapePixel < 200uy && Pixel.g shapePixel < 20uy && Pixel.b shapePixel > 100uy)
        check "Q restores default AIS" (restoredPixel = defaultPixel)
        check "explicit AIS false overrides inherited true" (explicitFalse = defaultPixel))

    test "PDF AIS applies ca and CA to their own fill and stroke coverage, including zero" (fun () ->
        let content = "0 0 1 rg 0 0 100 100 re f /Alphas gs 1 0 0 rg 1 0 0 RG 0 0 100 100 re f 10 w 15 15 70 70 re S"
        let form = $"<</Type /XObject /Subtype /Form /BBox [0 0 100 100] /Group <</S /Transparency /I true /K true>> /Resources <</ExtGState <</Alphas <</ca 0 /CA 0.5>>>>>> /Length {content.Length}>>\nstream\n{content}\nendstream"
        let resources = "/XObject <</F 5 0 R>> /ExtGState <</Shape <</AIS true>>>>"
        let paint prefix =
            renderFixture "/MediaBox [0 0 100 100]" "" resources [5,form] (prefix + " /F Do") 1.0 |> rasterize
        let defaultPixels = paint ""
        let shapedPixels = paint "/Shape gs"
        let center (p: uint32[]) = p.[50*100+50]
        let stroke (p: uint32[]) = p.[50*100+15]
        check "zero ca still knocks out prior color by default" (Pixel.r (center defaultPixels) > 245uy)
        check "zero ca preserves earlier opaque shape when AIS true" (Pixel.r (center shapedPixels) < 20uy && Pixel.b (center shapedPixels) > 245uy)
        check "CA changes stroke knockout without changing its painted opacity"
            (int (Pixel.r (stroke defaultPixels)) - int (Pixel.r (stroke shapedPixels)) > 40))

    test "PDF soft mask affects shape only under AIS, without double applying color opacity" (fun () ->
        let content = "0 0 1 rg 0 0 100 100 re f /Masked gs 1 0 0 rg 0 0 100 100 re f"
        let form = $"<</Type /XObject /Subtype /Form /BBox [0 0 100 100] /Group <</S /Transparency /I true /K true>> /Resources <</ExtGState <</Masked <</SMask <</S /Alpha /G 6 0 R>>>>>>>> /Length {content.Length}>>\nstream\n{content}\nendstream"
        let maskContent = "/Half gs 1 g 0 0 100 100 re f"
        let mask = $"<</Type /XObject /Subtype /Form /BBox [0 0 100 100] /Group <</S /Transparency /I true>> /Resources <</ExtGState <</Half <</ca 0.5>>>>>> /Length {maskContent.Length}>>\nstream\n{maskContent}\nendstream"
        let resources = "/XObject <</F 5 0 R>> /ExtGState <</Shape <</AIS true>>>>"
        let sample prefix =
            renderFixture "/MediaBox [0 0 100 100]" "" resources [5,form; 6,mask]
                (prefix + " /F Do") 1.0 |> rasterize |> fun pixels -> pixels.[50*100+50]
        let opacity, shape = sample "", sample "/Shape gs"
        check "opacity mask knocks out the full red geometry" (Pixel.r opacity > 245uy && Pixel.g opacity > 110uy)
        check "AIS makes the mask partial shape but color still has half opacity"
            (Pixel.r shape < 200uy && Pixel.g shape < 20uy && Pixel.b shape > 100uy))

    test "nested Form shape does not promote internal Form opacity into caller AIS" (fun () ->
        let innerContent = "/Inner gs 0 1 0 rg 0 0 100 100 re f"
        let inner = $"<</Type /XObject /Subtype /Form /BBox [0 0 100 100] /Group <</S /Transparency /I true>> /Resources <</ExtGState <</Inner <</ca 0.5 /AIS false>>>>>> /Length {innerContent.Length}>>\nstream\n{innerContent}\nendstream"
        let outerContent = "0 0 1 rg 0 0 100 100 re f /F Do"
        let outer = $"<</Type /XObject /Subtype /Form /BBox [0 0 100 100] /Group <</S /Transparency /I true /K true>> /Resources <</XObject <</F 6 0 R>>>> /Length {outerContent.Length}>>\nstream\n{outerContent}\nendstream"
        let resources = "/XObject <</Outer 5 0 R>> /ExtGState <</Shape <</AIS true>>>>"
        let pixels =
            renderFixture "/MediaBox [0 0 100 100]" "" resources [5,outer;6,inner]
                "/Shape gs /Outer Do" 1.0 |> rasterize
        let p = pixels.[50*100+50]
        check "inner half-opacity green retains full geometric knockout shape"
            (Pixel.r p > 110uy && Pixel.g p > 245uy && Pixel.b p > 110uy))

    test "zero-opacity nested Form still has intrinsic shape at an AIS boundary" (fun () ->
        let innerContent = "/Invisible gs 0 1 0 rg 0 0 100 100 re f"
        let inner = $"<</Type /XObject /Subtype /Form /BBox [0 0 100 100] /Group <</S /Transparency /I true>> /Resources <</ExtGState <</Invisible <</ca 0 /AIS false>>>>>> /Length {innerContent.Length}>>\nstream\n{innerContent}\nendstream"
        let outerContent = "1 0 0 rg 0 0 100 100 re f /Half gs /Nested Do"
        let outer = $"<</Type /XObject /Subtype /Form /BBox [0 0 100 100] /Group <</S /Transparency /I true /K true>> /Resources <</XObject <</Nested 6 0 R>> /ExtGState <</Half <</ca 0.5>>>>>> /Length {outerContent.Length}>>\nstream\n{outerContent}\nendstream"
        let resources = "/XObject <</Outer 5 0 R>> /ExtGState <</Shape <</AIS true>>>>"
        let sample prefix =
            renderFixture "/MediaBox [0 0 100 100]" "" resources [5,outer;6,inner]
                (prefix + "/Outer Do") 1.0 |> rasterize |> fun pixels -> pixels.[50*100+50]
        let opacity, shape = sample "", sample "/Shape gs "
        check "default group boundary removes earlier red despite zero painted opacity"
            (Pixel.r opacity > 245uy && Pixel.g opacity > 245uy)
        check "AIS group boundary knocks out only half the previous red"
            (Pixel.r shape > 245uy && Pixel.g shape > 110uy && Pixel.g shape < 190uy && Pixel.b shape > 110uy))

    test "PDF image SMask is AIS-dependent; image masks override the graphics-state mask" (fun () ->
        let rgb = "\xff\x00\x00\xff\x00\x00"
        let image suffix =
            $"<</Type /XObject /Subtype /Image /Width 2 /Height 1 /BitsPerComponent 8 /ColorSpace /DeviceRGB {suffix} /Length 6>>\nstream\n{rgb}\nendstream"
        let soft = "<</Type /XObject /Subtype /Image /Width 2 /Height 1 /BitsPerComponent 8 /ColorSpace /DeviceGray /Length 2>>\nstream\n\x80\x80\nendstream"
        let hard = "<</Type /XObject /Subtype /Image /Width 2 /Height 1 /ImageMask true /BitsPerComponent 1 /Length 1>>\nstream\n\x40\nendstream"
        let zero = "0 0 0 0 re f"
        let maskGroup = $"<</Type /XObject /Subtype /Form /BBox [0 0 100 100] /Group <</S /Transparency /I true>> /Length {zero.Length}>>\nstream\n{zero}\nendstream"
        let content = "0 0 1 rg 0 0 100 100 re f /Zero gs q 100 0 0 100 0 0 cm /Im Do Q"
        let form = $"<</Type /XObject /Subtype /Form /BBox [0 0 100 100] /Group <</S /Transparency /I true /K true>> /Resources <</XObject <</Im 7 0 R>> /ExtGState <</Zero <</SMask <</S /Alpha /G 10 0 R>>>>>>>> /Length {content.Length}>>\nstream\n{content}\nendstream"
        let resources = "/XObject <</F 5 0 R>> /ExtGState <</Shape <</AIS true>>>>"
        let sample suffix shape =
            renderFixture "/MediaBox [0 0 100 100]" "" resources
                [5,form;7,image suffix;8,soft;9,hard;10,maskGroup]
                ((if shape then "/Shape gs " else "") + "/F Do") 1.0 |> rasterize
        let plain = sample "" false
        let imageSoftOpacity = sample "/SMask 8 0 R" false
        let imageSoftShape = sample "/SMask 8 0 R" true
        let explicit = sample "/Mask 9 0 R" false
        let both = sample "/Mask 9 0 R /SMask 8 0 R" false
        let nonJpxMaskInData = sample "/SMaskInData 1" false
        let left (p: uint32[]) = p.[50*100+25]
        let right (p: uint32[]) = p.[50*100+75]
        check "ordinary image obeys zero graphics-state mask" (Pixel.g (left plain) > 245uy)
        check "SMaskInData is ignored outside JPX and cannot suppress the graphics-state mask"
            (Pixel.g (left nonJpxMaskInData) > 245uy)
        check "image SMask overrides graphics-state mask" (Pixel.r (left imageSoftOpacity) > 245uy && Pixel.g (left imageSoftOpacity) < 200uy)
        check "image SMask changes knockout coverage with AIS" (Pixel.r (left imageSoftShape) < 200uy && Pixel.g (left imageSoftShape) < 20uy)
        check "explicit Mask is geometric and overrides graphics-state SMask"
            (Pixel.r (left explicit) > 245uy && Pixel.g (left explicit) < 20uy &&
             Pixel.r (right explicit) < 20uy && Pixel.b (right explicit) > 245uy)
        check "SMask overrides image Mask, including the Mask's transparent sample"
            (Pixel.r (right both) > 245uy && Pixel.g (right both) < 200uy))

    test "JPX embedded soft mask has precedence and retains AIS shape semantics" (fun () ->
        use stream = System.Reflection.Assembly.GetExecutingAssembly().GetManifestResourceStream("ais-rgba-jpx.base64")
        use reader = new System.IO.StreamReader(stream)
        let bytes = Convert.FromBase64String(reader.ReadToEnd())
        let encoded = text bytes
        let image = $"<</Type /XObject /Subtype /Image /Width 32 /Height 8 /ColorSpace /DeviceRGB /Filter /JPXDecode /SMaskInData 1 /SMask 6 0 R /Mask [0 0 0 0 255 255] /Length {bytes.Length}>>\nstream\n{encoded}\nendstream"
        let zeroImage = "<</Type /XObject /Subtype /Image /Width 1 /Height 1 /ColorSpace /DeviceGray /BitsPerComponent 8 /Length 1>>\nstream\n\x00\nendstream"
        let zeroGroup = "<</Type /XObject /Subtype /Form /BBox [0 0 100 100] /Group <</S /Transparency /I true>> /Resources <<>> /Length 0>>\nstream\n\nendstream"
        let content = "1 0 0 rg 0 0 100 100 re f /Alpha gs q 100 0 0 100 0 0 cm /Im Do Q"
        let form = $"<</Type /XObject /Subtype /Form /BBox [0 0 100 100] /Group <</S /Transparency /I true /K true>> /Resources <</XObject <</Im 5 0 R>> /ExtGState <</Alpha <</ca 0.5 /SMask <</S /Alpha /G 8 0 R>>>>>>>> /Length {content.Length}>>\nstream\n{content}\nendstream"
        let resources = "/XObject <</F 7 0 R>> /ExtGState <</Shape <</AIS true>>>>"
        let sample prefix =
            renderFixture "/MediaBox [0 0 100 100]" "" resources [5,image;6,zeroImage;7,form;8,zeroGroup]
                (prefix + "/F Do") 1.0 |> rasterize
        let opacity, shape = sample "", sample "/Shape gs "
        let rgbNear (r,g,b) pixel =
            abs(int(Pixel.r pixel)-r) <= 2 && abs(int(Pixel.g pixel)-g) <= 2 && abs(int(Pixel.b pixel)-b) <= 2
        check "zero embedded opacity still knocks out earlier geometry" (rgbNear (255,255,255) opacity.[5025])
        check "embedded alpha overrides image and graphics-state masks" (rgbNear (191,191,255) opacity.[5075])
        check "zero embedded shape retains earlier geometry" (rgbNear (255,0,0) shape.[5025])
        check "embedded shape and ca multiply once" (rgbNear (191,0,64) shape.[5075]))

    test "stencil intrinsic shape does not override the graphics-state soft mask" (fun () ->
        let stencil = "<</Type /XObject /Subtype /Image /Width 2 /Height 1 /ImageMask true /BitsPerComponent 1 /Length 1>>\nstream\n\x40\nendstream"
        let zeroGroup = "<</Type /XObject /Subtype /Form /BBox [0 0 100 100] /Group <</S /Transparency /I true>> /Resources <<>> /Length 0>>\nstream\n\nendstream"
        let resources = "/XObject <</Im 5 0 R>> /ExtGState <</Zero <</SMask <</S /Alpha /G 6 0 R>>>>>>"
        let pixels = renderFixture "/MediaBox [0 0 100 100]" "" resources [5,stencil;6,zeroGroup]
                         "0 0 1 rg 0 0 100 100 re f /Zero gs 1 0 0 rg q 100 0 0 100 0 0 cm /Im Do Q" 1.0 |> rasterize
        check "graphics-state zero soft mask suppresses stencil ink"
            (Pixel.r pixels.[5025] = 0uy && Pixel.b pixels.[5025] = 255uy))

    test "inline stencil geometric shape remains distinct from zero paint alpha" (fun () ->
        let content = "0 0 1 rg 0 0 100 100 re f /Zero gs 1 0 0 rg q 100 0 0 100 0 0 cm BI /W 2 /H 1 /IM true /BPC 1 ID \x40 EI Q"
        let form = $"<</Type /XObject /Subtype /Form /BBox [0 0 100 100] /Group <</S /Transparency /I true /K true>> /Resources <</ExtGState <</Zero <</ca 0>>>>>> /Length {content.Length}>>\nstream\n{content}\nendstream"
        let resources = "/XObject <</F 5 0 R>> /ExtGState <</Shape <</AIS true>>>>"
        let sample prefix =
            renderFixture "/MediaBox [0 0 100 100]" "" resources [5,form] (prefix + "/F Do") 1.0 |> rasterize
        let defaultPixels, shapedPixels = sample "", sample "/Shape gs "
        let left (p: uint32[]) = p.[50*100+25]
        let right (p: uint32[]) = p.[50*100+75]
        check "zero-alpha stencil knocks out only its inked sample by default"
            (Pixel.r (left defaultPixels) > 245uy && Pixel.r (right defaultPixels) < 20uy)
        check "AIS true zero-alpha stencil cannot knock out prior ink"
            (Pixel.r (left shapedPixels) < 20uy && Pixel.b (left shapedPixels) > 245uy))

    test "pattern cell opacity does not become its intrinsic shape under caller AIS" (fun () ->
        let tileContent = "/Inner gs 1 0 0 rg 0 0 5 10 re f"
        let tile = $"<</Type /Pattern /PatternType 1 /PaintType 1 /TilingType 1 /BBox [0 0 10 10] /XStep 10 /YStep 10 /Resources <</ExtGState <</Inner <</ca 0.5 /AIS false>>>>>> /Length {tileContent.Length}>>\nstream\n{tileContent}\nendstream"
        let formContent = "0 0 1 rg 0 0 100 100 re f /Pattern cs /P scn 0 0 100 100 re f"
        let form = $"<</Type /XObject /Subtype /Form /BBox [0 0 100 100] /Group <</S /Transparency /I true /K true>> /Resources <</Pattern <</P 6 0 R>>>> /Length {formContent.Length}>>\nstream\n{formContent}\nendstream"
        let resources = "/XObject <</F 5 0 R>> /ExtGState <</Shape <</AIS true>>>>"
        let pixels =
            renderFixture "/MediaBox [0 0 100 100]" "" resources [5,form;6,tile]
                "/Shape gs /F Do" 1.0 |> rasterize
        let ink, gap = pixels.[50*100+22], pixels.[50*100+27]
        check "half-transparent tile ink knocks out opaque blue with full cell geometry"
            (Pixel.r ink > 245uy && Pixel.g ink > 110uy && Pixel.b ink > 110uy)
        check "unpainted half of tile does not knock out underlying blue"
            (Pixel.r gap < 20uy && Pixel.b gap > 245uy))

    test "shading ca changes geometric coverage only when AIS true" (fun () ->
        let shading = "<</ShadingType 2 /ColorSpace /DeviceRGB /Coords [0 50 100 50] /Function <</FunctionType 2 /Domain [0 1] /C0 [1 0 0] /C1 [1 0 0] /N 1>> /Extend [true true]>>"
        let content = "0 0 1 rg 0 0 100 100 re f /Half gs /Red sh"
        let form = $"<</Type /XObject /Subtype /Form /BBox [0 0 100 100] /Group <</S /Transparency /I true /K true>> /Resources <</Shading <</Red 6 0 R>> /ExtGState <</Half <</ca 0.5>>>>>> /Length {content.Length}>>\nstream\n{content}\nendstream"
        let resources = "/XObject <</F 5 0 R>> /ExtGState <</Shape <</AIS true>>>>"
        let sample state =
            renderFixture "/MediaBox [0 0 100 100]" "" resources [5,form;6,shading]
                (state + "/F Do") 1.0 |> rasterize |> fun pixels -> pixels.[50*100+50]
        let opacity, shape = sample "", sample "/Shape gs "
        check "default shading alpha knocks out opaque underpaint" (Pixel.r opacity > 245uy && Pixel.g opacity > 110uy)
        check "AIS shading alpha retains underpaint without duplicating the shader"
            (Pixel.r shape < 200uy && Pixel.g shape < 20uy && Pixel.b shape > 110uy))

    test "PDF AIS text fill uses glyph geometry rather than opacity as knockout shape" (fun () ->
        let content = "0 0 1 rg 0 0 100 100 re f /Half gs 1 0 0 rg BT /F1 80 Tf 1 0 0 1 10 10 Tm (A) Tj ET"
        let form = $"<</Type /XObject /Subtype /Form /BBox [0 0 100 100] /Group <</S /Transparency /I true /K true>> /Resources <<{testFont} /ExtGState <</Half <</ca 0.5>>>>>> /Length {content.Length}>>\nstream\n{content}\nendstream"
        let resources = "/XObject <</F 5 0 R>> /ExtGState <</Shape <</AIS true>>>>"
        let sample prefix =
            renderFixture "/MediaBox [0 0 100 100]" "" resources [5,form]
                (prefix + "/F Do") 1.0 |> rasterize
        let opacity, shape = sample "", sample "/Shape gs "
        let mutable glyphPixels = 0
        for i in 0 .. opacity.Length-1 do
            let a, b = opacity.[i], shape.[i]
            if Pixel.r a > 240uy && Pixel.g a > 80uy && Pixel.g a < 180uy &&
               Pixel.r b < 200uy && Pixel.g b < 30uy && Pixel.b b > 80uy then
                glyphPixels <- glyphPixels + 1
        check "cached glyph paint retains half opacity but changes knockout coverage" (glyphPixels > 20))

    test "ICC luminosity masks composite in group space before PCS and transfer" (fun () ->
        // Adobe RGB (1998), D50 matrix primaries and a 563/256 gamma TRC.
        let profile = Convert.FromBase64String("AAABVgAAAAACIAAAc2NuclJHQiBYWVogAAAAAAAAAAAAAAAAYWNzcAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAPbWAAEAAAAA0y0AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAHd3RwdAAAANgAAAAUclhZWgAAAOwAAAAUZ1hZWgAAAQAAAAAUYlhZWgAAARQAAAAUclRSQwAAASgAAAAOZ1RSQwAAATgAAAAOYlRSQwAAAUgAAAAOWFlaIAAAAAAAAPbWAAEAAAAA0y1YWVogAAAAAAAAnBkAAE+mAAAE/VhZWiAAAAAAAAA0iwAAoCsAAA+XWFlaIAAAAAAAACY0AAAQLwAAvq5jdXJ2AAAAAAAAAAECMwAAY3VydgAAAAAAAAABAjMAAGN1cnYAAAAAAAAAAQIz") |> text
        let profileObject = $"<</N 3 /Length {profile.Length}>>\nstream\n{profile}\nendstream"
        let gray = "/Managed cs 0.5 0.5 0.5 sc 0 0 100 100 re f"
        let halfBlack = "/Managed cs 0 0 0 sc /Half gs 0 0 100 100 re f"
        let multiplyBlue = "/Managed cs 0 0 1 sc /Multiply gs 0 0 100 100 re f"
        let inverse = "/TR <</FunctionType 2 /Domain [0 1] /C0 [1] /C1 [0] /N 1>>"
        // Expected gray on the white page after painting black through the mask.
        // Adobe RGB 0.5 has Y ~= 0.218; its blue and red primaries have
        // Y ~= 0.063 and 0.311, respectively.
        let cases =
            [ "encoded half gray", "Luminosity", "true", "false", "/BC [1 1 1]", "", gray, 199, 0
              "half black over white", "Luminosity", "true", "false", "/BC [1 1 1]", "", halfBlack, 199, 0
              "isolated Multiply", "Luminosity", "true", "false", "/BC [1 0 0]", "", multiplyBlue, 239, 176
              "nonisolated Multiply", "Luminosity", "false", "false", "/BC [1 0 0]", "", multiplyBlue, 255, 176
              "inverse transfer", "Luminosity", "true", "false", "/BC [1 1 1]", inverse, gray, 56, 255
              "default black backdrop", "Luminosity", "true", "false", "", "", gray, 199, 255
              "isolated knockout", "Luminosity", "true", "true", "/BC [1 1 1]", "", gray + " " + halfBlack, 199, 0
              "isolated non-knockout", "Luminosity", "true", "false", "/BC [1 1 1]", "", gray + " " + halfBlack, 243, 0
              "alpha inverse outside BBox", "Alpha", "false", "false", "", inverse, halfBlack, 128, 0 ]
        for label, subtype, isolated, knockout, bc, tr, content, inside, outside in cases do
            let groupResources = "/ColorSpace <</Managed [/ICCBased 6 0 R]>> /ExtGState <</Half <</ca 0.5>> /Multiply <</BM /Multiply>>>>"
            let group =
                $"<</Type /XObject /Subtype /Form /BBox [0 0 50 100] /Group <</S /Transparency /CS [/ICCBased 6 0 R] /I {isolated} /K {knockout}>> /Resources <<{groupResources}>> /Length {content.Length}>>\nstream\n{content}\nendstream"
            let resources = $"/ExtGState <</M <</SMask <</S /{subtype} /G 5 0 R {bc} {tr}>>>>>>"
            let pixels =
                renderFixture "/MediaBox [0 0 100 100]" "" resources [5,group; 6,profileObject]
                    "0 g /M gs 0 0 100 100 re f" 1.0 |> rasterize
            for location, x, expected in ["inside", 25, inside; "outside", 75, outside] do
                let p = pixels.[50*100+x]
                let close c = abs (int c - expected) <= 3
                check $"{label}: {location}" (Pixel.a p = 255uy && close (Pixel.r p) && close (Pixel.g p) && close (Pixel.b p)))

    test "PDF DCT samples use Decode rather than standalone Adobe polarity" (fun () ->
        // One 8x8 MCU with constant CMYK samples (0,128,128,0), unit
        // quantization and DC-only blocks. APP14 declares transform zero.
        let jpeg = cmykJpeg
        let unmarked = Array.append jpeg.[0..1] jpeg.[18..]
        for label, data, decode, black in
            [ "Adobe default", jpeg, "", false
              "Adobe identity", jpeg, "/Decode [0 1 0 1 0 1 0 1]", false
              "Adobe reversed", jpeg, "/Decode [1 0 1 0 1 0 1 0]", true
              "unmarked default", unmarked, "", false ] do
            let payload = text data
            let image = $"<</Type /XObject /Subtype /Image /Width 8 /Height 8 /BitsPerComponent 8 /ColorSpace /DeviceCMYK /Filter /DCTDecode {decode} /Length {data.Length}>>\nstream\n{payload}\nendstream"
            let pixels =
                renderFixture "/MediaBox [0 0 20 20]" "" "/XObject <</Im 5 0 R>>" [5,image]
                    "q 20 0 0 20 0 0 cm /Im Do Q" 1.0 |> rasterize
            let pixel = pixels.[10*20+10]
            check $"{label} preserves CMYK sample polarity"
                (if black then Pixel.r pixel = 0uy && Pixel.g pixel = 0uy && Pixel.b pixel = 0uy
                 else Pixel.r pixel > 220uy && Pixel.g pixel > 80uy && Pixel.g pixel < 180uy
                      && Pixel.b pixel > 80uy && Pixel.b pixel < 180uy))

    test "browser JPEG pixels apply only to eligible PDF RGB streams" (fun () ->
        let doc = Pdf.openData (build normal onePage 1)
        let image bytes extra =
            PdfStream(Map.ofList
                (["Width", PdfInt 8L; "Height", PdfInt 8L; "BitsPerComponent", PdfInt 8L
                  "ColorSpace", PdfName "DeviceRGB"; "Filter", PdfName "DCTDecode"] @ extra), bytes)
        let rgb = Rbt.Pdf.Render.ImageDecode.decodeComponents rgbJpeg None |> Option.get
        let expected = Pixel.pack rgb.Data.[2] rgb.Data.[1] rgb.Data.[0] 255uy
        let green = Pixel.pack 0uy 255uy 0uy 255uy
        let cached = Array.create 64 green
        let target space values =
            let struct(r,g,b) = Rbt.Pdf.Render.PdfColor.toRgb space values
            struct(r,g,b,0uy)
        let render decoder display four convert obj =
            Rbt.Pdf.Render.PdfImages.decode decoder convert four display doc PdfNull obj Color.black 0uy 0
        let first decoder obj =
            let _,_,pixels,_,_,_,_ = render decoder true false target obj |> Option.get
            pixels.[0]
        let eligible = image rgbJpeg []
        check "ordinary RGB JPEG renders decoded RGB"
            (Rbt.Pdf.Render.PdfImages.tryBrowserJpeg doc PdfNull eligible |> Option.isSome &&
             first Rbt.Pdf.Render.ImageDecode.decode eligible = expected)
        let identity =
            image rgbJpeg ["Decode", PdfArray [for _ in 1..3 do yield PdfInt 0L; yield PdfInt 1L]]
        check "identity Decode keeps the same decoded color"
            (Rbt.Pdf.Render.PdfImages.tryBrowserJpeg doc PdfNull identity |> Option.isSome &&
             first Rbt.Pdf.Render.ImageDecode.decode identity = expected)
        let dark = image darkRgbJpeg []
        let _,_,darkPixels = Rbt.Pdf.Render.ImageDecode.decode darkRgbJpeg |> Option.get
        let source = darkPixels.[0]
        let sourceSpace = Rbt.Pdf.Render.PdfColor.device 3 |> Option.get
        let sourceValues =
            [| float (Pixel.r source) / 255.0; float (Pixel.g source) / 255.0; float (Pixel.b source) / 255.0 |]
        let struct(ec,em,ey,ek) =
            Rbt.Pdf.Render.PdfColor.toWorkingCmyk Rbt.Pdf.Render.PdfColor.deviceCmykSpace sourceSpace sourceValues
        let _,_,converted,_,_,_,fourth =
            render Rbt.Pdf.Render.ImageDecode.decode false true
                (Rbt.Pdf.Render.PdfColor.toWorkingCmyk Rbt.Pdf.Render.PdfColor.deviceCmykSpace) dark
            |> Option.get
        check "browser RGB enters CMYK working space with a distinct black plate"
            (ec > 0uy && em > 0uy && ek > 0uy &&
             converted.[0] = Pixel.pack ey em ec 255uy &&
             (fourth |> Option.get).[0] = Pixel.pack ek ek ek 255uy)
        let gray = image grayJpeg ["ColorSpace",PdfName "DeviceGray"]
        let graySamples = Rbt.Pdf.Render.ImageDecode.decodeComponents grayJpeg None |> Option.get
        let graySpace = Rbt.Pdf.Render.PdfColor.device 1 |> Option.get
        let struct(gc,gm,gy,gk) =
            Rbt.Pdf.Render.PdfColor.toWorkingCmyk Rbt.Pdf.Render.PdfColor.deviceCmykSpace
                graySpace [|float graySamples.Data.[0] / 255.0|]
        let _,_,grayPixels,_,_,_,grayK =
            render Rbt.Pdf.Render.ImageDecode.decode false true
                (Rbt.Pdf.Render.PdfColor.toWorkingCmyk Rbt.Pdf.Render.PdfColor.deviceCmykSpace) gray
            |> Option.get
        check "DeviceGray browser JPEG converts from one gray component to CMYK"
            (Rbt.Pdf.Render.PdfImages.tryBrowserJpeg doc PdfNull gray |> Option.isSome &&
             grayPixels.[0] = Pixel.pack gy gm gc 255uy &&
             (grayK |> Option.get).[0] = Pixel.pack gk gk gk 255uy &&
             gk > 0uy)
        let _,_,wrongGray,_,_,_,wrongGrayK =
            render (fun _ -> Some(8,8,cached)) false true
                (Rbt.Pdf.Render.PdfColor.toWorkingCmyk Rbt.Pdf.Render.PdfColor.deviceCmykSpace) gray
            |> Option.get
        check "colored callback output for DeviceGray falls back to gray samples"
            (wrongGray.[0] = grayPixels.[0] &&
             (wrongGrayK |> Option.get).[0] = (grayK |> Option.get).[0])
        for label, bad in
            [ "missing cache", (fun _ -> None)
              "wrong dimensions", (fun _ -> Some(7,8,cached))
              "short pixel array", (fun _ -> Some(8,8,[|green|]))
              "transparent JPEG pixel", (fun _ -> Some(8,8,Array.create 64 0u)) ] do
            check $"{label} falls back to PDF component decoding"
                (first bad eligible = expected)
        let poison _ = Some(8,8,cached)
        let noSpace =
            match eligible with
            | PdfStream (header, bytes) -> PdfStream (Map.remove "ColorSpace" header, bytes)
            | _ -> failwith "Expected JPEG stream"
        check "unmarked RGB JPEG retains its original no-ColorSpace preview"
            (Rbt.Pdf.Render.PdfImages.tryBrowserJpeg doc PdfNull noSpace |> Option.isSome &&
             first Rbt.Pdf.Render.ImageDecode.decode noSpace = expected)
        let reversed =
            image rgbJpeg ["Decode", PdfArray [for _ in 1..3 do yield PdfInt 1L; yield PdfInt 0L]]
        let reversedPixel = first poison reversed
        check "reversed Decode uses managed JPEG components, not cached RGB"
            (reversedPixel = Pixel.pack (255uy-rgb.Data.[2]) (255uy-rgb.Data.[1]) (255uy-rgb.Data.[0]) 255uy)
        let masked =
            image rgbJpeg ["Mask", PdfArray [for _ in 1..3 do yield PdfInt 0L; yield PdfInt 255L]]
        check "color-key Mask removes all matching JPEG pixels" (first poison masked = 0u)
        let soft = PdfStream(Map.ofList
            ["Width",PdfInt 1L; "Height",PdfInt 1L; "BitsPerComponent",PdfInt 8L
             "ColorSpace",PdfName "DeviceGray"], [|128uy|])
        let softened = first poison (image rgbJpeg ["SMask",soft])
        check "soft mask modulates managed JPEG colors" (Pixel.a softened = 128uy && Pixel.r softened > 100uy && Pixel.g softened < 30uy)
        let raw = Rbt.Pdf.Render.ImageDecode.decodeComponents rgbJpeg (Some 0) |> Option.get
        let untransformed = first poison (image rgbJpeg
            ["DecodeParms", PdfDict (Map.ofList ["ColorTransform",PdfInt 0L])])
        check "explicit ColorTransform applies to managed JPEG samples"
            (untransformed = Pixel.pack raw.Data.[2] raw.Data.[1] raw.Data.[0] 255uy)
        let mismatched = image rgbJpeg ["Width",PdfInt 7L]
        check "PDF/JPEG dimension mismatch cannot be offered to browser"
            (Rbt.Pdf.Render.PdfImages.tryBrowserJpeg doc PdfNull mismatched = None &&
             render poison true false target mismatched = None)
        let marker code (payload: byte[]) =
            Array.concat
                [ rgbJpeg.[0..1]
                  [|255uy;code;byte ((payload.Length+2) >>> 8);byte (payload.Length+2)|]
                  payload
                  rgbJpeg.[2..] ]
        let exif = marker 0xE1uy (latin1 "Exif\000\000II*\000\008\000\000\000\000\000")
        let icc = marker 0xE2uy (latin1 "ICC_PROFILE\000\001\001")
        for label, bytes in ["EXIF",exif; "embedded ICC",icc] do
            let obj = image bytes []
            check $"{label} metadata declines browser and retains managed RGB"
                (Rbt.Pdf.Render.PdfImages.tryBrowserJpeg doc PdfNull obj = None &&
                 first poison obj = expected)
        let adobe = marker 0xEEuy (Array.append (latin1 "Adobe") [|0uy;0uy;0uy;0uy;0uy;0uy;0uy|])
        let adobeRaw = Rbt.Pdf.Render.ImageDecode.decodeComponents adobe None |> Option.get
        check "Adobe direct-RGB metadata declines browser and uses stream's component transform"
            (Rbt.Pdf.Render.PdfImages.tryBrowserJpeg doc PdfNull (image adobe []) = None &&
             first poison (image adobe []) =
                 Pixel.pack adobeRaw.Data.[2] adobeRaw.Data.[1] adobeRaw.Data.[0] 255uy)
        let named = image rgbJpeg ["ColorSpace",PdfName "Alias"]
        let resources = PdfDict (Map.ofList
            ["ColorSpace",PdfDict (Map.ofList ["Alias",PdfName "DeviceRGB";"DefaultRGB",PdfName "DeviceRGB"])])
        check "named color spaces and DefaultRGB overrides decline browser"
            (Rbt.Pdf.Render.PdfImages.tryBrowserJpeg doc resources named = None &&
             Rbt.Pdf.Render.PdfImages.tryBrowserJpeg doc resources eligible = None))


    test "truncated Flate content retains its actual decoded prefix" (fun () ->
        // issue22044's truncated stream; Python zlib independently recovers
        // 2371 bytes, ending in an incomplete text-positioning instruction.
        let encoded = Convert.FromBase64String("eJztyrEJgDAQhtHeKf5SKxNQtA5csIhEjhtBLNx/AOcQvle/EpprVt4Vj9akbUmKW+NhrXVV76fcLu+T4pXFUPh8Pp/P5/P5")
        let line = "BT /F1 18 Tf 50 740 Td (HELLO FROM REPRO) Tj ET\n"
        let expected = (String.replicate 54 line).Substring(0,2371)
        let decoded = Streams.decompress "FlateDecode" encoded
        check "all bytes before truncation survive without compressed garbage" (text decoded = expected)
        let objects =
            [ 1, "<</Type /Catalog /Pages 2 0 R>>"
              2, "<</Type /Pages /Kids [3 0 R] /Count 1>>"
              3, "<</Type /Page /Parent 2 0 R /MediaBox [0 0 612 792] /Resources <</Font <</F1 5 0 R>>>> /Contents 6 0 R>>"
              4, $"<</Filter /FlateDecode /Length {encoded.Length}>>\nstream\n{text encoded}\nendstream"
              5, "<</Type /Font /Subtype /Type1 /BaseFont /Helvetica>>"
              6, "[4 0 R]" ]
        let doc = Pdf.openData (build normal objects 1)
        let _,_,_,boxes = renderPage (RenderOptions.native ()) doc 1 1.0 |> Option.get
        let selected = boxes |> Array.map (fun box -> box.Char) |> String.concat ""
        check "complete text shows remain renderable before the damaged suffix"
            (selected = String.replicate (expected.Length / line.Length) "HELLO FROM REPRO")
        let refused =
            try Streams.decompress "FlateDecode" [|0uy;0uy|] |> ignore; false
            with _ -> true
        check "undecodable Flate bytes are not returned as content" refused)

    for resource, finalHeight in ["vertical-cid.pdf", 26.0; "vertical-cid-default.pdf", 20.0] do
        test ("vertical CID metrics " + resource) (fun () ->
            use stream = Reflection.Assembly.GetExecutingAssembly().GetManifestResourceStream(resource)
            use bytes = new IO.MemoryStream()
            stream.CopyTo bytes
            let doc = Pdf.openData (bytes.ToArray())
            match renderPage (RenderOptions.native ()) doc 1 1.0 with
            | Some (_, _, _, boxes) ->
                let expected = [|92.0,150.0,16.0,18.0; 90.0,168.0,20.0,22.0; 88.0,190.0,24.0,24.0; 94.0,214.0,12.0,finalHeight|]
                check "vertical mixed-width CMap selects all four characters" (boxes.Length = expected.Length)
                if boxes.Length = expected.Length then
                    for i in 0 .. expected.Length - 1 do
                        let x,y,w,h = expected.[i]
                        let b = boxes.[i]
                        check $"vertical selection origin and advance {resource} glyph {i}"
                            (near x b.X && near y b.Y && near w b.W && near h b.H)
            | None -> check "vertical CID page renders" false)

    test "named PostScript usecmap inheritance" (fun () ->
        let parent = "/WMode 1 def\n2 begincodespacerange\n<00> <7f>\n<8100> <81ff>\nendcodespacerange\n2 begincidrange\n<41> <41> 2\n<8140> <8142> 4\nendcidrange"
        let child = "/Parent usecmap\n1 begincidchar\n<41> 3\nendcidchar"
        let cycleA = "/CycleB usecmap\n1 begincidchar\n<41> 9\nendcidchar"
        let cycleB = "/CycleA usecmap\n/WMode 1 def"
        let cmaps = ["Parent", latin1 parent; "Child", latin1 child; "CycleA", latin1 cycleA; "CycleB", latin1 cycleB] |> Map.ofList
        let doc = Pdf.openData (build normal onePage 1)
        let resources name =
            let font =
                PdfDict (Map.ofList [
                    "Type", PdfName "Font"; "Subtype", PdfName "Type0"; "BaseFont", PdfName "Fixture"
                    "Encoding", PdfName name
                    "DescendantFonts", PdfArray [PdfDict (Map.ofList ["Subtype", PdfName "CIDFontType2"])] ])
            PdfDict (Map.ofList ["Font", PdfDict (Map.ofList ["F1", font])])
        let font = Rbt.Pdf.Render.Fonts.resolve cmaps doc (resources "Child") "F1"
        let codes = Rbt.Pdf.Render.Fonts.sourceCodes font [|0x41uy; 0x81uy; 0x40uy; 0x81uy; 0x41uy|]
        check "inherited CMap writing mode" font.IsVertical
        check "inherited mixed CMap code widths" ((codes |> Array.map (fun (_, b) -> b.Length)) = [|1;2;2|])
        check "child CMap overrides inherited CID"
            ((codes |> Array.map (fun (code,b) -> Rbt.Pdf.Render.Fonts.cid font code b.Length)) = [|3;4;5|])
        let cyclic = Rbt.Pdf.Render.Fonts.resolve cmaps doc (resources "CycleA") "F1"
        check "cyclic usecmap retains reachable mappings"
            (cyclic.IsVertical && Rbt.Pdf.Render.Fonts.cid cyclic 0x41 1 = 9))

    test "page content stream junctions distinguish adjacent and split operators" joinedOperatorsRegression

    test "page content junctions preserve graphics state and binary data" joinedContentRegression

    test "DeviceN shading and path tint colors" deviceNShadingRegression

    test "Separation tints preserve alternate components and no-paint shape" (fun () ->
        let doc = Pdf.openData (build normal onePage 1)
        let numbers xs = PdfArray (xs |> List.map PdfReal)
        let fn domain c0 c1 =
            PdfDict (Map.ofList ["FunctionType", PdfInt 2L; "Domain", numbers domain
                                 "C0", numbers c0; "C1", numbers c1; "N", PdfInt 1L])
        let transform = fn [0.0;1.0] [0.0;0.0;0.0;0.0] [0.0;0.0;0.0;1.0]
        let spec name alternate f = PdfArray [PdfName "Separation"; PdfName name; alternate; f]
        let resolve obj = Rbt.Pdf.Render.PdfColor.resolve doc PdfNull obj
        let spot = resolve (spec "Ink" (PdfName "DeviceCMYK") transform) |> Option.get
        let convert t = Rbt.Pdf.Render.PdfColor.toWorkingCmyk Rbt.Pdf.Render.PdfColor.deviceCmykSpace spot [|t|]
        check "tint transform preserves CMYK black and clamps input"
            (convert (-1.0) = struct(0uy,0uy,0uy,0uy) &&
             convert 0.5 = struct(0uy,0uy,0uy,128uy) &&
             convert 2.0 = struct(0uy,0uy,0uy,255uy))
        let struct(r,g,b) = Rbt.Pdf.Render.PdfColor.toRgb spot [|0.5|]
        check "tint is converted to display through the alternate" (r=128uy && g=128uy && b=128uy)
        check "wrong function arity and illegal alternates rejected"
            ((resolve (spec "Ink" (PdfName "DeviceRGB") transform)).IsNone &&
             (resolve (spec "Ink" (PdfName "DeviceGray") (fn [0.0;1.0;0.0;1.0] [0.0] [1.0]))).IsNone &&
             (resolve (spec "Ink" (PdfArray [PdfName "Indexed"; PdfName "DeviceGray"; PdfInt 1L; PdfString [|0uy;255uy|]]) (fn [0.0;1.0] [0.0] [1.0]))).IsNone)
        let tint = "<</FunctionType 2 /Domain [0 1] /C0 [0 0 0 0] /C1 [0 0 0 1] /N 1>>"
        let resources = $"/ColorSpace <</Spot [/Separation /Ink /DeviceCMYK {tint}] /AllInk [/Separation /All /DeviceCMYK {tint}]>>"
        let pixels = renderFixture "/MediaBox [0 0 60 20] /Group <</S /Transparency /CS /DeviceCMYK>>" "" resources []
                        "/Spot cs 0.5 sc 0 0 20 20 re f /AllInk cs 0.5 sc 20 0 20 20 re f /Spot cs 40 0 20 20 re f" 1.0 |> rasterize
        check "spot and All paint alternate while initial tint is one"
            (abs (int (Pixel.r pixels.[610])-128) <= 3 &&
             abs (int (Pixel.r pixels.[630])-128) <= 3 && Pixel.r pixels.[650] < 4uy)
        let gray = "<</FunctionType 2 /Domain [0 1] /C0 [1] /C1 [0] /N 1>>"
        let content = "0 0 1 rg 0 0 100 100 re f /No cs 0 sc 0 0 100 100 re f"
        let form = $"<</Type /XObject /Subtype /Form /BBox [0 0 100 100] /Group <</S /Transparency /I true /K true>> /Resources <</ColorSpace <</No [/Separation /None /DeviceGray {gray}]>>>> /Length {content.Length}>>\nstream\n{content}\nendstream"
        let result = renderFixture "/MediaBox [0 0 100 100]" "" "/XObject <</F 5 0 R>>" [5,form] "/F Do" 1.0 |> rasterize
        let p = result.[5050]
        check "None does not knock out earlier blue in a knockout group" (Pixel.r p = 0uy && Pixel.g p = 0uy && Pixel.b p = 255uy))

    test "named color spaces remain scoped across form resources" (fun () ->
        let spot color =
            $"[/Separation /Ink /DeviceRGB <</FunctionType 2 /Domain [0 1] /C0 [1 1 1] /C1 [{color}] /N 1>>]"
        let red, blue = spot "1 0 0", spot "0 0 1"
        let content = "/Spot cs 1 sc 20 0 20 20 re f"
        let form =
            $"<</Type /XObject /Subtype /Form /BBox [0 0 60 20] /Resources <</ColorSpace <</Spot {blue}>>>> /Length {content.Length}>>\nstream\n{content}\nendstream"
        let resources = $"/ColorSpace <</Spot {red}>> /XObject <</F 5 0 R>>"
        let pixels =
            renderFixture "/MediaBox [0 0 60 20]" "" resources [5,form]
                "/Spot cs 1 sc 0 0 20 20 re f /F Do 1 sc 40 0 20 20 re f /Spot CS 1 SC 2 w 0 2 m 60 2 l S" 1.0 |> rasterize
        for x, expected in [10, (255uy,0uy,0uy); 30, (0uy,0uy,255uy); 50, (255uy,0uy,0uy)] do
            let p = pixels.[10*60+x]
            check $"color resource scope at {x}" ((Pixel.r p, Pixel.g p, Pixel.b p) = expected)
        let stroke = pixels.[18*60+30]
        check "stroke uses restored parent color resource"
            (Pixel.r stroke = 255uy && Pixel.g stroke = 0uy && Pixel.b stroke = 0uy))

    test "Separation images and strokes use tint and None never marks" (fun () ->
        let tint = "<</FunctionType 2 /Domain [0 1] /C0 [1 1 1] /C1 [1 0 0] /N 1>>"
        let resources = $"/ColorSpace <</Spot [/Separation /Ink /DeviceRGB {tint}] /No [/Separation /None /DeviceRGB {tint}]>> /XObject <</Im 5 0 R /NoIm 6 0 R /Stencil 7 0 R>>"
        let image cs = $"<</Type /XObject /Subtype /Image /Width 1 /Height 1 /BitsPerComponent 8 /ColorSpace /{cs} /Length 1>>\nstream\nÿ\nendstream"
        let stencil = "<</Type /XObject /Subtype /Image /Width 1 /Height 1 /ImageMask true /BitsPerComponent 1 /Length 1>>\nstream\n\000\nendstream"
        let content = "0 0 1 rg 0 0 80 20 re f q 20 0 0 20 0 0 cm /Im Do Q /Spot CS 1 SC 8 w 20 10 m 40 10 l S q 20 0 0 20 40 0 cm /NoIm Do Q /No cs q 20 0 0 20 60 0 cm /Stencil Do Q"
        let pixels = renderFixture "/MediaBox [0 0 80 20]" "" resources [5,image "Spot"; 6,image "No"; 7,stencil] content 1.0 |> rasterize
        let imagePixel, strokePixel, noneImage, noneStencil = pixels.[810], pixels.[830], pixels.[850], pixels.[870]
        check "image and stroke use the Separation tint"
            (Pixel.r imagePixel > 245uy && Pixel.b imagePixel < 10uy &&
             Pixel.r strokePixel > 245uy && Pixel.b strokePixel < 10uy)
        check "None image and stencil leave existing paint untouched"
            (Pixel.b noneImage = 255uy && Pixel.r noneImage = 0uy &&
             Pixel.b noneStencil = 255uy && Pixel.r noneStencil = 0uy))

    test "DeviceCMYK groups retain a separate K and subtractive Multiply" (fun () ->
        let cmyk = Rbt.Pdf.Render.PdfColor.device 4 |> Option.get
        let working = Rbt.Pdf.Render.PdfColor.tryWorkingSpace cmyk |> Option.get
        let struct(c,m,y,k) =
            Rbt.Pdf.Render.PdfColor.toWorkingCmyk working cmyk [|0.1;0.2;0.3;0.7|]
        check "native device components bypass RGB and preserve K"
            (c = 26uy && m = 51uy && y = 77uy && k = 179uy)
        let resources = "/ExtGState <</Multiply <</BM /Multiply>>>>"
        let paint =
            "0 0 0 0.5 k 0 0 40 20 re f " +
            "/Multiply gs 0 0 0 0.25 k 20 0 20 20 re f " +
            "0 0 0 0.625 k 40 0 20 20 re f"
        let pixels = renderFixture
                        "/MediaBox [0 0 60 20] /Group <</S /Transparency /CS /DeviceCMYK>>"
                        "" resources [] paint 1.0 |> rasterize
        let left, blended, direct = pixels.[10*60+10], pixels.[10*60+30], pixels.[10*60+50]
        check "DeviceCMYK K=0.5 converts to exact mid-gray at page boundary"
            (abs (int (Pixel.r left)-128) <= 3 && Pixel.g left = Pixel.r left && Pixel.b left = Pixel.r left)
        check "fourth channel Multiply is subtractive, not RGB multiplication"
            (abs (int (Pixel.r blended)-int (Pixel.r direct)) <= 3 &&
             abs (int (Pixel.r direct)-96) <= 3))

    test "CMYK shading, tiling and luminosity mask retain black component" (fun () ->
        let page = "/MediaBox [0 0 60 20] /Group <</S /Transparency /CS /DeviceCMYK>>"
        let gray p = abs (int (Pixel.r p) - 128) <= 5 &&
                     abs (int (Pixel.g p) - 128) <= 5 &&
                     abs (int (Pixel.b p) - 128) <= 5
        let tileContent = "0 0 0 0.5 k 0 0 10 10 re f"
        let tile =
            $"<</Type /Pattern /PatternType 1 /PaintType 1 /TilingType 1 /BBox [0 0 10 10] /XStep 10 /YStep 10 /Resources <<>> /Length {tileContent.Length}>>\nstream\n{tileContent}\nendstream"
        let patterned =
            renderFixture page "" "/Pattern <</P 5 0 R>>" [5,tile]
                "/Pattern cs /P scn 0 0 60 20 re f" 1.0 |> rasterize
        check "four-component tiling repeats encoded K, not flattened RGB" (gray patterned.[10*60+25])
        let shading =
            "<</ShadingType 2 /ColorSpace /DeviceCMYK /Coords [0 0 60 0] /Extend [true true] /Function <</FunctionType 2 /Domain [0 1] /C0 [0 0 0 0.5] /C1 [0 0 0 0.5] /N 1>>>>"
        let shaded =
            renderFixture page "" "/Shading <</Shade 5 0 R>>" [5,shading]
                "/Shade sh" 1.0 |> rasterize
        check "four-component axial shading interpolates K independently" (gray shaded.[10*60+25])
        let maskContent = "0 0 0 0.5 k 0 0 30 20 re f"
        let maskForm =
            $"<</Type /XObject /Subtype /Form /BBox [0 0 30 20] /Group <</S /Transparency /CS /DeviceCMYK /I true>> /Length {maskContent.Length}>>\nstream\n{maskContent}\nendstream"
        let resources = "/ExtGState <</M <</SMask <</S /Luminosity /BC [0 0 0 0] /G 5 0 R>>>>>>"
        let masked =
            renderFixture page "" resources [5,maskForm]
                "0 0 0 1 k /M gs 0 0 60 20 re f" 1.0 |> rasterize
        check "CMYK luminosity mask uses PCS Y from all four components"
            (int (Pixel.r masked.[10*60+15]) > int (Pixel.r masked.[10*60+45]) + 20))

    test "CMYK ICC source and bidirectional four-component blending preserve K" (fun () ->
        // ICC lut16 u1.15 XYZ: the fourth input selects X=0 or X=1.5.
        let offset, header, entries, channels = 144, 52, 2, 4
        let size = offset + header + 2*(channels*entries + 16*3 + 3*entries)
        let bytes = Array.zeroCreate<byte> size
        let u16 p n = bytes.[p] <- byte (n >>> 8); bytes.[p+1] <- byte n
        let u32 p n =
            bytes.[p] <- byte (n >>> 24); bytes.[p+1] <- byte (n >>> 16)
            bytes.[p+2] <- byte (n >>> 8); bytes.[p+3] <- byte n
        let sigAt p (s: string) = for i in 0..3 do bytes.[p+i] <- byte s.[i]
        u32 0 size; sigAt 12 "scnr"; sigAt 16 "CMYK"; sigAt 20 "XYZ "; sigAt 36 "acsp"
        u32 128 1; sigAt 132 "A2B0"; u32 136 offset; u32 140 (size-offset)
        sigAt offset "mft2"
        bytes.[offset+8] <- 4uy; bytes.[offset+9] <- 3uy; bytes.[offset+10] <- 2uy
        for i in 0..2 do u32 (offset+12+16*i) 65536
        u16 (offset+48) 2; u16 (offset+50) 2
        let mutable pos = offset+header
        let sample n = u16 pos n; pos <- pos+2
        for _ in 1..4 do sample 0; sample 65535
        for corner in 0..15 do
            sample (if corner &&& 1 = 1 then 49152 else 0)
            sample 8192
            sample 4096
        for _ in 1..3 do sample 0; sample 65535
        let doc = Pdf.openData (build normal onePage 1)
        let range = [0.0;1.0;0.0;1.0;0.0;1.0;0.25;0.75] |> List.map PdfReal |> PdfArray
        let stream = PdfStream (Map.ofList ["N", PdfInt 4L; "Range", range], bytes)
        let spec = PdfArray [PdfName "ICCBased"; stream]
        let space = Rbt.Pdf.Render.PdfColor.resolve doc PdfNull spec |> Option.get
        check "LUT CMYK is not a blending space" (Rbt.Pdf.Render.PdfColor.tryWorkingSpace space |> Option.isNone)
        let target: Rbt.Pdf.Render.PdfColor.WorkingSpace =
            { IsDisplay = false; IsGray = false
              ToPcs = fun r g b -> struct(r,g,b)
              FromPcs = fun x y z -> struct(x/2.0,y,z)
              FourChannel = None; ProfileSource = None }
        let convert k = Rbt.Pdf.Render.PdfColor.toWorkingRgb target space [|0.0;0.0;0.0;k|]
        // Range clips K without rescaling: X=1.5*K, then target R=X/2.
        let struct(r0,g0,b0) = convert 0.0
        let struct(r1,g1,b1) = convert 1.0
        check "ICC Range clips low fourth input" (r0 = 48uy && g0 = 64uy && b0 = 32uy)
        check "ICC Range clips high fourth input without display clipping" (r1 = 143uy && g1 = 64uy && b1 = 32uy)
        // Turn the 4→3 forward LUT above into a bidirectional CMYK profile.
        // A2B X=1.5*K; B2A receives XYZ encoded as X/2, so its K output
        // has slope 4/3 over the encoded domain [0,.75].
        let inverseSize = 52 + 2*(3*2 + 125*4 + 4*2)
        let profile = Array.zeroCreate<byte> (size + 12 + inverseSize)
        Array.blit bytes 0 profile 0 144
        Array.blit bytes 144 profile 156 (size-144)
        let u16 p n = profile.[p] <- byte (n >>> 8); profile.[p+1] <- byte n
        let u32 p n =
            profile.[p] <- byte (n >>> 24); profile.[p+1] <- byte (n >>> 16)
            profile.[p+2] <- byte (n >>> 8); profile.[p+3] <- byte n
        let sigAt p (s: string) = for i in 0..3 do profile.[p+i] <- byte s.[i]
        let inverseOffset = size + 12
        u32 0 profile.Length; u32 128 2; u32 136 156
        sigAt 144 "B2A0"; u32 148 inverseOffset; u32 152 inverseSize
        sigAt inverseOffset "mft2"
        profile.[inverseOffset+8] <- 3uy
        profile.[inverseOffset+9] <- 4uy
        profile.[inverseOffset+10] <- 5uy
        for axis in 0..2 do u32 (inverseOffset+12+axis*16) 65536
        u16 (inverseOffset+48) 2; u16 (inverseOffset+50) 2
        let mutable p = inverseOffset+52
        let sample value = u16 p value; p <- p+2
        for _ in 0..2 do sample 0; sample 65535
        for x in 0..4 do
            for _ in 0..24 do
                sample 0; sample 0; sample 0
                sample (min 65535 (x*65535/3))
        for _ in 0..3 do sample 0; sample 65535
        let profileStream = PdfStream (Map.ofList ["N", PdfInt 4L], profile)
        let managed = PdfArray [PdfName "ICCBased"; profileStream]
        let managedSpace = Rbt.Pdf.Render.PdfColor.resolve doc PdfNull managed |> Option.get
        let working = Rbt.Pdf.Render.PdfColor.tryWorkingSpace managedSpace |> Option.get
        let struct(c,m,y,k) =
            Rbt.Pdf.Render.PdfColor.toWorkingCmyk working managedSpace [|0.0;0.0;0.0;0.5|]
        check "source ICC CMYK retains K instead of reducing to three colors"
            (c=0uy && m=0uy && y=0uy && k=128uy)
        let tint = PdfDict (Map.ofList [
            "FunctionType", PdfInt 2L; "Domain", PdfArray [PdfInt 0L;PdfInt 1L]
            "C0", PdfArray [PdfInt 0L;PdfInt 0L;PdfInt 0L;PdfInt 0L]
            "C1", PdfArray [PdfInt 0L;PdfInt 0L;PdfInt 0L;PdfInt 1L]; "N", PdfInt 1L ])
        let separation = PdfArray [PdfName "Separation"; PdfName "Ink"; managed; tint]
        let separationSpace = Rbt.Pdf.Render.PdfColor.resolve doc PdfNull separation |> Option.get
        let struct(sc,sm,sy,sk) =
            Rbt.Pdf.Render.PdfColor.toWorkingCmyk working separationSpace [|0.5|]
        check "Separation preserves ICC profile identity and its native K"
            (sc=0uy && sm=0uy && sy=0uy && sk=128uy)
        let struct(_,_,_,invertedK) =
            Rbt.Pdf.Render.PdfColor.toWorkingCmyk working (Rbt.Pdf.Render.PdfColor.device 3 |> Option.get)
                [|1.0;0.0;0.0|]
        check "PCS inverse returns the fourth channel for RGB source" (invertedK > 0uy)
        let image =
            PdfStream
                (Map.ofList ["Width", PdfInt 1L; "Height", PdfInt 1L; "BitsPerComponent", PdfInt 8L
                             "ColorSpace", managed], [|0uy;0uy;0uy;128uy|])
        let channel value = byte (max 0 (min 255 (int (value*255.0+0.5))))
        let decoder _ = None
        let imagePixels =
            Rbt.Pdf.Render.PdfImages.decode decoder
                (fun _ values -> struct(channel values.[0],channel values.[1],channel values.[2],channel values.[3]))
                true false doc PdfNull image Color.black 0uy 0 |> Option.get
        let (_,_,_,_,_,_,fourth) = imagePixels
        let fourthPixel = fourth |> Option.get |> Array.head
        check "PDF ICC CMYK image keeps distinct unconverted black plane" (Pixel.r fourthPixel = 128uy)
        let colorProfile = $"<</N 4 /Length {profile.Length}>>\nstream\n{text profile}\nendstream"
        let resources = "/ColorSpace <</Managed [/ICCBased 6 0 R]>> /ExtGState <</Multiply <</BM /Multiply>>>> /XObject <</Fm 7 0 R>>"
        let formContent = "q 20 0 0 20 20 0 cm /Im Do Q"
        let form =
            $"<</Type /XObject /Subtype /Form /BBox [20 0 40 20] /Group <</S /Transparency /CS [/ICCBased 6 0 R] /I false>> /Resources <</XObject <</Im 8 0 R>>>> /Length {formContent.Length}>>\nstream\n{formContent}\nendstream"
        let imageData = [|0uy;0uy;0uy;64uy|]
        let imageObject =
            $"<</Type /XObject /Subtype /Image /Width 1 /Height 1 /BitsPerComponent 8 /ColorSpace [/ICCBased 6 0 R] /Length 4>>\nstream\n{text imageData}\nendstream"
        let paint =
            "/Managed cs 0 0 0 0.5 sc 0 0 40 20 re f " +
            "/Multiply gs /Fm Do " +
            "/Managed cs 0 0 0 0.625 sc 40 0 20 20 re f"
        let pixels = renderFixture
                        "/MediaBox [0 0 60 20] /Group <</S /Transparency /CS [/ICCBased 6 0 R]>>"
                        "" resources [6,colorProfile;7,form;8,imageObject] paint 1.0 |> rasterize
        let left, blended, direct = pixels.[10*60+10], pixels.[10*60+30], pixels.[10*60+50]
        let forward, _ = working.FourChannel |> Option.get
        let struct(x,y,z) = forward 0.0 0.0 0.0 0.5
        let struct(er,eg,eb) = Rbt.Image.Codecs.Icc.xyzD50ToRgb x y z
        let close actual expected = abs (int actual - int (expected*255.0+0.5)) <= 5
        check "native CMYK page group converts black plate only at display boundary"
            (close (Pixel.r left) er && close (Pixel.g left) eg && close (Pixel.b left) eb)
        check "nonisolated Multiply Form blends the PDF image K against the CMYK backdrop"
            (abs (int (Pixel.r blended) - int (Pixel.r direct)) <= 4 &&
             abs (int (Pixel.g blended) - int (Pixel.g direct)) <= 4 &&
             abs (int (Pixel.b blended) - int (Pixel.b direct)) <= 4))

    let loadLutFixture name =
        use stream = Reflection.Assembly.GetExecutingAssembly().GetManifestResourceStream(name)
        use reader = new IO.StreamReader(stream)
        Convert.FromBase64String(reader.ReadToEnd())

    test "ICC and CMYK JPEGs keep PDF component color conversion" (fun () ->
        let doc = Pdf.openData (build normal onePage 1)
        let fixture = Pdf.openData (loadLutFixture "icc-rgb-lut8-xyz-page.base64")
        let page = Pdf.getPage fixture 1 |> Option.get
        let resources = Pdf.dictGet fixture "Resources" page |> Option.get
        let colorSpaces = Pdf.dictGet fixture "ColorSpace" resources |> Option.get
        let profileBytes =
            match Pdf.deref fixture (Pdf.dictGet fixture "Working" colorSpaces |> Option.get) with
            | PdfArray [PdfName "ICCBased"; profile] -> Pdf.getStreamData fixture profile
            | _ -> failwith "Missing RGB ICC profile"
        let icc = PdfArray [PdfName "ICCBased"; PdfStream(Map.ofList ["N",PdfInt 3L],profileBytes)]
        let image color bytes =
            PdfStream(Map.ofList
                ["Width",PdfInt 8L; "Height",PdfInt 8L; "BitsPerComponent",PdfInt 8L
                 "ColorSpace",color; "Filter",PdfName "DCTDecode"],bytes)
        let target cs values =
            let struct(r,g,b) = Rbt.Pdf.Render.PdfColor.toRgb cs values
            struct(r,g,b,0uy)
        let poison _ = Some(8,8,Array.create 64 (Pixel.pack 0uy 255uy 0uy 255uy))
        for label, color, bytes in
            ["ICC",icc,rgbJpeg; "CMYK",PdfName "DeviceCMYK",cmykJpeg] do
            let obj = image color bytes
            let cs = Rbt.Pdf.Render.PdfColor.resolve doc PdfNull color |> Option.get
            let components = Rbt.Pdf.Render.ImageDecode.decodeComponents bytes None |> Option.get
            let values =
                Array.init components.Components (fun c -> float components.Data.[c] / 255.0)
            let struct(r,g,b) = Rbt.Pdf.Render.PdfColor.toRgb cs values
            let expected = Pixel.pack b g r 255uy
            let _,_,pixels,_,_,_,_ =
                Rbt.Pdf.Render.PdfImages.decode poison target false true doc PdfNull obj Color.black 0uy 0
                |> Option.get
            check $"{label} excludes browser pixels and retains native PDF color interpretation"
                (Rbt.Pdf.Render.PdfImages.tryBrowserJpeg doc PdfNull obj = None &&
                 pixels.[0] = expected && pixels.[0] <> Pixel.pack 0uy 255uy 0uy 255uy))


    test "explicit RGB LUT8 XYZ and LUT16 Lab inverse admit PDF blending spaces" (fun () ->
        let fixture name colorName =
            let fixtureDoc = Pdf.openData (loadLutFixture name)
            let page = Pdf.getPage fixtureDoc 1 |> Option.get
            let resources = Pdf.dictGet fixtureDoc "Resources" page |> Option.get
            let spaces = Pdf.dictGet fixtureDoc "ColorSpace" resources |> Option.get
            let space = Pdf.dictGet fixtureDoc colorName spaces |> Option.get
            match Pdf.deref fixtureDoc space with
            | PdfArray [PdfName "ICCBased"; stream] -> Pdf.getStreamData fixtureDoc stream
            | _ -> failwith "LUT fixture has no ICC profile"
        let doc = Pdf.openData (build normal onePage 1)
        let space bytes =
            Rbt.Pdf.Render.PdfColor.resolve doc PdfNull
                (PdfArray [PdfName "ICCBased"; PdfStream (Map.ofList ["N", PdfInt 3L], bytes)])
            |> Option.get
        let xyzBytes = fixture "icc-rgb-lut8-xyz-page.base64" "Working"
        let labBytes = fixture "icc-rgb-lut16-lab-forms.base64" "Lab"
        let xyzSpace, labSpace = space xyzBytes, space labBytes
        let xyz = Rbt.Pdf.Render.PdfColor.tryWorkingSpace xyzSpace |> Option.get
        let lab = Rbt.Pdf.Render.PdfColor.tryWorkingSpace labSpace |> Option.get
        // Independent fixture definition: A2B swaps R/G and halves XYZ;
        // B2A accepts physical D50 XYZ (not a normalized or display RGB triplet).
        let struct(x,y,z) = xyz.ToPcs 0.75 0.25 0.5
        check "RGB lut8 forward XYZ component order" (abs(x-0.125)<0.004 && abs(y-0.375)<0.004 && abs(z-0.25)<0.004)
        let struct(r,g,b) = xyz.FromPcs 0.125 0.375 0.25
        check "RGB lut8 B2A XYZ physical encoding" (abs(r-0.5625)<0.015 && abs(g-0.25)<0.015 && abs(b-0.5)<0.015)
        let struct(l,a,c) = lab.FromPcs 0.9642 1.0 0.8249
        check "RGB lut16 B2A Lab D50 white encoding"
            (abs(l-0.8)<0.006 && abs(a-0.502)<0.008 && abs(c-0.502)<0.008)
        let missing = Array.copy xyzBytes
        let struct(sr,sg,sb) =
            Rbt.Pdf.Render.PdfColor.toWorkingRgb xyz xyzSpace [|0.75;0.25;0.5|]
        check "same ICC source stays encoded despite non-reciprocal B2A"
            (sr=191uy && sg=64uy && sb=128uy)
        let struct(ll,aa,bb) =
            Rbt.Pdf.Render.PdfColor.toWorkingRgb lab labSpace [|0.5;0.5;0.5|]
        check "same Lab source avoids lossy B2A L contraction"
            (ll=128uy && aa=128uy && bb=128uy)
        // Hide B2A0 in the tag table, leaving the valid forward A2B0 intact.
        let marker = latin1 "B2A0"
        let index =
            [132 .. missing.Length-4]
            |> List.find (fun i -> missing.[i]=marker.[0] && missing.[i+1]=marker.[1]
                                   && missing.[i+2]=marker.[2] && missing.[i+3]=marker.[3])
        missing.[index] <- byte 'X'
        check "RGB LUT without explicit inverse is unsupported as group"
            (Rbt.Pdf.Render.PdfColor.tryWorkingSpace (space missing) |> Option.isNone)
        let malformed = Array.copy xyzBytes
        let offset =
            [0..3] |> List.fold (fun value n -> value*256 + int malformed.[index+4+n]) 0
        malformed.[offset] <- byte 'X'
        check "unsupported inverse preserves valid forward RGB source"
            (Rbt.Pdf.Render.PdfColor.tryWorkingSpace (space malformed) |> Option.isNone
             && (match Rbt.Pdf.Render.PdfColor.toWorkingRgb Rbt.Pdf.Render.PdfColor.displaySpace
                           (space malformed) [|1.0;0.0;0.0|] with
                 | struct(_,green,_) -> green > 245uy)))

    test "RGB LUT page and Form groups composite before display and boundary effects" (fun () ->
        let render name =
            loadLutFixture name
            |> Pdf.openData
            |> fun doc -> renderPage (RenderOptions.native ()) doc 1 1.0 |> Option.get |> rasterize
        let pixel (pixels: uint32[]) x y = pixels.[y*200+x]
        let checkColor label (r,g,b) p =
            check label (abs(int(Pixel.r p)-r)<=5 && abs(int(Pixel.g p)-g)<=5
                         && abs(int(Pixel.b p)-b)<=5)
        let page = render "icc-rgb-lut8-xyz-page.base64"
        // LittleCMS relative-colorimetric oracle, RGB [128,0,128] -> [0,186,148].
        for x,y in [50,50;150,50;50,150;150,150] do
            checkColor $"RGB LUT page encoded blend ({x},{y})" (0,186,148) (pixel page x y)
        let forms = render "icc-rgb-lut16-lab-forms.base64"
        // LittleCMS: Lab LUT RGB [191,128,128] -> sRGB [186,184,183].
        checkColor "RGB LUT isolated Form" (186,184,183) (pixel forms 50 50)
        checkColor "RGB LUT non-isolated Form sees green backdrop" (128,255,127) (pixel forms 150 50)
        checkColor "RGB LUT boundary half-opacity in sRGB" (93,220,92) (pixel forms 50 150)
        // XYZ blue -> Lab [0,.5,0]; half over Lab [.5,.5,.5] gives
        // [.25,.5,.25], LittleCMS sRGB [0,64,159]. At the boundary
        // Multiply over green with 0.5 opacity * 0.5 Alpha mask -> [0,207,0].
        checkColor "RGB LUT nested XYZ to Lab, boundary Multiply and mask" (0,207,0) (pixel forms 150 150))

    test "ICC range bounds and image Decode preserve component values" (fun () ->
        let profile = Convert.FromBase64String("AAAAvAAAAAACIAAAc2NuckdSQVlYWVogAAAAAAAAAAAAAAAAYWNzcAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAPbWAAEAAAAA0y0AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAACd3RwdAAAAJwAAAAUa1RSQwAAALAAAAAMWFlaIAAAAAAAAPbWAAEAAAAA0y1jdXJ2AAAAAAAAAAA=") |> text
        let profileObject = $"<</N 1 /Range [0.2 0.8] /Length {profile.Length}>>\nstream\n{profile}\nendstream"
        let image extra = $"<</Type /XObject /Subtype /Image /Width 1 /Height 1 /BitsPerComponent 8 /ColorSpace [/ICCBased 5 0 R] {extra} /Length 1>>\nstream\n\000\nendstream"
        let resources = "/ColorSpace <</Managed [/ICCBased 5 0 R]>> /XObject <</Low 6 0 R /High 7 0 R>>"
        let pixels =
            renderFixture "/MediaBox [0 0 300 400]" "" resources [5,profileObject;6,image "";7,image "/Decode [0.8 0.2]"]
                "q 20 0 0 20 10 20 cm /Low Do Q /Managed cs 0.2 sc 40 20 20 20 re f 0.8 sc 70 20 20 20 re f q 20 0 0 20 100 20 cm /High Do Q" 1.0 |> rasterize
        for x, expected in [20,124;50,124;80,231;110,231] do
            let p = pixels.[370*300+x]
            check $"ICC bounded or decoded sample {x}"
                (abs(int(Pixel.r p)-expected)<=1 && abs(int(Pixel.g p)-expected)<=1 && abs(int(Pixel.b p)-expected)<=1))

    test "calibrated color spaces use transfer curves and XYZ" (fun () ->
        let resources = "/ColorSpace <</G [/CalGray <</WhitePoint [0.9642 1 0.8249] /Gamma 2>>] /L [/Lab <</WhitePoint [0.9642 1 0.8249]>>] /R [/CalRGB <</WhitePoint [0.9642 1 0.8249] /Matrix [0.3851 0.7169 0.0971 0.4361 0.2225 0.0139 0.1431 0.0606 0.7141]>>]>>"
        let pixels = renderFixture "/MediaBox [0 0 300 400]" "" resources []
                        "/G cs 0.5 sc 10 20 20 20 re f /L cs 50 0 0 sc 40 20 20 20 re f /R cs 1 0 0 sc 70 20 20 20 re f" 1.0 |> rasterize
        for x,r,g,b in [20,137,137,137;50,119,119,119;80,0,255,0] do
            let p = pixels.[370*300+x]
            check $"calibrated color {x}"
                (abs(int(Pixel.r p)-r)<=1 && abs(int(Pixel.g p)-g)<=1 && abs(int(Pixel.b p)-b)<=1))

    test "renderer transforms path coordinates" (fun () ->
        let events = renderContent "2 0 0 3 50 60 cm 10 20 m 20 30 l S" |> drawingEvents Matrix3x2.identity false
        match events with
        | [_, _, [a; b]] ->
            check "transformed path start" (a = vec2 70.0 280.0)
            check "transformed path endpoint" (b = vec2 90.0 250.0)
        | _ -> check "transformed path emitted" false)

    test "renderer close restores subpath start" (fun () ->
        let events = renderContent "10 20 m 30 40 l h 50 60 70 80 v S" |> drawingEvents Matrix3x2.identity false
        match events with
        | [_, _, [_; _; cp; _; _]] ->
            check "v control point after h" (cp = vec2 10.0 380.0)
        | _ -> check "closed curve emitted" false)

    test "renderer transformed fill and clip pixels" (fun () ->
        let pixels = renderPixels "q 2 0 0 3 50 60 cm 0 0 10 10 re W n 1 0 0 rg 0 0 20 20 re f Q 0 0 1 rg 0 0 5 5 re f"
        check "transformed fill inside transformed clip" (pixels.[320 * 300 + 60] = Pixel.pack 0uy 0uy 255uy 255uy)
        check "transformed clip excludes rest of fill" (pixels.[320 * 300 + 80] = Pixel.fromColorPremul Color.white)
        check "Q restores transform and clipping" (pixels.[397 * 300 + 2] = Pixel.pack 255uy 0uy 0uy 255uy))

    test "renderer text can be covered and clipped" (fun () ->
        let text = "BT /F1 24 Tf 20 40 Td (Visible) Tj ET "
        let white = Pixel.fromColorPremul Color.white
        let visible = renderPixels text
        check "control text paints visible pixels" (visible |> Array.exists ((<>) white))
        let covered = renderPixels (text + "1 g 0 0 300 400 re f")
        check "later opaque fill covers text" (covered |> Array.forall ((=) white))
        let clipped = renderPixels ("q 0 0 1 1 re W n " + text + "Q")
        check "path clip excludes text" (clipped |> Array.forall ((=) white)))

    test "renderer crop origin and inherited rotations" (fun () ->
        // Rectangles are observed in screen space, including scale and crop origin.
        for rotation, expectedW, expectedH, expectedX, expectedY in
            [ 0, 400.0, 200.0, 0.0, 200.0
              90, 200.0, 400.0, 0.0, 0.0
              180, 400.0, 200.0, 400.0, 0.0
              270, 200.0, 400.0, 200.0, 400.0
              -90, 200.0, 400.0, 200.0, 400.0 ] do
            let cmds, w, h, _ =
                renderFixture "/MediaBox [100 200 400 600]"
                    $"/CropBox [120 230 320 330] /Rotate {rotation}" "" []
                    "120 230 20 10 re f" 2.0
            check $"rotation {rotation}: cropped size" (w = expectedW && h = expectedH)
            let _, _, points = drawingEvents Matrix3x2.identity false cmds |> List.exactlyOne
            check $"rotation {rotation}: cropped origin" (points.Head = vec2 expectedX expectedY)
        let empty, w, h, _ =
            renderFixture "/MediaBox [100 200 400 600]" "/CropBox [120 230 320 330] /Rotate 90" "" [] "" 1.0
        check "empty page retains rotated cropped dimensions" (w = 100.0 && h = 200.0)
        check "empty page remains visually blank"
            (rasterize (empty, w, h, [||]) |> Array.forall ((=) 0xffffffffu))
        let pixels =
            renderFixture "/MediaBox [100 200 340 360]" "" "" [] "1 0 0 rg 120 220 65 45 re f" 1.0 |> rasterize
        check "nonzero MediaBox paints visible content" (pixels.[130 * 240 + 30] = Pixel.pack 0uy 0uy 255uy 255uy))

    test "renderer text transforms and PDF advances" (fun () ->
        let _, _, _, boxes =
            renderFixture "/MediaBox [0 0 300 400]" "" testFont []
                "BT /F1 20 Tf 2 Tc 50 Tz 10 Ts 0 1 -1 0 100 100 Tm (AB) Tj (A) Tj ET" 1.0
        check "selection bounds follow glyph transform"
            (boxes.Length = 3 && near 74.0 boxes.[0].X && near 294.0 boxes.[0].Y
             && near 20.0 boxes.[0].W && near 6.0 boxes.[0].H)
        check "successive shows retain PDF advances"
            (near 290.5 boxes.[1].Y && near 284.5 boxes.[2].Y)
        let _, _, _, mirroredBoxes =
            renderFixture "/MediaBox [0 0 300 400]" "" testFont []
                "BT /F1 -20 Tf 1 0 0 1 100 100 Tm (A) Tj (A) Tj ET" 1.0
        check "negative font size mirrors selection and advances backward"
            (mirroredBoxes.Length = 2 && near 90.0 mirroredBoxes.[0].X && near 80.0 mirroredBoxes.[1].X
             && mirroredBoxes |> Array.forall (fun box -> box.W > 0.0 && box.H > 0.0)))

    test "renderer TJ and word spacing" (fun () ->
        let font = "/Font <</F1 <</Type /Font /Subtype /Type1 /BaseFont /Helvetica>>>>"
        let _, _, _, boxes =
            renderFixture "/MediaBox [0 0 300 400]" "" font []
                "BT /F1 10 Tf 2 Tc 3 Tw 50 Tz 1 0 0 1 20 40 Tm [(A ) 200 (B)] TJ ET" 1.0
        // Helvetica A = 667; space = 278; TJ 200 shifts by -1 at this Tz.
        check "word spacing applies only to space and TJ scales once"
            (boxes.Length = 3 && near 24.335 boxes.[1].X
             && near 27.225 boxes.[2].X))

    test "renderer clips Form XObjects to transformed BBox" (fun () ->
        let content = "1 0 0 rg -10 -10 40 40 re f"
        let form = $"<</Type /XObject /Subtype /Form /BBox [0 0 20 20] /Matrix [2 0 0 2 20 30] /Length {content.Length}>>\nstream\n{content}\nendstream"
        let pixels =
            renderFixture "/MediaBox [0 0 300 400]" "" "/XObject <</Fm 5 0 R>>" [5, form]
                "/Fm Do 0 0 1 rg 0 0 5 5 re f" 1.0 |> rasterize
        check "form paints inside transformed BBox" (pixels.[360 * 300 + 30] = Pixel.pack 0uy 0uy 255uy 255uy)
        check "form BBox excludes overflowing content" (pixels.[360 * 300 + 10] = Pixel.fromColorPremul Color.white)
        check "form clip does not leak into caller" (pixels.[397 * 300 + 2] = Pixel.pack 255uy 0uy 0uy 255uy))

    test "glyph-indexed TrueType subsets and CID map bounds" (fun () ->
        let font = IO.File.ReadAllBytes(IO.Path.Combine(__SOURCE_DIRECTORY__, "../../assets/NotoSans-Regular.ttf"))
        let parsed = Rbt.Shaper.Shaper.parseFont font
        let gid = Rbt.Shaper.OpenType.Types.CmapLookup.lookup parsed.Cmap (int 'A')
        let subset = Array.copy font
        let count = (int subset.[4] <<< 8) ||| int subset.[5]
        let cmapOffset =
            [0 .. count-1]
            |> List.map (fun i -> 12 + i*16)
            |> List.find (fun offset -> Encoding.ASCII.GetString(subset, offset, 4) = "cmap")
        Array.blit subset (12 + (count-1)*16) subset cmapOffset 16
        subset.[4] <- byte ((count-1) >>> 8)
        subset.[5] <- byte (count-1)
        let fontData = text subset
        let rec glyphIds commands =
            [ for command in commands do
                match command with
                | Group (_, _, children) | Clip (_, _, children)
                | TransparencyGroup (_, _, _, _, _, children)
                | ColorManagedGroup (_, _, _, _, _, _, children)
                | ColorManagedGroup4 (_, _, _, _, _, _, children) -> yield! glyphIds children
                | Components4 (first, _) -> yield! glyphIds [first]
                | DrawGlyphs (_, runs, _) ->
                    for run in runs do
                        for glyph in run.Glyphs do yield glyph.GlyphId
                | _ -> () ]
        for mapping, payload, expected in ["/Identity", "", gid; "8 0 R", "", 0; "8 0 R", "\000\000", 0] do
            let objects =
                [ 5, "<</Type /Font /Subtype /Type0 /BaseFont /Subset /Encoding /Identity-H /DescendantFonts [6 0 R]>>"
                  6, $"<</Type /Font /Subtype /CIDFontType2 /BaseFont /Subset /CIDSystemInfo <</Registry (Adobe) /Ordering (Identity) /Supplement 0>> /FontDescriptor 7 0 R /CIDToGIDMap {mapping} /DW 500>>"
                  7, "<</Type /FontDescriptor /FontName /Subset /Flags 32 /FontFile2 9 0 R>>"
                  8, $"<</Length {payload.Length}>>\nstream\n{payload}\nendstream"
                  9, $"<</Length {fontData.Length}>>\nstream\n{fontData}\nendstream" ]
            let code = gid.ToString("X4")
            let commands, _, _, _ =
                renderFixture "/MediaBox [0 0 100 100]" "" "/Font <</F1 5 0 R>>" objects
                    $"BT /F1 40 Tf 1 0 0 1 20 40 Tm <{code}> Tj ET" 1.0
            check $"CID glyph selection with {mapping} and {payload.Length}-byte map" (glyphIds commands = [expected])
        let indirect =
            [ 5, "<</Type /Font /Subtype /Type0 /BaseFont /Subset /Encoding /Identity-H /DescendantFonts 10 0 R>>"
              6, "<</Type /Font /Subtype /CIDFontType2 /BaseFont /Subset /CIDSystemInfo <</Registry (Adobe) /Ordering (Identity) /Supplement 0>> /FontDescriptor 7 0 R /CIDToGIDMap /Identity /DW 12 0 R /W 11 0 R>>"
              7, "<</Type /FontDescriptor /FontName /Subset /Flags 32 /FontFile2 9 0 R>>"
              9, $"<</Length {fontData.Length}>>\nstream\n{fontData}\nendstream"
              10, "[6 0 R]"
              11, $"[{gid} [300]]"
              12, "700" ]
        let codes = gid.ToString("X4") + (gid + 1).ToString("X4")
        let commands, _, _, boxes =
            renderFixture "/MediaBox [0 0 100 100]" "" "/Font <</F1 5 0 R>>" indirect
                $"BT /F1 40 Tf 1 0 0 1 20 40 Tm <{codes}> Tj ET" 1.0
        check "indirect descendant array retains embedded glyphs" (glyphIds commands = [gid;gid+1])
        check "indirect CID widths and default place successive glyphs"
            (boxes.Length = 2 && near 20.0 boxes.[0].X && near 12.0 boxes.[0].W
             && near 32.0 boxes.[1].X && near 28.0 boxes.[1].W))

    test "PDF page and nested Form blend independently of caller background" (fun () ->
        let formContent = "0 0 1 rg 0 0 80 30 re f"
        let form = $"<</Type /XObject /Subtype /Form /BBox [0 0 80 30] /Resources <<>> /Group <</S /Transparency /CS /DeviceRGB /I false>> /Length {formContent.Length}>>\nstream\n{formContent}\nendstream"
        let commands, _, _, _ =
            renderFixture "/MediaBox [0 0 80 60]" ""
                "/ExtGState <</D <</BM /Difference>>>> /XObject <</Fm 5 0 R>>" [5, form]
                "1 0 0 rg 0 0 40 60 re f q /D gs 0 0 1 rg 0 30 80 30 re f Q q /D gs /Fm Do Q" 1.0
        let draw background =
            let backend = Raster.create ()
            backend.Init 100 100
            backend.Submit (Clear background :: commands)
            backend.Finish () |> Framebuffer.tryGetArray |> Option.get
        for background in [Color.white; Color.rgb 0uy 255uy 0uy] do
            let pixels = draw background
            for y in [15; 45] do
                check $"Difference uses painted page backdrop at y={y}" (pixels.[y*100+20] = Pixel.pack 255uy 0uy 255uy 255uy)
                check $"Difference ignores external page backdrop at y={y}" (pixels.[y*100+60] = Pixel.pack 255uy 0uy 0uy 255uy)
            check "page clipping preserves surrounding backdrop" (pixels.[90*100+90] = Pixel.fromColorPremul background))

    test "PDF page group knockout" (fun () ->
        let pixels =
            renderFixture "/MediaBox [0 0 100 100] /Group <</S /Transparency /CS /DeviceRGB /K true>>"
                "" "/ExtGState <</Half <</ca 0.5>>>>" []
                "/Half gs 1 0 0 rg 0 0 70 100 re f 0 0 1 rg 30 0 70 100 re f" 1.0 |> rasterize
        let overlap = pixels.[50*100+50]
        check "page knockout removes earlier translucent member"
            (abs (int (Pixel.r overlap) - 127) <= 1 && abs (int (Pixel.g overlap) - 127) <= 1 && Pixel.b overlap = 255uy))

    test "simple-font advances outside explicit widths" (fun () ->
        for descriptor, expected in ["/MissingWidth 0", 110.0; "/MissingWidth 250", 115.0; "", 110.0] do
            let resources =
                $"/Font <</F1 <</Type /Font /Subtype /Type1 /BaseFont /Helvetica /FirstChar 65 /LastChar 66 /Widths [500 250] /FontDescriptor <</Type /FontDescriptor /FontName /Helvetica /Flags 32 {descriptor}>>>>>>"
            let _, _, _, boxes =
                renderFixture "/MediaBox [0 0 300 200]" "" resources []
                    "BT /F1 20 Tf 1 0 0 1 100 100 Tm (A B) Tj ET" 1.0
            let b = boxes |> Array.find (fun box -> box.Char = "B")
            check $"out-of-range space uses descriptor width ({descriptor})" (near expected b.X))

    test "indirect widths preserve PDF 2.0 simple-font advances" (fun () ->
        // The PDF Association's Simple PDF 2.0 example puts /Widths in 8 0 R,
        // starts the width array at code 33, and assigns code 32 /MissingWidth 0.
        let widths = Array.zeroCreate<int> 94
        for code, width in [ 'H', 722; 'e', 556; 'l', 222; 'o', 556
                             'W', 944; 'r', 333; 'd', 556 ] do
            widths.[int code - 33] <- width
        let widthArray = widths |> Array.map string |> String.concat " "
        let font = "<</Type /Font /Subtype /Type1 /BaseFont /Helvetica /FirstChar 33 /LastChar 126 /Widths 8 0 R /FontDescriptor 9 0 R>>"
        let descriptor = "<</Type /FontDescriptor /FontName /Helvetica /Flags 32 /MissingWidth 0>>"
        let _, _, _, boxes =
            renderFixture "/MediaBox [0 0 612 396]" "" "/Font <</F1 7 0 R>>"
                [7, font; 8, $"[{widthArray}]"; 9, descriptor]
                "BT /F1 24 Tf 100 100 Td (Hello World) Tj ET" 1.0
        check "indirect widths place World immediately after Hello"
            (boxes.Length = 11 && near 154.672 boxes.[6].X
             && near 217.336 (boxes.[10].X + boxes.[10].W)))

    test "sampled PDF transfer functions" (fun () ->
        let resolve dict data =
            let body = $"<<{dict} /Length {String.length data}>>\nstream\n{data}\nendstream"
            let objects = [1, "<</Type /Catalog /Pages 2 0 R>>"; 2, "<</Type /Pages /Kids [3 0 R] /Count 1>>"; 3, "<</Type /Page /Parent 2 0 R /MediaBox [0 0 10 10] /F 5 0 R>>"; 5, body]
            let doc = Pdf.openData (build normal objects 1)
            let obj = Pdf.dictGet doc "F" (Pdf.getPageRefs doc |> List.head) |> Option.get
            Rbt.Pdf.Render.Shading.tryEvaluateFunction doc obj
        for bits, data in [1, [0x40]; 2, [0x30]; 4, [0x0f]; 8, [0;255]; 12, [0;15;255]; 16, [0;0;255;255]; 24, [0;0;0;255;255;255]; 32, [0;0;0;0;255;255;255;255]] do
            let payload = data |> List.map char |> Array.ofList |> String
            let f = resolve $"/FunctionType 0 /Domain [0 1] /Range [0 1] /Size [2] /BitsPerSample {bits}" payload |> Option.get
            check $"sampled {bits}-bit interpolation and clipping" (near 0.0 (f -1.0) && near 0.5 (f 0.5) && near 1.0 (f 2.0))
        let f = resolve "/FunctionType 0 /Domain [0 1] /Range [0.2 0.8] /Size [2] /BitsPerSample 8 /Encode [1 0] /Decode [0 1]" (String [|char 0; char 255|]) |> Option.get
        check "sampled reversed Encode and range clipping" (near 0.8 (f 0.0) && near 0.5 (f 0.5) && near 0.2 (f 1.0))
        let cubicDict = "/FunctionType 0 /Domain [0 3] /Range [0 1] /Size [4] /BitsPerSample 8 /Order 3"
        let cubic bytes = resolve cubicDict (bytes |> List.map char |> Array.ofList |> String) |> Option.get
        let crest = cubic [0;255;255;0]
        let trough = cubic [255;0;0;255]
        // At the middle of two unit-height knots, Hermite tangents are
        // +1/2 and -1/2: the unbounded value is 9/8 (or -1/8 inverted).
        check "cubic overshoot clipped after interpolation"
            (near 1.0 (crest 1.5) && near 0.0 (trough 1.5))
        let crestUnclipped =
            resolve "/FunctionType 0 /Domain [0 3] /Range [0 2] /Size [4] /BitsPerSample 8 /Order 3 /Decode [0 1]"
                (String [|char 0; char 255; char 255; char 0|]) |> Option.get
        check "cubic interpolates before output clipping" (near 1.125 (crestUnclipped 1.5))
        let edge = cubic [0;255;0;0]
        // First secant tangent = 1 and next centered tangent = 0,
        // hence the first half-segment is 1/2 + 1/8 = 5/8.
        check "cubic endpoint tangents and exact knots"
            (near 0.0 (edge -1.0) && near 0.625 (edge 0.5)
             && near 1.0 (edge 1.0) && near 0.0 (edge 3.0)
             && near 0.0 (edge 4.0))
        let rightEdge = cubic [0;0;255;0]
        check "cubic right endpoint secant and exact knot"
            (near 0.625 (rightEdge 2.5) && near 0.0 (rightEdge 3.0))
        let reversedCubic =
            resolve (cubicDict + " /Encode [3 0]") (String [|char 0; char 255; char 0; char 0|]) |> Option.get
        check "cubic reversed Encode and clipped input"
            (near 0.625 (reversedCubic 2.5) && near 0.0 (reversedCubic -1.0)
             && near 0.0 (reversedCubic 4.0))
        let decodedCubic =
            resolve "/FunctionType 0 /Domain [0 3] /Range [0.25 0.75] /Size [4] /BitsPerSample 8 /Order 3 /Decode [0.2 0.8]"
                (String [|char 0; char 255; char 255; char 0|]) |> Option.get
        check "cubic Decode followed by Range clipping"
            (near 0.25 (decodedCubic 0.0) && near 0.75 (decodedCubic 1.5))
        for size, bytes, expected in
            [1, [255], 1.0; 2, [0;255], 0.5; 3, [0;255;0], 0.5] do
            let short =
                resolve $"/FunctionType 0 /Domain [0 1] /Range [0 1] /Size [{size}] /BitsPerSample 8 /Order 3"
                    (bytes |> List.map char |> Array.ofList |> String) |> Option.get
            check $"cubic Size {size} uses constant or linear interpolation"
                (near expected (short (if size = 3 then 0.25 else 0.5)))
        check "sampled unsupported interpolation orders rejected"
            ([0;2;4;-1] |> List.forall (fun order ->
                (resolve $"/FunctionType 0 /Domain [0 1] /Range [0 1] /Size [2] /BitsPerSample 8 /Order {order}"
                    (String [|char 0; char 255|])).IsNone))
        let decoded = resolve "/FunctionType 0 /Domain [0 1] /Range [0 1] /Size [2] /BitsPerSample 8 /Decode [1 0]" (String [|char 0; char 255|]) |> Option.get
        check "sampled reversed Decode" (near 1.0 (decoded 0.0) && near 0.25 (decoded 0.75) && near 0.0 (decoded 1.0))
        check "odd Encode rejected" ((resolve "/FunctionType 0 /Domain [0 1] /Range [0 1] /Size [2] /BitsPerSample 8 /Encode [0 1 2]" (String [|char 0; char 255|])).IsNone)
        check "odd Decode rejected" ((resolve "/FunctionType 0 /Domain [0 1] /Range [0 1] /Size [2] /BitsPerSample 8 /Decode [0 1 2]" (String [|char 0; char 255|])).IsNone)
        let sampled = Rbt.Pdf.Render.PdfSampled.create
        check "sampled evaluator rejects odd Encode without indexing past end"
            ((sampled [|0.0;1.0|] [|0.0;1.0|] [|2|] 8 1 [|0.0;1.0;2.0|] [|0.0;1.0|] [|0uy;255uy|]).IsNone)
        check "sampled evaluator rejects odd Decode without indexing past end"
            ((sampled [|0.0;1.0|] [|0.0;1.0|] [|2|] 8 1 [|0.0;1.0|] [|0.0;1.0;2.0|] [|0uy;255uy|]).IsNone)
        let paired =
            sampled [|0.0;3.0|] [|0.0;2.0;-1.0;1.0|] [|4|] 8 3
                [|0.0;3.0|] [|0.0;1.0;0.0;1.0|]
                [|0uy;255uy;255uy;0uy;255uy;0uy;0uy;255uy|] |> Option.get
        let pairedResult = [|0.0;0.0|]
        check "cubic interleaved output components decode independently"
            (paired [|1.5|] pairedResult && near 1.125 pairedResult.[0] && near -0.125 pairedResult.[1])
        let mixedSamples = [|0uy;255uy;255uy;0uy;255uy;0uy;0uy;255uy|]
        let mixed = sampled [|0.0;3.0;0.0;1.0|] [|0.0;1.0|] [|4;2|] 8 3
                        [|0.0;3.0;0.0;1.0|] [|0.0;1.0|] mixedSamples |> Option.get
        let mixedResult = [|0.0|]
        // At x=3/2 the rows are 9/8 and -1/8; linear y=1/4 yields 13/16.
        check "cubic tensor with short dimension and first-dimension-fast samples"
            (mixed [|1.5;0.25|] mixedResult && near 0.8125 mixedResult.[0])
        let grid = Array.zeroCreate<byte> 16
        for y in 2 .. 3 do
            for x in 1 .. 2 do
                grid.[y * 4 + x] <- 255uy
        let tensor = sampled [|0.0;3.0;0.0;3.0|] [|0.0;2.0|] [|4;4|] 8 3
                        [|0.0;3.0;0.0;3.0|] [|0.0;1.0|] grid |> Option.get
        let tensorResult = [|0.0|]
        // Row x=3/2 gives 9/8, and y=3/2 between 0 and 1 gives 1/2.
        check "cubic tensor interpolates in both dimensions"
            (tensor [|1.5;1.5|] tensorResult && near 0.5625 tensorResult.[0])
        check "truncated samples rejected" ((resolve "/FunctionType 0 /Domain [0 1] /Range [0 1] /Size [2] /BitsPerSample 8" (String [|char 0|])).IsNone))

    test "calculator PDF transfer functions" (fun () ->
        let resolve program =
            let body = $"<</FunctionType 4 /Domain [0 1] /Range [0 1] /Length {String.length program}>>\nstream\n{program}\nendstream"
            let objects = [1, "<</Type /Catalog /Pages 2 0 R>>"; 2, "<</Type /Pages /Kids [3 0 R] /Count 1>>"; 3, "<</Type /Page /Parent 2 0 R /MediaBox [0 0 10 10] /F 5 0 R>>"; 5, body]
            let doc = Pdf.openData (build normal objects 1)
            let obj = Pdf.dictGet doc "F" (Pdf.getPageRefs doc |> List.head) |> Option.get
            Rbt.Pdf.Render.Shading.tryEvaluateFunction doc obj
        let f = resolve "{ dup .5 lt { 2 mul } { pop 3 1 bitshift 6 eq { .75 } { 0 } ifelse } ifelse }" |> Option.get
        check "calculator nested branches and integer bit operations" (near 0.5 (f 0.25) && near 0.75 (f 0.75))
        let fails program =
            match resolve program with
            | None -> true
            | Some f -> try f 0.5 |> ignore; false with _ -> true
        check "calculator rejects bad operand types" (fails "{ true 1 add }")
        let ints = resolve "{ pop 7 3 idiv 2 eq { .4 } { 0 } ifelse }" |> Option.get
        check "calculator integer division and equality" (near 0.4 (ints 0.5))
        let rounded = resolve "{ pop -.5 round 1 add }" |> Option.get
        check "calculator round negative half toward positive infinity" (near 1.0 (rounded 0.5))
        check "calculator rounding preserves real type" (fails "{ pop 3.5 floor 1 bitshift }")
        check "calculator rejects real operands to integer bitshift" (fails "{ pop 3.0 1 bitshift }")
        check "calculator rejects division by zero" (fails "{ 0 div }")
        check "calculator rejects unknown operators" (fails "{ pop bogus }")
        check "calculator bounds stack" (fails ("{ " + String.replicate 1025 "1 " + "}")))

    test "two-dimensional function shading" (fun () ->
        let program = "{ 0 }"
        let fn = $"<</FunctionType 4 /Domain [0 1 0 1] /Range [0 1 0 1 0 1] /Length {program.Length}>>\nstream\n{program}\nendstream"
        let shading = "<</ShadingType 1 /ColorSpace /DeviceRGB /Domain [0 1 0 1] /Matrix [80 0 0 80 10 10] /BBox [10 10 90 90] /Function 6 0 R>>"
        let pixels = renderFixture "/MediaBox [0 0 100 100]" "" "/Shading <</S 5 0 R>>" [5, shading; 6, fn] "/S sh" 1.0 |> rasterize
        let p = pixels.[69 * 100 + 30]
        check "2D function evaluates transformed x and y" (abs (int (Pixel.r p) - 65) < 5 && abs (int (Pixel.g p) - 65) < 5 && Pixel.b p = 0uy)
        check "2D shading respects BBox" (pixels.[95 * 100 + 5] = Pixel.fromColorPremul Color.white)
        let data = [|0;0;0; 255;0;0; 0;255;0; 255;255;0|] |> Array.map char |> String
        let sampled = $"<</FunctionType 0 /Domain [0 1 0 1] /Range [0 1 0 1 0 1] /Size [2 2] /BitsPerSample 8 /Length {data.Length}>>\nstream\n{data}\nendstream"
        let samplePixels = renderFixture "/MediaBox [0 0 100 100]" "" "/Shading <</S 5 0 R>>" [5, shading; 6, sampled] "/S sh" 1.0 |> rasterize
        let q = samplePixels.[29 * 100 + 30]
        check "sampled 2D first dimension varies fastest" (abs (int (Pixel.r q) - 65) < 5 && abs (int (Pixel.g q) - 193) < 5 && Pixel.b q = 0uy))

    test "renderer axial shading domain and extension" (fun () ->
        let resources = "/Shading <</Grad 5 0 R>>"
        let shading = "<</ShadingType 2 /ColorSpace /DeviceRGB /Coords [10 0 90 0] /BBox [0 0 100 20] /Function <</FunctionType 2 /Domain [0 1] /C0 [1 0 0] /C1 [0 0 1] /N 2>>>>"
        let pixels =
            renderFixture "/MediaBox [0 0 300 400]" "" resources [5, shading]
                "1 0 0 1 20 40 cm /Grad sh" 1.0 |> rasterize
        let mid = pixels.[350 * 300 + 70]
        check "nonlinear gradient uses function exponent" (abs (int (Pixel.r mid) - 191) <= 4 && abs (int (Pixel.b mid) - 64) <= 4)
        check "default Extend leaves both sides unpainted"
            (pixels.[350 * 300 + 25] = Pixel.fromColorPremul Color.white && pixels.[350 * 300 + 115] = Pixel.fromColorPremul Color.white)
        check "shading BBox clips perpendicular axis" (pixels.[330 * 300 + 70] = Pixel.fromColorPremul Color.white)
        let extended = shading.Replace("/BBox", "/Extend [true false] /BBox")
        let extendedPixels =
            renderFixture "/MediaBox [0 0 300 400]" "" resources [5, extended]
                "1 0 0 1 20 40 cm /Grad sh" 1.0 |> rasterize
        check "asymmetric Extend pads only start"
            (extendedPixels.[350 * 300 + 25] = Pixel.pack 0uy 0uy 255uy 255uy
             && extendedPixels.[350 * 300 + 115] = Pixel.fromColorPremul Color.white))

    test "renderer tiling pattern anchoring and tint" (fun () ->
        let tile = "0 0 4 10 re f"
        let pattern = $"<</Type /Pattern /PatternType 1 /PaintType 2 /TilingType 1 /BBox [0 0 10 10] /XStep 10 /YStep 10 /Resources <<>> /Length {tile.Length}>>\nstream\n{tile}\nendstream"
        let resources = "/ColorSpace <</P [/Pattern /DeviceRGB]>> /Pattern <</Tiles 5 0 R>>"
        let pixels =
            renderFixture "/MediaBox [0 0 300 400]" "" resources [5, pattern]
                "/P cs 1 0 0 /Tiles scn q 1 0 0 1 3 0 cm 0 20 47 20 re f Q 0 0 1 rg 60 20 10 20 re f" 1.0 |> rasterize
        check "uncolored pattern uses selected red tint" (pixels.[370 * 300 + 12] = Pixel.pack 0uy 0uy 255uy 255uy)
        check "pattern remains anchored across later cm" (pixels.[370 * 300 + 16] = Pixel.fromColorPremul Color.white)
        check "device color operator leaves pattern space" (pixels.[370 * 300 + 65] = Pixel.pack 255uy 0uy 0uy 255uy))

    test "renderer patterned stroke uses stroke shape" (fun () ->
        let tile = "1 0 0 rg 0 0 10 10 re f"
        let pattern = $"<</Type /Pattern /PatternType 1 /PaintType 1 /TilingType 1 /BBox [0 0 10 10] /XStep 10 /YStep 10 /Resources <<>> /Length {tile.Length}>>\nstream\n{tile}\nendstream"
        let pixels =
            renderFixture "/MediaBox [0 0 300 400]" "" "/Pattern <</P 5 0 R>>" [5, pattern]
                "/Pattern CS /P SCN 10 w 20 30 m 80 30 l S" 1.0 |> rasterize
        check "pattern paints stroke interior" (pixels.[370 * 300 + 50] = Pixel.pack 0uy 0uy 255uy 255uy)
        check "pattern excludes stroke exterior" (pixels.[360 * 300 + 50] = Pixel.fromColorPremul Color.white)
        let fractional =
            renderFixture "/MediaBox [0 0 300 400]" "" "/Pattern <</P 5 0 R>>" [5, pattern]
                "/Pattern CS /P SCN 10 w 20 30 m 80 30 l S" 1.25 |> rasterize
        check "fractional zoom leaves no pattern cell seams"
            ([31 .. 93] |> List.forall (fun x -> fractional.[462 * 375 + x] = Pixel.pack 0uy 0uy 255uy 255uy)))

    test "renderer radial shading preserves raster placement" (fun () ->
        let shading = "<</ShadingType 3 /ColorSpace /DeviceRGB /Coords [50 30 0 50 30 20] /Function <</FunctionType 2 /Domain [0 1] /C0 [1 0 0] /C1 [0 0 1] /N 1>>>>"
        let pixels =
            renderFixture "/MediaBox [0 0 100 100]" "" "/Shading <</R 5 0 R>>" [5, shading] "/R sh" 1.0 |> rasterize
        let centre = pixels.[70 * 100 + 50]
        let middle = pixels.[70 * 100 + 60]
        check "radial centre is red at lower page location" (Pixel.r centre > 230uy && Pixel.b centre < 25uy)
        check "radial interpolation reaches midpoint" (abs (int (Pixel.r middle) - 128) < 20 && abs (int (Pixel.b middle) - 128) < 20)
        check "radial default extension leaves exterior white" (pixels.[30 * 100 + 50] = Pixel.fromColorPremul Color.white))

    test "predicted images resolve parameters at the corresponding filter" predictedImageRegression

    test "renderer affine image orientation" (fun () ->
        let bytes = "\xff\x00\x00\x00\xff\x00\x00\x00\xff\xff\xff\x00"
        let image = $"<</Type /XObject /Subtype /Image /Width 2 /Height 2 /BitsPerComponent 8 /ColorSpace /DeviceRGB /Length 12>>\nstream\n{bytes}\nendstream"
        let pixels =
            renderFixture "/MediaBox [0 0 300 400]" "" "/XObject <</Im 5 0 R>>" [5, image]
                "q 0 80 -80 0 140 30 cm /Im Do Q" 1.0 |> rasterize
        for x, y, r, g, b in [80,50,255,0,0; 80,65,255,0,0; 80,75,0,255,0; 80,90,0,255,0; 120,50,0,0,255; 120,90,255,255,0] do
            let p = pixels.[(400-y)*300+x]
            check $"rotated image sample {x},{y}"
                (abs (int (Pixel.r p)-r) <= 5 && abs (int (Pixel.g p)-g) <= 5 && abs (int (Pixel.b p)-b) <= 5))

    test "renderer soft mask preserves premultiplied colors" (fun () ->
        let image = "<</Type /XObject /Subtype /Image /Width 1 /Height 1 /BitsPerComponent 8 /ColorSpace /DeviceRGB /SMask 6 0 R /Length 3>>\nstream\n\xff\x00\x00\nendstream"
        let mask = "<</Type /XObject /Subtype /Image /Width 1 /Height 1 /BitsPerComponent 8 /ColorSpace /DeviceGray /Length 1>>\nstream\n\x80\nendstream"
        let pixels =
            renderFixture "/MediaBox [0 0 300 400]" "" "/XObject <</Im 5 0 R>>" [5, image; 6, mask]
                "0 0 1 rg 0 0 100 100 re f q 100 0 0 100 0 0 cm /Im Do Q" 1.0 |> rasterize
        let p = pixels.[350*300+50]
        check "half red over blue is purple without double premultiplication"
            (abs (int (Pixel.r p)-128) <= 2 && Pixel.g p = 0uy && abs (int (Pixel.b p)-127) <= 2))

    test "inline image binary whitespace and dictionaries" (fun () ->
        let pixels =
            renderFixture "/MediaBox [0 0 300 400]" "" "" []
                "q 60 0 0 60 20 20 cm BI /W 1 /H 1 /BPC 8 /CS /RGB /DP << /Predictor 1 >> ID \xff\x00\x0a EI Q" 1.0 |> rasterize
        let p = pixels.[350*300+50]
        check "last whitespace-valued sample survives EI boundary"
            (Pixel.r p = 255uy && Pixel.g p = 0uy && Pixel.b p = 10uy))

    test "text stroke modes and accumulated clipping" (fun () ->
        let render mode suffix =
            renderFixture "/MediaBox [0 0 300 400]" "" testFont []
                $"1 0 0 rg 0 0 1 RG 2 w q BT /F1 60 Tf {mode} Tr 1 0 0 1 20 40 Tm (A) Tj 1 0 0 1 100 40 Tm (B) Tj ET {suffix} Q" 1.0 |> rasterize
        let count predicate x0 x1 (pixels: uint32[]) =
            seq { for y in 290 .. 365 do for x in x0 .. x1 do if predicate pixels.[y*300+x] then yield 1 } |> Seq.sum
        let red p = Pixel.r p > 180uy && Pixel.g p < 50uy && Pixel.b p < 50uy
        let blue p = Pixel.b p > 180uy && Pixel.g p < 50uy && Pixel.r p < 50uy
        let green p = Pixel.g p > 180uy && Pixel.r p < 50uy && Pixel.b p < 50uy
        let outlined = render 1 ""
        check "stroke-only glyphs use stroke rather than fill color" (count blue 10 150 outlined > 100 && count red 10 150 outlined = 0)
        let both = render 2 ""
        check "fill-and-stroke glyphs preserve both paints" (count blue 10 150 both > 100 && count red 10 150 both > 100)
        check "invisible text paints nothing" (render 3 "" |> Array.forall ((=) (Pixel.fromColorPremul Color.white)))
        let clipped = render 7 "0 1 0 rg 0 0 300 400 re f"
        check "ET unions separate text shows before clipping" (count green 15 65 clipped > 150 && count green 95 145 clipped > 150)
        check "text clip excludes inter-glyph gap" (clipped.[350*300+80] = Pixel.fromColorPremul Color.white))

    test "Type3 charprocs use FontMatrix and ignore Tr" (fun () ->
        let glyph = "500 0 d0 0 0 1 rg 0 0 400 700 re f"
        let font = "<</Type /Font /Subtype /Type3 /FontBBox [0 0 500 700] /FontMatrix [0.002 0 0 0.001 0 0] /FirstChar 65 /LastChar 65 /Widths [500] /Encoding <</Differences [65 /A]>> /CharProcs <</A 6 0 R>> /Resources <<>>>>"
        let procedure = $"<</Length {glyph.Length}>>\nstream\n{glyph}\nendstream"
        let pixels =
            renderFixture "/MediaBox [0 0 300 400]" "" "/Font <</F1 5 0 R>>" [5, font; 6, procedure]
                "BT /F1 20 Tf 3 Tr 1 0 0 1 20 40 Tm (AA) Tj ET" 1.0 |> rasterize
        let blue = Pixel.pack 255uy 0uy 0uy 255uy
        check "Type3 paints both glyphs despite invisible Tr" (pixels.[350*300+25] = blue && pixels.[350*300+45] = blue)
        check "Type3 advance includes nonstandard FontMatrix" (pixels.[350*300+38] = Pixel.fromColorPremul Color.white))

    test "documents with matching BaseFont names keep distinct outlines" (fun () ->
        let original = IO.File.ReadAllBytes(IO.Path.Combine(__SOURCE_DIRECTORY__, "../../assets/NotoSans-Regular.ttf"))
        let smaller = Array.copy original
        let u16 offset = (int original.[offset] <<< 8) ||| int original.[offset+1]
        let u32 offset = (u16 offset <<< 16) ||| u16 (offset+2)
        let head =
            [0 .. u16 4 - 1]
            |> List.map (fun i -> 12 + i*16)
            |> List.find (fun offset -> Encoding.ASCII.GetString(original, offset, 4) = "head")
            |> fun offset -> u32 (offset+8)
        let upm = 2 * u16 (head+18)
        smaller.[head+18] <- byte (upm >>> 8)
        smaller.[head+19] <- byte upm
        let height bytes =
            let font = "<</Type /Font /Subtype /TrueType /BaseFont /SharedName /FirstChar 65 /LastChar 65 /Widths [600] /FontDescriptor 6 0 R>>"
            let descriptor = "<</Type /FontDescriptor /FontName /SharedName /Flags 32 /FontFile2 7 0 R>>"
            let stream = $"<</Length {Array.length bytes}>>\nstream\n{text bytes}\nendstream"
            let pixels =
                renderFixture "/MediaBox [0 0 300 400]" "" "/Font <</F1 5 0 R>>" [5,font; 6,descriptor; 7,stream]
                    "BT /F1 60 Tf 20 40 Td (A) Tj ET" 1.0 |> rasterize
            let rows = pixels |> Array.mapi (fun i p -> if Pixel.r p < 128uy then Some (i/300) else None) |> Array.choose id
            if Array.isEmpty rows then 0 else Array.max rows - Array.min rows + 1
        let full, half = height original, height smaller
        check "later document uses its own embedded font units"
            (full > 30 && abs (2*half-full) <= 3))

    test "junk prefix" (fun () ->
        // NV Energy bills: 8 bytes before %PDF, offsets relative to the header.
        assertHello "junk prefix" (build { normal with Prefix = "[BEGIN]\n" } onePage 1))

    test "junk prefix, file-relative offsets" (fun () ->
        assertHello "junk prefix, file-relative offsets"
            (build { normal with Prefix = "[BEGIN]\n"; OffsetsIncludePrefix = true } onePage 1))

    test "header beyond 1 KB" (fun () ->
        let bytes = build { normal with Prefix = String('x', 1100) } onePage 1
        let refused = try Pdf.openData bytes |> ignore; false with ex -> ex.Message.Contains "Not a PDF"
        check "header beyond 1 KB is refused" refused)

    test "trailer on the xref line" (fun () ->
        // Henderson water bills: "trailer <</Size 57 /Root 56 0 R>>" on one line.
        assertHello "trailer on the xref line" (build { normal with TrailerOnXRefLine = true } onePage 1))

    test "no xref" (fun () ->
        assertHello "no xref (reconstructed)" (build { normal with OmitXRef = true } onePage 1))

    test "garbled offsets" (fun () ->
        assertHello "garbled offsets (repaired)" (build { normal with GarbleOffsets = true } onePage 1))

    test "bogus startxref" (fun () ->
        assertHello "bogus startxref (reconstructed)" (build { normal with StartXRefBogus = true } onePage 1))

    test "garbled xref section" (fun () ->
        let bytes = build normal onePage 1 |> text
        let broken = bytes.Replace("0000000000 65535 f\r\n", "0000000000 65535 f\r\nthis is not an xref entry\r\n")
        assertHello "garbled xref section (reconstructed)" (latin1 broken))

    test "inherited page attributes" (fun () ->
        // MediaBox, Resources and Rotate live on the Pages node, not the page.
        let objects =
            [ 1, "<</Type /Catalog /Pages 2 0 R>>"
              2, "<</Type /Pages /Kids [3 0 R] /Count 1 /MediaBox [0 0 200 100] /Rotate 90 /Resources <</Font <</F1 5 0 R>>>>>>"
              3, "<</Type /Page /Parent 2 0 R /Contents 4 0 R>>"
              4, "<</Length 18>>\nstream\nBT (Hello) Tj ET\nendstream"
              5, "<</Type /Font /Subtype /Type1 /BaseFont /Helvetica>>" ]
        let doc = Pdf.openData (build normal objects 1)
        let check' label (copy: PdfDocument) =
            let copy = copy |> Operations.toBytes |> Pdf.openData
            let page = Pdf.getPageRefs copy |> List.head
            let d = match Pdf.deref copy page with PdfDict d -> d | _ -> Map.empty
            check $"{label}: MediaBox on the page" (Map.tryFind "MediaBox" d = Some (PdfArray [ PdfInt 0L; PdfInt 0L; PdfInt 200L; PdfInt 100L ]))
            check $"{label}: Rotate on the page" (Map.tryFind "Rotate" d = Some (PdfInt 90L))
            let font =
                Map.tryFind "Resources" d
                |> Option.bind (fun r -> Pdf.dictGet copy "Font" r)
                |> Option.bind (fun f -> Pdf.dictGet copy "F1" f)
                |> Option.map (Pdf.deref copy)
            check $"{label}: Resources font copied" (match font with Some (PdfDict f) -> Map.tryFind "BaseFont" f = Some (PdfName "Helvetica") | _ -> false)
        check' "merge" (Operations.merge [ doc ])
        check' "extractPages" (Operations.extractPages doc [ 1 ]))

    test "annotation cycle and long chains" (fun () ->
        // An annotation's /P points back at its page, and a 20,000-link chain
        // of objects hangs off the page: neither may loop or overflow the stack.
        let chain = 20_000
        let objects =
            [ yield 1, "<</Type /Catalog /Pages 2 0 R>>"
              yield 2, "<</Type /Pages /Kids [3 0 R 6 0 R] /Count 2>>"
              yield 3, "<</Type /Page /Parent 2 0 R /MediaBox [0 0 300 400] /Contents 4 0 R /Annots [5 0 R] /Chain 10 0 R>>"
              yield 4, "<</Length 18>>\nstream\nBT (Hello) Tj ET\nendstream"
              yield 5, "<</Type /Annot /Subtype /Link /Rect [0 0 10 10] /P 3 0 R /Dest [6 0 R /Fit]>>"
              yield 6, "<</Type /Page /Parent 2 0 R /MediaBox [0 0 300 400]>>"
              for i in 0 .. chain - 1 do
                  let next = if i = chain - 1 then "null" else $"{11 + i} 0 R"
                  yield 10 + i, $"<</Next {next} /Up 3 0 R>>" ]
        let doc = Pdf.openData (build normal objects 1)
        // Page 1 only: the link to page 2 must not drag page 2 in.
        let copy = Operations.extractPages doc [ 1 ] |> Operations.toBytes |> Pdf.openData
        let pages = Pdf.getPageRefs copy
        check "cycle: one page" (pages.Length = 1)
        let page = pages.Head
        let annot = Pdf.dictGet copy "Annots" page |> Option.map (Pdf.deref copy)
        match annot with
        | Some (PdfArray [ a ]) ->
            check "cycle: annotation /P is the copied page" (Pdf.dictGet copy "P" a = Some page)
            check "cycle: link to an uncopied page is null" (Pdf.dictGet copy "Dest" a = Some (PdfArray [ PdfNull; PdfName "Fit" ]))
        | _ -> check "cycle: annotation copied" false
        let rec chainLength n (node: PdfObj option) =
            match node |> Option.map (Pdf.deref copy) with
            | Some (PdfDict d) -> chainLength (n + 1) (Map.tryFind "Next" d)
            | _ -> n
        check "cycle: whole chain copied" (chainLength 0 (Pdf.dictGet copy "Chain" page) = chain))

    test "stream trailing newlines" (fun () ->
        // Stream data that itself ends in CR/LF bytes, with an indirect /Length
        // (the parser must not trim the data's own newlines) and with a direct one.
        let data = "x\x9c\n\r\n"  // arbitrary binary ending in LF CR LF
        let objects =
            [ 1, "<</Type /Catalog /Pages 2 0 R>>"
              2, "<</Type /Pages /Kids [3 0 R] /Count 1>>"
              3, "<</Type /Page /Parent 2 0 R /MediaBox [0 0 300 400] /Resources <</XObject <</A 4 0 R /B 6 0 R>>>>>>"
              4, $"<</Length 5 0 R>>\nstream\n{data}\nendstream"
              5, string data.Length
              6, $"<</Length {data.Length}>>\nstream\n{data}\nendstream" ]
        let raw (doc: PdfDocument) name =
            let page = Pdf.getPageRefs doc |> List.head
            Pdf.getPageInheritable doc page "Resources"
            |> Option.bind (Pdf.dictGet doc "XObject")
            |> Option.bind (Pdf.dictGet doc name)
            |> Option.map (Pdf.deref doc)
            |> function Some (PdfStream (_, d)) -> text d | _ -> "<none>"
        let doc = Pdf.openData (build normal objects 1)
        check "stream: indirect /Length keeps trailing newlines" (raw doc "A" = data)
        check "stream: direct /Length keeps trailing newlines" (raw doc "B" = data)
        let copy = Operations.merge [ doc ] |> Operations.toBytes |> Pdf.openData
        check "stream: indirect /Length survives merge" (raw copy "A" = data)
        check "stream: direct /Length survives merge" (raw copy "B" = data))

    test "stream with a wrong /Length" (fun () ->
        let objects =
            [ 1, "<</Type /Catalog /Pages 2 0 R>>"
              2, "<</Type /Pages /Kids [3 0 R] /Count 1>>"
              3, "<</Type /Page /Parent 2 0 R /MediaBox [0 0 300 400] /Contents 4 0 R>>"
              4, "<</Length 99>>\nstream\nBT (Hello) Tj ET\nendstream" ]
        assertHello "wrong /Length" (build normal objects 1))

    // ---------------------------------------------------------------- forms
    let formFixture () =
        let check (name: string) = $"<</Type /XObject /Subtype /Form /BBox [0 0 12 12] /Length 0>>\nstream\n\nendstream"
        let objects =
            [ 1, "<</Type /Catalog /Pages 2 0 R /AcroForm 20 0 R>>"
              2, "<</Type /Pages /Kids [3 0 R] /Count 1>>"
              3, "<</Type /Page /Parent 2 0 R /MediaBox [0 0 612 792] /Contents 4 0 R /Annots [5 0 R 6 0 R 10 0 R 11 0 R 9 0 R 12 0 R 13 0 R]>>"
              4, "<</Length 18>>\nstream\nBT (Form) Tj ET\n\nendstream"
              // A text field merged with its widget.
              5, "<</FT /Tx /T (name) /TU (Business name) /Subtype /Widget /P 3 0 R /Rect [50 700 250 720] /F 4>>"
              // A checkbox with Yes/Off appearances.
              6, "<</FT /Btn /T (llc) /Subtype /Widget /P 3 0 R /Rect [50 670 62 682] /V /Off /AS /Off /AP <</N <</Yes 14 0 R /Off 15 0 R>>>>>>"
              // A radio group of two widgets.
              7, "<</FT /Btn /Ff 49152 /T (class) /V /Off /Kids [10 0 R 11 0 R]>>"
              10, "<</Subtype /Widget /Parent 7 0 R /P 3 0 R /Rect [50 640 62 652] /AS /Off /AP <</N <</individual 14 0 R /Off 15 0 R>>>>>>"
              11, "<</Subtype /Widget /Parent 7 0 R /P 3 0 R /Rect [80 640 92 652] /AS /Off /AP <</N <</partnership 14 0 R /Off 15 0 R>>>>>>"
              // A nested field: addr.line1.
              8, "<</T (addr) /FT /Tx /Kids [9 0 R]>>"
              9, "<</T (line1) /Parent 8 0 R /Subtype /Widget /P 3 0 R /Rect [50 600 300 616] /DA (/Helv 9 Tf 0 0 1 rg)>>"
              // A comb field of nine cells, and a read-only field.
              12, "<</FT /Tx /T (ein) /Ff 16777216 /MaxLen 9 /Subtype /Widget /P 3 0 R /Rect [50 560 230 576]>>"
              13, "<</FT /Tx /T (locked) /Ff 1 /V (keep) /Subtype /Widget /P 3 0 R /Rect [50 520 150 536]>>"
              14, check "on"
              15, check "off"
              20, "<</Fields [5 0 R 6 0 R 7 0 R 8 0 R 12 0 R 13 0 R] /DA (/Helv 0 Tf 0 g) /DR <</Font <</Helv 21 0 R>>>> /XFA [(template) 22 0 R]>>"
              21, "<</Type /Font /Subtype /Type1 /BaseFont /Helvetica>>"
              22, "<</Length 0>>\nstream\n\nendstream" ]
        build normal objects 1

    let fieldNamed (doc: PdfDocument) name = Forms.fields doc |> List.find (fun f -> f.Name = name)

    test "forms: fields lists names, kinds, options and boxes from the page's top-left" (fun () ->
        let doc = Pdf.openData (formFixture ())
        let all = Forms.fields doc
        check "forms: every terminal field" (all |> List.map (fun f -> f.Name) = [ "name"; "llc"; "class"; "addr.line1"; "ein"; "locked" ])
        check "forms: kinds" (all |> List.map (fun f -> f.Kind) = [ "text"; "checkbox"; "radio"; "text"; "text"; "text" ])
        let name = fieldNamed doc "name"
        check "forms: tooltip" (name.Tooltip = "Business name")
        check "forms: box from the top-left" (name.Widgets = [ { Page = 1; X = 50.0; Y = 72.0; Width = 200.0; Height = 20.0; Option = "" } ])
        check "forms: checkbox options" ((fieldNamed doc "llc").Options = [ "Yes" ])
        check "forms: radio options across widgets" ((fieldNamed doc "class").Options = [ "individual"; "partnership" ])
        check "forms: radio has two widgets" ((fieldNamed doc "class").Widgets.Length = 2)
        check "forms: comb max length" ((fieldNamed doc "ein").MaxLength = Some 9)
        check "forms: read-only and its value" ((fieldNamed doc "locked").ReadOnly && (fieldNamed doc "locked").Value = "keep")
        check "forms: a PDF with no form has no fields" (Forms.fields (Pdf.openData (build normal onePage 1)) = []))

    test "forms: fill sets values with appearances, keeps the original bytes, and survives a reopen" (fun () ->
        let original = formFixture ()
        let doc = Pdf.openData original
        let result =
            Forms.fill doc [
                "name", "Hang Chu LLC"
                "llc", "yes"
                "class", "Partnership"
                "addr.line1", "722 N Royal Crest Circle #51"
                "ein", "123456789"
                "locked", "changed"
                "missing", "x"
                "class", "corporation" ]
        check "forms: filled" (result.Filled = [ "name"; "llc"; "class"; "addr.line1"; "ein" ])
        check "forms: errors say why" (result.Errors |> List.map fst = [ "locked"; "missing"; "class" ])
        check "forms: read-only refused" (result.Errors |> List.exists (fun (n, why) -> n = "locked" && why = "read-only"))
        check "forms: a bad option lists the options" (result.Errors |> List.exists (fun (n, why) -> n = "class" && why.Contains "individual, partnership"))
        let bytes = Forms.toBytes doc
        check "forms: the original bytes come first, unchanged" (bytes.Length > original.Length && Array.sub bytes 0 original.Length = original)
        let reopened = Pdf.openData bytes
        check "forms: text value" ((fieldNamed reopened "name").Value = "Hang Chu LLC")
        check "forms: checkbox on" ((fieldNamed reopened "llc").Value = "Yes")
        check "forms: radio choice" ((fieldNamed reopened "class").Value = "partnership")
        check "forms: nested value" ((fieldNamed reopened "addr.line1").Value = "722 N Royal Crest Circle #51")
        check "forms: read-only untouched" ((fieldNamed reopened "locked").Value = "keep")
        let widgetState n =
            match Pdf.dictGet reopened "AS" (PdfIndirect (n, 0)) with
            | Some (PdfName s) -> s
            | _ -> "<none>"
        check "forms: checkbox widget shows Yes" (widgetState 6 = "Yes")
        check "forms: only the chosen radio widget is on" (widgetState 10 = "Off" && widgetState 11 = "partnership")
        let appearance n =
            Pdf.dictGet reopened "AP" (PdfIndirect (n, 0))
            |> Option.bind (Pdf.dictGet reopened "N")
            |> Option.map (Pdf.getStreamData reopened >> text)
            |> Option.defaultValue ""
        check "forms: text appearance shows the value" ((appearance 5).Contains "(Hang Chu LLC) Tj")
        check "forms: the field's DA size and color are used" ((appearance 9).Contains "/RbtHelv 9 Tf" && (appearance 9).Contains "0 0 1 rg")
        check "forms: a comb field draws a cell per character" (Text.RegularExpressions.Regex.Matches(appearance 12, " Tj").Count = 9)
        let acro = Pdf.dictGet reopened "AcroForm" reopened.Catalog |> Option.get
        check "forms: XFA data is dropped" (Pdf.dictGet reopened "XFA" acro = None)
        // The filled page renders the value as glyphs.
        let cmds, _, _, _ = renderPage (RenderOptions.native ()) reopened 1 1.0 |> Option.get
        check "forms: the filled page renders" (not cmds.IsEmpty)
        // Filling again over a filled document works too.
        let again = Pdf.openData bytes
        let second = Forms.fill again [ "name", "Hang Chu, LLC" ]
        check "forms: refill" (second.Filled = [ "name" ] && (fieldNamed (Pdf.openData (Forms.toBytes again)) "name").Value = "Hang Chu, LLC"))

    test "forms: a radio group whose /Opt repeats a value is chosen by state, one button at a time" (fun () ->
        let ap state = $"<</N <</{state} 9 0 R /Off 9 0 R>>>>"
        let objects =
            [ 1, "<</Type /Catalog /Pages 2 0 R /AcroForm <</Fields [4 0 R]>>>>"
              2, "<</Type /Pages /Kids [3 0 R] /Count 1>>"
              3, "<</Type /Page /Parent 2 0 R /MediaBox [0 0 612 792] /Annots [5 0 R 6 0 R 7 0 R]>>"
              4, "<</FT /Btn /Ff 49152 /T (Tax Class) /V /7 /Opt [(Choice1) (Choice2) (Choice2)] /Kids [5 0 R 6 0 R 7 0 R]>>"
              5, $"<</Subtype /Widget /Parent 4 0 R /P 3 0 R /Rect [70 620 84 634] /AS /Off /AP {ap 0}>>"
              6, $"<</Subtype /Widget /Parent 4 0 R /P 3 0 R /Rect [246 620 260 634] /AS /Off /AP {ap 1}>>"
              7, $"<</Subtype /Widget /Parent 4 0 R /P 3 0 R /Rect [84 600 98 614] /AS /Off /AP {ap 2}>>"
              9, "<</Type /XObject /Subtype /Form /BBox [0 0 14 14] /Length 0>>\nstream\n\nendstream" ]
        let doc = Pdf.openData (build normal objects 1)
        let field = fieldNamed doc "Tax Class"
        check "forms: duplicate labels give way to states" (field.Options = [ "0"; "1"; "2" ])
        check "forms: each button names its option" (field.Widgets |> List.map (fun w -> w.Option) = [ "0"; "1"; "2" ])
        let result = Forms.fill doc [ "Tax Class", "2" ]
        check "forms: filled by state" (result.Filled = [ "Tax Class" ])
        let filled = Pdf.openData (Forms.toBytes doc)
        let state n = match Pdf.dictGet filled "AS" (PdfIndirect (n, 0)) with Some (PdfName s) -> s | _ -> ""
        check "forms: only the third button is on" (state 5 = "Off" && state 6 = "Off" && state 7 = "2")
        check "forms: the value reads back" ((fieldNamed filled "Tax Class").Value = "2"))

    test "forms: values outside Latin-1 are stored as UTF-16" (fun () ->
        let doc = Pdf.openData (formFixture ())
        let result = Forms.fill doc [ "name", "Ḫang Čhu" ]
        check "forms: filled" (result.Filled = [ "name" ])
        check "forms: round trip" ((fieldNamed (Pdf.openData (Forms.toBytes doc)) "name").Value = "Ḫang Čhu"))

    test "forms: stamp writes text on the page from its top-left, keeping the page's content" (fun () ->
        let doc = Pdf.openData (build normal onePage 1)
        Forms.stamp doc [ { Page = 1; X = 72.0; Y = 100.0; Text = "Hang Chu LLC\nLas Vegas"; Size = 11.0 } ]
        let stamped = Pdf.openData (Forms.toBytes doc)
        let content = pageContent stamped 1
        check "forms: original content kept" (content.Contains "BT (Hello) Tj ET")
        check "forms: stamped lines" (content.Contains "(Hang Chu LLC) Tj" && content.Contains "(Las Vegas) Tj")
        check "forms: the original content is wrapped" (content.StartsWith "q")
        let page = Pdf.getPageRefs stamped |> List.head
        let _, _, _, top = PageOps.getMediaBox stamped page |> Option.get
        let baseline = top - 100.0 - 11.0 * 0.8
        check "forms: placed from the top-left" (content.Contains $"1 0 0 1 72 {baseline.ToString(Globalization.CultureInfo.InvariantCulture)} Tm")
        let threw = try Forms.stamp (Pdf.openData (build normal onePage 1)) [ { Page = 2; X = 0.0; Y = 0.0; Text = "x"; Size = 10.0 } ]; false with _ -> true
        check "forms: a missing page is refused" threw)

    test "Group 4 fax: a black run reaches the last reference transition" (fun () ->
        // VL1 then V0 against an all-white reference; two V0s repeat the row.
        let opts : Rbt.Pdf.Render.CcittDecode.Options =
            { K = -1; Columns = 8; Rows = 2; EndOfLine = false
              EncodedByteAlign = false; EndOfBlock = false; BlackIs1 = false }
        check "rightmost pixel black on both rows"
            (Rbt.Pdf.Render.CcittDecode.decode [| 0x5cuy |] opts = Some [| 0xfeuy; 0xfeuy |]))

    // ---------------------------------------------------------- encryption
    test "encryption: RC4 matches the published test vector" (fun () ->
        check "encryption: rc4" (bytesToHex (Encryption.rc4 "Key"B "Plaintext"B) = "BBF316E8D940AF0AD3"))

    let infoFixture () =
        [ 1, "<</Type /Catalog /Pages 2 0 R>>"
          2, "<</Type /Pages /Kids [3 0 R] /Count 1>>"
          3, "<</Type /Page /Parent 2 0 R /MediaBox [0 0 300 400] /Contents 4 0 R>>"
          4, "<</Length 16>>\nstream\nBT (Hello) Tj ET\nendstream" ]

    let run (a: Async<'a>) = Async.RunSynchronously a
    let fillOnlyP = -1052  // print, annotate and fill forms; no modify, copy or assemble
    test "encrypted image stamp names survive the decryption rewrite" encryptedStampRegression
    test "encryption: RC4 opens a wide document with encrypted object streams" bulkRc4Regression

    for r in [ 3; 4; 6 ] do
        test $"encryption: R{r} with no user password opens, decrypts strings and streams, and reports permissions" (fun () ->
            let encrypted = Encrypt.pdf r "" "owner-secret" fillOnlyP (formFixture ())
            check $"encryption R{r}: the fixture is encrypted" (Encryption.isEncrypted (Pdf.openData encrypted))
            let result = Encryption.decrypt netCrypto "" encrypted |> run
            let doc = Pdf.openData result.Data
            check $"encryption R{r}: no longer encrypted" (not (Encryption.isEncrypted doc))
            check $"encryption R{r}: field values decrypted" ((fieldNamed doc "locked").Value = "keep" && (fieldNamed doc "name").Tooltip = "Business name")
            check $"encryption R{r}: user, not owner" (not result.Owner)
            check $"encryption R{r}: permissions" (result.Permissions.FillForms && result.Permissions.Print && not result.Permissions.Modify && not result.Permissions.Assemble)
            let filled = Forms.fill doc [ "name", "Hang Chu LLC" ]
            check $"encryption R{r}: fillable after decrypting" (filled.Filled = [ "name" ] && (fieldNamed (Pdf.openData (Forms.toBytes doc)) "name").Value = "Hang Chu LLC")
            let content = pageContent (Pdf.openData (Encryption.decrypt netCrypto "" (Encrypt.pdf r "" "o" -4 (build normal (infoFixture ()) 1)) |> run).Data) 1
            check $"encryption R{r}: page content decrypted" (content.Contains "BT (Hello) Tj ET")
            let asOwner = Encryption.decrypt netCrypto "owner-secret" encrypted |> run
            check $"encryption R{r}: the owner password gives every permission" (asOwner.Owner && asOwner.Permissions.Modify))

        test $"encryption: R{r} with a user password needs it" (fun () ->
            let encrypted = Encrypt.pdf r "open-me" "owner-secret" -4 (formFixture ())
            let message pw = try Encryption.decrypt netCrypto pw encrypted |> run |> ignore; "" with e -> e.Message
            check $"encryption R{r}: no password" (message "" = "The PDF needs a password to open.")
            check $"encryption R{r}: wrong password" (message "nope" = "The password is not correct for this PDF.")
            let result = Encryption.decrypt netCrypto "open-me" encrypted |> run
            check $"encryption R{r}: right password" ((fieldNamed (Pdf.openData result.Data) "locked").Value = "keep"))

    test "encryption: an unencrypted file is returned as it is" (fun () ->
        let plain = build normal onePage 1
        let result = Encryption.decrypt netCrypto "" plain |> run
        check "encryption: same bytes" (Object.ReferenceEquals(result.Data, plain) && result.Owner))

    // A real encrypted file, when present locally (not committed).
    match Environment.GetEnvironmentVariable "RBT_PDF_ENCRYPTED_SAMPLE" with
    | null | "" -> ()
    | path ->
        test "encryption: local sample decrypts and lists its fields" (fun () ->
            let result = Encryption.decrypt netCrypto "" (IO.File.ReadAllBytes path) |> run
            let doc = Pdf.openData result.Data
            let fields = Forms.fields doc
            printfn "  sample: %d pages, %d fields, P=%d fill=%b" (Pdf.getPageRefs doc).Length fields.Length result.Permissions.Raw result.Permissions.FillForms
            for f in fields |> List.truncate 60 do printfn "    %-60s %-9s %A" f.Name f.Kind f.Tooltip
            check "encryption: sample has fields" (not fields.IsEmpty))

    test "write: a page's MediaBox keeps a size's fraction, written invariantly" (fun () ->
        let previous = System.Threading.Thread.CurrentThread.CurrentCulture
        System.Threading.Thread.CurrentThread.CurrentCulture <- System.Globalization.CultureInfo "de-DE"
        try
            let builder = Doc.create ()
            Doc.addPage builder (595.3, 841.9) [] [] []
            let text = Text.Encoding.Latin1.GetString(Doc.toBytes builder)
            let at = text.IndexOf "/MediaBox"
            let box = if at < 0 then "" else text.Substring(at, min 40 (text.Length - at))
            if not (box.Contains "595.3" && box.Contains "841.9") then printfn "  MediaBox written: %s" box
            check "write: A4 MediaBox" (box.Contains "595.3" && box.Contains "841.9" && not (box.Contains "595,3"))
            let doc = Pdf.openData (Doc.toBytes builder)
            check "write: reads back" ((Pdf.getPageRefs doc).Length = 1)
        finally System.Threading.Thread.CurrentThread.CurrentCulture <- previous)

    if failures > 0 then
        printfn "%d failure(s)" failures
        1
    else
        printfn "all passed"
        0

[<EntryPoint>]
let main args =
    match args with
    | [| "--write-bulk-rc4-fixture"; file |] ->
        IO.File.WriteAllBytes(file, bulkRc4Fixture ())
        0
    | _ -> runTests ()
