module Rbt.Pdf.Web.PageView

open Fable.Core
open Fable.Core.JsInterop
open Browser.Types
open Rbt.Renderer.CanvasApi

[<Emit("window.devicePixelRatio || 1")>]
let private devicePixelRatio () : float = jsNative

[<Emit("requestAnimationFrame($0)")>]
let private requestAnimationFrame (cb: unit -> unit) : int = jsNative

[<Emit("$0.style[$1] = $2")>]
let private setS (el: obj) (prop: string) (v: string) : unit = jsNative

type private PageInfo = {
    W: float
    H: float
    Div: HTMLElement
    mutable Canvas: HTMLCanvasElement option
    mutable TextDiv: HTMLElement option
    mutable Gen: int
    mutable Version: int
}

type PageView(container: HTMLElement, sizes: float[][], worker: WorkerClient.Client) =
    let pageCount = sizes.Length
    let mutable zoom = 1.0
    let mutable generation = 0
    let mutable disposed = false
    let mutable renderPending = false
    let pendingPages = System.Collections.Generic.HashSet<int>()
    let visiblePages = System.Collections.Generic.HashSet<int>()
    // The worker executes page rendering synchronously; posting a queue of
    // prefetched pages only delays a newly visible page.
    let mutable activePage = 0
    let mutable activeAttempt = 0
    let mutable observer : obj = null
    let mutable observerVersion = 0

    let mutable pages =
        container.innerHTML <- ""
        [| for i in 0 .. pageCount - 1 do
            let w, h = sizes.[i].[0], sizes.[i].[1]
            let div : HTMLElement = downcast Browser.Dom.document.createElement "div"
            div.className <- "page"
            setS div "width" (sprintf "%.0fpx" w)
            setS div "height" (sprintf "%.0fpx" h)
            setS div "position" "relative"
            setS div "overflow" "hidden"
            setS div "flex" "none"
            setS div "margin" "0 auto 8px"
            div.setAttribute("data-page", string (i + 1))
            container.appendChild(div) |> ignore
            yield { W = w; H = h; Div = div; Canvas = None; TextDiv = None; Gen = -1; Version = 0 } |]

    let evictPage (idx: int) =
        let info = pages.[idx]
        info.Version <- info.Version + 1
        // Keep only visible page layers; zeroing a canvas releases its backing
        // store, but retaining its DOM node still grows with every page visited.
        match info.Canvas with
        | Some c ->
            c.width <- 0
            c.height <- 0
            emitJsExpr c "$0.remove()"
            info.Canvas <- None
        | None -> ()
        match info.TextDiv with
        | Some d ->
            emitJsExpr d "$0.remove()"
            info.TextDiv <- None
        | None -> ()
        info.Gen <- -1
    let installPage (info: PageInfo) (result: WorkerClient.RenderedPage) (scale: float) (dpr: float) =
        // Ownership of result.Bitmap ends here. Close even if DOM/text construction fails.
        try
            let canvas =
                match info.Canvas with
                | Some c -> c
                | None ->
                    let c : HTMLCanvasElement = downcast Browser.Dom.document.createElement "canvas"
                    setS c "position" "absolute"
                    setS c "left" "0"
                    setS c "top" "0"
                    setS c "width" "100%"
                    setS c "height" "100%"
                    info.Div.appendChild(c) |> ignore
                    info.Canvas <- Some c
                    c
            canvas.width <- result.Width
            canvas.height <- result.Height
            let ctx = canvas.getContext_2d()
            ctxDrawImageBitmap ctx result.Bitmap 0.0 0.0
            let textDiv =
                match info.TextDiv with
                | Some d -> d
                | None ->
                    let d : HTMLElement = downcast Browser.Dom.document.createElement "div"
                    d.className <- "text-layer"
                    setS d "position" "absolute"
                    setS d "left" "0"
                    setS d "top" "0"
                    setS d "width" "100%"
                    setS d "height" "100%"
                    setS d "overflow" "hidden"
                    info.Div.appendChild(d) |> ignore
                    info.TextDiv <- Some d
                    d
            TextLayer.build textDiv result.Boxes scale dpr
        finally result.Bitmap.close()

    let rec scheduleRender fromObserver =
        if not disposed && activePage = 0 && not renderPending && pendingPages.Count > 0 then
            renderPending <- true
            let dispatch () =
                renderPending <- false
                if not disposed && activePage = 0 && pendingPages.Count > 0 then
                    // IntersectionObserver includes a viewport of prefetch margin.
                    // Prefer the page occupying the actual viewport, then the
                    // nearest prefetched page; recalculate after every response.
                    let root : obj = emitJsExpr container "$0.getBoundingClientRect()"
                    let viewportTop = max 0.0 (emitJsExpr root "$0.top")
                    let viewportBottom : float = emitJsExpr root "Math.min(window.innerHeight, $0.bottom)"
                    let mutable nextPage = 0
                    let mutable bestPriority = System.Double.PositiveInfinity
                    for pageNum in pendingPages do
                        let rect : obj = emitJsExpr pages.[pageNum - 1].Div "$0.getBoundingClientRect()"
                        let pageTop : float = emitJsExpr rect "$0.top"
                        let pageBottom : float = emitJsExpr rect "$0.bottom"
                        let overlap = min viewportBottom pageBottom - max viewportTop pageTop
                        let priority =
                            if overlap > 0.0 then -overlap
                            else max (viewportTop - pageBottom) (pageTop - viewportBottom)
                        if priority < bestPriority then
                            bestPriority <- priority
                            nextPage <- pageNum
                    if nextPage <> 0 then
                        pendingPages.Remove(nextPage) |> ignore
                        if visiblePages.Contains(nextPage) then
                            let info = pages.[nextPage - 1]
                            if info.Gen <> generation then
                                activePage <- nextPage
                                activeAttempt <- activeAttempt + 1
                                let attempt = activeAttempt
                                let gen = generation
                                let version = info.Version
                                let dpr = devicePixelRatio ()
                                let scale = zoom * dpr
                                let mutable retry = false
                                worker.Render(nextPage, scale)
                                |> promiseMap (fun rendered ->
                                    if not disposed && gen = generation && version = info.Version && visiblePages.Contains(nextPage) then
                                        try
                                            installPage info rendered scale dpr
                                            info.Gen <- gen
                                        with ex ->
                                            evictPage (nextPage - 1)
                                            emitJsExpr (nextPage, ex) "console.error('PDF page', $0, 'install failed:', $1)"
                                    else
                                        retry <- not disposed && visiblePages.Contains(nextPage) && (gen <> generation || version <> info.Version)
                                        rendered.Bitmap.close())
                                |> promiseCatch (fun err ->
                                    if not disposed then
                                        retry <- visiblePages.Contains(nextPage) && (gen <> generation || version <> info.Version)
                                        if gen = generation && version = info.Version && visiblePages.Contains(nextPage) then
                                            emitJsExpr (nextPage, err) "console.error('PDF page', $0, 'render failed:', $1)"
                                    promiseReturn ())
                                |> promiseMap (fun () ->
                                    if activeAttempt = attempt then
                                        activePage <- 0
                                        if retry && not disposed && visiblePages.Contains(nextPage) && info.Gen <> generation then
                                            pendingPages.Add(nextPage) |> ignore
                                        scheduleRender false)
                                |> promiseCatch (fun err ->
                                    if not disposed then emitJsExpr err "console.error('PDF render scheduling failed:', $0)"
                                    promiseReturn ())
                                |> ignore
                            else scheduleRender false
                        else scheduleRender false
            // The observer has just reported layout. Dispatch its best page now;
            // after a worker reply, allow a frame for scrolling before prefetching.
            if fromObserver then dispatch ()
            else requestAnimationFrame dispatch |> ignore

    let cancelActive () =
        if activePage <> 0 then
            activeAttempt <- activeAttempt + 1
            activePage <- 0
            worker.CancelRender()

    let observerCallback (entries: obj[]) =
        if not disposed then
            for entry in entries do
                let isIntersecting : bool = emitJsExpr entry "$0.isIntersecting"
                let target : HTMLElement = emitJsExpr entry "$0.target"
                let pageStr : string = emitJsExpr target "$0.getAttribute('data-page')"
                match System.Int32.TryParse(pageStr) with
                | true, pageNum when pageNum > 0 && pageNum <= pageCount ->
                    let idx = pageNum - 1
                    if isIntersecting then
                        visiblePages.Add(pageNum) |> ignore
                        if pages.[idx].Gen <> generation then
                            pendingPages.Add(pageNum) |> ignore
                    else
                        visiblePages.Remove(pageNum) |> ignore
                        pendingPages.Remove(pageNum) |> ignore
                        evictPage idx
                | _ -> ()
            // Inspect the complete observer batch: a page can leave and re-enter
            // before this callback finishes, in which case its render remains useful.
            if activePage <> 0 && not (visiblePages.Contains activePage) then cancelActive ()
            scheduleRender true

    let setupObserver () =
        if not (isNull observer) then
            emitJsExpr observer "$0.disconnect()"
        // Pre-render a viewport height before and after the visible region.
        observerVersion <- observerVersion + 1
        let version = observerVersion
        let callback (entries: obj[]) =
            if version = observerVersion then observerCallback entries
        let obs = emitJsExpr callback "new IntersectionObserver($0, { root: null, rootMargin: '100% 0px', threshold: 0 })"
        observer <- obs
        for info in pages do emitJsExpr (obs, info.Div) "$0.observe($1)"

    do setupObserver ()

    member _.SetZoom(z: float) =
        if not disposed && z > 0.0 && z <> zoom then
            zoom <- z
            generation <- generation + 1
            pendingPages.Clear()
            visiblePages.Clear()
            cancelActive ()
            for i in 0 .. pageCount - 1 do
                let info = pages.[i]
                evictPage i
                setS info.Div "width" (sprintf "%.0fpx" (info.W * zoom))
                setS info.Div "height" (sprintf "%.0fpx" (info.H * zoom))
            // Fresh observer callbacks identify the pages to re-render at this zoom.
            setupObserver ()

    member _.Zoom = zoom
    member _.PageCount = pageCount

    member _.ScrollToPage(pageNum: int) =
        let idx = pageNum - 1
        if not disposed && idx >= 0 && idx < pageCount then
            emitJsExpr pages.[idx].Div "$0.scrollIntoView({ behavior: 'smooth', block: 'start' })"

    member _.Dispose() =
        if not disposed then
            disposed <- true
            generation <- generation + 1
            if not (isNull observer) then
                emitJsExpr observer "$0.disconnect()"
                observer <- null
            pendingPages.Clear()
            visiblePages.Clear()
            worker.Dispose()
            for i in 0 .. pageCount - 1 do evictPage i
            container.innerHTML <- ""
            // A disposed viewer may still be held by its caller; do not retain
            // the detached placeholders and their former page-layer references.
            pages <- [||]
