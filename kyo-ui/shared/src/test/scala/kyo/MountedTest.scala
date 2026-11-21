package kyo

import kyo.internal.HtmlRenderer
import kyo.internal.MountDispatch
import kyo.internal.MountState
import kyo.internal.MountSupervision
import kyo.internal.MountTableRef
import kyo.internal.MouseEventData
import kyo.internal.ReactiveRegion
import kyo.internal.ReactiveUI
import kyo.internal.RecordingExchange
import kyo.internal.RegionKeys
import kyo.internal.UIEvent
import kyo.internal.UIExchange

/** Behavior of [[kyo.UI.mounted]] on the shared engine, without a browser: a tree is normalized and subscribed against an exchange that
  * records every paint, and events go straight to the subscription's handler.
  *
  * What a path shows is the last paint at that path or at one of its ancestors, since an ancestor's paint replaces everything below it.
  */
class MountedTest extends kyo.test.Test[Any]:

    import UI.*

    /** @param keepsRows
      *   answers a list patch the way the DOM backend does: only the changed rows are painted, the kept ones stay in place
      * @param beforePaint
      *   runs before a paint is recorded, with its path and markup, and may suspend it there, as a slow transport would
      */
    private class Recorder(keepsRows: Boolean = false, beforePaint: (Seq[String], String) => Unit < Async = (_, _) => ())
        extends RecordingExchange:
        // What the page shows by path: this renders each paint, where the log it extends keeps the UI.
        private val pages = AtomicRef.Unsafe.init(Chunk.empty[(Seq[String], String)])(using AllowUnsafe.embrace.danger)

        override def onListPatch(
            region: ReactiveRegion,
            path: Seq[String],
            contentContext: ReactiveRegion.RegionIdentity,
            parentContext: ReactiveRegion.ParentContext,
            previous: Maybe[UI],
            rows: Seq[kyo.internal.ListRow]
        )(using Frame): Boolean < Async =
            if !keepsRows then super.onListPatch(region, path, contentContext, parentContext, previous, rows)
            else
                Kyo.foreachDiscard(rows.filter(_.changed)) { row =>
                    HtmlRenderer.render(row.ui, path :+ row.key).map(html =>
                        Sync.Unsafe.defer(discard(pages.getAndUpdate(_.append((path :+ row.key, html)))))
                    )
                }.andThen(true)

        override def onChange(
            region: ReactiveRegion,
            path: Seq[String],
            context: ReactiveRegion.RegionIdentity,
            parentContext: ReactiveRegion.ParentContext,
            previous: Maybe[UI],
            ui: UI
        )(using Frame): Unit < Async =
            HtmlRenderer.render(ui, path).map(html =>
                beforePaint(path, html).andThen(Sync.Unsafe.defer(discard(pages.getAndUpdate(_.append((path, html))))))
            )

        /** The initial page, which a transport renders itself before subscribing. */
        def initial(ui: UI)(using Frame): Unit < Sync =
            HtmlRenderer.render(ui, Seq.empty).map(html => Sync.Unsafe.defer(discard(pages.getAndUpdate(_.append((Seq.empty, html))))))

        def shown(path: Seq[String])(using Frame): String < Sync =
            Sync.Unsafe.defer(pages.get()).map { all =>
                all.reverseIterator.find((p, _) => path.startsWith(p)).map(_._2).getOrElse("")
            }

        def paintsAt(path: Seq[String])(using Frame): Int < Sync =
            Sync.Unsafe.defer(pages.get()).map(_.count((p, _) => p == path))

        def paintCount(using Frame): Int < Sync = Sync.Unsafe.defer(pages.get().size)

        /** Every paint after the first `n`, oldest first. */
        def paintsAfter(n: Int)(using Frame): Chunk[(Seq[String], String)] < Sync = Sync.Unsafe.defer(pages.get().drop(n))

        def paintsEndingWith(suffix: Seq[String])(using Frame): Int < Sync =
            Sync.Unsafe.defer(pages.get()).map(_.count((p, _) => p.endsWith(suffix)))
    end Recorder

    private def click(path: String*): UIEvent = UIEvent.Click(path, MouseEventData(UI.Modifiers.none, Absent))

    private def mount[A](ui: UI, keepsRows: Boolean = false, beforePaint: (Seq[String], String) => Unit < Async = (_, _) => ())(
        f: (Recorder, (Seq[String], UIEvent) => Boolean < Async) => A < (Async & Scope)
    )(using Frame): A < Async =
        Scope.run {
            val recorder = new Recorder(keepsRows, beforePaint)
            for
                _    <- recorder.initial(ui)
                root <- ReactiveUI.normalize(ui, Seq.empty)
                sub  <- ReactiveUI.subscribe(root, recorder)
                a    <- f(recorder, sub.handle)
            yield a
            end for
        }

    private def showsEventually(recorder: Recorder, path: Seq[String], text: String)(using Frame, kyo.test.AssertScope): Unit < Async =
        assertEventually(recorder.shown(path).map(_.contains(text)))

    "a mounted node shows its placeholder until the effect publishes, then the content" in {
        for
            gate <- Promise.init[Unit, Any]
            ui = div(UI.mounted(gate.get.andThen(span("ready"))).placeholder(span("loading")))
            _ <- mount(ui) { (recorder, _) =>
                for
                    _ <- showsEventually(recorder, Seq("0"), "loading")
                    _ <- gate.completeUnitDiscard
                    _ <- showsEventually(recorder, Seq("0"), "ready")
                yield ()
            }
        yield succeed
    }

    // A component that renders its body both as its placeholder and as its content (a tab strip: its static projection is
    // the strip with its panels) holds every keyed mount in its body twice, and the instance the placeholder started is the
    // one the content keeps. The demo's pages are exactly that, a section per keyed mount inside the tabs' panel, and a
    // section whose own content was still on its way when the tabs revealed theirs never left its placeholder.
    private def nestedKeyed(outerGate: Promise[Unit, Any], innerGate: Promise[Unit, Any])(using Frame): UI =
        def inner: UI = UI.mounted(innerGate.get.andThen(span("inner-ready"))).keyed("section").placeholder(span("inner-loading"))
        div(UI.mounted(outerGate.get.andThen(div(span("outer-ready"), inner))).placeholder(div(span("outer-loading"), inner)))

    "a keyed mount the outer placeholder started is revealed once its effect publishes after the outer reveal" in {
        for
            outerGate <- Promise.init[Unit, Any]
            innerGate <- Promise.init[Unit, Any]
            _         <- mount(nestedKeyed(outerGate, innerGate)) { (recorder, _) =>
                for
                    _ <- showsEventually(recorder, Seq("0"), "outer-loading")
                    _ <- outerGate.completeUnitDiscard
                    _ <- showsEventually(recorder, Seq("0"), "outer-ready")
                    _ <- innerGate.completeUnitDiscard
                    _ <- showsEventually(recorder, Seq("0", "1"), "inner-ready")
                yield ()
            }
        yield succeed
    }

    // The outer boundary waits for a slow sibling, and the inner one, a boundary of its own, reveals in the meantime: its paint
    // reaches the outer gate while that still drops what comes from below. The outer reveal then paints the live state, which
    // has to be the inner content and not the inner placeholder, or the inner never shows again. The demo's sections inside
    // a tab strip were exactly this, and a section that revealed before the strip did kept its static copy for good.
    "a boundary that revealed while the boundary around it was still waiting shows its content after the outer reveal" in {
        for
            outerGate <- Promise.init[Unit, Any]
            innerGate <- Promise.init[Unit, Any]
            slowGate  <- Promise.init[Unit, Any]
            innerRan  <- Promise.init[Unit, Any]
            inner = UI.mounted(innerGate.get.andThen(innerRan.completeUnitDiscard).andThen(span("inner-ready")))
                .keyed("section").placeholder(span("inner-loading"))
            slow = UI.mounted(slowGate.get.andThen(span("slow-ready")))
            ui   = div(UI.mounted(outerGate.get.andThen(div(span("outer-ready"), inner, slow))).placeholder(span("outer-loading")))
            _ <- mount(ui) { (recorder, _) =>
                for
                    _     <- showsEventually(recorder, Seq("0"), "outer-loading")
                    _     <- outerGate.completeUnitDiscard
                    _     <- innerGate.completeUnitDiscard
                    _     <- innerRan.get
                    _     <- slowGate.completeUnitDiscard
                    _     <- showsEventually(recorder, Seq("0"), "slow-ready")
                    shown <- recorder.shown(Seq("0", "1"))
                    // The inner boundary's own paint, not only the outer reveal's rendering of it: a client that morphs the reveal
                    // over a placeholder of the same shape leaves the inner keyed slot for its instance to paint, and the paint it
                    // made while the outer one waited was dropped there.
                    _ <- assertEventually(recorder.paintsAt(Seq("0", "1")).map(_ > 0))
                yield assert(shown.contains("inner-ready"), s"the inner boundary after the outer reveal: $shown")
            }
        yield succeed
    }

    // Two boundaries deep: a section revealed inside a waiting strip, with a boundary of its own revealed inside it. The strip's
    // reveal paints both again. A paint of the section takes the section's lock and then the strip's, so a repaint that went
    // down through the section's lock while holding the strip's waited on a section that waited on the strip. Under a slow CPU
    // the demo's pages stopped there, most sections on their placeholder. Here the strip's reveal paint is held at the
    // transport while the section paints. The sleeps only give the boundaries time to get where the scenario needs them: if
    // they fall short a round passes without having met the case, it never fails because of them, and there are enough rounds.
    "a reveal that paints two boundaries deep again while the boundary between them paints finishes" in {
        Kyo.foreachDiscard(1 to 20) { _ =>
            for
                outerGate <- Promise.init[Unit, Any]
                slowGate  <- Promise.init[Unit, Any]
                midRan    <- Promise.init[Unit, Any]
                bottomRan <- Promise.init[Unit, Any]
                revealing <- Promise.init[Unit, Any]
                release   <- Promise.init[Unit, Any]
                tick      <- Signal.initRef(0)
                bottom = UI.mounted(bottomRan.completeUnitDiscard.andThen(span("bottom-ready")))
                    .keyed("bottom").placeholder(span("bottom-loading"))
                mid = UI.mounted(midRan.completeUnitDiscard.andThen(div(tick.render(n => span(s"tick:$n")), bottom)))
                    .keyed("mid").placeholder(span("mid-loading"))
                slow       = UI.mounted(slowGate.get.andThen(span("slow-ready")))
                ui         = div(UI.mounted(outerGate.get.andThen(div(span("outer-ready"), mid, slow))).placeholder(span("outer-loading")))
                holdReveal = (path: Seq[String], html: String) =>
                    if path == Seq("0") && html.contains("slow-ready") then revealing.completeUnitDiscard.andThen(release.get) else Kyo.unit
                _ <- mount(ui, beforePaint = holdReveal) { (recorder, _) =>
                    for
                        _ <- showsEventually(recorder, Seq("0"), "outer-loading")
                        _ <- outerGate.completeUnitDiscard
                        _ <- midRan.get
                        _ <- bottomRan.get
                        _ <- Async.sleep(50.millis)
                        _ <- slowGate.completeUnitDiscard
                        _ <- revealing.get
                        _ <- tick.set(1)
                        _ <- Async.sleep(50.millis)
                        _ <- release.completeUnitDiscard
                        _ <- assertEventually(recorder.shown(Seq("0", "1", "1")).map(_.contains("bottom-ready")))
                        // The reveal paint already shows the first tick, so only a later one tells whether the section still paints.
                        _ <- tick.set(2)
                        // Bounded only so that a section that stopped fails here rather than at the suite's timeout.
                        _ <- assertEventually(recorder.shown(Seq("0", "1", "0")).map(_.contains("tick:2")), within = 10.seconds)
                    yield ()
                }
            yield ()
        }.andThen(succeed)
    }

    // The same, with the inner boundary in a keyed list row, which is where a tab strip keeps its panels: inside a waiting
    // boundary a list goes the whole-region way, and its rows are resolved from the live state on the reveal too.
    "a boundary in a keyed row that revealed while the boundary around it was waiting shows its content after the reveal" in {
        for
            outerGate <- Promise.init[Unit, Any]
            innerGate <- Promise.init[Unit, Any]
            slowGate  <- Promise.init[Unit, Any]
            innerRan  <- Promise.init[Unit, Any]
            rows      <- Signal.initRef(Chunk("panel"))
            inner = UI.mounted(innerGate.get.andThen(innerRan.completeUnitDiscard).andThen(span("inner-ready")))
                .keyed("section").placeholder(span("inner-loading"))
            slow = UI.mounted(slowGate.get.andThen(span("slow-ready")))
            ui   = div(UI.mounted(outerGate.get.andThen(div(div(rows.foreachKeyed(identity)(_ => div(inner))), slow)))
                .placeholder(span("outer-loading")))
            _ <- mount(ui) { (recorder, _) =>
                for
                    _ <- showsEventually(recorder, Seq("0"), "outer-loading")
                    _ <- outerGate.completeUnitDiscard
                    _ <- innerGate.completeUnitDiscard
                    _ <- innerRan.get
                    _ <- slowGate.completeUnitDiscard
                    _ <- showsEventually(recorder, Seq("0"), "slow-ready")
                    _ <- showsEventually(recorder, Seq("0"), "inner-ready")
                yield ()
            }
        yield succeed
    }

    // A placeholder is painted, not subscribed, so the keyed mount inside it starts with the content; an effect that has
    // nothing left to wait for by then publishes at once.
    "a keyed mount inside an outer placeholder and its content is revealed when its effect has nothing to wait for" in {
        for
            outerGate <- Promise.init[Unit, Any]
            innerGate <- Promise.init[Unit, Any]
            _         <- mount(nestedKeyed(outerGate, innerGate)) { (recorder, _) =>
                for
                    _ <- showsEventually(recorder, Seq("0"), "outer-loading")
                    _ <- innerGate.completeUnitDiscard
                    _ <- outerGate.completeUnitDiscard
                    _ <- showsEventually(recorder, Seq("0"), "outer-ready")
                    _ <- showsEventually(recorder, Seq("0", "1"), "inner-ready")
                yield ()
            }
        yield succeed
    }

    "a keyless node gets a new instance whenever its region re-renders" in {
        for
            runs <- AtomicInt.init(0)
            tick <- Signal.initRef(0)
            ui = div(tick.render(_ => div(UI.mounted(runs.incrementAndGet.map(n => span(s"runs:$n"))))))
            _ <- mount(ui) { (recorder, _) =>
                for
                    _ <- showsEventually(recorder, Seq("0", "0"), "runs:1")
                    _ <- tick.set(1)
                    _ <- showsEventually(recorder, Seq("0", "0"), "runs:2")
                yield ()
            }
        yield succeed
    }

    "a keyed node keeps its instance while its region re-renders" in {
        for
            runs <- AtomicInt.init(0)
            tick <- Signal.initRef(0)
            ui = div(tick.render(n => div(span(s"tick:$n"), UI.mounted(runs.incrementAndGet.map(r => span(s"runs:$r"))).keyed("box"))))
            _ <- mount(ui) { (recorder, _) =>
                for
                    _ <- showsEventually(recorder, Seq("0", "1"), "runs:1")
                    _ <- tick.set(1)
                    _ <- showsEventually(recorder, Seq("0", "0"), "tick:1")
                    _ <- showsEventually(recorder, Seq("0", "1"), "runs:1")
                    _ <- tick.set(2)
                    _ <- showsEventually(recorder, Seq("0", "0"), "tick:2")
                    _ <- showsEventually(recorder, Seq("0", "1"), "runs:1")
                yield ()
            }
            total <- runs.get
        yield assert(total == 1)
    }

    /** Runs `change`, waits for the next paint at `path`, and returns what the path shows then. */
    private def afterRepaint(recorder: Recorder, path: Seq[String])(change: => Unit < Async)(using
        Frame,
        kyo.test.AssertScope
    ): String < Async =
        for
            before <- recorder.paintsAt(path)
            _      <- change
            _      <- assertEventually(recorder.paintsAt(path).map(_ > before))
            shown  <- recorder.shown(path)
        yield shown

    "a keyed node keeps its instance when an outer region re-renders the region around it" in {
        for
            runs  <- AtomicInt.init(0)
            outer <- Signal.initRef(0)
            inner <- Signal.initRef("x")
            node = UI.mounted(runs.incrementAndGet.map(r => span(s"runs:$r"))).keyed("box")
            ui   = div(outer.render(n => div(span(s"outer:$n"), inner.render(_ => div(node)))))
            _ <- mount(ui) { (recorder, _) =>
                for
                    _      <- showsEventually(recorder, Seq("0", "1", "0"), "runs:1")
                    first  <- afterRepaint(recorder, Seq("0", "1", "0"))(outer.set(1))
                    _      <- inner.set("y")
                    second <- afterRepaint(recorder, Seq("0", "1", "0"))(outer.set(2))
                    total  <- runs.get
                yield
                    assert(first.contains("runs:1") && second.contains("runs:1"), s"shown: $first / $second")
                    assert(total == 1, s"the instance was rebuilt by outer re-renders: $total runs")
            }
        yield succeed
    }

    "a keyless node gets a new instance when an outer region re-renders the region around it" in {
        for
            runs  <- AtomicInt.init(0)
            outer <- Signal.initRef(0)
            node = UI.mounted(runs.incrementAndGet.map(r => span(s"runs:$r")))
            ui   = div(outer.render(n => div(span(s"outer:$n"), outer.map(_ => "x").render(_ => div(node)))))
            _ <- mount(ui) { (recorder, _) =>
                for
                    _      <- showsEventually(recorder, Seq("0", "1", "0"), "runs:")
                    before <- runs.get
                    _      <- outer.set(1)
                    // The inner region may also render again on its own, so the check is a new run, shown, not an exact count.
                    _ <- assertEventually(runs.get.map(_ > before))
                    _ <- assertEventually(
                        runs.get.map(latest => recorder.shown(Seq("0", "1", "0")).map(_.contains(s"runs:$latest")))
                    )
                yield ()
            }
        yield succeed
    }

    "row keys deeper than 63 levels identify instances without taking positions along" in {
        for
            runs  <- AtomicInt.init(0)
            extra <- Signal.initRef(false)
            items = Signal.initConst(Chunk("a"))
            node  = UI.mounted(runs.incrementAndGet.map(r => span(s"runs:$r"))).keyed("row")
            row   = (show: Boolean) =>
                if show then UI.Ast.Div(children = Chunk(span("inserted"), node)) else UI.Ast.Div(children = Chunk(node))
            deep = (show: Boolean) =>
                (1 to 70).foldLeft[UI](items.foreachKeyed(identity)(_ => row(show)))((inner, _) => div(inner))
            ui = div(extra.render(deep))
            _ <- mount(ui) { (recorder, _) =>
                for
                    _ <- assertEventually(runs.get.map(_ == 1))
                    _ <- extra.set(true)
                    // The mount now sits second in its row; a paint there means it was subscribed again after the re-render.
                    _     <- assertEventually(recorder.paintsEndingWith(Seq("a", "1")).map(_ >= 1))
                    total <- runs.get
                yield assert(total == 1, s"a sibling deep inside a row rebuilt the instance: $total runs")
            }
        yield succeed
    }

    "a sibling inserted before the region around a keyed node leaves the instance in place" in {
        for
            runs  <- AtomicInt.init(0)
            outer <- Signal.initRef(false)
            inner <- Signal.initRef("x")
            node   = UI.mounted(runs.incrementAndGet.map(r => span(s"runs:$r"))).keyed("box")
            region = inner.render(_ => div(node))
            ui     = div(outer.render { extra =>
                if extra then UI.Ast.Div(children = Chunk(span("inserted"), region)) else UI.Ast.Div(children = Chunk(region))
            })
            _ <- mount(ui) { (recorder, _) =>
                for
                    _     <- showsEventually(recorder, Seq("0", "0", "0"), "runs:1")
                    shown <- afterRepaint(recorder, Seq("0", "1", "0"))(outer.set(true))
                    total <- runs.get
                yield
                    assert(shown.contains("runs:1"), s"shown: $shown")
                    assert(total == 1, s"the inserted sibling rebuilt the instance: $total runs")
            }
        yield succeed
    }

    "a keyed instance is released when the region around it goes away" in {
        for
            released <- AtomicBoolean.init(false)
            outer    <- Signal.initRef(true)
            inner    <- Signal.initRef("x")
            node = UI.mounted(Scope.ensure(released.set(true)).andThen(span("held"))).keyed("box")
            ui   = div(outer.render(show => if show then div(inner.render(_ => div(node))) else div(span("gone"))))
            _ <- mount(ui) { (recorder, _) =>
                for
                    _ <- showsEventually(recorder, Seq("0", "0", "0"), "held")
                    _ <- outer.set(false)
                    _ <- showsEventually(recorder, Seq("0"), "gone")
                    _ <- assertEventually(released.get)
                yield ()
            }
        yield succeed
    }

    "an outer re-render that interrupts a region while it releases its keyed instances still releases all of them" in {
        for
            entered  <- AtomicInt.init(0)
            released <- AtomicInt.init(0)
            gate     <- Promise.init[Unit, Any]
            outer    <- Signal.initRef(0)
            inner    <- Signal.initRef(true)
            node = (name: String) =>
                UI.mounted(
                    Scope.ensure(entered.incrementAndGet.andThen(gate.get).andThen(released.incrementAndGet.unit)).andThen(span(name))
                ).keyed(name)
            ui = div(outer.render(_ => div(inner.render(s => if s then div(node("mount-a"), node("mount-b")) else div(span("empty"))))))
            _ <- mount(ui) { (recorder, _) =>
                for
                    _ <- showsEventually(recorder, Seq("0", "0", "0"), "mount-a")
                    _ <- showsEventually(recorder, Seq("0", "0", "1"), "mount-b")
                    _ <- inner.set(false)
                    _ <- assertEventually(entered.get.map(_ == 1))
                    _ <- afterRepaint(recorder, Seq("0"))(outer.set(1))
                    _ <- gate.completeUnitDiscard
                    _ <- assertEventually(released.get.map(_ == 2))
                yield ()
            }
        yield succeed
    }

    private def mountedNodes(rui: ReactiveUI): Chunk[ReactiveUI] =
        Chunk.from(rui.mounted.fold(Seq.empty[ReactiveUI])(_ => Seq(rui)) ++ rui.children.flatMap(mountedNodes))

    // An outer re-render stops the old subscription of a region only once the outer value's scope has drained, while the new
    // subscription of that region already works on the same table. The table follows the newest subscription; the older one, still
    // running a pass, must neither release nor record anything in it.
    "a region's newer subscription owns its mount table, and an older one still running leaves the table alone" in {
        Scope.run {
            for
                released <- AtomicBoolean.init(false)
                root <- ReactiveUI.normalize(div(UI.mounted(Scope.ensure(released.set(true)).andThen(span("held"))).keyed("k")), Seq.empty)
                node     = mountedNodes(root).head
                spec     = node.mounted.get
                identity = spec.identity.get
                outer <- Sync.Unsafe.defer(MountTableRef.init())
                pass = RegionKeys(Seq(root))
                older <- Sync.Unsafe.defer(outer.child(pass, root))
                _     <- older.beginWalk(Seq(node), RegionKeys(Seq(node)))
                first <- older.claim(node, identity, spec)
                _     <- older.endWalk
                _     <- assertEventually(first.cell.current.map(_.isInstanceOf[MountState.Ready]))
                newer <- Sync.Unsafe.defer(outer.child(pass, root))
                _     <- newer.beginWalk(Seq(node), RegionKeys(Seq(node)))
                kept  <- newer.claim(node, identity, spec)
                _     <- older.beginWalk(Seq.empty, RegionKeys.empty)
                _     <- older.endWalk
                stale <- older.claim(node, identity, spec)
                _     <- newer.endWalk
                gone  <- released.get
                _     <- newer.beginWalk(Seq(node), RegionKeys(Seq(node)))
                again <- newer.claim(node, identity, spec)
                _     <- newer.endWalk
                _     <- outer.evictAll
            yield
                assert(kept eq first, "the newer subscription did not find the kept instance")
                assert(!gone, "the older subscription released the instance the newer one shows")
                assert(stale eq first, "the older subscription's claim did not reuse the live instance")
                assert(again eq first, "the table lost the instance after the older subscription's pass")
        }
    }

    "an event registration that ends leaves a later one at the same path in place" in {
        for
            dispatch <- MountDispatch.init
            cell     <- Signal.initRef[MountState](MountState.Pending(Absent))
            path = Seq("0", "1")
            at   = ReactiveRegion.RegionIdentity(path, 1)
            node = UI.mounted(Kyo.lift(UI.empty))
            _     <- dispatch.register(at, cell)
            _     <- dispatch.register(at, cell)
            _     <- dispatch.unregister(at, cell)
            found <- dispatch.lookup(at)
        yield assert(found.exists(_ eq cell))
    }

    "two mounts at one path, one the content of the other, made under one frame, are each found by their own content" in {
        // A helper taking a `Frame` makes both under its caller's, so only how deep each one's content sits at the path tells them apart.
        def nested(using Frame)    = (UI.mounted(Kyo.lift(UI.empty)), UI.mounted(Kyo.lift(UI.empty)))
        val (outerNode, innerNode) = nested
        val path                   = Seq("0")
        val outerAt                = ReactiveRegion.RegionIdentity(path, 1)
        val innerAt                = ReactiveRegion.RegionIdentity(path, 3)
        for
            dispatch <- MountDispatch.init
            outer    <- Signal.initRef[kyo.internal.MountState](kyo.internal.MountState.Pending(Absent))
            inner    <- Signal.initRef[kyo.internal.MountState](kyo.internal.MountState.Pending(Absent))
            _        <- dispatch.register(outerAt, outer)
            before   <- dispatch.lookup(innerAt)
            _        <- dispatch.register(innerAt, inner)
            o        <- dispatch.lookup(outerAt)
            i        <- dispatch.lookup(innerAt)
        yield
            assert(outerNode.frame == innerNode.frame)
            assert(before.isEmpty, "the inner mount found the outer one's cell before its own registered")
            assert(o.exists(_ eq outer) && i.exists(_ eq inner))
        end for
    }

    "siblings appearing before a keyed node do not change its identity" in {
        for
            runs  <- AtomicInt.init(0)
            extra <- Signal.initRef(false)
            node = UI.mounted(runs.incrementAndGet.map(r => span(s"runs:$r"))).keyed("box")
            ui   = div(extra.render { show =>
                val before = if show then Chunk[UI](span("first"), span("second")) else Chunk.empty[UI]
                UI.Ast.Div(children = before.append(node))
            })
            _ <- mount(ui) { (recorder, _) =>
                for
                    _ <- showsEventually(recorder, Seq("0", "0"), "runs:1")
                    _ <- extra.set(true)
                    _ <- showsEventually(recorder, Seq("0", "2"), "runs:1")
                    _ <- extra.set(false)
                    _ <- showsEventually(recorder, Seq("0", "0"), "runs:1")
                yield ()
            }
            total <- runs.get
        yield assert(total == 1)
    }

    "two call sites at the same position with the same key are separate instances" in {
        for
            aRuns  <- AtomicInt.init(0)
            bRuns  <- AtomicInt.init(0)
            choice <- Signal.initRef(true)
            ui = div(choice.render { a =>
                if a then div(UI.mounted(aRuns.incrementAndGet.map(n => span(s"a:$n"))).keyed(1))
                else div(UI.mounted(bRuns.incrementAndGet.map(n => span(s"b:$n"))).keyed(1))
            })
            _ <- mount(ui) { (recorder, _) =>
                for
                    _ <- showsEventually(recorder, Seq("0", "0"), "a:1")
                    _ <- choice.set(false)
                    _ <- showsEventually(recorder, Seq("0", "0"), "b:1")
                    _ <- choice.set(true)
                    _ <- showsEventually(recorder, Seq("0", "0"), "a:2")
                yield ()
            }
        yield succeed
    }

    // The helpers below take a `(using Frame)` the way application code does, so every mount they build gets the same frame.

    private def counted(runs: AtomicRef[Map[String, Int]], name: String)(using Frame): UI < Sync =
        runs.updateAndGet(m => m.updated(name, m.getOrElse(name, 0) + 1)).map(m => span(s"$name:${m(name)}"))

    private def panels(id: String, saveFirst: Boolean, runs: AtomicRef[Map[String, Int]])(using Frame): UI =
        val cover = UI.mounted(counted(runs, "cover")).keyed(id)
        val save  = UI.mounted(counted(runs, "save")).keyed(id)
        div(if saveFirst then save else cover, if saveFirst then cover else save)
    end panels

    "mounts built under one passed-down Frame are told apart by where .keyed is written" in {
        for
            runs      <- AtomicRef.init(Map.empty[String, Int])
            saveFirst <- Signal.initRef(false)
            ui = div(saveFirst.render(first => panels("album-1", first, runs)))
            _ <- mount(ui) { (recorder, _) =>
                for
                    _ <- showsEventually(recorder, Seq("0", "0"), "cover:1")
                    _ <- showsEventually(recorder, Seq("0", "1"), "save:1")
                    _ <- saveFirst.set(true)
                    _ <- showsEventually(recorder, Seq("0", "0"), "save:1")
                    _ <- showsEventually(recorder, Seq("0", "1"), "cover:1")
                yield ()
            }
            counts <- runs.get
        yield assert(counts == Map("cover" -> 1, "save" -> 1), counts.toString)
    }

    private def tile(ref: String, runs: AtomicInt, released: AtomicInt)(using Frame): UI =
        UI.mounted(Scope.ensure(released.incrementAndGet.unit).andThen(runs.incrementAndGet.map(n => span(s"$ref:$n")))).keyed(ref)

    "the same keyed tile shown twice in one region gives each slot its own instance" in {
        for
            runs     <- AtomicInt.init(0)
            released <- AtomicInt.init(0)
            tick     <- Signal.initRef(0)
            ui = div(tick.render(_ => UI.Ast.Div(children = Chunk("x", "y", "x").map(tile(_, runs, released)))))
            _ <- mount(ui) { (recorder, _) =>
                for
                    _       <- assertEventually(runs.get.map(_ == 3))
                    _       <- showsEventually(recorder, Seq("0", "0"), "x:")
                    _       <- showsEventually(recorder, Seq("0", "2"), "x:")
                    first   <- recorder.shown(Seq("0", "0"))
                    second  <- recorder.shown(Seq("0", "2"))
                    _       <- afterRepaint(recorder, Seq("0"))(tick.set(1))
                    _       <- showsEventually(recorder, Seq("0", "0"), first)
                    _       <- showsEventually(recorder, Seq("0", "2"), second)
                    total   <- runs.get
                    dropped <- released.get
                yield
                    assert(first != second, s"both slots show $first")
                    assert(total == 3 && dropped == 0, s"runs: $total, released: $dropped")
            }
        yield succeed
    }

    "a duplicate that goes away leaves the other instances where they are" in {
        for
            runs     <- AtomicInt.init(0)
            released <- AtomicInt.init(0)
            show     <- Signal.initRef(true)
            ui = div(show.render { s =>
                UI.Ast.Div(children = Chunk("x", "y", "x").zipWithIndex.map { (ref, i) =>
                    if i == 0 && !s then UI.empty else tile(ref, runs, released)
                })
            })
            _ <- mount(ui) { (recorder, _) =>
                for
                    _      <- assertEventually(runs.get.map(_ == 3))
                    _      <- showsEventually(recorder, Seq("0", "2"), "x:")
                    before <- recorder.shown(Seq("0", "2"))
                    _      <- afterRepaint(recorder, Seq("0"))(show.set(false))
                    _      <- assertEventually(released.get.map(_ == 1))
                    _      <- showsEventually(recorder, Seq("0", "2"), "x:")
                    after  <- recorder.shown(Seq("0", "2"))
                    total  <- runs.get
                yield assert(after == before && total == 3, s"before: $before, after: $after, runs: $total")
            }
        yield succeed
    }

    "duplicates whose places all shift keep their instances" in {
        for
            runs     <- AtomicInt.init(0)
            released <- AtomicInt.init(0)
            lead     <- Signal.initRef(false)
            ui = div(lead.render { l =>
                UI.Ast.Div(children = Chunk.from((if l then Seq(span("lead"))
                                                  else Seq.empty) ++ Seq("x", "x").map(tile(_, runs, released))))
            })
            _ <- mount(ui) { (recorder, _) =>
                for
                    _       <- assertEventually(runs.get.map(_ == 2))
                    _       <- afterRepaint(recorder, Seq("0"))(lead.set(true))
                    _       <- showsEventually(recorder, Seq("0", "1"), "x:")
                    _       <- showsEventually(recorder, Seq("0", "2"), "x:")
                    total   <- runs.get
                    dropped <- released.get
                yield assert(total == 2 && dropped == 0, s"runs: $total, released: $dropped")
            }
        yield succeed
    }

    private def editorOrViewer(editing: Boolean, id: String, runs: AtomicRef[Map[String, Int]])(using Frame): UI =
        if editing then UI.mounted(counted(runs, "editor")).keyed(id)
        else UI.mounted(counted(runs, "viewer")).keyed(id)

    "two .keyed sites in one helper at one position are separate instances" in {
        for
            runs    <- AtomicRef.init(Map.empty[String, Int])
            editing <- Signal.initRef(false)
            ui = div(editing.render(e => div(editorOrViewer(e, "doc-1", runs))))
            _ <- mount(ui) { (recorder, _) =>
                for
                    _ <- showsEventually(recorder, Seq("0", "0"), "viewer:1")
                    _ <- editing.set(true)
                    _ <- showsEventually(recorder, Seq("0", "0"), "editor:1")
                    _ <- editing.set(false)
                    _ <- showsEventually(recorder, Seq("0", "0"), "viewer:2")
                yield ()
            }
        yield succeed
    }

    private def card(name: String, runs: AtomicRef[Map[String, Int]])(using Frame, UI.MountSite): UI =
        UI.mounted(counted(runs, name)).keyed("card")

    "a helper that takes the MountSite makes each of its callers a place of its own" in {
        for
            runs   <- AtomicRef.init(Map.empty[String, Int])
            choice <- Signal.initRef(true)
            ui = div(choice.render(a => div(if a then card("a", runs) else card("b", runs))))
            _ <- mount(ui) { (recorder, _) =>
                for
                    _ <- showsEventually(recorder, Seq("0", "0"), "a:1")
                    _ <- choice.set(false)
                    _ <- showsEventually(recorder, Seq("0", "0"), "b:1")
                    _ <- choice.set(true)
                    _ <- showsEventually(recorder, Seq("0", "0"), "a:2")
                yield ()
            }
        yield succeed
    }

    private def rowsKeepTheirInstances(keepsRows: Boolean)(using Frame, kyo.test.AssertScope) =
        for
            runs  <- AtomicRef.init(Map.empty[String, Int])
            items <- Signal.initRef(Chunk("a", "b"))
            row = (id: String) =>
                UI.mounted(runs.updateAndGet(m => m.updated(id, m.getOrElse(id, 0) + 1)).map(m => span(s"$id:${m(id)}")))
                    .keyed("row")
            ui = div(items.foreachKeyed(identity)(id => div(row(id))))
            _ <- mount(ui, keepsRows) { (recorder, _) =>
                for
                    _ <- showsEventually(recorder, Seq("0", "a", "0"), "a:1")
                    _ <- showsEventually(recorder, Seq("0", "b", "0"), "b:1")
                    _ <- items.set(Chunk("c", "a", "b"))
                    _ <- showsEventually(recorder, Seq("0", "c", "0"), "c:1")
                    _ <- showsEventually(recorder, Seq("0", "a", "0"), "a:1")
                    _ <- showsEventually(recorder, Seq("0", "b", "0"), "b:1")
                yield ()
            }
            counts <- runs.get
        yield assert(counts == Map("a" -> 1, "b" -> 1, "c" -> 1))

    "rows of a keyed list keep separate instances of the same keyed node across list changes" in {
        rowsKeepTheirInstances(keepsRows = false)
    }

    "rows a list patch leaves in place keep their keyed instances, and a new row with the same key gets its own" in {
        rowsKeepTheirInstances(keepsRows = true)
    }

    "the same call site shown twice with one key inside a list row gives each slot its own instance" in {
        for
            runs  <- AtomicInt.init(0)
            items <- Signal.initRef(Chunk("a"))
            row = (_: String) =>
                UI.Ast.Div(children =
                    Chunk.from(Seq(1, 2).map(_ => UI.mounted(runs.incrementAndGet.map(n => span(s"runs:$n"))).keyed("same")))
                )
            ui = div(items.foreachKeyed(identity)(row))
            _ <- mount(ui, keepsRows = true) { (recorder, _) =>
                for
                    _      <- showsEventually(recorder, Seq("0", "a", "1"), "runs:")
                    _      <- items.set(Chunk("b", "a"))
                    _      <- showsEventually(recorder, Seq("0", "b", "0"), "runs:")
                    _      <- showsEventually(recorder, Seq("0", "b", "1"), "runs:")
                    first  <- recorder.shown(Seq("0", "b", "0"))
                    second <- recorder.shown(Seq("0", "b", "1"))
                yield assert(first != second, s"both slots show $first")
            }
            total <- runs.get
        yield assert(total == 4, s"runs: $total")
    }

    "the same call site shown twice with one key gives each slot its own instance" in {
        for
            runs <- AtomicInt.init(0)
            ui = UI.Ast.Div(children =
                Chunk.from(Seq(1, 2).map(_ => UI.mounted(runs.incrementAndGet.map(n => span(s"runs:$n"))).keyed("same")))
            )
            _ <- mount(ui) { (recorder, _) =>
                for
                    _      <- showsEventually(recorder, Seq("0"), "runs:")
                    _      <- showsEventually(recorder, Seq("1"), "runs:")
                    first  <- recorder.shown(Seq("0"))
                    second <- recorder.shown(Seq("1"))
                yield assert(first != second, s"both slots show $first")
            }
            total <- runs.get
        yield assert(total == 2)
    }

    "a key change releases the old instance completely before the new effect starts" in {
        for
            key               <- Signal.initRef("a")
            releasing         <- Promise.init[Unit, Any]
            finishRelease     <- Promise.init[Unit, Any]
            released          <- AtomicBoolean.init(false)
            sawReleaseAtStart <- Promise.init[Boolean, Any]
            effect = (k: String) =>
                if k == "a" then
                    Scope.ensure(releasing.completeUnitDiscard.andThen(finishRelease.get).andThen(released.set(true)))
                        .andThen(span("a"))
                else released.get.map(r => sawReleaseAtStart.completeDiscard(Result.succeed(r))).andThen(span("b"))
            ui = div(key.render(k => div(UI.mounted(effect(k)).keyed(k))))
            _ <- mount(ui) { (recorder, _) =>
                for
                    _        <- showsEventually(recorder, Seq("0", "0"), ">a<")
                    _        <- key.set("b")
                    _        <- releasing.get
                    started  <- sawReleaseAtStart.done
                    _        <- finishRelease.completeUnitDiscard
                    observed <- sawReleaseAtStart.get
                    _        <- showsEventually(recorder, Seq("0", "0"), ">b<")
                yield
                    assert(!started)
                    assert(observed)
            }
        yield succeed
    }

    "while a new instance is pending, KeepLatest shows an inert snapshot of the old content" in {
        for
            key        <- Signal.initRef("a")
            gate       <- Promise.init[Unit, Any]
            nestedRuns <- AtomicInt.init(0)
            clicks     <- AtomicInt.init(0)
            effect = (k: String) =>
                if k == "a" then
                    Kyo.lift(div(
                        span("old"),
                        button("hit").onClick(clicks.incrementAndGet.unit),
                        UI.mounted(nestedRuns.incrementAndGet.map(n => span(s"nested:$n")))
                    ))
                else gate.get.andThen(span("new"))
            ui = div(key.render(k => div(UI.mounted(effect(k)).keyed(k))))
            _ <- mount(ui) { (recorder, handle) =>
                for
                    _      <- showsEventually(recorder, Seq("0", "0", "2"), "nested:1")
                    _      <- handle(Seq("0", "0", "1"), click("0", "0", "1"))
                    _      <- assertEventually(clicks.get.map(_ == 1))
                    before <- recorder.paintsAt(Seq("0"))
                    _      <- key.set("b")
                    _      <- assertEventually(recorder.paintsAt(Seq("0")).map(_ > before))
                    _      <- showsEventually(recorder, Seq("0", "0"), "old")
                    _      <- handle(Seq("0", "0", "1"), click("0", "0", "1"))
                    _      <- gate.completeUnitDiscard
                    _      <- showsEventually(recorder, Seq("0", "0"), "new")
                    n      <- nestedRuns.get
                    c      <- clicks.get
                yield
                    assert(n == 1, s"the snapshot re-ran a nested mount: $n runs")
                    assert(c == 1, s"a click on the snapshot reached the old handler: $c clicks")
            }
        yield succeed
    }

    "while a new instance is pending, the KeepLatest snapshot shows what the nested mounts showed" in {
        // A detail view whose thread is a mount of its own: the snapshot is the whole old view, thread included, not the
        // view with an empty hole where the thread was.
        for
            key  <- Signal.initRef("a")
            gate <- Promise.init[Unit, Any]
            effect = (k: String) =>
                if k == "a" then
                    Kyo.lift(div(
                        span("old"),
                        UI.mounted(Kyo.lift(span("keyless:a"))),
                        UI.mounted(Kyo.lift(span("thread:a"))).keyed("thread-a")
                    ))
                else gate.get.andThen(span("new"))
            ui = div(key.render(k => div(UI.mounted(effect(k)).keyed(k))))
            _ <- mount(ui) { (recorder, _) =>
                for
                    _      <- showsEventually(recorder, Seq("0", "0", "2"), "thread:a")
                    _      <- showsEventually(recorder, Seq("0", "0", "1"), "keyless:a")
                    before <- recorder.paintsAt(Seq("0"))
                    _      <- key.set("b")
                    _      <- assertEventually(recorder.paintsAt(Seq("0")).map(_ > before))
                    _      <- showsEventually(recorder, Seq("0", "0"), "old")
                    held   <- recorder.shown(Seq("0", "0"))
                    _      <- gate.completeUnitDiscard
                    _      <- showsEventually(recorder, Seq("0", "0"), "new")
                yield assert(held.contains("keyless:a") && held.contains("thread:a"), s"the snapshot lost a nested mount: $held")
            }
        yield succeed
    }

    "the KeepLatest snapshot is held, so nothing in it looks live, until the new content shows" in {
        // The snapshot takes no events, so a field in it must not look like one the reader can type into.
        for
            key  <- Signal.initRef("a")
            gate <- Promise.init[Unit, Any]
            effect = (k: String) => if k == "a" then Kyo.lift(input.id("note")) else gate.get.andThen(span("new"))
            ui     = div(key.render(k => div(UI.mounted(effect(k)).keyed(k))))
            _ <- mount(ui) { (recorder, _) =>
                for
                    _       <- showsEventually(recorder, Seq("0", "0"), "note")
                    _       <- key.set("b")
                    _       <- assertEventually(recorder.holds.map(_.map(_.held) == Chunk(true)))
                    whileIn <- recorder.holds
                    _       <- gate.completeUnitDiscard
                    _       <- showsEventually(recorder, Seq("0", "0"), "new")
                    _       <- assertEventually(recorder.holds.map(_.map(_.held) == Chunk(true, false)))
                    all     <- recorder.holds
                yield assert(all.map(_.region).distinct == Chunk(whileIn.head.region), s"held and released different ranges: $all")
            }
        yield succeed
    }

    "a key change under KeepLatest paints the snapshot and then the new content, never an empty slot" in {
        for
            key  <- Signal.initRef("a")
            gate <- Promise.init[Unit, Any]
            effect = (k: String) => if k == "a" then Kyo.lift(span("old")) else gate.get.andThen(span("new"))
            ui     = div(key.render(k => div(UI.mounted(effect(k)).keyed(k))))
            _ <- mount(ui) { (recorder, _) =>
                for
                    _      <- showsEventually(recorder, Seq("0", "0"), "old")
                    before <- recorder.paintCount
                    _      <- key.set("b")
                    _      <- assertEventually(recorder.paintsAfter(before).map(_.nonEmpty))
                    _      <- gate.completeUnitDiscard
                    _      <- showsEventually(recorder, Seq("0", "0"), "new")
                    after  <- recorder.paintsAfter(before)
                yield
                    val empty = after.filterNot((_, html) => html.contains("old") || html.contains("new"))
                    assert(empty.isEmpty, s"a paint showed neither the old content nor the new: $empty")
            }
        yield succeed
    }

    "while a new instance is pending, Placeholder shows the placeholder" in {
        for
            key  <- Signal.initRef("a")
            gate <- Promise.init[Unit, Any]
            effect = (k: String) => if k == "a" then Kyo.lift(span("old")) else gate.get.andThen(span("new"))
            ui     = div(key.render(k =>
                div(UI.mounted(effect(k)).keyed(k).placeholder(span("waiting")).whilePending(PendingPolicy.Placeholder))
            ))
            _ <- mount(ui) { (recorder, _) =>
                for
                    _   <- showsEventually(recorder, Seq("0", "0"), "old")
                    _   <- key.set("b")
                    _   <- showsEventually(recorder, Seq("0", "0"), "waiting")
                    now <- recorder.shown(Seq("0", "0"))
                    _   <- gate.completeUnitDiscard
                    _   <- showsEventually(recorder, Seq("0", "0"), "new")
                yield assert(!now.contains("old"))
            }
        yield succeed
    }

    "a failed effect renders onError and the enclosing region keeps working" in {
        for
            tick <- Signal.initRef(0)
            ui = div(tick.render(n =>
                div(
                    span(s"tick:$n"),
                    UI.mounted(Abort.fail(new Exception("boom")))
                        .onError(e => span(s"error:${e.message}:${e.source}"))
                )
            ))
            _ <- mount(ui) { (recorder, _) =>
                for
                    _ <- showsEventually(recorder, Seq("0", "1"), "error:boom:Effect")
                    _ <- tick.set(1)
                    _ <- showsEventually(recorder, Seq("0", "0"), "tick:1")
                yield ()
            }
        yield succeed
    }

    "a UI.fork fiber that fails after the node published switches it to its error" in {
        for
            feed <- Promise.init[Unit, Any]
            effect = UI.fork(feed.get.andThen(Abort.fail(new Exception("feed died")))).andThen(span("content"))
            ui     = div(UI.mounted(effect).onError(e => span(s"error:${e.message}:${e.source}")))
            _ <- mount(ui) { (recorder, _) =>
                for
                    _ <- showsEventually(recorder, Seq("0"), "content")
                    _ <- feed.completeUnitDiscard
                    _ <- showsEventually(recorder, Seq("0"), "error:feed died:Fork")
                yield ()
            }
        yield succeed
    }

    "a failure is final: a later publish does not replace it" in {
        val failed = MountState.Failed(UI.Ast.Text("first")(using Frame.internal))
        val after  = MountSupervision.publish(UI.Ast.Text("late")(using Frame.internal))(failed)
        assert(after == failed)
    }

    "a fork failure is not overwritten when the effect publishes afterwards" in {
        for
            effectDone <- Promise.init[Unit, Any]
            effect =
                for
                    fiber <- UI.fork(Abort.fail(new Exception("early")))
                    _     <- fiber.getResult
                    _     <- effectDone.completeUnitDiscard
                yield span("late content")
            ui = div(UI.mounted(effect).onError(e => span(s"error:${e.message}")))
            _ <- mount(ui) { (recorder, _) =>
                for
                    _     <- showsEventually(recorder, Seq("0"), "error:early")
                    _     <- effectDone.get
                    shown <- recorder.shown(Seq("0"))
                yield assert(!shown.contains("late content"))
            }
        yield succeed
    }

    "a plain Fiber.init failure does not switch the node" in {
        for
            done <- Promise.init[Unit, Any]
            effect =
                for
                    fiber <- Fiber.init(Abort.fail(new Exception("ignored")))
                    _     <- fiber.getResult
                    _     <- done.completeUnitDiscard
                yield span("content")
            ui = div(UI.mounted(effect).onError(e => span(s"error:${e.message}")))
            _ <- mount(ui) { (recorder, _) =>
                for
                    _     <- done.get
                    _     <- showsEventually(recorder, Seq("0"), "content")
                    shown <- recorder.shown(Seq("0"))
                yield assert(!shown.contains("error"))
            }
        yield succeed
    }

    "a handler inside the content of a kept instance runs after its region re-renders" in {
        for
            tick   <- Signal.initRef(0)
            clicks <- AtomicInt.init(0)
            ui = div(tick.render(n =>
                div(span(s"tick:$n"), UI.mounted(Kyo.lift(div(button("hit").onClick(clicks.incrementAndGet.unit)))).keyed("k"))
            ))
            _ <- mount(ui) { (recorder, handle) =>
                for
                    _ <- showsEventually(recorder, Seq("0", "1"), "hit")
                    _ <- tick.set(1)
                    _ <- showsEventually(recorder, Seq("0", "0"), "tick:1")
                    _ <- showsEventually(recorder, Seq("0", "1"), "hit")
                    _ <- handle(Seq("0", "1", "0"), click("0", "1", "0"))
                    _ <- assertEventually(clicks.get.map(_ == 1))
                yield ()
            }
        yield succeed
    }

    "a keyed node nested in a kept instance survives the outer region's re-renders" in {
        for
            tick      <- Signal.initRef(0)
            innerRuns <- AtomicInt.init(0)
            inner = UI.mounted(innerRuns.incrementAndGet.map(n => span(s"inner:$n"))).keyed("inner")
            outer = UI.mounted(Kyo.lift(div(inner))).keyed("outer")
            ui    = div(tick.render(n => div(span(s"tick:$n"), outer)))
            _ <- mount(ui) { (recorder, _) =>
                for
                    _ <- showsEventually(recorder, Seq("0", "1", "0"), "inner:1")
                    _ <- tick.set(1)
                    _ <- showsEventually(recorder, Seq("0", "0"), "tick:1")
                    _ <- showsEventually(recorder, Seq("0", "1", "0"), "inner:1")
                yield ()
            }
            total <- innerRuns.get
        yield assert(total == 1)
    }

    "a button inside mounted content submits the form around the mount" in {
        for
            submits <- AtomicInt.init(0)
            ui = UI.form.onSubmit(submits.incrementAndGet.unit)(UI.mounted(Kyo.lift(div(button("send")))))
            _ <- mount(ui) { (recorder, handle) =>
                for
                    _ <- showsEventually(recorder, Seq("0"), "send")
                    _ <- handle(Seq("0", "0"), click("0", "0"))
                    _ <- assertEventually(submits.get.map(_ == 1))
                yield ()
            }
        yield succeed
    }

    "a disabled button inside mounted content does not submit the form around the mount" in {
        for
            submits <- AtomicInt.init(0)
            ui = UI.form.onSubmit(submits.incrementAndGet.unit)(UI.mounted(Kyo.lift(div(button("send").disabled(true)))))
            _ <- mount(ui) { (recorder, handle) =>
                for
                    _ <- showsEventually(recorder, Seq("0"), "send")
                    _ <- handle(Seq("0", "0"), click("0", "0"))
                    n <- submits.get
                yield assert(n == 0)
            }
        yield succeed
    }

    "closing the subscription releases what a keyed instance acquired" in {
        for
            released <- AtomicBoolean.init(false)
            ui = div(UI.mounted(Scope.ensure(released.set(true)).andThen(span("held"))).keyed("k"))
            _ <- mount(ui)((recorder, _) => showsEventually(recorder, Seq("0"), "held"))
            r <- released.get
        yield assert(r)
    }

    "an interrupt while a rebuilt row subscribes still releases what the row had subscribed" in {
        // A rebuilt row claims its keyed mount, whose instance has already published, and repaints it inline while the row
        // is still subscribing. The exchange holds that paint, the region around the list closes meanwhile, and the list's
        // fiber is interrupted inside the row: what the row had subscribed by then must still be released.
        val held      = "held-mount"
        val armed     = new java.util.concurrent.atomic.AtomicBoolean(false)
        val published = new java.util.concurrent.atomic.AtomicBoolean(false)
        val recorder  = new Recorder()
        def holding(entered: Promise[Unit, Any], forever: Promise[Unit, Any]): UIExchange = new UIExchange:
            def onChange(
                region: ReactiveRegion,
                path: Seq[String],
                context: ReactiveRegion.RegionIdentity,
                parentContext: ReactiveRegion.ParentContext,
                previous: Maybe[UI],
                ui: UI
            )(using Frame): Unit < Async =
                HtmlRenderer.render(ui, path).map { html =>
                    if armed.get() && html.contains(held) then entered.completeUnitDiscard.andThen(forever.get)
                    else
                        if html.contains(held) then published.set(true)
                        recorder.onChange(region, path, context, parentContext, previous, ui)
                }
        for
            open    <- Signal.initRef(true)
            items   <- Signal.initRef(Chunk(("a", 0)))
            probe   <- Signal.initRef(0)
            entered <- Promise.init[Unit, Any]
            forever <- Promise.init[Unit, Any]
            ui = div(open.map(o =>
                if o then
                    div(items.foreachKeyed(_._1)((k, v) =>
                        div(
                            probe.map(p => span(s"$k:$v:$p")),
                            UI.mounted(Kyo.lift[UI, Async](span(held))).keyed("m").placeholder(span("..."))
                        )
                    )): UI
                else span("closed"): UI
            ))
            _ <- Scope.run {
                for
                    _    <- recorder.initial(ui)
                    root <- ReactiveUI.normalize(ui, Seq.empty)
                    _    <- ReactiveUI.subscribe(root, holding(entered, forever))
                    _    <- assertEventually(Sync.defer(published.get()))
                    _    <- Sync.defer(armed.set(true))
                    _    <- items.set(Chunk(("a", 1)))
                    _    <- assertEventually(entered.done)
                    _    <- open.set(false)
                    _    <- assertEventually(recorder.shown(Seq("0")).map(_.contains("closed")))
                    _    <- assertEventually(Sync.Unsafe.defer(probe.unsafe.waiters() == 0))
                yield ()
            }
        yield succeed
        end for
    }

end MountedTest
