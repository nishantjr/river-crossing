XXX RENAME SeatInfo.handle => outputHandle
XXX Audit giving credit for modules taken from XMonad

XXX Floating does not delete destroyed windows
XXX Layout.Workspaces: Remember focused window per seat/workspace
XXX Layout.Workspaces: There seem to be a lot of invalid states representable.
                       Unassigned seats, seat-tag pairs with stale/without focused windows.
                       Look at cleaning that up.
XXX Layout.Workspaces: Send Hide message
XXX Layout.Workspaces: OutputDestroyed is broken--does not unassign seats correctly

    handleBroadcast l m | Just (OutputDestroyed o) <- fromMessage @(WindowMessages a) m = pure $ Just $
        l { outputs = B.delete o l.outputs
          , seats = foldr M.delete l.seats (orphaned o)
          , unassignedSeats = (orphaned o) ++ l.unassignedSeats
            -- XXX These should be assigned to some existing output if available.
          }
      where
        orphaned o = [s | (s, oi') <- M.toList l.seats, o == oi'.handle]

XXX Review messages and their replies. There is a conflation between "did not handle"
    and "handled but nothing to do"

River Crossing, or Crossing for short, is a Window Manager for the River Wayland
compositor inspired by XMonad. We do not aim for XMonad configurations to run on
Crossing---the protocols and architecture are just too different. For example,
XMonad's StackSet was designed with a single seat in mind, while Wayland allows
multiple seats. Instead we implement a capability layer to allow us to bring
in some of the community goodies, such as layouts.

Immediate Goals
===============

Our first goal is to get something we can use as a daily driver:

- [x] Support River's Window Management interface basic window management
- [x] Support River's XKB Binding for keybindings (only keyPress right now)
- [x] Compatibility for XMonad Layouts--at least the ones that are mostly pure.
      We choose *not* to bring in workspaces because it seems like a fairly
      opinionated method of organizing windows.
      For example, tags, multiple of which may be selected, are an alternative;
      XMonad forces floating windows to be per-output rather than per-workspace...
      They will instead be implemented as a Layout making them configurable.

- [x] Remove dependency on focused window from Layouts (i.e. move from StackSet
      to plain list of Windows.
- [x] Layout combinator for Full
- [x] Layout combinator for Workspaces
- [x] Layout combinator for Floating
- [x] Port pure portions of BSP Layout (Done as Layout.I3)

- [ ] Inform River re the stacking order

- [ ] Allow layouts to garbage collect destroyed windows.

- [ ] Mouse bindings

- [ ] Automatically generate Wayland bindings.
- [ ] Clean up abstractions

- [ ] Lifetime management of WM objects
      (send destroy messages to server; done: send bookkeeping messages to layouts)

- [x] `sendMessage` and multi-seat? Layouts such as Workspaces and XMonad's
      Magnifier need to be aware of the focused window in order to forward
      messages to the correct workspace and to magnify the correct windows.

      The SeatHandle may not just be another member of the message since
      then the Workspaces layout would need to be aware of which messages use
      the Seat.

      At the same time other messages may be triggered outside the context of
      seats: e.g. the `Hide` messasge during the doLayout function of `(|||)`.

      (Done via separation of sendMessage and doBroadcast)

- [ ] Explore the lens/optics packages and see if they are useful.


Design Choices
==============

### Why is Layout parametric over a Monad?

This allows layouts to explicitly request the functionality they require
through constraints.

For example a "pure" layout works over an unconstrained Monad, allowing us
to drop the `pureMessage` and `pureLayout` class methods;
A layout that must perform IO may request it through the MonadIO constraint.
We can even allow layout combinators to provide additional context that
can be accessed even in deeply nested sub-layouts.

Another reason at the back of my mind, is that this will allow sharing
layouts between a River-based window manager and a full Wayland compositor,
or perhaps even a X window manager (though this is not something I'm
interested in). Explicitly documenting what context is used by a layout
through constraints will make this easier.

### Why don't we re-use `StackSet`?

The StackSet data type forces a dependency for all layouts on knowing the
focused window. In Wayland, there may be multiple seats and therefore
multiple focuses. So, it doesn't really make sense to talk about *the* focused
window except in the context of an action initiated by a binding. For this
we provide an additional parameter to onMessage.

It also seems that layouts that arrange windows differently depending on the
focused window are the exception rather than the rule.
These exceptions may implement some kind of focus tracking, or treat one seat
as special if they need to. This decision however must be made explicitly
by the layout, rather than by the core.

This may seem to be pedantry---99% of the time we use a single seat desktop.
But could this allow interesting new use cases?
Maybe editing files in parallel while pair-programming?

### Why split Workspace/Floating out of the core interface?

This allows that part of the core API to evolve--for example, could we
allow placing two independent workspaces on a tall or wide monitor?
Windows that appear simultanously on two workspaces/outputs?


--------------------------------------------------------------------------------


Possible Tweaks
===============

- `sendMessage` could now return a value, since it is guaranteed to be
  handled by a single layout. `broadcastMessage` is used when we want
  multiple layouts to handle it.

