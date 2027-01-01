import arc/host.{type HostMethod, HostMethod}
import arc/rt/types.{mk_undefined}
import spark/natives

pub fn natives() -> List(HostMethod(host)) {
  [
    // the innermost calls running now: the name, the place and the line of
    // each, one after the other
    HostMethod("callSites", 1, fn(ctx, args, _this) {
      use count, ctx <- natives.whole(ctx, args, 0)
      let #(places, ctx) = host.array(ctx, host.running_calls(ctx, count))
      #(Ok(places), ctx)
    }),
    // what makes the `stack` of an error when it's first read, from the global
    // object of the error's realm, the error, and the calls as above
    HostMethod("writeStacksWith", 1, fn(ctx, args, _this) {
      let writer = host.first_arg(args)
      let ctx =
        host.write_stacks_with(ctx, fn(ctx, args, this) {
          host.call(ctx, writer, this, args)
        })
      #(Ok(mk_undefined()), ctx)
    }),
  ]
}
