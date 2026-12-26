structure EngineTest =
struct
  fun run () =
    Check.group "engine" (fn () =>
      Check.string ("name", "cRunch", Engine.name))
end
