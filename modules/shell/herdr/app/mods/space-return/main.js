import { View, div } from "gpui-kit";
import { spaces, run } from "herdr";

export default class SpaceReturn extends View {
  init() {
    this.history = [];
    this.active = null;
  }

  render(cx) {
    const ids = new Set(spaces().map((s) => s.id));
    const active = spaces().find((s) => s.active)?.id ?? null;
    const previous = this.active;
    this.history = this.history.filter((id) => ids.has(id));
    if (previous && !ids.has(previous) && active && active !== previous) {
      const back = this.history[0];
      if (back && back !== active) {
        this.active = back;
        cx.spawn(async () => run("space.select", { id: back }));
        return div();
      }
    }
    if (active) {
      this.history = [active, ...this.history.filter((id) => id !== active)];
    }
    this.active = active;
    return div();
  }
}
