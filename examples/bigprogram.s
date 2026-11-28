{
        val base: Int = 4;
        val factor: Float = 2.0f;
        val label: String = "ok";
        val missing = null;
        val unit = ();
        val ready: Boolean = true;
        val dead = 999;
        var total: Int = 0;
        var i: Int = 0;
        var noise = 0;
        def adjust(base: Int, delta: Int): Int = {
          val local = base + delta;
          val unusedLocal = 99;
          def twice(v: Int): Int = {
            v * 2
          };
          noise = noise + 1;
          twice(local)
        };
        def unusedFunction(x) = {
          x + dead
        };
        while (i < 3) {
          total = total + i;
          noise = noise + 10;
          i = i + 1
        };
        do {
          total = total + 1;
          i = i - 1
        } while (0 < i);
        total = total + adjust(base, {
          val base = 2;
          base + 1
        });
        if (((ready & !(total <= 0)) | false) &&
            ((label + "!") == "ok!") &&
            ((missing == null) && (unit == ())) || false) {
          total = {
            val bump = -2;
            val unusedBump = 50;
            total - bump
          }
        } else {
          noise = 100;
          total = 0
        };
        noise = 200;
        ((total / 2 + total % 3) max 10) + factor
      }