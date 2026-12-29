// The events of a terminal a person sits at, on their way to the program. What
// happens on Ctrl-C and while the kernel has the terminal is the same for every
// such terminal, so ansi.mjs and the one in the browser share it.
//
//   interrupt(deliver)   see Host in bindings.mjs
//   quit()               end the host, whatever it is waiting for

export function terminalEvents({ interrupt, quit }) {
  const program = mailbox();
  let kernel = null;   // while the kernel has the terminal

  const push = (event) => {
    if (kernel) {
      kernel.put(event);
      // The program needs to know the new size too, later.
      if (event.type !== 'resize') return;
    }
    program.put(event);
  };

  return {
    push(event) {
      // Ctrl-C always works: the kernel stops a program that is computing and
      // doesn't react, and one that isn't reading events (because of a stuck
      // request, say) is ended here.
      if (event.key === 'Ctrl-C' && !kernel) {
        if (interrupt?.(() => push(event))) return;
        if (!program.waiting()) {
          quit();
          return;
        }
      }
      push(event);
    },

    nextEvent(signal) {
      if (program.waiting()) return Promise.reject(new Error('another request is already waiting for terminal events'));
      return program.take(signal);
    },

    // Take the terminal away from the program for a while: it gets no keys
    // until the release, and must not be drawing.
    takeOver({ size, draw }) {
      kernel = mailbox();
      return {
        size,
        draw,
        next: () => kernel.take(),
        release() { kernel = null; },
      };
    },
  };
}

// Events in order, for one reader at a time.
function mailbox() {
  const queue = [];
  let waiter = null;
  return {
    waiting: () => waiter !== null,
    put(event) {
      if (!waiter) {
        queue.push(event);
        return;
      }
      const w = waiter;
      waiter = null;
      w(event);
    },
    take(signal) {
      if (queue.length) return Promise.resolve(queue.shift());
      return new Promise((resolve, reject) => {
        const cancelled = () => {
          waiter = null;
          reject(new Error('cancelled'));
        };
        // A fork makes many requests with the same signal, so don't leave anything on it.
        waiter = (event) => {
          signal?.removeEventListener('abort', cancelled);
          resolve(event);
        };
        signal?.addEventListener('abort', cancelled, { once: true });
      });
    },
  };
}
