#include "xr_console.hpp"

#include <R.h>
#include <Rinternals.h>
#include <R_ext/GraphicsEngine.h>
#include <R_ext/GraphicsDevice.h>

#include "xr_windows.hpp"

namespace xeus_r::r::console
{
    namespace
    {
        read_function current_reader = nullptr;
    }

    int read(
        const char* prompt,
        unsigned char* buffer,
        int length,
        int add_to_history
    )
    {
        if (current_reader == nullptr)
        {
            if (buffer != nullptr && length > 0)
            {
                buffer[0] = '\0';
            }

            // End of input.
            return 0;
        }

        return current_reader(prompt, buffer, length, add_to_history);
    }

    read_function set_reader(read_function reader) noexcept
    {
        read_function previous = current_reader;
        current_reader = reader;
        return previous;
    }

    bool interrupt_pending() noexcept
    {
#ifdef _WIN32
        // The interrupt only reaches R when its thread processes window
        // messages.
        if (windows::interrupt_requested())
        {
            return true;
        }
#endif
        // Set by R's signal handler, on any thread.
        return *static_cast<volatile int*>(&R_interrupts_pending) != 0;
    }
}
