import { schemeToJs } from '../interpreter/js_interop.js';

// Side effects
if (typeof window !== 'undefined') {
    window.fetchData = (successCallback) => {
        setTimeout(() => {
            console.log("JavaScript is executing the callback.");
            // The successCallback is a Scheme closure wrapped by NativeJsFunction
            successCallback("Fetched data from JS");
        }, 1000); // 1 second delay
    };
    window.globalK = null;
}

export function getAsyncPrimitives(interpreter) {
    return {
        // A procedure crosses into JavaScript as a function it can call (`schemeToJs`).
        'js-set-timeout': (cb, ms) => setTimeout(schemeToJs(cb), ms),
        'js-fetch-data': (typeof window !== 'undefined') ? (cb) => window.fetchData(schemeToJs(cb)) : () => { },

        // Stores a value (e.g., a continuation) in a global JS variable.
        'js-store-k': (k) => {
            if (typeof window !== 'undefined') window.globalK = schemeToJs(k);
            return true;
        }
    };
}
