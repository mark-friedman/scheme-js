// How deep a recursion of one function reaches before the engine stops it,
// at several frame shapes, each written as the emitter writes a procedure,
// and what that is in the emitter's slots (`frame-size` in
// `src/compiler/emit.scm`: locals and parameters, and 8). One function each,
// so on an engine that optimizes it partway down the figure is too high
// (`src/core/interpreter/stack_capacity.js`); in Node and the shells it is
// not. Run by node, sm and jsc alike:
//   node shapes.js; ~/.jsvu/bin/sm shapes.js; ~/.jsvu/bin/jsc shapes.js
var out = typeof print === 'function' ? print : console.log;
function depthOf(f) { try { f(0, 0, 0, 0); } catch (e) { /* the stack is full */ } return f.depth; }

var shapes = [
  ['0 parameters, 2 temporaries, a call of none', 10, function () {
    var f = function () { let t0, t1; t0 = f.depth = (f.depth | 0) + 1; t1 = t0; return f() + t1; }; return f; }],
  ['1 parameter, 2 temporaries, a call of one', 11, function () {
    var f = function (a) { let t0, t1; f.depth = a; t0 = a + 1; t1 = t0; return f(t1) + 0; }; return f; }],
  ['1 parameter, 2 temporaries, a call of four', 11, function () {
    var f = function (a) { let t0, t1; f.depth = a; t0 = a + 1; t1 = t0; return f(t1, t0, a, t1) + 0; }; return f; }],
  ['4 parameters, 6 temporaries, a call of four', 18, function () {
    var f = function (a, b, c, d) { let t0, t1, t2, t3, t4, t5; f.depth = a; t0 = a + 1; t1 = b; t2 = c; t3 = d; t4 = t0; t5 = t1;
      return f(t4, t5, t2, t3) + 0; }; return f; }],
  ['2 parameters, 20 temporaries, a call of two', 30, function () {
    var f = function (a, b) { let t0, t1, t2, t3, t4, t5, t6, t7, t8, t9, u0, u1, u2, u3, u4, u5, u6, u7, u8, u9;
      f.depth = a; t0 = a + 1; t1 = b; t2 = t0; t3 = t1; t4 = t2; t5 = t3; t6 = t4; t7 = t5; t8 = t6; t9 = t7;
      u0 = t8; u1 = t9; u2 = u0; u3 = u1; u4 = u2; u5 = u3; u6 = u4; u7 = u5; u8 = u6; u9 = u7; return f(u8, u9) + 0; }; return f; }]
];
for (var i = 0; i < shapes.length; i++) {
  var d = depthOf(shapes[i][2]());
  out(shapes[i][0] + ' (' + shapes[i][1] + ' slots): ' + d + ' frames, ' + d * shapes[i][1] + ' slots');
}
