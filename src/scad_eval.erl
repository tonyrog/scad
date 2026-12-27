%%% @author Tony Rogvall <tony@rogvall.se>
%%% @copyright (C) 2024, Tony Rogvall
%%% @doc
%%%	OpenScad runtime functions
%%% @end
%%% Created : 24 Jan 2024 by Tony Rogvall <tony@rogvall.se>

-module(scad_eval).

-export([file/1, file/2]).
-export([string/1, string/2]).
-export([stmt_list/1, stmt/2, expr/2]).
-export([color/1]).
-export([default_scope/0]).

-export([rad2deg/1, deg2rad/1, bool/1,
	 lt/2, lte/2, gt/2, gte/2, eq/2, neq/2,
	 add/2, subtract/2, negate/1,
	 multiply/2, divide/2, scale/2,
	 reminder/2, dot_/2, norm/1, cross/2,
	 lookup/2, matmul_/2, transpose/1]).

-export([bim_union/3, bim_difference/3, bim_intersection/3, bim_hull/3]).
-export([bim_echo/3, bim_assert/3, bim_children/3]).
-export([bim_translate/3, bim_rotate/3, bim_scale/3]).
-export([bim_color/3]).
-export([bim_cylinder/3, bim_sphere/3, bim_cube/3]).
-export([bim_import/3, bif_dxf_dim/2, bif_dxf_cross/2, bim_text/3]).
-export([bim_square/3, bim_circle/3, bim_polygon/3,
	 bim_linear_extrude/3, bim_rotate_extrude/3]).
	 
-export([bif_cos/1, bif_sin/1, bif_tan/1, bif_acos/1, bif_asin/1, 
	 bif_atan/1, bif_atan2/1]).

-export([bif_abs/1]).
-export([bif_ceil/1]).
-export([bif_concat/1]).
-export([bif_cross/1]).
-export([bif_exp/1]).
-export([bif_floor/1]).
-export([bif_ln/1]).
-export([bif_len/1]).
-export([bif_log/1]).
-export([bif_lookup/1]).
-export([bif_max/1]).
-export([bif_min/1]).
-export([bif_norm/1]).
-export([bif_pow/1]).
-export([bif_rands/1]).
-export([bif_round/1]).
-export([bif_sign/1]).
-export([bif_sqrt/1]).
-export([bif_parent_module/2]). %% yes +scope!
-export([bif_str/1]).
-export([bif_chr/1]).
-export([bif_ord/1]).
-export([bif_is_string/1]).
-export([bif_is_list/1]).
-export([bif_is_num/1]).
-export([bif_is_bool/1]).
-export([bif_is_undef/1]).
-export([bif_is_function/1]).

-include("scad.hrl").

%% -define(OUTPUT_PREFIX, "// ").
-define(OUTPUT_PREFIX, "").

%%-define(dbg(F,A), io:format(F,A)).
-define(dbg(F,A), ok).


-type vector() :: [number()|vector()] | [].

file(Filename) ->
    file(Filename, []).
file(Filename, Opts) ->
    {ok, Stmts} = scad_lint:file(Filename, Opts),
    stmt_list(Stmts).

string(String) ->
    string(String, []).
string(String, Opts) ->
    {ok, Stmts} = scad_lint:string(String, Opts),
    stmt_list(Stmts).

stmt_list(Stmts) ->
    Scope = default_scope(),
    {Objs,_} = stmt_list_(Stmts, Scope),
    lists:reverse(Objs).

%% returns list of objects reverses!
%% Functions and modules are visible in the whole block, also before
%% their definition. They are defined first, and defined again after each
%% assignment so they see the variables of the block.
%% As in OpenSCAD the assignments of a block are done before its
%% objects (a module body may use a variable it sets further down).
stmt_list_(Stmts0, Scope) ->
    %% the file name first (assignments may read files: dxf_dim), then
    %% the assignments, then the rest
    {Files, Stmts1} = lists:partition(fun({file,_}) -> true; (_) -> false end, Stmts0),
    {Assigns, Rest} = lists:partition(fun({'=',_,_}) -> true; (_) -> false end, Stmts1),
    Stmts = Files ++ Assigns ++ Rest,
    Defs = [S || S <- Stmts, is_record(S, mod) orelse is_record(S, func)],
    stmt_list_(Stmts, Defs, define(Defs, Scope), []).

stmt_list_([{file,Filename}|Stmts], Defs, Scope, Acc) ->
    stmt_list_(Stmts, Defs, Scope#{filename=>Filename}, Acc);
stmt_list_([Stmt={'=',_,_}|Stmts], Defs, Scope, Acc) ->
    {true,Scope1} = stmt(Stmt, Scope),
    stmt_list_(Stmts, Defs, define(Defs, Scope1), Acc);
stmt_list_([Stmt|Stmts], Defs, Scope, Acc) ->
    {Obj,Scope1} = stmt(Stmt, Scope),
    ?dbg("eval: stmt:~p, obj=~p\n", [Stmt,Obj]),
    stmt_list_(Stmts, Defs, Scope1, prepend(Obj, Acc));
stmt_list_([], _Defs, Scope, Acc) ->
    {Acc, Scope}.

define([Def|Defs], Scope) ->
    {true, Scope1} = stmt(Def, Scope),
    define(Defs, Scope1);
define([], Scope) ->
    Scope.

prepend([Obj|Objs], Acc) -> prepend(Objs,[Obj|Acc]);
prepend([], Acc) -> Acc;
prepend(true, Acc) -> Acc;
prepend(Obj, Acc) -> [Obj|Acc].

append(Objs, Acc) when is_list(Objs) -> Acc ++ Objs;
append(true, Acc) -> Acc;
append(Obj, Acc) -> Acc ++ [Obj].
     

stmt(Stmt, Scope) ->
    case Stmt of
	empty ->
	    {true, Scope};  %% empty?
	{block,Stmts} -> %% not a scope
	    stmt_list_(Stmts, Scope);
	#mod{name=Name,use=Bind} ->
	    Bound = get_vars(Bind, Scope),
	    Mod = Stmt#mod{use=Bound},
	    Scope1 = set_module(Name, Mod, Scope),
	    {true,Scope1};
	#func{name=Name,use=Bind} ->
	    Bound = get_vars(Bind, Scope),
	    Func = Stmt#func{use=Bound},
	    Scope1 = set_function(Name, Func, Scope),
	    {true,Scope1};
	{'=',Var,Expr} ->
	    Value = expr(Expr, Scope),
	    {true, set(Var, Value, Scope)};
	{'let',_Tags,Args,ChildStmt} ->
	    Scope1 = let_args(Args, Scope),
	    stmt(ChildStmt, Scope1);
	{'for',_Tags,Args,ChildStmt} ->
	    for(Args, ChildStmt, Scope);
	{mcall,ID,Tags,Args,ChildStmt} ->
	    Obj = mcall(ID, Args, Tags, ChildStmt, Scope),
	    {Obj, Scope};
	{'if', Cond, Then, Else} ->
	    C = expr(Cond, Scope),
	    case bool(C) of
		true -> stmt(Then, Scope);
		false -> stmt(Else, Scope)
	    end;
	{'if', Cond, Then} ->
	    C = expr(Cond, Scope),
	    case bool(C) of
		true -> stmt(Then, Scope);
		false -> {true,Scope}
	    end
    end.

%% [!#%*] ID(Args) { Stmt1; Stmt2; ... }
mcall(ID, Args, _Tags, ChildStmt, Scope0) ->
    case get_module(ID, Scope0) of
	#mod{params=_Params,stmt=ModFun} when is_function(ModFun) ->
	    Args1 = args(Args, Scope0),
	    ModFun(Args1, ChildStmt, Scope0);
	#mod{use=Bound,params=Params,stmt=Stmt} ->
	    Args1 = args(Args, Scope0),
	    Scope1 = set(Bound, Scope0),  %% update scope with bound variables
	    %% {Values0,PMap} = params(Params, Scope1),
	    ?dbg("eval: mcall ~s,bound=~p,params=~p\n",
		      [ID,Bound,Params]),
	    ?dbg("eval: mcall args = ~p\n", [Args1]),
	    %% Scope2 = bindx(Args1, Values0, PMap, Scope1),
	    Scope2 = bind0(Params, Args1, Scope1),
	    Children = child(ChildStmt, Scope0),
	    Len = length(Children),
	    Parents = maps:get(parent_modules,Scope0,[]),
	    Parents1 = [ID|Parents],
	    {Obj,_} = stmt(Stmt, Scope2#{"$children" => Len,
					 children=>Children,
					 parent_modules=>Parents1,
					 "$parent_modules"=>Parents1}),
	    Obj
    end.

%% for (v1 = range1, ...  vn = rangen) { stmts }
for([{'=',Var,Range}|Args], Stmts, Scope) ->
    case expr(Range, Scope) of
	_R = {range,{S,I,E}} ->
	    fold_sequence(S, E, I,
			  fun(Val, {Acc,Sa}) ->
				  Sb = set(Var, Val, Sa),
				  {Obj,Sc} = for(Args, Stmts, Sb),
				  {append(Obj,Acc),Sc}
			  end, {[],Scope});
	Vec when is_list(Vec) ->
	    lists:foldl(fun(Val, {Acc,Sa}) ->
				Sb = set(Var, Val, Sa),
				{Obj,Sc} = for(Args, Stmts, Sb),
				{append(Obj,Acc),Sc}
			end, {[],Scope}, Vec);
	One when is_number(One); is_boolean(One) ->  %% one value: once
	    {Obj,Sc} = for(Args, Stmts, set(Var, One, Scope)),
	    {append(Obj,[]),Sc};
	_ ->  %% undef: nothing
	    {[],Scope}
    end;
for([], Smts, Scope) ->
    stmt(Smts, Scope).

expr(Expr, Scope) ->
    expr_(Expr, Scope).
%%    try expr_(Expr, Scope) of
%%	Value ->
%%	    Value
%%    catch
%%	error:Reason:_Stack ->
%%	    ?dbg("eval:expr: failed ~p ~p\n~p\n", [Expr,Reason,_Stack]),
%%	    error(_Stack)
%%    end.

expr_(Expr,Scope) ->
    Value = expr__(Expr,Scope),
    ?dbg("eval:expr_: ~p => ~p\n", [Expr,Value]),
    Value.

expr__({vector,Elems}, Scope) ->
    vector(Elems, Scope);
expr__({var,Var}, Scope) ->
     maps:get(Var, Scope, undef);
expr__({range,{Start,Inc,End}}, Scope) ->
    S = expr_(Start, Scope),
    I = expr_(Inc, Scope),
    E = expr_(End, Scope),
    {range, {S, I, E}};
expr__(#func{use=Bind,params=Params,expr=Expr}, Scope) ->
    Bound = get_vars(Bind, Scope),
    %% FIXME handle named parameters
    fun(Vs,FScope) ->
	    FScope1 = set(Bound, FScope),  %% update scope with bound variables
	    FScope2 = bind(Params, Vs, FScope1),
	    expr(Expr, FScope2)
    end;
expr__({'echo',Args,Expr}, Scope) ->
    As = args(Args, Scope),  %% name = value as in echo()
    echo(As),
    expr_(Expr, Scope);
expr__({'assert',Line,Args,Expr}, Scope) ->
    As = [expr(A, Scope) || A <- Args],
    assert(As,Args,Line,Scope),
    expr(Expr, Scope);
expr__({'let',Args,Expr}, Scope) ->
    Scope1 = let_args(Args, Scope),
    expr_(Expr, Scope1);
expr__({op,call,Call,Args},Scope) ->
    case call(Call, Scope) of
	{Params,Map,Fun} when is_function(Fun) ->
	    Args1 = args(Args, Scope),
	    Args2 = args_to_vec(Args1, Map, params_to_tuple(Params, Args1)),
	    Fun(Args2,Scope);
	_ ->
	    ?dbg("~p is not a function~n", [Call]),
	    undef
    end;
expr__({op,Op,Arg1},Scope) -> 
    A1 = expr_(Arg1, Scope),
    case Op of
	'+' -> A1;
	'-' -> negate(A1);
	'!' -> not bool(A1);
	_ -> undef
    end;
expr__({op,Op,Arg1,Arg2},Scope) ->
    A1 = expr_(Arg1, Scope),
    A2 = expr_(Arg2, Scope),
    case Op of
	'+' -> add(A1,A2);
	'-' -> subtract(A1,A2);
	'*' -> multiply(A1, A2);
	'/' -> divide(A1, A2);
	'%' -> reminder(A1, A2);
	'==' -> A1 == A2;
	'!=' -> A1 /= A2;
	'>' -> A1 > A2;
	'>=' -> A1 >= A2;
	'<' -> A1 < A2;
	'<=' -> A1 =< A2;
	'&&' -> bool(A1) andalso bool(A2);
	'||' -> bool(A1) orelse bool(A2);
	'^' -> math:pow(A1,A2);
	index -> index(A1,A2);
	_ -> undef
    end;
expr__({op,'?',Cond,Then,Else},Scope) ->
    C = expr_(Cond,Scope),
    case bool(C) of
	true -> expr_(Then, Scope);
	false -> expr_(Else, Scope)
    end;
%% number/string/boolan/undef/empty
expr__(Constant, _Scope) -> Constant.


call(#func{use=Bind,params=Params,map=Map,expr=Expr}, Scope) ->
    Bound = get_vars(Bind, Scope),
    {Params,Map,
     fun(Args,FScope) ->
	     FScope1 = set(Bound, FScope),
	     if  is_function(Expr, 1) ->
		     %% io:format("call: ~p(~p)\n", [Expr, Args]),
		     Expr(Args);
		 is_function(Expr, 2) ->
		     Expr(Args, FScope1);
		 true ->
		     FScope2 = bind0(Params, Args, FScope1),
		     expr(Expr, FScope2)
	     end
     end};
call({var,Var}, Scope) ->
    case maps:get(Var, Scope, undef) of
	undef -> 
	    case get_function(Var, Scope) of
		undefined -> 
		    ?dbg("~p is not a function\n", [Var]),
		    undef;
		Func=#func{} -> 
		    call(Func, Scope)
	    end;
	#func{name=anonymous,use=Bind,params=Params,map=Map,expr=Expr} ->
	    Bound = get_vars(Bind, Scope),
	    {Params,Map,
	     fun(Args,FScope) ->
		     FScope1 = set(Bound, FScope),
		     FScope2 = bind0(Params, Args, FScope1),
		     expr(Expr, FScope2)
	     end};
	_ ->
	    ?dbg("not a function ~p~n", [Var]),
	    undef
    end;
call(Expr, Scope) ->
    case expr_(Expr, Scope) of
	Func={_Parms,_Map,Fun} when is_function(Fun) ->
	    Func;
	_Value ->
	    ?dbg("not a function ~p~n", [_Value]),
	    undef
    end.


vector([Element|Es], Scope) ->
    vector_element(Element, Scope) ++ vector(Es, Scope);
vector([], _Scope) ->
    [].

vector_element(Element, Scope) ->
    case Element of
	{lc_for,Args,Element1} ->
	    lc_for(Args, Element1, Scope);

	{lc_let,Args,Element1} ->
	    Scope1 = let_args(Args, Scope),
	    vector_element(Element1, Scope1);

	{lc_each, Element1} ->  %% the elements of each value
	    lists:append([if is_list(V) -> V; true -> [V] end
			  || V <- vector_element(Element1, Scope)]);

	{lc_forc,Init,Cond,Update,Element1} ->
	    Scope1 = let_args(Init, Scope),
	    lc_forc(Cond, Update, Element1, Scope1);

	{lc_if,Cond,Then} ->
	    case bool(expr(Cond, Scope)) of
		true -> vector_element(Then, Scope);
		false -> []
	    end;
	    
	{lc_if,Cond,Then,Else} ->
	    case bool(expr(Cond, Scope)) of
		true -> vector_element(Then, Scope);
		false -> vector_element(Else, Scope)
	    end;
	_ ->
	    [expr(Element, Scope)]
    end.


lc_forc(Cond, Update, Element, Scope) ->
    case bool(expr(Cond, Scope)) of
	true ->
	    Value = vector_element(Element, Scope),
	    Scope1 = let_args(Update, Scope),
	    [Value | lc_forc(Cond, Update, Element, Scope1)];
	false ->
	    []
    end.

%% [for (a = A, b = B) E]: every a, for each every b (b may use a)
lc_for([{'=',Var,RangeExpr}|Args], Element, Scope) ->
    Each = fun(Val) -> lc_for(Args, Element, set(Var, Val, Scope)) end,
    case expr(RangeExpr, Scope) of
	{range,{Start,Inc,End}} ->
	    lists:append(lists:reverse(
			   fold_sequence(Start, End, Inc,
					 fun(Val, Acc) -> [Each(Val)|Acc] end, [])));
	Vec when is_list(Vec) ->
	    lists:append([Each(Val) || Val <- Vec]);
	Bin when is_binary(Bin) ->  %% a string: its characters
	    lists:append([Each(<<C/utf8>>) || <<C/utf8>> <= Bin]);
	N when is_number(N); is_boolean(N) ->  %% one value: once
	    Each(N);
	_ ->
	    []
    end;
lc_for([], Element, Scope) ->
    vector_element(Element, Scope).



%% sequential bind of
let_args([{'=',Var,Arg}|Args], Scope) ->
    Val = expr(Arg, Scope),
    let_args(Args, set(Var,Val,Scope));
let_args([], Scope) ->
    Scope.

args([{'=',Var,Arg}|Args], Scope) ->
    Val = expr(Arg, Scope),
    [{Var,Val}|args(Args, Scope)];
args([Arg|Args], Scope) ->
    Val = expr(Arg, Scope),
    [Val|args(Args, Scope)];
args([], _Scope) ->
    [].

%% params(Params, Scope) ->
%%     params(Params, Scope, 1, [], #{}).
%% params([{'=',Var,Expr}|Args], Scope, I, As, Map) ->
%%     Val = expr(Expr, Scope),
%%     params(Args, Scope, I+1, [Val|As], Map#{Var=>I});
%% params([Var|Args], Scope, I, As, Map) ->
%%     params(Args, Scope, I+1, [undef|As], Map#{Var=>I});
%% params([], _Scope, _I, As, Map) ->
%%     {lists:reverse(As), Map}.

%% return a vector of default paramters
params_to_tuple(?vararg, Args) ->
    erlang:make_tuple(length(Args), undef);
params_to_tuple(Params, _Args) ->
    params_to_tuple_(Params, []).

params_to_tuple_([{'=',Var,Default}|Params], Acc) when ?is_var(Var) ->
    params_to_tuple_(Params, [Default|Acc]);
params_to_tuple_([Var|Params], Acc) when ?is_var(Var) ->
    params_to_tuple_(Params, [undef|Acc]);
params_to_tuple_([], Acc) ->
    list_to_tuple(lists:reverse(Acc)).

args_to_vec(Args, Map, Tuple) ->
    args_to_vec(Args, 1, Map, Tuple).
args_to_vec([{'=',Var,Expr}|Args], I, Map, Tuple) when ?is_var(Var) ->
    case maps:get(Var, Map, undefined) of
	undefined -> args_to_vec(Args, I, Map, Tuple);  %% not a parameter
	J -> args_to_vec(Args, I, Map, setelement(J, Tuple, Expr))
    end;
args_to_vec([_Expr|Args], I, Map, Tuple) when I > tuple_size(Tuple) ->
    args_to_vec(Args, I+1, Map, Tuple);  %% more than the parameters
args_to_vec([Expr|Args], I, Map, Tuple) ->
    args_to_vec(Args, I+1, Map, setelement(I, Tuple, Expr));
args_to_vec([], _I, _Map, Tuple) ->
    tuple_to_list(Tuple).


%% Extract value from variables in Vs
get_vars(Vs, Scope) when is_list(Vs) ->
    [{V,maps:get(V, Scope, undef)} || V <- Vs];
get_vars(Vs, Scope) -> %% assume set!
    get_vars(sets:to_list(Vs), Scope).

%% bindx(Args, Values, PMap, Scope) ->
%%     bindx(Args, Values, Values, PMap, Scope).
%% bindx([{'=',Var,Value} | Args], Values, Values0, PMap, Scope) ->
%%     I = maps:get(Var, PMap, undef),
%%     case I of
%% 	undef ->
%% 	    bindx(Args, Values, Values0, PMap, set(Var,Value,Scope));
%% 	_ ->
%% 	    bindx(Args, Values, Values0, PMap, set(Var,lists:nth(I,Values0),
%% 						   Scope))
%%     end;
%% bindx([Var | Args], [Value|Values], Values0, PMap, Scope) ->
%%     bindx(Args, Values, Values0, PMap, set(Var,Value,Scope));
%% bindx([], _Values, _Values0, _PMap, Scope) ->
%% 	Scope.

%% fixme: understand the binding rules 
bind([{'=',Var,Default}|Ps], Vs, Scope) ->
    Value = proplists:get_value(Var, Vs, Default),
    bind(Ps, Vs, set(Var,Value,Scope));
bind([Var|Ps], [Val|Vs], Scope) when is_list(Var) ->
    bind(Ps, Vs, set(Var,Val,Scope));
bind([], _, Scope) ->
    Scope.

%% fixme: understand the binding rules 
bind0([{'=',Var,_Default}|Ps], [Val|As], Scope) ->
    bind0(Ps, As, set(Var,Val,Scope));
bind0([Var|Ps], [Val|Vs], Scope) when is_list(Var) ->
    bind0(Ps, Vs, set(Var,Val,Scope));
bind0([], _, Scope) ->
    Scope.

%% set a variable to a value in a scope
set(Name, Value, Scope) ->
    Scope#{ Name => Value }.

%% bind a list of variables to values in a scope
set([{Name,Value}|Vs], Scope) ->
    set(Vs, set(Name,Value,Scope));
set([], Scope) ->
    Scope.

echo(As) ->
    Data =
	lists:join(",",
		   [case A of
			{ID,Value} ->
			    [ID," = ", format_value(Value)];
			Value ->
			    format_value(Value)
		    end || A <- As]),
    io:format("~sECHO: ~s\n", [?OUTPUT_PREFIX,Data]).

format_value(Int) when is_integer(Int) ->   integer_to_list(Int);
format_value(Float) when is_float(Float) -> io_lib:format("~.6e", [Float]);
format_value(Str) when is_binary(Str) -> 
    [$", unicode:characters_to_list(Str), $"];
format_value(Atom) when is_atom(Atom) -> 
    atom_to_list(Atom);
format_value(Fun) when is_function(Fun) ->
    "#function";
format_value(Vec) when is_list(Vec) -> %% vector
    ["[",lists:join(",", [format_value(V) || V <- Vec]), "]"];
format_value({range,{S,I,E}}) -> 
    ["[",format_value(S),":",format_value(I),":",format_value(E),"]"];
format_value({_Params,_Map,Fun}) when is_function(Fun) -> "#function";
format_value(#func{}) -> "#function";
format_value(Other) -> io_lib:format("~p", [Other]).

assert([Cond],[Expr|_],Line,Scope) ->
    if not Cond ->
	    Filename = maps:get(filename, Scope, "unknown"),
	    io:format("~sERROR: Assertion '~p' failed in file ~s, line ~p\n", 
		      [?OUTPUT_PREFIX,Expr,Filename,Line]),
	    ?dbg("scope: ~p\n", [Scope]),
	    throw(assertion_failed);
       true ->
	    true
    end;
assert([Cond,Message],[Expr|_],Line,Scope) ->
    if not Cond ->
	    Filename = maps:get(filename, Scope, "unknown"),
	    io:format("~sERROR: Assertion '~p' ~p, failed in file ~s, line ~p\n", 
		      [?OUTPUT_PREFIX,Expr,Message,Filename,Line]),
	    ?dbg("scope: ~p\n", [Scope]),
	    throw(assertion_failed);
       true ->
	    true
    end.    

%% FIXME: use this
%% color props [{c,Color}, {alpha,Alpha}] to
%% {R,G,B,A} range 0..1
color(Props) ->
    A0 = proplists:get_value(alpha, Props, undef),
    C0 = proplists:get_value(c, Props, undef),
    case C0 of
	undef -> make_color([0.0,0.0,0.0], A0);
	Color when is_list(Color) -> make_color(Color,A0);
	<<"#",R,G,B>> -> %% #rgb
	    R4 = list_to_integer([R], 16),
	    G4 = list_to_integer([G], 16),
	    B4 = list_to_integer([B], 16),
	    make_color([R4/16,G4/16,B4/16], A0);
	<<"#",R,G,B,A>> -> %% #rgba
	    R4 = list_to_integer([R], 16),
	    G4 = list_to_integer([G], 16),
	    B4 = list_to_integer([B], 16),
	    A4 = list_to_integer([A], 16),
	    make_color([R4/16,G4/16,B4/16,A4/16], A0);
	<<"#",R1,R2,G1,G2,B1,B2>> -> %% #rrggbb
	    R8 = list_to_integer([R1,R2], 16),
	    G8 = list_to_integer([G1,G2], 16),
	    B8 = list_to_integer([B1,B2], 16),
	    make_color([R8/255,G8/255,B8/255], A0);
	<<"#",R1,R2,G1,G2,B1,B2,A1,A2>> -> %% #rrggbb
	    R8 = list_to_integer([R1,R2], 16),
	    G8 = list_to_integer([G1,G2], 16),
	    B8 = list_to_integer([B1,B2], 16),
	    A8 = list_to_integer([A1,A2], 16),
	    make_color([R8/255,G8/255,B8/255,A8/255], A0);
	ColorName when is_binary(ColorName); is_atom(ColorName) ->
	    {R,G,B} = scad_color:from_name(ColorName),
	    make_color([R,G,B], A0)
    end.

make_color(Color, undef) -> Color;
make_color([R,G,B], A)   -> [R,G,B,A];
make_color([R,G,B,_], A) -> [R,G,B,A].

sequence(Start, Stop, Step) when is_number(Start), is_number(Stop), 
				 is_number(Step),
				 Start =< Stop, Step > 0 ->
    map_sequence(Start, Stop, Step, fun(X) -> X end);
sequence(_, _, _) ->
    [].

map_sequence(Start, Stop, Step, Fun) ->
    lists:reverse(fold_sequence(Start, Stop, Step, fun(X,Acc) -> [Fun(X)|Acc] end, [])).

fold_sequence(Start, Stop, Step, Fun, Acc) 
  when is_function(Fun, 2),
       is_number(Start), is_number(Stop), 
       is_number(Step),
       Start =< Stop, Step > 0 ->
    fold_sequence_(Start, Stop, Step, Fun, Acc);
fold_sequence(_, _, _, _Fun, Acc) ->
    Acc.

fold_sequence_(Pos, End, Step, Fun, Acc) when Pos =< End ->
    Acc1 = Fun(Pos, Acc),
    fold_sequence_(Pos+Step, End, Step, Fun, Acc1);
fold_sequence_(_, _, _, _Fun, Acc) ->
    Acc.


-ifdef(not_used).
arg_list([{Var,Expr}|Args],[_|Order],Scope) ->
    Val = expr(Expr, Scope),
    [{Var,Val}|arg_list(Args, Order, Scope)];
arg_list([Arg|Args], [Var|Order], Scope) ->
    Val = expr(Arg, Scope),
    [{Var,Val}|arg_list(Args, Order, Scope)];
arg_list([], [Var=[$$|_]|Order], Scope) -> 
    case maps:get(Var, Scope, undef) of
	undef -> arg_list([], Order, Scope);
	Val -> [{Var,Val}|arg_list([], Order, Scope)]
    end;
arg_list([], [_Var|Order], Scope) ->
    arg_list([], Order, Scope);
arg_list([], [], _Scope) -> 
    [];
arg_list(Rest, [], _Scope) -> 
    [{rest,Rest}].
-endif.

%% v[i]: i rounded down; outside the vector (or not a vector) undef; a
%% string gives its character
index(Vec,Ind) when is_list(Vec), is_number(Ind) ->
    I = floor(Ind),
    if I >= 0, I < length(Vec) -> lists:nth(I+1, Vec);
       true -> undef
    end;
index(Str,Ind) when is_binary(Str), is_number(Ind) ->
    I = floor(Ind),
    case unicode:characters_to_list(Str) of
	Cs when is_list(Cs), I >= 0, I < length(Cs) -> <<(lists:nth(I+1, Cs))/utf8>>;
	_ -> undef
    end;
index(_, _) -> undef.

-spec rad2deg(number()) -> number().
rad2deg(Rad) ->
    Rad * 180 / math:pi().

-spec deg2rad(number()) -> number().
deg2rad(Deg) ->
    Deg * math:pi() / 180.	

-spec bool(any()) -> boolean().
bool(false) -> false;
bool(Num) when is_number(Num) -> not (Num == 0);
bool(<<>>) -> false;  %% empty string
bool([]) -> false;    %% empty vec
bool(undef) -> false;
bool(X) when not is_tuple(X) -> true.

eq(A, B) -> A == B.
neq(A, B) -> A =/= B.
gt(A, B) -> A > B.
gte(A, B) -> A >= B.
lt(A, B) -> A < B.
lte(A, B) -> A =< B.

-spec add(number()|vector(), number()|vector()) -> number()|vector().
add(A,B) when is_number(A), is_number(B) -> A + B;
add([A|As],[B|Bs]) -> [add(A,B)|add(As,Bs)];
add([], _) -> [];
add(_, []) -> [];
add(_, _) -> undef.

-spec subtract(number()|vector(), number()|vector()) -> number()|vector().
subtract(A,B) when is_number(A), is_number(B) -> A - B;
subtract([A|As],[B|Bs]) -> [subtract(A,B)|subtract(As,Bs)];
subtract([], _) -> [];
subtract(_, []) -> [];
subtract(_, _) -> undef.  %% undef, a number and a vector

-spec negate(number()|vector()) -> number()|vector().
negate(A) when is_number(A) -> -A;
negate([A|As]) -> [negate(A)|negate(As)];
negate([]) -> [];
negate(_) -> undef.

multiply(A,B) when is_number(A), is_number(B) -> A * B;
multiply(A,Bs) when is_number(A), is_list(Bs) -> scale_(A, Bs);
multiply(As,B) when is_list(As), is_number(B) -> scale_(B, As);
multiply(As,Bs) when is_list(As), is_number(hd(As)),
		     is_list(Bs), is_number(hd(Bs)) ->
    dot_(As, Bs);
multiply(As,Bs) when is_list(As), is_list(hd(As)),
		     is_list(Bs), is_number(hd(Bs)) ->
    Cs = matmul_(As, [Bs]),
    [C || [C] <- Cs];
multiply(As,Bs) when is_list(As), is_number(hd(As)),
		is_list(Bs), is_list(hd(Bs)) ->
    matmul_([As], transpose(Bs));
multiply(As,Bs) when is_list(As), is_list(hd(As)),
		     is_list(Bs), is_list(hd(Bs)) ->
    matmul_(As, transpose(Bs)).

%% % is fmod (the sign of A), x % 0 is undef (nan in OpenSCAD)
reminder(A,B) when is_integer(A), is_integer(B), B =/= 0 -> A rem B;
reminder(A,B) when is_number(A), is_number(B), B /= 0 -> math:fmod(A,B);
reminder(_,_) -> undef.

divide(A,B) when is_integer(A), is_integer(B), B =/= 0 ->
    if A rem B  =:= 0 -> A div B;
       true -> A / B
    end;
divide(A,B) when is_number(A), is_number(B), B /= 0 -> A / B;
divide(A,Bs) when is_number(A), is_list(Bs) -> iscale_(A, Bs);
divide(As,B) when is_list(As), is_number(B), B /= 0 -> scale_(1/B, As);
divide(_,_) -> undef.  %% undef, division by zero (inf/nan in OpenSCAD)

scale(A, B) when is_number(A), is_number(B) -> 
    A * B;
scale(A,Bs) when is_number(A), is_list(Bs) -> 
    scale_(A, Bs);
scale(As,B) when is_list(As), is_number(B)  -> 
    scale_(B, As).

scale_(A, [B|Bs]) when is_number(B) -> [A*B|scale_(A, Bs)];
scale_(A, [B|Bs]) when is_list(B) -> [scale_(A,B)|scale_(A,Bs)];
scale_(_A, []) -> [].

iscale_(A, [B|Bs]) when is_number(B) -> [A/B|iscale_(A, Bs)];
iscale_(A, [B|Bs]) when is_list(B) -> [iscale_(A,B)|iscale_(A,Bs)];
iscale_(_A, []) -> [].

dot_([A|As], [B|Bs]) when is_number(A), is_number(B) ->
    A*B + dot_(As, Bs);
dot_([], []) -> 0.


%% 2D: a number, as OpenSCAD (the z of the 3D cross product)
cross([A1,A2], [B1,B2]) ->
    A1*B2 - A2*B1;
cross([A1,A2,A3], [B1,B2,B3]) ->
    [A2*B3 - A3*B2, A3*B1 - A1*B3, A1*B2 - A2*B1].

lookup(K, [[K1,V1]|_]) when K =< K1 -> V1;
lookup(K, [[K1,V1]|KVs]) -> lookup_(K, K1, V1, KVs).
    
lookup_(K, _K0, _V0, [[K1,V1]]) when K > K1 -> V1;
lookup_(K,  K0, V0, [[K1,V1]|_]) when K =< K1 ->
    Kd = K1 - K0,
    Vd = V1 - V0,
    V0 + Vd * (K - K0) / Kd;
lookup_(K, _K0, _V0, [[K1,V1]|KVs]) when K > K1 ->
    lookup_(K, K1, V1, KVs).

%%matmul(As,Bs) when is_list(As), is_list(hd(As)),
%%		   is_list(Bs), is_list(hd(Bs)) ->
%%    matmul_(As, transpose(Bs)).

matmul_([A|As], Bs) when is_list(A) ->
    [ [dot_(A, B) || B <- Bs] | matmul_(As, Bs)];
matmul_([], _) -> [].

transpose([A|As]) when is_list(A) ->
    [ [lists:nth(N, V) || V <- [A|As]] || N <- lists:seq(1,length(A))].


get_function(Name, Bound) ->
    Funcs = maps:get(functions, Bound),
    maps:get(Name, Funcs, undefined).
set_function(Name, Func, Bound=#{functions:=Funcs}) ->
    Bound#{functions => maps:put(Name, Func, Funcs)}.
    
get_module(Name, Bound) ->
    Mods = maps:get(modules, Bound),
    maps:get(Name, Mods, undefined).
set_module(Name, Mod, Bound=#{modules:=Mods}) ->
    Bound#{modules => maps:put(Name, Mod, Mods)}.


default_scope() ->
    #{
      functions => builtin_functions(),
      modules   => builtin_modules(),
      filename => "unknown",
      "PI" => math:pi(),  %% check that this is constant!
      "$fa" => 12,  %% is the minimum angle for a fragment (>= 0.01)
      "$fs" => 2,   %% the minimum size of a fragment (>= 0.01)
      "$fn" => 0,  %% the number of fragments
      "$t" => 0,   %% animation steps... (fimxe)
      "$vpr" => 0, %% viewport rotation
      "$vpt" => 0, %% viewport translation
      "$vpf" => 0, %% viewport FOV
      "$vpd" => 0, %% viewport camera distance
      "$preview" => false
     }.


-define(BIFx(Name,Fun),
	Name => #func{name=Name,params=["x"],map=#{"x"=>1},expr=Fun}).
-define(BIF(Name,Params,Fun),
	Name => #func{name=Name,params=Params,expr=Fun}).
-define(BIF(Name,Params,Map,Fun),
	Name => #func{name=Name,params=Params,map=Map,expr=Fun}).

builtin_functions() ->
    #{
      "version" => #func{name="version", expr=[2024,1,24]},
      "version_num" => #func{name="version_num",expr=20240124},
      ?BIFx("cos", fun scad_eval:bif_cos/1),
      ?BIFx("sin", fun scad_eval:bif_sin/1),
      ?BIFx("tan", fun scad_eval:bif_tan/1),
      ?BIFx("acos", fun scad_eval:bif_acos/1),
      ?BIFx("asin", fun scad_eval:bif_asin/1),
      ?BIFx("atan", fun scad_eval:bif_atan/1),
      ?BIF("atan2", ["y","x"], #{ "y"=>1, "x"=>2}, fun scad_eval:bif_atan2/1),
      ?BIFx("abs", fun scad_eval:bif_abs/1),
      ?BIFx("ceil", fun scad_eval:bif_ceil/1),
      ?BIF("concat",?vararg, fun scad_eval:bif_concat/1),
      ?BIF("cross",["a","b"],#{"a"=>1,"b"=>2},
	   fun scad_eval:bif_cross/1),
      ?BIFx("exp", fun scad_eval:bif_exp/1),
      ?BIFx("floor", fun scad_eval:bif_floor/1),
      ?BIFx("ln", fun scad_eval:bif_ln/1),
      ?BIFx("len", fun scad_eval:bif_len/1),
      ?BIFx("log", fun scad_eval:bif_log/1),
      ?BIF("lookup",["k","kv"], #{"k"=>1, "kv"=>2},fun scad_eval:bif_lookup/1),
      ?BIF("max",?vararg, fun scad_eval:bif_max/1),
      ?BIF("min",?vararg, fun scad_eval:bif_min/1),
      ?BIF("norm",["v"],#{ "v"=>1}, fun scad_eval:bif_norm/1),
      ?BIF("pow",["x","y"],#{ "x"=>1, "y"=>2},fun scad_eval:bif_pow/1),
      ?BIF("rands",["min_value","max_value",{'=',"value_count",1},
		    {'=',"seed_value",undef}],
	   #{"min_value"=>1,"max_value"=>2, "value_count"=>3, "seed_value"=>4},
	   fun scad_eval:bif_rands/1),
      ?BIFx("round", fun scad_eval:bif_round/1),
      ?BIFx("sign",  fun scad_eval:bif_sign/1),
      ?BIFx("sqrt",  fun scad_eval:bif_sqrt/1),
      ?BIF("dxf_dim",["file","name","layer","origin","scale"],
	   #{"file"=>1,"name"=>2,"layer"=>3,"origin"=>4,"scale"=>5},
	   fun scad_eval:bif_dxf_dim/2),
      ?BIF("dxf_cross",["file","layer","origin","scale"],
	   #{"file"=>1,"layer"=>2,"origin"=>3,"scale"=>4},
	   fun scad_eval:bif_dxf_cross/2),
      ?BIF("parent_module",["n"], #{ "n"=>1 },
	   fun scad_eval:bif_parent_module/2),
      ?BIF("str",?vararg, fun scad_eval:bif_str/1),
      ?BIFx("chr", fun scad_eval:bif_chr/1),
      ?BIFx("ord", fun scad_eval:bif_ord/1),
      ?BIFx("is_string", fun scad_eval:bif_is_string/1),
      ?BIFx("is_list", fun scad_eval:bif_is_list/1),
      ?BIFx("is_num",  fun scad_eval:bif_is_num/1),
      ?BIFx("is_bool", fun scad_eval:bif_is_bool/1),
      ?BIFx("is_undef", fun scad_eval:bif_is_undef/1),
      ?BIFx("is_function", fun scad_eval:bif_is_function/1)
     }.

%% built in functions (must be exported)
bif_abs([X]) -> abs(X).

bif_ceil([X]) -> trunc(math:ceil(X)).
bif_concat(X) -> lists:flatten(X).
bif_cross([A,B]) -> cross(A,B).
bif_exp([X]) -> math:exp(X).
bif_floor([X]) -> trunc(math:floor(X)).
bif_ln([X]) -> math:log(X).
bif_len([X]) ->
    if is_binary(X) -> length(unicode:characters_to_list(X));
       is_list(X) -> length(X);
       true -> undef
    end.
bif_log([X]) -> math:log10(X).
bif_lookup([K,KV]) -> lookup(K,KV).
bif_max(Xs) ->
    case Xs of
	[[]] -> undef;
	[V] when is_list(V) -> lists:max(V);
	[X,Y] when is_number(X), is_number(Y) -> max(X,Y);
	[] -> undef;
	_ -> lists:max(Xs)
    end.
bif_min(Xs) ->
    case Xs of
	[[]] -> undef;
	[V] when is_list(V) -> lists:min(V);
	[X,Y] when is_number(X), is_number(Y) -> min(X,Y);
	[] -> undef;
	_ -> lists:min(Xs)
    end.
bif_norm([V]) -> norm(V).
bif_pow([X,Y]) -> math:pow(X,Y).
bif_rands(Xs) ->
    case Xs of
	[A,B,N,undef] when is_number(A), is_number(B), A =< B,
			   is_integer(N), N >= 0 ->
	    D = B-A,
	    [A+D*rand:uniform() || _ <- lists:seq(1,N)];
	[A,B,N,Seed] when is_number(A), is_number(B), A =< B,
			  is_integer(N), N >= 0, 
			  is_integer(Seed) ->
	    rand:seed(exsss,Seed),
	    D = B-A,
	    [A+D*rand:uniform() || _ <- lists:seq(1,N)]
    end.
bif_round([X]) when is_number(X) -> round(X);
bif_round([_]) -> undef.
bif_sign([X]) ->
    if X > 0 -> 1;
       X < 0 -> -1;
       true -> 0
    end.
bif_sqrt([X]) -> math:sqrt(X).

bif_parent_module([N],Scope) ->
    Ps = maps:get(parent_modules,Scope,[]),
    lists:nth(N+1, Ps).

bif_cos([X]) -> math:cos(deg2rad(X)).
bif_sin([X]) -> math:sin(deg2rad(X)).
bif_tan([X]) -> math:tan(deg2rad(X)).
bif_acos([X]) -> rad2deg(math:acos(X)).
bif_asin([X]) -> rad2deg(math:asin(X)).
bif_atan([X]) -> rad2deg(math:atan(X)).
bif_atan2([Y,X]) -> rad2deg(math:atan2(Y,X)).

%% FIXME str/chr/ord need better treatment
%% str(...): the values one after another, a string as it is, numbers
%% as OpenSCAD writes them (6 significant digits)
bif_str(Xs) when is_list(Xs) ->
    unicode:characters_to_binary([str_value(X) || X <- Xs]).

str_value(B) when is_binary(B) -> B;
str_value(X) -> str_format(X).

str_format(I) when is_integer(I) -> integer_to_list(I);
str_format(F) when is_float(F), F == trunc(F), abs(F) < 1.0e15 ->
    integer_to_list(trunc(F));
str_format(F) when is_float(F) ->
    S = lists:flatten(io_lib:format("~.6g", [F])),
    case string:split(S, "e") of
	[M, E] -> strip0(M) ++ "e" ++ E;
	[M] -> strip0(M)
    end;
str_format(B) when is_binary(B) -> [$", B, $"];
str_format(L) when is_list(L) ->
    ["[", lists:join(", ", [str_format(X) || X <- L]), "]"];
str_format(true) -> "true";
str_format(false) -> "false";
str_format(undef) -> "undef";
str_format(X) -> format_value(X).

strip0(M) ->
    case lists:member($., M) of
	true -> string:trim(string:trim(M, trailing, "0"), trailing, ".");
	false -> M
    end.

bif_chr([X]) -> [X].
bif_ord([X]) -> hd(X).

bif_is_string([X]) -> is_binary(X).
bif_is_list([X]) -> is_list(X).
bif_is_num([X]) -> is_number(X).
bif_is_bool([X]) -> is_boolean(X).
bif_is_undef([X]) -> X == undef.
bif_is_function([X]) -> is_function(X).


norm([]) -> 0;
norm(As) when is_list(As), is_number(hd(As))  ->
    math:sqrt(lists:sum([A*A || A <- As])).


-define(BIM(Name,Params,Fun),
	Name => #mod{name=Name,params=Params,stmt=Fun}).
-define(BIM(Name,Params,Map,Fun),
	Name => #mod{name=Name,params=Params,map=Map,stmt=Fun}).

builtin_modules() ->
    #{
      %% "search" => ...
      %% FIXME: add more functions (ALL)
      %% 3D objects
      ?BIM("cylinder",
	   ["h","r","r1","r2","center","d","d1","d2"],
	   %% dyn = "$fa","$fs","$fn"
	   #{"h"=>1,"r"=>2,"r1"=>3,"r2"=>4,"center"=>5,"d"=>6,"d1"=>7,"d2"=>8},
	   fun scad_eval:bim_cylinder/3),
      %% 2D
      ?BIM("text",["text","size","font","halign","valign","spacing",
		   "direction","language","script"],
	   #{"text"=>1,"size"=>2,"font"=>3,"halign"=>4,"valign"=>5,
	     "spacing"=>6,"direction"=>7,"language"=>8,"script"=>9},
	   fun scad_eval:bim_text/3),
      ?BIM("square",["size","center"], #{"size"=>1,"center"=>2},
	   fun scad_eval:bim_square/3),
      ?BIM("circle",["r","d"], #{"r"=>1,"d"=>2}, fun scad_eval:bim_circle/3),
      ?BIM("import",["file","layer","convexity","origin","scale"],
	   #{"file"=>1,"layer"=>2,"convexity"=>3,"origin"=>4,"scale"=>5},
	   fun scad_eval:bim_import/3),
      ?BIM("polygon",["points","paths","convexity"],
	   #{"points"=>1,"paths"=>2,"convexity"=>3}, fun scad_eval:bim_polygon/3),
      ?BIM("linear_extrude",["height","center","convexity","twist","slices","scale"],
	   #{"height"=>1,"center"=>2,"convexity"=>3,"twist"=>4,"slices"=>5,"scale"=>6},
	   fun scad_eval:bim_linear_extrude/3),
      ?BIM("rotate_extrude",["angle","convexity"], #{"angle"=>1,"convexity"=>2},
	   fun scad_eval:bim_rotate_extrude/3),
      ?BIM("sphere",["r","d"],
	   %% dyn = "$fa", "$fs", "$fn"],
	   #{"r"=>1,"d"=>2},
	   fun scad_eval:bim_sphere/3),
      ?BIM("cube",["size", "center"],
	   #{"size"=>1, "center"=>2},
	   fun scad_eval:bim_cube/3),
      %% Color
      ?BIM("color",["c", "alpha"], fun scad_eval:bim_color/3),
      %% Transformations
      ?BIM("translate",["v"], #{ "v" => 1 }, fun scad_eval:bim_translate/3),
      ?BIM("rotate",["a","v"], #{ "a" => 1, "v" => 2 }, fun scad_eval:bim_rotate/3),
      ?BIM("scale",["v"], #{ "v" => 1 }, fun scad_eval:bim_scale/3),
      %% Operations
      ?BIM("assert",?vararg, fun scad_eval:bim_assert/3),
      ?BIM("echo",?vararg, fun scad_eval:bim_echo/3),

      ?BIM("children", ?vararg, fun scad_eval:bim_children/3),
      ?BIM("intersection",[], fun scad_eval:bim_intersection/3),
      ?BIM("union",[], fun scad_eval:bim_union/3),
      ?BIM("difference",[], fun scad_eval:bim_difference/3),
      ?BIM("hull",[], fun scad_eval:bim_hull/3)
      %% ADD more operations/objects and transformations
     }.

%%
%% built in modules - move to various files?
%%

bim_union([], Child, Scope) ->
    Children = child(Child, Scope),
    #object{type=union, children=Children}.
    

bim_difference([], Child, Scope) ->
    Children = child(Child, Scope),
    #object {type=difference, children=Children}.

bim_hull([], Child, Scope) ->
    Children = child(Child, Scope),
    #object {type=hull, children=Children}.

bim_intersection([], Child, Scope) ->
    Children = child(Child, Scope),
    #object {type=intersection, children=Children}.

%% FIXME: display floats/strings native/better
%% assert(condition, message): a warning when false, then on
bim_assert(Args, Child, Scope) ->
    case args(Args, Scope) of
	[C | Rest] ->
	    case bool(assert_value(C)) of
		true -> ok;
		false ->
		    Msg = [format_value(assert_value(M)) || M <- Rest],
		    io:format("~sWARNING: assertion failed ~s\n", [?OUTPUT_PREFIX, Msg])
	    end;
	[] -> ok
    end,
    case Child of
	empty -> true;
	_ -> stmt(Child, Scope)
    end.

assert_value({_Name, V}) -> V;
assert_value(V) -> V.

bim_echo(Args, _Child, Scope) ->
    As = args(Args, Scope),
    ?dbg("echo: args = ~p\n", [As]),
    echo(As),
    true.

bim_children([], _Child, Scope) ->
    maps:get(children, Scope);  %% flatten? filter true?
bim_children([A], _Child, Scope) ->
    Cs = maps:get(children, Scope),
    Nth = fun(J) when is_number(J), J >= 0, J < length(Cs) -> [lists:nth(floor(J)+1, Cs)];
	     (_) -> []
	  end,
    case expr(A, Scope) of
	{range,{S,I,E}} ->
	    lists:append([Nth(J) || J <- sequence(S, E, I)]);
	Is when is_list(Is) ->
	    lists:append([Nth(J) || J <- Is]);
	I ->
	    case Nth(I) of [C] -> C; [] -> true end
    end.

bim_translate([V], Child, Scope) ->
    Children = child(Child, Scope),
    #object { type=translate, params=[{v,V}], children=Children}.

bim_scale([V], Child, Scope) ->
    Children = child(Child, Scope),
    #object { type=scale, params=[{v,V}],children=Children}.

bim_rotate([A,V], Child, Scope) ->
    Children = child(Child, Scope),
    #object{type=rotate,params=[{a,A},{v,V}],children=Children}.

bim_color([C,Alpha], Child, Scope) ->
    Children = child(Child, Scope),
    #object {type=color,params=[{c,C},{alpha,Alpha}],children=Children}.

bim_cylinder([H,R,R1,R2,Center,D,D1,D2|Dyn], Child, Scope) ->
    Children = child(Child, Scope),
    DParams = dyn(Dyn, Scope),
    HH = if H =:= undef -> 1; true -> H end,
    RR = if R =:= undef -> 1; true -> R end,  %% OpenSCAD: r = 1
    RR1 = if D1 == undef, D /= undef -> D/2;
	     D1 == undef -> if R1 == undef -> RR; true -> R1 end;
	     true -> D1/2
	  end,
    RR2 = if D2 == undef, D /= undef -> D/2;
	     D2 == undef -> if R2 == undef -> RR; true -> R2 end;
	     true -> D2/2
	  end,
    Center1 = if Center =:= undef -> false; true -> Center end,
    #object{type=cylinder,
	    params=[{h,HH},{r1,RR1},{r2,RR2},{center,Center1}|DParams],
	    children=Children
	   }.

bim_sphere([R,D|Dyn], Child, Scope) ->
    %% io:format("R=~p, D=~p, Dyn=~p\n", [R, D, Dyn]),
    Children = child(Child, Scope),
    DParams = dyn(Dyn, Scope),
    R1 = if D == undef ->
		 if R == undef -> 1; true -> R end;
	    true ->
		D/2
	 end,
    #object{type=sphere,params=[{r,R1}|DParams],children=Children}.


bim_cube([Size,Center], Child, Scope) ->
    Children = child(Child, Scope),
    Size1 = if Size =:= undef -> [1,1,1]; true -> Size end,
    Center1 = if Center =:= undef -> false; true -> Center end,
    #object{type=cube, params=[{size,Size1},{center,Center1}], 
	    children=Children}.


child(empty, _Scope) -> [];
child({block,Stmts}, Scope) -> %% scope!
    {Objs,_} = stmt_list_(Stmts, Scope),
    lists:reverse(Objs);
child(Stmt, Scope) -> 
    case stmt(Stmt, Scope) of
	{Objs,_} when is_list(Objs) -> Objs;
	{true,_} -> [];
	{Obj,_} -> [Obj]
    end.

%% $fa, $fs and $fn: given to the call, else the ones in scope
dyn(Dyn, Scope) ->
    [{Key, case proplists:get_value(Name, Dyn) of
	       undefined -> maps:get(Name, Scope, Default);
	       V -> V
	   end} || {Name, Key, Default} <- [{"$fa",'$fa',12}, {"$fs",'$fs',2},
					    {"$fn",'$fn',0}]].

%% 2D shapes and the extrusions
%% import(file): a DXF file as a polygon (its layer, or all)
bim_import([File,Layer,_Convexity,Origin,Scale|Dyn], Child, Scope) ->
    _ = child(Child, Scope),
    Path = import_path(File, Scope),
    case string:lowercase(filename:extension(Path)) of
	".dxf" ->
	    Opts = maps:from_list([{layer, Layer}, {origin, Origin},
				   {scale, if is_number(Scale) -> Scale; true -> 1 end}
				   | dyn(Dyn, Scope)]),
	    try scad_dxf:polygon(Path, Opts) of
		{Points, Paths} ->
		    #object{type=polygon, params=[{points,Points},{paths,Paths}],
			    children=[]}
	    catch
		C:R ->
		    io:format("~sWARNING: import ~s: ~p\n", [?OUTPUT_PREFIX, Path, {C,R}]),
		    true
	    end;
	Ext ->
	    io:format("~sWARNING: import ~s: ~s not supported\n",
		      [?OUTPUT_PREFIX, Path, Ext]),
	    true
    end.

%% a file name relative to the file being evaluated
import_path(File, Scope) ->
    Name = if is_binary(File) -> binary_to_list(File); true -> File end,
    case filename:pathtype(Name) of
	absolute -> Name;
	_ -> filename:join(filename:dirname(maps:get(filename, Scope, ".")), Name)
    end.

bif_dxf_dim([File,Name,Layer,Origin,Scale], Scope) ->
    N = if is_binary(Name) -> binary_to_list(Name); true -> Name end,
    scad_dxf:dim(import_path(File, Scope), N,
		 #{layer => Layer, origin => Origin,
		   scale => if is_number(Scale) -> Scale; true -> 1 end}).

bif_dxf_cross([File,Layer,Origin,Scale], Scope) ->
    scad_dxf:cross(import_path(File, Scope),
		   #{layer => Layer, origin => Origin,
		     scale => if is_number(Scale) -> Scale; true -> 1 end}).

bim_square([Size,Center|_], Child, Scope) ->
    _ = child(Child, Scope),
    Size1 = case Size of
		undef -> [1,1];
		N when is_number(N) -> [N,N];
		[X,Y|_] -> [X,Y];
		_ -> [1,1]
	    end,
    #object{type=square, params=[{size,Size1},{center,Center =:= true}],
	    children=[]}.

bim_circle([R,D|Dyn], Child, Scope) ->
    _ = child(Child, Scope),
    R1 = if is_number(D) -> D/2; is_number(R) -> R; true -> 1 end,
    #object{type=circle, params=[{r,R1}|dyn(Dyn, Scope)], children=[]}.

%% text: a 2D shape, its outlines made where it is drawn (from the font)
bim_text([Text,Size,Font,HAlign,VAlign,Spacing,Direction,_Lang,_Script|Dyn],
	 Child, Scope) ->
    _ = child(Child, Scope),
    Str = fun(V, _D) when is_binary(V) -> binary_to_list(V);
	     (V, D) -> case io_lib:char_list(V) andalso V =/= [] of
			   true -> V;
			   false -> D
		       end
	  end,
    T = case Text of
	    B when is_binary(B) -> utf8(unicode:characters_to_list(B));
	    L when is_list(L) -> case io_lib:char_list(L) of
				     true -> utf8(L);
				     false -> lists:flatten(format_value(L))
				 end;
	    undef -> "";
	    V -> lists:flatten(format_value(V))
	end,
    #object{type=text,
	    params=[{text, T},
		    {size, if is_number(Size) -> Size; true -> 10 end},
		    {font, Str(Font, "")},
		    {halign, Str(HAlign, "left")},
		    {valign, Str(VAlign, "baseline")},
		    {spacing, if is_number(Spacing) -> Spacing; true -> 1 end},
		    {direction, Str(Direction, "ltr")}
		    | dyn(Dyn, Scope)],
	    children=[]}.

%% the scanner gives a string's bytes: as UTF-8 when they are that
utf8(L) ->
    case lists:all(fun(C) -> C < 256 end, L) andalso
	unicode:characters_to_list(list_to_binary(L), utf8) of
	U when is_list(U) -> U;
	_ -> L
    end.

bim_polygon([Points,Paths|_], Child, Scope) ->
    _ = child(Child, Scope),
    #object{type=polygon, params=[{points,Points},{paths,Paths}], children=[]}.

bim_linear_extrude([H,Center,_Convexity,Twist,Slices,Scale|Dyn], Child, Scope) ->
    #object{type=linear_extrude,
	    params=[{height, if is_number(H) -> H; true -> 100 end},
		    {center, Center =:= true},
		    {twist, if is_number(Twist) -> Twist; true -> 0 end},
		    {slices, Slices},
		    {scale, if Scale =:= undef -> 1; true -> Scale end}
		   | dyn(Dyn, Scope)],
	    children=child(Child, Scope)}.

bim_rotate_extrude([Angle,_Convexity|Dyn], Child, Scope) ->
    #object{type=rotate_extrude,
	    params=[{angle, if is_number(Angle) -> Angle; true -> 360 end}
		   | dyn(Dyn, Scope)],
	    children=child(Child, Scope)}.


