%%% @author Tony Rogvall <tony@rogvall.se>
%%% @copyright (C) 2026, Tony Rogvall
%%% @doc
%%%    DXF for OpenSCAD: import() of a layer as a polygon (points and
%%%    paths), dxf_dim() and dxf_cross().
%%%
%%%    The entities read: LINE, ARC, CIRCLE, LWPOLYLINE (bulges too),
%%%    POLYLINE with VERTEX, ELLIPSE, SPLINE (through its fit points, or
%%%    its control points), DIMENSION (for dxf_dim).  Curves are cut in
%%%    segments as OpenSCAD cuts circles ($fn, $fa, $fs).  The segments
%%%    are joined end to end into paths; an open path is closed by the
%%%    polygon, as OpenSCAD does.  INSERT draws a BLOCK (moved, scaled,
%%%    turned; what is on layer 0 in it is on the INSERT's layer).  A
%%%    point is (P - origin) * scale.
%%% @end
%%% Created : 26 Dec 2026 by Tony Rogvall <tony@rogvall.se>

-module(scad_dxf).

-export([polygon/2, dim/3, cross/2, entities/1, read/1]).

-define(SNAP, 1.0e6).     %% endpoints equal at 1/SNAP

%% Opts: layer (undef: all), origin [X,Y], scale, '$fn' '$fa' '$fs'
%% -> {Points [[X,Y]], Paths [[Index]]} (0 based)
polygon(File, Opts) ->
    #{entities := Es0, blocks := Blocks} = read(File),
    Placed = expand(Es0, Blocks, fun(P) -> P end, <<"0">>, 0),
    Layer = maps:get(layer, Opts, undef),
    Frag = fun(R) -> fragments(R, Opts) end,
    Xf = xform(Opts),
    Segs = [{M(A), M(B)} || {E, M} <- Placed, on_layer(E, Layer), {A, B} <- segments(E, Frag)],
    Paths = join([{Xf(A), Xf(B)} || {A, B} <- Segs, not same(A, B)]),
    {Points, Ix, _} =
        lists:foldl(fun(Path, {Ps, Is, K}) ->
                            N = length(Path),
                            {lists:reverse([[X, Y] || {X, Y} <- Path], Ps),
                             [lists:seq(K, K + N - 1) | Is], K + N}
                    end, {[], [], 0}, Paths),
    {lists:reverse(Points), lists:reverse(Ix)}.

%% the value of the dimension named Name (as OpenSCAD's dxf_dim)
dim(File, Name, Opts) ->
    Ds = [E || E = {'DIMENSION', _} <- layer(entities(File), maps:get(layer, Opts, undef)),
               str(E, 1) =:= Name],
    case Ds of
        [] -> undef;
        [D | _] -> dim_value(D) * maps:get(scale, Opts, 1)
    end.

dim_value(D) ->
    P = fun(I) -> {num(D, 10 + I, 0.0), num(D, 20 + I, 0.0)} end,
    Type = trunc(num(D, 70, 0)),
    case Type band 7 of
        0 ->                                    % rotated, horizontal, vertical
            {X, Y} = sub(P(4), P(3)),
            A = num(D, 50, 0.0) * math:pi() / 180,
            abs(X * math:cos(A) + Y * math:sin(A));
        1 ->                                    % aligned
            len(sub(P(4), P(3)));
        2 ->                                    % angular
            {X1, Y1} = sub(P(0), P(5)),
            {X2, Y2} = sub(P(4), P(3)),
            abs(math:atan2(X1, Y1) - math:atan2(X2, Y2)) * 180 / math:pi();
        T when T =:= 3; T =:= 4 ->             % diameter, radius
            len(sub(P(5), P(0)));
        6 ->                                    % ordinate
            {X, Y} = P(3),
            case Type band 64 of 0 -> Y; _ -> X end;
        _ -> undef
    end.

%% the crossing of the first two lines of the layer (dxf_cross)
cross(File, Opts) ->
    Xf = xform(Opts),
    case [{Xf(point(E, 10)), Xf(point(E, 11))}
          || E = {'LINE', _} <- layer(entities(File), maps:get(layer, Opts, undef))] of
        [{A, B}, {C, D} | _] ->
            {DX1, DY1} = sub(B, A), {DX2, DY2} = sub(D, C),
            Den = DX1 * DY2 - DY1 * DX2,
            case abs(Den) < 1.0e-12 of
                true -> undef;
                false ->
                    {AX, AY} = A, {CX, CY} = C,
                    T = ((CX - AX) * DY2 - (CY - AY) * DX2) / Den,
                    [AX + T * DX1, AY + T * DY1]
            end;
        _ -> undef
    end.

%% ---------------------------------------------------------------------
%% the file: [{Type, [{Code, Value}]}] of the ENTITIES section (read
%% once per file and change)
%% ---------------------------------------------------------------------

entities(File) -> maps:get(entities, read(File)).

read(File) ->
    Key = {?MODULE, File},
    Mtime = filelib:last_modified(File),
    case get(Key) of
        {Mtime, D} -> D;
        _ ->
            {ok, Bin} = file:read_file(File),
            Pairs = pairs(binary:split(Bin, [<<"\r\n">>, <<"\n">>, <<"\r">>], [global])),
            D = #{entities => join_poly(section(<<"ENTITIES">>, Pairs)),
                  blocks => blocks(join_poly(section(<<"BLOCKS">>, Pairs)))},
            put(Key, {Mtime, D}),
            D
    end.

%% BLOCK (name 2, base 10 20), its entities, ENDBLK
blocks([{'BLOCK', Cs} | Es]) ->
    {Body, Rest} = lists:splitwith(fun({T, _}) -> T =/= 'ENDBLK' end, Es),
    Rest1 = case Rest of [_ | R] -> R; [] -> [] end,
    B = #{base => {num({x, Cs}, 10, 0.0), num({x, Cs}, 20, 0.0)}, entities => Body},
    maps:put(proplists:get_value(2, Cs), B, blocks(Rest1));
blocks([_ | Es]) -> blocks(Es);
blocks([]) -> #{}.

%% the entities with where they are: [{Entity, PointFun}], INSERTs
%% replaced by their block (at most 16 deep)
expand(Es, Blocks, M, Layer, Depth) ->
    lists:append([place(E, Blocks, M, Layer, Depth) || E <- Es]).

place(E = {'INSERT', Cs}, Blocks, M, Layer, Depth) when Depth < 16 ->
    case maps:find(proplists:get_value(2, Cs), Blocks) of
        {ok, #{base := {BX, BY}, entities := Body}} ->
            {IX, IY} = point(E, 10),
            SX = num(E, 41, 1.0), SY = num(E, 42, 1.0),
            A = num(E, 50, 0.0) * math:pi() / 180,
            Ins = fun({X, Y}) ->
                          {X1, Y1} = {(X - BX) * SX, (Y - BY) * SY},
                          M({IX + X1 * math:cos(A) - Y1 * math:sin(A),
                             IY + X1 * math:sin(A) + Y1 * math:cos(A)})
                  end,
            expand(Body, Blocks, Ins, layer_of(E, Layer), Depth + 1);
        error -> []
    end;
place({'INSERT', _}, _Blocks, _M, _Layer, _Depth) -> [];
place({T, Cs}, _Blocks, M, Layer, _Depth) ->
    %% layer 0 in a block: the INSERT's
    [{{T, [{8, layer_of({T, Cs}, Layer)} | proplists:delete(8, Cs)]}, M}];
place(_, _, _, _, _) -> [].

layer_of({_, Cs}, Outer) ->
    case proplists:get_value(8, Cs) of
        <<"0">> -> Outer;
        undefined -> Outer;
        L -> L
    end.

on_layer(_E, undef) -> true;
on_layer(_E, "") -> true;
on_layer({_, Cs}, L) -> proplists:get_value(8, Cs) =:= iolist_to_binary(L).

pairs([C, V | T]) ->
    case string:to_integer(string:trim(C)) of
        {N, _} when is_integer(N) -> [{N, string:trim(V)} | pairs(T)];
        _ -> pairs([V | T])
    end;
pairs(_) -> [].

section(Name, Pairs) ->
    {_, Rest} = lists:splitwith(fun(P) -> P =/= {2, Name} end, Pairs),
    case Rest of
        [] -> [];
        [_ | Ps] -> entities_(Ps)
    end.

entities_([{0, <<"ENDSEC">>} | _]) -> [];
entities_([{0, Type} | Ps]) ->
    {Codes, Rest} = lists:splitwith(fun({C, _}) -> C =/= 0 end, Ps),
    [{binary_to_atom(Type), [{C, value(C, V)} || {C, V} <- Codes]} | entities_(Rest)];
entities_([_ | Ps]) -> entities_(Ps);
entities_([]) -> [].

%% numbers for the numeric group codes
value(C, V) when C >= 10, C =< 59; C >= 70, C =< 79; C >= 210, C =< 239 ->
    case string:to_float(V) of
        {F, _} when is_float(F) -> F;
        _ -> case string:to_integer(V) of
                 {I, _} when is_integer(I) -> I;
                 _ -> V
             end
    end;
value(_, V) -> V.

layer(Es, undef) -> Es;
layer(Es, "") -> Es;
layer(Es, L) ->
    LB = iolist_to_binary(L),
    [E || E = {_, Cs} <- Es, proplists:get_value(8, Cs) =:= LB].

num({_, Cs}, C, D) ->
    case proplists:get_value(C, Cs) of
        N when is_number(N) -> float(N);
        _ -> D
    end.

str({_, Cs}, C) ->
    case proplists:get_value(C, Cs) of
        B when is_binary(B) -> binary_to_list(B);
        _ -> undefined
    end.

point(E, C) -> {num(E, C, 0.0), num(E, C + 10, 0.0)}.

%% ---------------------------------------------------------------------
%% entities as segments [{P1, P2}]
%% ---------------------------------------------------------------------

segments(E = {'LINE', _}, _Frag) ->
    [{point(E, 10), point(E, 11)}];
segments(E = {'CIRCLE', _}, Frag) ->
    R = num(E, 40, 0.0),
    chain(arc(point(E, 10), R, 0.0, 360.0, Frag), true);
segments(E = {'ARC', _}, Frag) ->
    A0 = num(E, 50, 0.0), A1 = num(E, 51, 360.0),
    A1n = case A1 =< A0 of true -> A1 + 360.0; false -> A1 end,
    chain(arc(point(E, 10), num(E, 40, 0.0), A0, A1n, Frag), false);
segments(E = {'ELLIPSE', Cs}, Frag) ->
    {CX, CY} = point(E, 10),
    {MX, MY} = point(E, 11),
    Ratio = num(E, 40, 1.0),
    T0 = num(E, 41, 0.0), T1a = num(E, 42, 2 * math:pi()),
    T1 = case T1a =< T0 of true -> T1a + 2 * math:pi(); false -> T1a end,
    N = max(3, ceil(Frag(math:sqrt(MX * MX + MY * MY)) * (T1 - T0) / (2 * math:pi()))),
    Ps = [begin
              T = T0 + (T1 - T0) * I / N,
              {CX + MX * math:cos(T) - Ratio * MY * math:sin(T),
               CY + MY * math:cos(T) + Ratio * MX * math:sin(T)}
          end || I <- lists:seq(0, N)],
    _ = Cs,
    chain(Ps, false);
segments({'LWPOLYLINE', Cs}, Frag) ->
    Closed = flag(Cs, 70) band 1 =/= 0,
    Vs = lwvertices(Cs),
    polyline(Vs, Closed, Frag);
segments({'SPLINE', Cs}, _Frag) ->
    Fit = xy(Cs, 11, 21),
    Ctrl = xy(Cs, 10, 20),
    Ps = case Fit of [] -> Ctrl; _ -> Fit end,
    chain(Ps, flag(Cs, 70) band 1 =/= 0);
segments(_, _) -> [].

%% POLYLINE, VERTEX ..., SEQEND: one LWPOLYLINE (layer and flags of
%% the POLYLINE, the vertices' points and bulges)
join_poly([{'POLYLINE', Cs} | Es]) ->
    {Vs, Rest} = lists:splitwith(fun({T, _}) -> T =:= 'VERTEX' end, Es),
    Rest1 = case Rest of [{'SEQEND', _} | R] -> R; _ -> Rest end,
    Vcs = lists:append([[{C, V} || {C, V} <- VC, C =:= 10 orelse C =:= 20 orelse C =:= 42]
                        || {'VERTEX', VC} <- Vs]),
    Head = [{C, V} || {C, V} <- Cs, C =:= 8 orelse C =:= 70],
    [{'LWPOLYLINE', Head ++ Vcs} | join_poly(Rest1)];
join_poly([E | Es]) -> [E | join_poly(Es)];
join_poly([]) -> [].

%% LWPOLYLINE: a vertex is 10, 20 and maybe 42 (bulge) after them
lwvertices(Cs) -> lwvertices(Cs, []).
lwvertices([{10, X}, {20, Y} | T], Acc) ->
    {B, T1} = bulge(T),
    lwvertices(T1, [{{float(X), float(Y)}, B} | Acc]);
lwvertices([_ | T], Acc) -> lwvertices(T, Acc);
lwvertices([], Acc) -> lists:reverse(Acc).

bulge(T) ->
    {Before, After} = lists:splitwith(fun({C, _}) -> C =/= 10 andalso C =/= 42 end, T),
    case After of
        [{42, B} | Rest] -> {float(B), Before ++ Rest};
        _ -> {0.0, T}
    end.

%% vertices with bulges (tan of a quarter of the arc's angle, to the next)
polyline([], _Closed, _Frag) -> [];
polyline(Vs, Closed, Frag) ->
    Pairs = lists:zip(Vs, tl(Vs) ++ [hd(Vs)]),
    Use = case Closed of true -> Pairs; false -> lists:droplast(Pairs) end,
    lists:append([bulge_seg(P1, P2, B, Frag) || {{P1, B}, {P2, _}} <- Use]).

bulge_seg(P1, P2, B, _Frag) when abs(B) < 1.0e-9 -> [{P1, P2}];
bulge_seg(P1 = {X1, Y1}, P2 = {X2, Y2}, B, Frag) ->
    Theta = 4 * math:atan(B),                   % the arc's angle, signed
    D = len(sub(P2, P1)),
    R = D / (2 * math:sin(abs(Theta) / 2)),
    %% centre: from the chord's middle, perpendicular
    {MX, MY} = {(X1 + X2) / 2, (Y1 + Y2) / 2},
    H = R * math:cos(Theta / 2) * sign(B),
    {UX, UY} = {(X2 - X1) / D, (Y2 - Y1) / D},
    C = {MX - UY * H, MY + UX * H},
    A0 = ang(C, P1),
    N = max(1, ceil(Frag(R) * abs(Theta) / (2 * math:pi()))),
    Ps = [P1 | [on_arc(C, R, A0 + Theta * I / N) || I <- lists:seq(1, N - 1)]] ++ [P2],
    chain(Ps, false).

sign(X) when X < 0 -> -1.0;
sign(_) -> 1.0.

ang({CX, CY}, {X, Y}) -> math:atan2(Y - CY, X - CX).
on_arc({CX, CY}, R, A) -> {CX + R * math:cos(A), CY + R * math:sin(A)}.

xy(Cs, CX, CY) ->
    Xs = [X || {C, X} <- Cs, C =:= CX],
    Ys = [Y || {C, Y} <- Cs, C =:= CY],
    [{float(X), float(Y)} || {X, Y} <- lists:zip(Xs, lists:sublist(Ys, length(Xs)))].

flag(Cs, C) ->
    case proplists:get_value(C, Cs) of
        N when is_number(N) -> trunc(N);
        _ -> 0
    end.

%% points on an arc, degrees A0..A1, as many as a circle of R gets
arc(C, R, A0, A1, Frag) ->
    N = max(1, ceil(Frag(R) * (A1 - A0) / 360)),
    [on_arc(C, R, (A0 + (A1 - A0) * I / N) * math:pi() / 180) || I <- lists:seq(0, N)].

chain(Ps, Closed) ->
    Segs = lists:zip(lists:droplast(Ps), tl(Ps)),
    case {Closed, Ps} of
        {true, [First | _]} -> Segs ++ [{lists:last(Ps), First}];
        _ -> Segs
    end.

%% ---------------------------------------------------------------------
%% segments joined into closed paths
%% ---------------------------------------------------------------------

join(Segs) ->
    Ix = lists:zip(lists:seq(1, length(Segs)), Segs),
    ByEnd = lists:foldl(fun({I, {A, B}}, M) ->
                                M1 = maps:update_with(key(A), fun(L) -> [I | L] end, [I], M),
                                maps:update_with(key(B), fun(L) -> [I | L] end, [I], M1)
                        end, #{}, Ix),
    paths(Ix, maps:from_list(Ix), ByEnd, #{}, []).

paths([], _Segs, _ByEnd, _Used, Acc) -> lists:reverse(Acc);
paths([{I, _} | T], Segs, ByEnd, Used, Acc) when is_map_key(I, Used) ->
    paths(T, Segs, ByEnd, Used, Acc);
paths([{I, {A, B}} | T], Segs, ByEnd, Used, Acc) ->
    {Path, Used1, Closed} = follow(B, key(A), [B, A], Segs, ByEnd, Used#{I => true}),
    case Closed of
        true -> paths(T, Segs, ByEnd, Used1, [lists:reverse(tl(Path)) | Acc]);
        false ->
            %% open: on from the other end too, the polygon closes it
            {Back, Used2, _} = follow(A, none, [A], Segs, ByEnd, Used1),
            Open = lists:droplast(Back) ++ lists:reverse(Path),
            paths(T, Segs, ByEnd, Used2, [Open | Acc])
    end.

%% from point P on, to the start (StartKey): closed
follow(P, StartKey, Path, Segs, ByEnd, Used) ->
    case key(P) =:= StartKey of
        true -> {Path, Used, true};
        false ->
            case [J || J <- maps:get(key(P), ByEnd, []), not is_map_key(J, Used)] of
                [] -> {Path, Used, false};
                [J | _] ->
                    {A, B} = maps:get(J, Segs),
                    Next = case key(A) =:= key(P) of true -> B; false -> A end,
                    follow(Next, StartKey, [Next | Path], Segs, ByEnd, Used#{J => true})
            end
    end.

key({X, Y}) -> {round(X * ?SNAP), round(Y * ?SNAP)}.
same(A, B) -> key(A) =:= key(B).

%% ---------------------------------------------------------------------

xform(Opts) ->
    {OX, OY} = case maps:get(origin, Opts, undef) of
                   [X, Y | _] when is_number(X), is_number(Y) -> {float(X), float(Y)};
                   _ -> {0.0, 0.0}
               end,
    S = case maps:get(scale, Opts, 1) of
            N when is_number(N) -> float(N);
            _ -> 1.0
        end,
    fun({X, Y}) -> {(X - OX) * S, (Y - OY) * S} end.

%% as OpenSCAD (and glp_scad) cut a circle of radius R
fragments(R, Opts) ->
    Fn = maps:get('$fn', Opts, 0),
    Fs = maps:get('$fs', Opts, 2),
    Fa = maps:get('$fa', Opts, 12),
    if R < 1.0e-6 -> 3;
       is_number(Fn), Fn > 0 -> max(3, trunc(Fn));
       true -> trunc(ceil(max(min(360.0 / Fa, R * 2 * math:pi() / Fs), 5.0)))
    end.

sub({A, B}, {C, D}) -> {A - C, B - D}.
len({X, Y}) -> math:sqrt(X * X + Y * Y).
