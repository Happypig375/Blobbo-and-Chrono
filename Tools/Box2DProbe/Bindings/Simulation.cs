using System.Collections.Generic;
using System.Numerics;
using static Box2D.NET.Bindings.B2;

namespace Box2DProbe;

// Nu's current 2D backend uses the managed port, so this probe owns the native world directly.
internal sealed unsafe class Simulation : ISimulation
{
    private WorldId world;
    private readonly List<BodyId> balls = [];

    public Simulation ()
    {
        var worldDef = DefaultWorldDef ();
        worldDef.gravity = new Vec2 { y = -10f };
        worldDef.enableSleep = false;
        world = CreateWorld (&worldDef);

        var floorDef = DefaultBodyDef ();
        floorDef.position = new Vec2 { y = -0.5f };
        var floor = CreateBody (world, &floorDef);
        var shapeDef = DefaultShapeDef ();
        var box = MakeBox (1000f, 0.5f);
        CreatePolygonShape (floor, &shapeDef, &box);
    }

    public int AddBall (Vector2 position, float radius)
    {
        var bodyDef = DefaultBodyDef ();
        bodyDef.type = BodyType.dynamicBody;
        bodyDef.position = new Vec2 { x = position.X, y = position.Y };
        bodyDef.linearDamping = 0.22f;
        var body = CreateBody (world, &bodyDef);

        var shapeDef = DefaultShapeDef ();
        shapeDef.material.friction = 0.3f;
        shapeDef.material.restitution = 0.1f;
        shapeDef.filter.groupIndex = -1;
        var circle = new Circle { radius = radius };
        CreateCircleShape (body, &shapeDef, &circle);
        balls.Add (body);
        return balls.Count - 1;
    }

    public void Spring (int first, int second, float length)
    {
        var jointDef = DefaultDistanceJointDef ();
        jointDef.bodyIdA = balls[first];
        jointDef.bodyIdB = balls[second];
        jointDef.length = length;
        jointDef.enableSpring = true;
        jointDef.hertz = 7f;
        jointDef.dampingRatio = 0.78f;
        CreateDistanceJoint (world, &jointDef);
    }

    public void SetVelocity (int index, Vector2 velocity) =>
        BodySetLinearVelocity (balls[index], new Vec2 { x = velocity.X, y = velocity.Y });

    public Vector2 Position (int index)
    {
        var position = BodyGetPosition (balls[index]);
        return new Vector2 (position.x, position.y);
    }

    public void Step () => WorldStep (world, 1f / 60f, 4);

    public void Dispose ()
    {
        if (world.index1 == 0) return;
        DestroyWorld (world);
        world = default;
    }
}
