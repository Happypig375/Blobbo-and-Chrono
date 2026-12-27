using System.Collections.Generic;
using System.Numerics;
using Box2D.NET;

namespace Box2DProbe;

// Nu's World applies game unit conversions and contact tracking that would skew a solver comparison.
internal sealed class Simulation : ISimulation
{
    private readonly B2WorldId world;
    private readonly List<B2BodyId> balls = [];

    public Simulation ()
    {
        var worldDef = B2Types.b2DefaultWorldDef ();
        worldDef.gravity = new B2Vec2 (0f, -10f);
        worldDef.enableSleep = false;
        world = B2Worlds.b2CreateWorld (in worldDef);

        var floorDef = B2Types.b2DefaultBodyDef ();
        floorDef.position = new B2Vec2 (0f, -0.5f);
        var floor = B2Bodies.b2CreateBody (world, in floorDef);
        var shapeDef = B2Types.b2DefaultShapeDef ();
        var box = B2Geometries.b2MakeBox (1000f, 0.5f);
        B2Shapes.b2CreatePolygonShape (floor, in shapeDef, in box);
    }

    public int AddBall (Vector2 position, float radius)
    {
        var bodyDef = B2Types.b2DefaultBodyDef ();
        bodyDef.type = B2BodyType.b2_dynamicBody;
        bodyDef.position = new B2Vec2 (position.X, position.Y);
        bodyDef.linearDamping = 0.22f;
        var body = B2Bodies.b2CreateBody (world, in bodyDef);

        var shapeDef = B2Types.b2DefaultShapeDef ();
        shapeDef.material.friction = 0.3f;
        shapeDef.material.restitution = 0.1f;
        shapeDef.filter.groupIndex = -1;
        var circle = new B2Circle (default, radius);
        B2Shapes.b2CreateCircleShape (body, in shapeDef, in circle);
        balls.Add (body);
        return balls.Count - 1;
    }

    public void Spring (int first, int second, float length)
    {
        var jointDef = B2Joints.b2DefaultDistanceJointDef ();
        jointDef.@base.bodyIdA = balls[first];
        jointDef.@base.bodyIdB = balls[second];
        jointDef.length = length;
        jointDef.enableSpring = true;
        jointDef.hertz = 7f;
        jointDef.dampingRatio = 0.78f;
        B2Joints.b2CreateDistanceJoint (world, in jointDef);
    }

    public void SetVelocity (int index, Vector2 velocity) =>
        B2Bodies.b2Body_SetLinearVelocity (balls[index], new B2Vec2 (velocity.X, velocity.Y));

    public Vector2 Position (int index)
    {
        var position = B2Bodies.b2Body_GetPosition (balls[index]);
        return new Vector2 (position.X, position.Y);
    }

    public void Step () => B2Worlds.b2World_Step (world, 1f / 60f, 4);

    public void Dispose () => B2Worlds.b2DestroyWorld (world);
}
