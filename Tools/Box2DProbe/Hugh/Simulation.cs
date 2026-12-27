using System.Collections.Generic;
using System.Numerics;
using Box2D;

namespace Box2DProbe;

// Nu uses Box2D.NET internally, so only the native binding can exercise its own loading and stepping costs.
internal sealed class Simulation : ISimulation
{
    private readonly World world;
    private readonly List<Body> balls = [];

    public Simulation ()
    {
        world = new World (new WorldDef { Gravity = new (0f, -10f), EnableSleep = false, NativeWorkerCount = 1 });
        var floor = world.CreateBody (new BodyDef { Position = new (0f, -0.5f) });
        floor.CreateShape (new ShapeDef (), Polygon.MakeBox (1000f, 0.5f));
    }

    public int AddBall (Vector2 position, float radius)
    {
        var body = world.CreateBody (new BodyDef
        {
            Type = BodyType.Dynamic,
            Position = position,
            LinearDamping = 0.22f
        });
        var shape = new ShapeDef
        {
            Density = 1f,
            Material = new SurfaceMaterial { Friction = 0.3f, Restitution = 0.1f },
            Filter = new Filter { GroupIndex = -1 }
        };
        body.CreateShape (shape, new Circle (Vector2.Zero, radius));
        balls.Add (body);
        return balls.Count - 1;
    }

    public void Spring (int first, int second, float length)
    {
        world.CreateJoint (new DistanceJointDef
        {
            BodyA = balls[first],
            BodyB = balls[second],
            Length = length,
            EnableSpring = true,
            Hertz = 7f,
            DampingRatio = 0.78f
        });
    }

    public void SetVelocity (int index, Vector2 velocity)
    {
        var body = balls[index];
        body.LinearVelocity = velocity;
    }

    public Vector2 Position (int index) => balls[index].Position;

    public void Step () => world.Step (1f / 60f, 4);

    public void Dispose () => world.Destroy ();
}
